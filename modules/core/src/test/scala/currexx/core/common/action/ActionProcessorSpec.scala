package currexx.core.common.action

import currexx.core.fixtures.Processing
import currexx.core.signal.SignalBatch
import cats.data.NonEmptyList
import cats.effect.{Deferred, IO, Ref, Temporal}
import cats.syntax.foldable.*
import currexx.core.MockActionDispatcher
import currexx.core.fixtures.{Markets, Signals, Trades, Users}
import currexx.core.market.MarketService
import currexx.core.monitor.MonitorService
import currexx.core.signal.SignalService
import currexx.core.trade.{BrokerPosition, PendingOrder, TradeAction, TradeService}
import currexx.core.settings.SettingsService
import currexx.domain.errors.AppError
import currexx.domain.market.{CandleCount, CurrencyPair, Interval}
import currexx.domain.signal.Direction
import currexx.domain.user.UserId
import kirill5k.common.cats.test.IOWordSpec
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.time.Instant
import scala.concurrent.duration.*

class ActionProcessorSpec extends IOWordSpec {

  given Logger[IO] = Slf4jLogger.getLogger[IO]

  "An ActionProcessor" should {
    "forward the configured candle count when fetching market data" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val count                                       = CandleCount.from(250).toOption.get
      val pairs                                       = NonEmptyList.of(Markets.gbpeur)

      val result = for
        processed <- Deferred[IO, Unit]
        _ = when(tradesvc.fetchMarketData(Users.uid, pairs, Interval.H1, count)).thenReturn(processed.complete(()).void)
        dispatcher <- ActionDispatcher.make[IO]
        processor  <- ActionProcessor.make[IO](dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _          <- dispatcher.dispatch(Action.FetchMarketData(Users.uid, pairs, Interval.H1, count))
        _          <- processor.run.interruptWhen(processed.get.attempt).compile.drain.timeout(3.seconds)
      yield ()

      result.asserting { _ =>
        verify(tradesvc).fetchMarketData(Users.uid, pairs, Interval.H1, count)
        verifyNoMoreInteractions(tradesvc)
        succeed
      }
    }

    "process detected signal batches" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks

      when(marksvc.processSignals(any[UserId], any[CurrencyPair], any[SignalBatch])).thenReturn(IO.unit)

      val signal = Signals.trend(Direction.Upward)
      val result = for
        dispatcher <- ActionDispatcher.make[IO]
        processor  <- ActionProcessor.make[IO](dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _          <- dispatcher.dispatch(Action.ProcessSignals(Users.uid, Markets.gbpeur, Processing.batch(List(signal))))
        res        <- processor.run.interruptAfter(2.second).compile.drain
      yield res

      result.asserting { r =>
        verify(marksvc).processSignals(Users.uid, Markets.gbpeur, Processing.batch(List(signal)))
        r mustBe ()
      }
    }

    "read and pass the current state to trade evaluation when its entry price is known" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val state                                       = Markets.state.copy(currentPosition = None)
      when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturnIO(state)
      when(tradesvc.processMarketStateUpdate(state)).thenReturnUnit
      (for
        dispatcher <- ActionDispatcher.make[IO]
        processor  <- ActionProcessor.make[IO](dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _          <- dispatcher.dispatch(Action.ProcessMarketStateUpdate(Users.uid, Markets.gbpeur))
        _          <- processor.run.interruptAfter(2.second).compile.drain
      yield ()).asserting { _ =>
        verify(marksvc).getState(Users.uid, Markets.gbpeur)
        verify(tradesvc).processMarketStateUpdate(state)
        verifyNoMoreInteractions(tradesvc)
        succeed
      }
    }

    "enrich a missing entry price before passing the repaired state to trade evaluation" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val snapshot                                    = Markets.state
      val position                                    = BrokerPosition.Open(snapshot.currentPosition.get.position, BigDecimal("1.25"))
      val repaired = snapshot.copy(currentPosition = snapshot.currentPosition.map(_.copy(openPrice = Some(BigDecimal("1.25")))))
      when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturnIO(snapshot)
      when(tradesvc.findBrokerPosition(Users.uid, Markets.gbpeur)).thenReturnIO(position)
      when(marksvc.reconcileEntryPrice(snapshot, position)).thenReturnIO(repaired)
      when(tradesvc.processMarketStateUpdate(repaired)).thenReturnUnit
      (for
        dispatcher <- ActionDispatcher.make[IO]
        processor  <- ActionProcessor.make[IO](dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _          <- dispatcher.dispatch(Action.ProcessMarketStateUpdate(Users.uid, Markets.gbpeur))
        _          <- processor.run.interruptAfter(2.second).compile.drain
      yield ()).asserting { _ =>
        verify(marksvc).reconcileEntryPrice(snapshot, position)
        verify(tradesvc).processMarketStateUpdate(repaired)
        succeed
      }
    }

    "store an order that the broker did not confirm on the market state" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val dispatcher                                  = MockActionDispatcher[IO]
      when(marksvc.storePendingOrder(Users.uid, Markets.gbpeur, pendingClose)).thenReturnUnit
      (for
        _         <- dispatcher.dispatch(Action.StorePendingOrder(Users.uid, Markets.gbpeur, pendingClose))
        processor <- ActionProcessor.make[IO](dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _         <- processor.run.compile.drain
      yield ()).asserting { _ =>
        verify(marksvc).storePendingOrder(Users.uid, Markets.gbpeur, pendingClose)
        verifyNoInteractions(tradesvc)
        succeed
      }
    }

    "apply a placement together with the pending order that it settles" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val dispatcher                                  = MockActionDispatcher[IO]
      when(marksvc.processTradeOrderPlacement(Trades.order, None)).thenReturnUnit
      when(marksvc.processTradeOrderPlacement(Trades.order, Some(requestedAt))).thenReturnUnit
      (for
        _         <- dispatcher.dispatch(Action.ProcessTradeOrderPlacement(Trades.order))
        _         <- dispatcher.dispatch(Action.ProcessTradeOrderPlacement(Trades.order, Some(requestedAt)))
        processor <- ActionProcessor.make[IO](dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _         <- processor.run.compile.drain
      yield ()).asserting { _ =>
        verify(marksvc).processTradeOrderPlacement(Trades.order, None)
        verify(marksvc).processTradeOrderPlacement(Trades.order, Some(requestedAt))
        verifyNoInteractions(tradesvc)
        succeed
      }
    }

    "discard a pending order that will not be sent again" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val dispatcher                                  = MockActionDispatcher[IO]
      when(marksvc.discardPendingOrder(Users.uid, Markets.gbpeur, requestedAt)).thenReturnUnit
      (for
        _         <- dispatcher.dispatch(Action.DiscardPendingOrder(Users.uid, Markets.gbpeur, requestedAt))
        processor <- ActionProcessor.make[IO](dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _         <- processor.run.compile.drain
      yield ()).asserting { _ =>
        verify(marksvc).discardPendingOrder(Users.uid, Markets.gbpeur, requestedAt)
        verifyNoInteractions(tradesvc)
        succeed
      }
    }

    "resume the stored pending orders" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val dispatcher                                  = MockActionDispatcher[IO]
      when(marksvc.resumePendingOrders).thenReturnUnit
      when(marksvc.resumePendingOrder(Users.uid, Markets.gbpeur, requestedAt)).thenReturnUnit
      (for
        _         <- dispatcher.dispatch(Action.ResumePendingOrders)
        _         <- dispatcher.dispatch(Action.ResumePendingOrder(Users.uid, Markets.gbpeur, requestedAt))
        processor <- ActionProcessor.make[IO](dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _         <- processor.run.compile.drain
      yield ()).asserting { _ =>
        verify(marksvc).resumePendingOrders
        verify(marksvc).resumePendingOrder(Users.uid, Markets.gbpeur, requestedAt)
        verifyNoInteractions(tradesvc)
        succeed
      }
    }

    List[(String, Throwable)](
      "an unexpected error" -> new RuntimeException("database is unreachable"),
      "a domain error"      -> AppError.MissingMarketState(Markets.gbpeur)
    ).foreach { (description, error) =>
      s"repeat an action that keeps a pending order for as long as it fails with $description" in {
        val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
        val dispatcher                                  = MockActionDispatcher[IO]
        val store                                       = Action.StorePendingOrder(Users.uid, Markets.gbpeur, pendingClose)
        val settle                                      = Action.ProcessTradeOrderPlacement(Trades.order, Some(requestedAt))
        val discard                                     = Action.DiscardPendingOrder(Users.uid, Markets.gbpeur, requestedAt)
        val resume                                      = Action.ResumePendingOrder(Users.uid, Markets.gbpeur, requestedAt)
        // Past the five attempts that any other action is given, and past the point where the delay stops growing
        val failing =
          List(store, Action.Retried(settle, 5), Action.Retried(discard, 8), Action.Retried(resume, 40), Action.ResumePendingOrders)
        when(marksvc.storePendingOrder(Users.uid, Markets.gbpeur, pendingClose)).thenReturn(IO.raiseError(error))
        when(marksvc.processTradeOrderPlacement(Trades.order, Some(requestedAt))).thenReturn(IO.raiseError(error))
        when(marksvc.discardPendingOrder(Users.uid, Markets.gbpeur, requestedAt)).thenReturn(IO.raiseError(error))
        when(marksvc.resumePendingOrder(Users.uid, Markets.gbpeur, requestedAt)).thenReturn(IO.raiseError(error))
        when(marksvc.resumePendingOrders).thenReturn(IO.raiseError(error))
        (for
          events    <- Ref.of[IO, List[String]](Nil)
          _         <- failing.traverse_(dispatcher.dispatch)
          processor <- ActionProcessor.make[IO](dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)(using
            recordingSleeps(events),
            summon[Logger[IO]]
          )
          _        <- processor.run.compile.drain
          recorded <- events.get
        yield recorded).asserting { recorded =>
          recorded.sorted mustBe List("sleep 256s", "sleep 300s", "sleep 32s")
          dispatcher.submittedActions.toSet mustBe failing.toSet ++ Set(
            Action.Retried(store, 1),
            Action.Retried(settle, 6),
            Action.Retried(discard, 9),
            Action.Retried(resume, 41),
            Action.Retried(Action.ResumePendingOrders, 1)
          )
        }
      }
    }

    "wait for the delay of the attempt before sending a pending order again" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val dispatcher                                  = MockActionDispatcher[IO]
      (for
        events <- Ref.of[IO, List[String]](Nil)
        _ = when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturn(events.update(_ :+ "state").as(pendingState))
        _ = when(tradesvc.retryPendingOrder(pendingState, requestedAt, 3)).thenReturn(events.update(_ :+ "retry"))
        _         <- dispatcher.dispatch(Action.RetryPendingOrder(Users.uid, Markets.gbpeur, requestedAt, 3))
        processor <- ActionProcessor.make[IO](dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)(using
          recordingSleeps(events),
          summon[Logger[IO]]
        )
        _        <- processor.run.compile.drain
        recorded <- events.get
      yield recorded).asserting { recorded =>
        recorded mustBe List("sleep 120s", "state", "retry")
        verify(tradesvc).retryPendingOrder(pendingState, requestedAt, 3)
        dispatcher.submittedActions must have size 1
      }
    }

    "dispatch the next attempt when the market state of a pending order cannot be read" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val dispatcher                                  = MockActionDispatcher[IO]
      when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturn(IO.raiseError(new RuntimeException("state could not be read")))
      (for
        events    <- Ref.of[IO, List[String]](Nil)
        _         <- dispatcher.dispatch(Action.RetryPendingOrder(Users.uid, Markets.gbpeur, requestedAt, 4))
        processor <- ActionProcessor.make[IO](dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)(using
          recordingSleeps(events),
          summon[Logger[IO]]
        )
        _        <- processor.run.compile.drain
        recorded <- events.get
      yield recorded).asserting { recorded =>
        recorded mustBe List("sleep 240s")
        verifyNoInteractions(tradesvc)
        dispatcher.submittedActions.toList mustBe List(
          Action.RetryPendingOrder(Users.uid, Markets.gbpeur, requestedAt, 4),
          Action.RetryPendingOrder(Users.uid, Markets.gbpeur, requestedAt, 5)
        )
      }
    }

    List(true, false).foreach { samePair =>
      val description =
        if samePair then "wait for its pair's in-flight retry before reading state" else "evaluate another pair while a retry is in flight"
      s"$description" in {
        val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
        val pair                                        = if samePair then Markets.gbpeur else Markets.gbpusd
        val state                                       = Markets.state.copy(currencyPair = pair, currentPosition = None)

        (for
          events    <- Ref.of[IO, List[String]](Nil)
          entered   <- Deferred[IO, Unit]
          release   <- Deferred[IO, Unit]
          evaluated <- Deferred[IO, Unit]
          _ = when(marksvc.getState(any[UserId], any[CurrencyPair])).thenAnswer { invocation =>
            val cp = invocation.getArgument[CurrencyPair](1)
            events.update(_ :+ s"read $cp").as(if cp == pair then state else pendingState)
          }
          // When the pairs match the first lookup also returns `state`.
          retryState = if samePair then state else pendingState
          _          = when(tradesvc.retryPendingOrder(retryState, requestedAt, 1)).thenReturn(
            entered.complete(()).void >> release.get >> events.update(_ :+ "retry finished")
          )
          _ = when(tradesvc.processMarketStateUpdate(state)).thenReturn(
            events.update(_ :+ "evaluated") >> evaluated.complete(()).void
          )
          dispatcher <- ActionDispatcher.make[IO]
          processor  <- ActionProcessor.make[IO](dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)(using
            recordingSleeps(events),
            summon[Logger[IO]]
          )
          recorded <- processor.run.compile.drain.background.use { _ =>
            for
              _                <- dispatcher.dispatch(Action.RetryPendingOrder(Users.uid, Markets.gbpeur, requestedAt, 1))
              _                <- entered.get.timeout(3.seconds)
              _                <- dispatcher.dispatch(Action.ProcessMarketStateUpdate(Users.uid, pair))
              ranWhileRetrying <-
                if samePair then evaluated.get.as(true).timeoutTo(100.millis, IO.pure(false))
                else evaluated.get.as(true).timeout(3.seconds)
              _        <- release.complete(())
              _        <- evaluated.get.timeout(3.seconds)
              recorded <- events.get
            yield (ranWhileRetrying, recorded)
          }
        yield recorded).asserting { case (ranWhileRetrying, events) =>
          ranWhileRetrying mustBe !samePair
          if samePair then events.filterNot(_.startsWith("sleep")) mustBe List(s"read $pair", "retry finished", s"read $pair", "evaluated")
          else events must contain("evaluated")
        }
      }
    }

    List[(String, Throwable)](
      "an unexpected error" -> new RuntimeException("settings could not be read"),
      "a domain error"      -> AppError.NotSetup("Trade")
    ).foreach { (description, error) =>
      s"dispatch the next attempt when sending a pending order again fails with $description" in {
        val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
        val dispatcher                                  = MockActionDispatcher[IO]
        when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturnIO(pendingState)
        when(tradesvc.retryPendingOrder(pendingState, requestedAt, 4)).thenReturn(IO.raiseError(error))
        (for
          events    <- Ref.of[IO, List[String]](Nil)
          _         <- dispatcher.dispatch(Action.RetryPendingOrder(Users.uid, Markets.gbpeur, requestedAt, 4))
          processor <- ActionProcessor.make[IO](dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)(using
            recordingSleeps(events),
            summon[Logger[IO]]
          )
          _        <- processor.run.compile.drain
          recorded <- events.get
        yield recorded).asserting { recorded =>
          recorded mustBe List("sleep 240s")
          // Neither dropped as a domain error nor limited to the five attempts of a generic retry
          dispatcher.submittedActions.toList mustBe List(
            Action.RetryPendingOrder(Users.uid, Markets.gbpeur, requestedAt, 4),
            Action.RetryPendingOrder(Users.uid, Markets.gbpeur, requestedAt, 5)
          )
        }
      }
    }

    "stop sending a pending order again once the market state of its pair is gone" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val dispatcher                                  = MockActionDispatcher[IO]
      when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturn(IO.raiseError(AppError.MissingMarketState(Markets.gbpeur)))
      (for
        events    <- Ref.of[IO, List[String]](Nil)
        _         <- dispatcher.dispatch(Action.RetryPendingOrder(Users.uid, Markets.gbpeur, requestedAt, 1))
        processor <- ActionProcessor.make[IO](dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)(using
          recordingSleeps(events),
          summon[Logger[IO]]
        )
        _        <- processor.run.compile.drain
        recorded <- events.get
      yield recorded).asserting { recorded =>
        recorded mustBe List("sleep 30s")
        verifyNoInteractions(tradesvc)
        dispatcher.submittedActions must have size 1
      }
    }

    "keep dropping domain errors and retrying unexpected errors of other actions" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val dispatcher                                  = MockActionDispatcher[IO]
      val closeAll                                    = Action.CloseAllOpenOrders(Users.uid)
      val closeOne                                    = Action.CloseOpenOrders(Users.uid, Markets.gbpeur)
      when(tradesvc.closeOpenOrders(Users.uid)).thenReturn(IO.raiseError(AppError.MissingMarketState(Markets.gbpeur)))
      when(tradesvc.closeOpenOrders(Users.uid, Markets.gbpeur)).thenReturn(IO.raiseError(new RuntimeException("broker is unreachable")))
      (for
        _         <- dispatcher.dispatch(closeAll)
        _         <- dispatcher.dispatch(closeOne)
        processor <- ActionProcessor.make[IO](dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _         <- processor.run.compile.drain
      yield ()).asserting { _ =>
        dispatcher.submittedActions.toList mustBe List(closeAll, closeOne, Action.Retried(closeOne, 1))
      }
    }

    "give up an action that keeps no pending order after five retries" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val dispatcher                                  = MockActionDispatcher[IO]
      val placement                                   = Action.ProcessTradeOrderPlacement(Trades.order)
      when(marksvc.processTradeOrderPlacement(Trades.order, None))
        .thenReturn(IO.raiseError(new RuntimeException("database is unreachable")))
      (for
        events    <- Ref.of[IO, List[String]](Nil)
        _         <- dispatcher.dispatch(Action.Retried(placement, 4))
        _         <- dispatcher.dispatch(Action.Retried(placement, 5))
        processor <- ActionProcessor.make[IO](dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)(using
          recordingSleeps(events),
          summon[Logger[IO]]
        )
        _        <- processor.run.compile.drain
        recorded <- events.get
      yield recorded).asserting { recorded =>
        recorded.sorted mustBe List("sleep 16s", "sleep 32s")
        dispatcher.submittedActions.toList mustBe List(
          Action.Retried(placement, 4),
          Action.Retried(placement, 5),
          Action.Retried(placement, 5)
        )
      }
    }

  }

  private val requestedAt  = Instant.parse("2026-01-02T22:01:40Z")
  private val pendingClose = PendingOrder(TradeAction.ClosePosition, requestedAt, "market is closed", Trades.account)
  private val pendingState = Markets.state.copy(pendingOrder = Some(pendingClose))

  // Records each sleep in place of waiting for it, so that a retry delay of minutes is observed without the wait
  private def recordingSleeps(events: Ref[IO, List[String]]): Temporal[IO] =
    val io = IO.asyncForIO
    new Temporal[IO]:
      export io.{canceled, cede, deferred, flatMap, forceR, handleErrorWith, monotonic, never, onCancel, pure, raiseError}
      export io.{realTime, ref, start, tailRecM, uncancelable, unique}
      def sleep(time: FiniteDuration): IO[Unit] = events.update(_ :+ s"sleep ${time.toSeconds}s")

  def mocks: (MonitorService[IO], SignalService[IO], MarketService[IO], TradeService[IO], SettingsService[IO]) =
    (mock[MonitorService[IO]], mock[SignalService[IO]], mock[MarketService[IO]], mock[TradeService[IO]], mock[SettingsService[IO]])
}
