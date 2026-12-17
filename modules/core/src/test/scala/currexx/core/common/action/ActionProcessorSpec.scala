package currexx.core.common.action

import currexx.core.fixtures.Processing
import currexx.core.signal.SignalBatch
import cats.data.NonEmptyList
import cats.effect.std.KeyedMutex
import cats.effect.{Deferred, IO, Ref, Temporal}
import cats.syntax.foldable.*
import currexx.core.MockActionDispatcher
import currexx.core.fixtures.{Markets, Signals, Trades, Users}
import currexx.core.market.MarketService
import currexx.core.monitor.MonitorService
import currexx.core.signal.SignalService
import currexx.core.trade.{BrokerPosition, EntrySignal, ExitGuard, PendingOrder, PendingSettlement, RetryResult, TradeService}
import currexx.core.settings.SettingsService
import currexx.domain.errors.AppError
import currexx.domain.market.{CandleCount, CurrencyPair, Interval, TradeOrder}
import currexx.domain.signal.Direction
import currexx.domain.user.UserId
import kirill5k.common.cats.test.IOWordSpec
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.time.Instant
import scala.concurrent.duration.*

class ActionProcessorSpec extends IOWordSpec {

  given Logger[IO] = Slf4jLogger.getLogger[IO]

  private val requestedAt  = Instant.parse("2026-01-02T22:01:40Z")
  private val exitGuard    = ExitGuard(NonEmptyList.one("43"), Some(BigDecimal("1.23")))
  private val pendingClose = PendingOrder.Close(requestedAt, Trades.account, exitGuard)
  private val pendingEntry = PendingOrder.Open(requestedAt, Trades.account, EntrySignal(TradeOrder.Position.Buy))
  private val pendingState = Markets.state.copy(pendingOrder = Some(pendingClose))

  "An ActionProcessor" should {
    "forward the configured candle count when fetching market data" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val count                                       = CandleCount.from(250).toOption.get
      val pairs                                       = NonEmptyList.of(Markets.gbpeur)

      val result = for
        processed <- Deferred[IO, Unit]
        _ = when(tradesvc.fetchMarketData(Users.uid, pairs, Interval.H1, count)).thenReturn(processed.complete(()).void)
        dispatcher <- ActionDispatcher.make[IO]
        processor  <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _          <- dispatcher.dispatch(Action.FetchMarketData(Users.uid, pairs, Interval.H1, count))
        _          <- processor.run.interruptWhen(processed.get.attempt).compile.drain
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

      val signal     = Signals.trend(Direction.Upward)
      val dispatcher = MockActionDispatcher[IO]
      val result     = for
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _         <- dispatcher.dispatch(Action.ProcessSignals(Users.uid, Markets.gbpeur, Processing.batch(List(signal))))
        res       <- processor.run.compile.drain
      yield res

      result.asserting { r =>
        verify(marksvc).processSignals(Users.uid, Markets.gbpeur, Processing.batch(List(signal)))
        verifyPairLock(tradesvc)
        r mustBe ()
      }
    }

    "sleep in ScheduleMonitor before dispatching TriggerMonitor and retry TriggerMonitor on transient failures only" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val dispatcher                                  = MockActionDispatcher[IO]
      val mid                                         = currexx.core.fixtures.Monitors.mid
      val schedule                                    = Action.ScheduleMonitor(Users.uid, mid, 15.seconds, generation = 3L)
      val trigger                                     = Action.TriggerMonitor(Users.uid, mid, generation = 3L)
      val deletedTrigger                              = Action.TriggerMonitor(Users.uid, mid, generation = 4L)
      when(monsvc.runScheduled(Users.uid, mid, 3L)).thenReturn(IO.raiseError(new RuntimeException("mongo down")))
      when(monsvc.runScheduled(Users.uid, mid, 4L))
        .thenReturn(IO.raiseError(AppError.EntityDoesNotExist("Monitor", mid.value)))
      (for
        events    <- Ref.of[IO, List[String]](Nil)
        _         <- dispatcher.dispatch(schedule)
        _         <- dispatcher.dispatch(Action.Retried(trigger, 5))
        _         <- dispatcher.dispatch(deletedTrigger)
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)(using
          recordingSleeps(events),
          summon[Logger[IO]]
        )
        _        <- processor.run.compile.drain
        recorded <- events.get
      yield recorded).asserting { recorded =>
        recorded.sorted mustBe List("sleep 15s", "sleep 32s")
        dispatcher.submittedActions.toList must contain theSameElementsAs List(
          schedule,
          Action.Retried(trigger, 5),
          deletedTrigger,
          trigger,
          Action.Retried(trigger, 6)
        )
      }
    }

    "read and pass the current state to trade evaluation when its entry price is known" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val state                                       = Markets.state.copy(currentPosition = None)
      val dispatcher                                  = MockActionDispatcher[IO]
      when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturnIO(state)
      when(tradesvc.processMarketStateUpdate(state)).thenReturnUnit
      (for
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _         <- dispatcher.dispatch(Action.ProcessMarketStateUpdate(Users.uid, Markets.gbpeur))
        _         <- processor.run.compile.drain
      yield ()).asserting { _ =>
        verify(marksvc).getState(Users.uid, Markets.gbpeur)
        verify(tradesvc).processMarketStateUpdate(state)
        verifyPairLock(tradesvc)
        succeed
      }
    }

    "enrich a missing entry price before passing the repaired state to trade evaluation" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val snapshot                                    = Markets.state
      val position                                    = BrokerPosition.Open(snapshot.currentPosition.get.position, BigDecimal("1.25"))
      val repaired   = snapshot.copy(currentPosition = snapshot.currentPosition.map(_.copy(openPrice = Some(BigDecimal("1.25")))))
      val dispatcher = MockActionDispatcher[IO]
      when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturnIO(snapshot)
      when(tradesvc.findBrokerPosition(Users.uid, Markets.gbpeur)).thenReturnIO(position)
      when(marksvc.reconcileEntryPrice(snapshot, position)).thenReturnIO(repaired)
      when(tradesvc.processMarketStateUpdate(repaired)).thenReturnUnit
      (for
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _         <- dispatcher.dispatch(Action.ProcessMarketStateUpdate(Users.uid, Markets.gbpeur))
        _         <- processor.run.compile.drain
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
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _         <- processor.run.compile.drain
      yield ()).asserting { _ =>
        verify(marksvc).storePendingOrder(Users.uid, Markets.gbpeur, pendingClose)
        verifyPairLock(tradesvc)
        succeed
      }
    }

    "apply a placement together with the pending order that it settles" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val dispatcher                                  = MockActionDispatcher[IO]
      val settled                                     = PendingSettlement.Settled(requestedAt)
      when(marksvc.processTradeOrderPlacement(Trades.order, PendingSettlement.Direct)).thenReturnUnit
      when(marksvc.processTradeOrderPlacement(Trades.order, settled)).thenReturnUnit
      (for
        _         <- dispatcher.dispatch(Action.ProcessTradeOrderPlacement(Trades.order))
        _         <- dispatcher.dispatch(Action.ProcessTradeOrderPlacement(Trades.order, settled))
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _         <- processor.run.compile.drain
      yield ()).asserting { _ =>
        verify(marksvc).processTradeOrderPlacement(Trades.order, PendingSettlement.Direct)
        verify(marksvc).processTradeOrderPlacement(Trades.order, settled)
        verifyPairLock(tradesvc, count = 2)
        succeed
      }
    }

    "resume the stored pending orders" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val dispatcher                                  = MockActionDispatcher[IO]
      when(marksvc.resumePendingOrders).thenReturnUnit
      when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturnIO(pendingState)
      when(tradesvc.recoverPendingEntry(pendingState, pendingClose)).thenReturnIO(false)
      when(marksvc.resumePendingOrder(Users.uid, Markets.gbpeur, requestedAt)).thenReturnUnit
      (for
        _         <- dispatcher.dispatch(Action.ResumePendingOrders)
        _         <- dispatcher.dispatch(Action.ResumePendingOrder(Users.uid, Markets.gbpeur, requestedAt))
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _         <- processor.run.compile.drain
      yield ()).asserting { _ =>
        verify(marksvc).resumePendingOrders
        verify(marksvc).resumePendingOrder(Users.uid, Markets.gbpeur, requestedAt)
        verify(tradesvc).recoverPendingEntry(pendingState, pendingClose)
        verifyPairLock(tradesvc)
        succeed
      }
    }

    "skip expiry when the entry was already filled and its placement is being recovered" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val dispatcher                                  = MockActionDispatcher[IO]
      val state                                       = pendingState.copy(currentPosition = None, pendingOrder = Some(pendingEntry))
      when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturnIO(state)
      when(tradesvc.recoverPendingEntry(state, pendingEntry)).thenReturnIO(true)
      (for
        _         <- dispatcher.dispatch(Action.ResumePendingOrder(Users.uid, Markets.gbpeur, requestedAt))
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _         <- processor.run.compile.drain
      yield ()).asserting { _ =>
        verify(tradesvc).recoverPendingEntry(state, pendingEntry)
        verify(marksvc, never).resumePendingOrder(Users.uid, Markets.gbpeur, requestedAt)
        dispatcher.submittedActions must have size 1
      }
    }

    val resumeEntry = Action.ResumePendingOrder(Users.uid, Markets.gbpeur, requestedAt)
    List[(String, Throwable)](
      ("retry only the lookup on a temporary outage", AppError.BrokerUnavailable("503")),
      ("retain an order while authorization is unavailable", AppError.AccessDenied("401"))
    ).foreach { (description, error) =>
      s"$description during restart reconciliation" in {
        val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
        val dispatcher                                  = MockActionDispatcher[IO]
        val state                                       = pendingState.copy(currentPosition = None, pendingOrder = Some(pendingEntry))
        when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturnIO(state)
        when(tradesvc.recoverPendingEntry(state, pendingEntry)).thenReturn(IO.raiseError(error))
        (for
          _         <- dispatcher.dispatch(resumeEntry)
          processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
          _         <- processor.run.compile.drain
        yield ()).asserting { _ =>
          verify(tradesvc).recoverPendingEntry(state, pendingEntry)
          verify(marksvc, never).resumePendingOrder(Users.uid, Markets.gbpeur, requestedAt)
          dispatcher.submittedActions.toList mustBe List(resumeEntry, Action.Retried(resumeEntry, 1))
        }
      }
    }

    "discard directly under the pair lock when the broker position is unsafe during restart reconciliation" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val dispatcher                                  = MockActionDispatcher[IO]
      val flip  = PendingOrder.Flip(requestedAt, Trades.account, exitGuard, EntrySignal(TradeOrder.Position.Sell))
      val state = pendingState.copy(pendingOrder = Some(flip))
      when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturnIO(state)
      when(tradesvc.recoverPendingEntry(state, flip))
        .thenReturn(IO.raiseError(AppError.OrderPlacementBlocked(Markets.gbpeur, "hedged position")))
      when(marksvc.discardPendingOrder(Users.uid, Markets.gbpeur, requestedAt)).thenReturnUnit
      (for
        _         <- dispatcher.dispatch(resumeEntry)
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _         <- processor.run.compile.drain
      yield ()).asserting { _ =>
        verify(tradesvc).recoverPendingEntry(state, flip)
        verify(marksvc).discardPendingOrder(Users.uid, Markets.gbpeur, requestedAt)
        verify(marksvc, never).resumePendingOrder(Users.uid, Markets.gbpeur, requestedAt)
        dispatcher.submittedActions.toList mustBe List(resumeEntry)
      }
    }

    List[(String, Throwable)](
      "an unexpected error"    -> new RuntimeException("database is unreachable"),
      "a broker outage"        -> AppError.BrokerUnavailable("503"),
      "an access denied error" -> AppError.AccessDenied("401")
    ).foreach { (description, error) =>
      s"repeat an action that keeps a pending order for as long as it fails with $description" in {
        val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
        val dispatcher                                  = MockActionDispatcher[IO]
        val store                                       = Action.StorePendingOrder(Users.uid, Markets.gbpeur, pendingClose)
        val settled                                     = PendingSettlement.Settled(requestedAt)
        val settle                                      = Action.ProcessTradeOrderPlacement(Trades.order, settled)
        val resume                                      = Action.ResumePendingOrder(Users.uid, Markets.gbpeur, requestedAt)
        // Past the five attempts that any other action is given, and past the point where the delay stops growing
        val failing = List(store, Action.Retried(settle, 5), Action.Retried(resume, 40), Action.ResumePendingOrders)
        when(marksvc.storePendingOrder(Users.uid, Markets.gbpeur, pendingClose)).thenReturn(IO.raiseError(error))
        when(marksvc.processTradeOrderPlacement(Trades.order, settled)).thenReturn(IO.raiseError(error))
        when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturnIO(pendingState)
        when(tradesvc.recoverPendingEntry(pendingState, pendingClose)).thenReturnIO(false)
        when(marksvc.resumePendingOrder(Users.uid, Markets.gbpeur, requestedAt)).thenReturn(IO.raiseError(error))
        when(marksvc.resumePendingOrders).thenReturn(IO.raiseError(error))
        (for
          events    <- Ref.of[IO, List[String]](Nil)
          _         <- failing.traverse_(dispatcher.dispatch)
          processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)(using
            recordingSleeps(events),
            summon[Logger[IO]]
          )
          _        <- processor.run.compile.drain
          recorded <- events.get
        yield recorded).asserting { recorded =>
          recorded.sorted mustBe List("sleep 300s", "sleep 32s")
          dispatcher.submittedActions.toList must contain theSameElementsAs (failing ++ List(
            Action.Retried(store, 1),
            Action.Retried(settle, 6),
            Action.Retried(resume, 41),
            Action.Retried(Action.ResumePendingOrders, 1)
          ))
        }
      }
    }

    List[(String, AppError)](
      "missing settings"   -> AppError.NotSetup("Trade"),
      "missing state"      -> AppError.MissingMarketState(Markets.gbpeur),
      "a client rejection" -> AppError.ClientFailure("oanda", "bad request")
    ).foreach { (description, error) =>
      s"not retry an action that keeps a pending order forever on permanent $description" in {
        val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
        val dispatcher                                  = MockActionDispatcher[IO]
        val store                                       = Action.StorePendingOrder(Users.uid, Markets.gbpeur, pendingClose)
        val resume                                      = Action.ResumePendingOrder(Users.uid, Markets.gbpeur, requestedAt)
        when(marksvc.storePendingOrder(Users.uid, Markets.gbpeur, pendingClose)).thenReturn(IO.raiseError(error))
        when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturnIO(pendingState)
        when(tradesvc.recoverPendingEntry(pendingState, pendingClose)).thenReturn(IO.raiseError(error))
        (for
          _         <- dispatcher.dispatch(store)
          _         <- dispatcher.dispatch(resume)
          processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
          _         <- processor.run.compile.drain
        yield ()).asserting { _ =>
          dispatcher.submittedActions.toList mustBe List(store, resume)
        }
      }
    }

    "wait for the delay of the attempt before sending a pending order again" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val dispatcher                                  = MockActionDispatcher[IO]
      (for
        events <- Ref.of[IO, List[String]](Nil)
        _ = when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturn(events.update(_ :+ "state").as(pendingState))
        _ = when(tradesvc.retryPendingOrder(pendingState, requestedAt)).thenReturn(events.update(_ :+ "retry").as(RetryResult.Done))
        _         <- dispatcher.dispatch(Action.RetryPendingOrder(Users.uid, Markets.gbpeur, requestedAt, 3))
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)(using
          recordingSleeps(events),
          summon[Logger[IO]]
        )
        _        <- processor.run.compile.drain
        recorded <- events.get
      yield recorded).asserting { recorded =>
        recorded mustBe List("sleep 120s", "state", "retry")
        verify(tradesvc).retryPendingOrder(pendingState, requestedAt)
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
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)(using
          recordingSleeps(events),
          summon[Logger[IO]]
        )
        _        <- processor.run.compile.drain
        recorded <- events.get
      yield recorded).asserting { recorded =>
        recorded mustBe List("sleep 240s")
        verifyPairLock(tradesvc)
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
          contended <- Deferred[IO, Unit]
          _ = when(marksvc.getState(any[UserId], any[CurrencyPair])).thenAnswer { invocation =>
            val cp = invocation.getArgument[CurrencyPair](1)
            events.update(_ :+ s"read $cp").as(if cp == pair then state else pendingState)
          }
          // When the pairs match the first lookup also returns `state`.
          retryState = if samePair then state else pendingState
          _          = when(tradesvc.retryPendingOrder(retryState, requestedAt)).thenReturn(
            entered.complete(()).void >> release.get >> events.update(_ :+ "retry finished").as(RetryResult.Done)
          )
          _ = when(tradesvc.processMarketStateUpdate(state)).thenReturn(
            events.update(_ :+ "evaluated") >> evaluated.complete(()).void
          )
          dispatcher <- ActionDispatcher.make[IO]
          processor  <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc, onContention = Some(contended))(using
            recordingSleeps(events),
            summon[Logger[IO]]
          )
          recorded <- processor.run.compile.drain.background.use { _ =>
            for
              _                <- dispatcher.dispatch(Action.RetryPendingOrder(Users.uid, Markets.gbpeur, requestedAt, 1))
              _                <- entered.get
              _                <- dispatcher.dispatch(Action.ProcessMarketStateUpdate(Users.uid, pair))
              ranWhileRetrying <-
                if samePair then IO.race(evaluated.get, contended.get).map(_.isLeft)
                else evaluated.get.as(true)
              _        <- release.complete(())
              _        <- evaluated.get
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

    val retry     = Action.RetryPendingOrder(Users.uid, Markets.gbpeur, requestedAt, 4)
    val next      = Action.RetryPendingOrder(Users.uid, Markets.gbpeur, requestedAt, 5)
    val reconcile = Action.ResumePendingOrder(Users.uid, Markets.gbpeur, requestedAt)
    List[(String, IO[RetryResult], Action)](
      ("retry a closed market", IO.pure(RetryResult.MarketClosed), next),
      ("retry a transient database error", IO.raiseError(new RuntimeException("settings could not be read")), next),
      ("retry a rate limit", IO.raiseError(AppError.BrokerUnavailable("429")), next),
      (
        "retry a market-data feed failure without discarding the pending order",
        IO.raiseError(AppError.MarketDataUnavailable("twelve-data", "HTTP 400")),
        next
      ),
      ("retain the pending order while settings are missing", IO.raiseError(AppError.NotSetup("Trade")), next),
      ("retain an exit during price feed authorization failures", IO.raiseError(AppError.AccessDenied("401")), next),
      ("reconcile an uncertain entry without resubmitting", IO.raiseError(AppError.OrderOutcomeUnknown("no confirmation")), reconcile)
    ).foreach { (description, result, expected) =>
      description in {
        val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
        val dispatcher                                  = MockActionDispatcher[IO]
        when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturnIO(pendingState)
        when(tradesvc.retryPendingOrder(pendingState, requestedAt)).thenReturn(result)
        (for
          events    <- Ref.of[IO, List[String]](Nil)
          _         <- dispatcher.dispatch(retry)
          processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)(using
            recordingSleeps(events),
            summon[Logger[IO]]
          )
          _        <- processor.run.compile.drain
          recorded <- events.get
        yield recorded).asserting { recorded =>
          recorded mustBe List("sleep 240s")
          dispatcher.submittedActions.toList mustBe List(retry, expected)
        }
      }
    }

    List[(String, IO[RetryResult])](
      ("discard when retry reports Discard", IO.pure(RetryResult.Discard)),
      ("discard a permanent broker rejection", IO.raiseError(AppError.ClientFailure("oanda", "Open position returned 400"))),
      ("discard a replaced position", IO.raiseError(AppError.OrderPlacementBlocked(Markets.gbpeur, "changed")))
    ).foreach { (description, result) =>
      s"$description directly under the pair lock" in {
        val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
        val dispatcher                                  = MockActionDispatcher[IO]
        when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturnIO(pendingState)
        when(tradesvc.retryPendingOrder(pendingState, requestedAt)).thenReturn(result)
        when(marksvc.discardPendingOrder(Users.uid, Markets.gbpeur, requestedAt)).thenReturnUnit
        (for
          events    <- Ref.of[IO, List[String]](Nil)
          _         <- dispatcher.dispatch(retry)
          processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)(using
            recordingSleeps(events),
            summon[Logger[IO]]
          )
          _        <- processor.run.compile.drain
          recorded <- events.get
        yield recorded).asserting { recorded =>
          recorded mustBe List("sleep 240s")
          verify(marksvc).discardPendingOrder(Users.uid, Markets.gbpeur, requestedAt)
          dispatcher.submittedActions.toList mustBe List(retry)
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
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)(using
          recordingSleeps(events),
          summon[Logger[IO]]
        )
        _        <- processor.run.compile.drain
        recorded <- events.get
      yield recorded).asserting { recorded =>
        recorded mustBe List("sleep 30s")
        verifyPairLock(tradesvc)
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
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _         <- processor.run.compile.drain
      yield ()).asserting { _ =>
        dispatcher.submittedActions.toList mustBe List(closeAll, closeOne, Action.Retried(closeOne, 1))
      }
    }

    "bound retries of ordinary broker and market-data outages without repeating uncertain entries" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val dispatcher                                  = MockActionDispatcher[IO]
      val close                                       = Action.CloseOpenOrders(Users.uid, Markets.gbpeur)
      val evaluate                                    = Action.ProcessMarketStateUpdate(Users.uid, Markets.gbpusd)
      val feedOutage                                  = Action.ProcessMarketStateUpdate(Users.uid, Markets.gbpeur)
      val actions                                     = List(
        Action.Retried(close, 4),
        Action.Retried(close, 5),
        Action.Retried(feedOutage, 4),
        Action.Retried(feedOutage, 5),
        evaluate
      )
      when(tradesvc.closeOpenOrders(Users.uid, Markets.gbpeur)).thenReturn(IO.raiseError(AppError.BrokerUnavailable("503")))
      when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturnIO(Markets.state.copy(currentPosition = None))
      when(tradesvc.processMarketStateUpdate(Markets.state.copy(currentPosition = None)))
        .thenReturn(IO.raiseError(AppError.MarketDataUnavailable("twelve-data", "Rate limit exceeded after 3 retries")))
      when(marksvc.getState(Users.uid, Markets.gbpusd))
        .thenReturnIO(Markets.state.copy(currencyPair = Markets.gbpusd, currentPosition = None))
      when(tradesvc.processMarketStateUpdate(Markets.state.copy(currencyPair = Markets.gbpusd, currentPosition = None)))
        .thenReturn(IO.raiseError(AppError.OrderOutcomeUnknown("unconfirmed")))

      (for
        events    <- Ref.of[IO, List[String]](Nil)
        _         <- actions.traverse_(dispatcher.dispatch)
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)(using recordingSleeps(events), summon[Logger[IO]])
        _         <- processor.run.compile.drain
      yield ()).asserting { _ =>
        dispatcher.submittedActions.toList must contain theSameElementsAs (actions ++ List(
          Action.Retried(close, 5),
          Action.Retried(feedOutage, 5)
        ))
      }
    }

    "identify the user and pairs in retry logs without including action payloads" in {
      val uid       = Users.uid
      val cp        = Markets.gbpeur
      val pairs     = NonEmptyList.of(cp, Markets.gbpusd)
      val placement = Action.ProcessTradeOrderPlacement(Trades.order)
      placement.logName mustBe s"ProcessTradeOrderPlacement($uid/$cp)"
      Action.Retried(placement, 1).logName mustBe placement.logName
      Action.CloseOpenOrders(uid, cp).logName mustBe s"CloseOpenOrders($uid/$cp)"
      Action.CloseAllOpenOrders(uid).logName mustBe s"CloseAllOpenOrders($uid)"
      Action.StorePendingOrder(uid, cp, pendingClose).logName mustBe s"StorePendingOrder($uid/$cp)"
      Action.ProcessMarketData(uid, Markets.timeSeriesData).logName mustBe s"ProcessMarketData($uid/$cp)"
      Action.FetchMarketData(uid, pairs, Interval.H1, CandleCount.Default).logName mustBe s"FetchMarketData($uid/[$cp,${Markets.gbpusd}])"
    }

    "retry an unsaved flip transition even when it started without a pending order" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val dispatcher                                  = MockActionDispatcher[IO]
      val exit = Trades.order.copy(order = TradeOrder.Exit(Markets.gbpeur, Some(BigDecimal(Markets.priceRange.close))))
      val remaining: PendingOrder.Open = PendingOrder.Open(requestedAt, Trades.account, EntrySignal(TradeOrder.Position.Sell))
      val settlement                   = PendingSettlement.PartialFlip(None, remaining)
      val partial                      = Action.ProcessTradeOrderPlacement(exit, settlement)
      when(marksvc.processTradeOrderPlacement(exit, settlement)).thenReturn(IO.raiseError(new RuntimeException("db unavailable")))
      (for
        events    <- Ref.of[IO, List[String]](Nil)
        _         <- dispatcher.dispatch(Action.Retried(partial, 5))
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)(using recordingSleeps(events), summon[Logger[IO]])
        _         <- processor.run.compile.drain
      yield ()).asserting { _ =>
        verify(marksvc).processTradeOrderPlacement(exit, settlement)
        dispatcher.submittedActions.toList mustBe List(Action.Retried(partial, 5), Action.Retried(partial, 6))
      }
    }

    "give up an action that keeps no pending order after five retries" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val dispatcher                                  = MockActionDispatcher[IO]
      val placement                                   = Action.ProcessTradeOrderPlacement(Trades.order)
      when(marksvc.processTradeOrderPlacement(Trades.order, PendingSettlement.Direct))
        .thenReturn(IO.raiseError(new RuntimeException("database is unreachable")))
      (for
        events    <- Ref.of[IO, List[String]](Nil)
        _         <- dispatcher.dispatch(Action.Retried(placement, 4))
        _         <- dispatcher.dispatch(Action.Retried(placement, 5))
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)(using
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

  private def verifyPairLock(trades: TradeService[IO], count: Int = 1): Unit =
    val _ = verify(trades, times(count)).withPairLock(eqTo(Users.uid), eqTo(Markets.gbpeur))(any[IO[Unit]])
    verifyNoMoreInteractions(trades)

  private def makeProcessor(
      dispatcher: ActionDispatcher[IO],
      monitors: MonitorService[IO],
      signals: SignalService[IO],
      markets: MarketService[IO],
      trades: TradeService[IO],
      settings: SettingsService[IO],
      onContention: Option[Deferred[IO, Unit]] = None
  )(using Temporal[IO], Logger[IO]): IO[ActionProcessor[IO]] =
    for
      mutex  <- KeyedMutex[IO, (UserId, CurrencyPair)]
      active <- Ref.of[IO, Set[(UserId, CurrencyPair)]](Set.empty)
    yield
      when(trades.withPairLock(any[UserId], any[CurrencyPair])(any[IO[Unit]])).thenAnswer { call =>
        val key  = call.getArgument[UserId](0) -> call.getArgument[CurrencyPair](1)
        val body = call.getArgument[IO[Unit]](2)
        val note = onContention.fold(IO.unit)(d => active.get.flatMap(held => IO.whenA(held.contains(key))(d.complete(()).void)))
        note >> mutex.lock(key).surround(active.update(_ + key).bracket(_ => body)(_ => active.update(_ - key)))
      }
      ActionProcessor[IO](dispatcher, monitors, signals, markets, trades, settings)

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
