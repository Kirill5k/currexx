package currexx.core.common.action

import cats.data.NonEmptyList
import cats.effect.std.KeyedMutex
import cats.effect.{Deferred, IO, Ref, Temporal}
import cats.syntax.foldable.*
import currexx.clients.broker.BrokerClient
import currexx.clients.data.MarketDataClient
import currexx.core.MockActionDispatcher
import currexx.core.fixtures.{InMemoryMarketStateRepository, Markets, Processing, Settings, Signals, Trades, Users}
import currexx.core.market.{MarketService, MarketState, PositionState}
import currexx.core.market.db.MarketStateRepository
import currexx.core.monitor.MonitorService
import currexx.core.settings.SettingsService
import currexx.core.signal.SignalService
import currexx.core.trade.db.{OrderStatusRepository, TradeOrderRepository}
import currexx.core.trade.{
  BrokerPosition,
  EntrySignal,
  ExitGuard,
  PendingOrder,
  PendingSettlement,
  RetryResult,
  Rule,
  TradeAction,
  TradeOrderPlacement,
  TradeService,
  TradeStrategy
}
import currexx.domain.errors.AppError
import currexx.domain.market.{CandleCount, CurrencyPair, Interval, OrderPlacementResult, OrderPlacementStatus, OrderRef, TradeOrder}
import currexx.domain.signal.{Condition, Direction, ValueRole}
import currexx.domain.user.UserId
import kirill5k.common.cats.Clock
import kirill5k.common.cats.test.IOWordSpec
import org.mockito.ArgumentMatchers.argThat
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
  private val initialTime  = Markets.ts
  private val newerCandle  = initialTime.plusSeconds(3600)
  private val initialState = Markets.state.copy(
    currentPosition = None,
    configRevision = Some(0L),
    sources = Processing.sources,
    interval = Some(Interval.H1),
    lastCandleTime = Some(initialTime),
    lastTimeStateCandle = Some(initialTime),
    pendingOrder = Some(pendingEntry)
  )
  private val recoveredFill = Trades.order.copy(
    time = requestedAt.plusSeconds(1),
    executions = List(Trades.execution.copy(time = requestedAt.plusSeconds(1))),
    brokerPosition = Some(BrokerPosition.Open(TradeOrder.Position.Buy, BigDecimal("1.15")))
  )
  private val recoveredPosition = PositionState(TradeOrder.Position.Buy, requestedAt.plusSeconds(1), Some(BigDecimal("1.15")))
  private val reconcileOrder    = pendingEntry.toReconcile
  private val nextCandle        = Action.ProcessSignals(
    Users.uid,
    Markets.gbpeur,
    Processing.batch(List(Signals.trend(Direction.Downward, time = newerCandle)))
  )

  "An ActionProcessor" should {
    "persist a failed native order reference before recovery, even if its signal expires during a database outage" in {
      val original =
        PendingOrder.Flip(requestedAt, Trades.account, exitGuard, EntrySignal(TradeOrder.Position.Buy, Some(initialTime), Some(0L)))
      val ref    = OrderRef("native-order", Some("500"))
      val marked = PendingOrder.Reconcile(
        requestedAt,
        Trades.account,
        TradeOrder.Position.Buy,
        Some(exitGuard),
        currexx.core.trade.OrderTrigger.from(original),
        Some(ref)
      )
      (for
        fail <- Ref.of[IO, Boolean](false)
        f    <- recoveryFixture(initialState.copy(pendingOrder = None), InMemoryMarketStateRepository.failingSave(_, fail))
        _ = when(f.trades.retryPendingOrder(any[MarketState], eqTo(requestedAt)))
          .thenReturn(IO.raiseError(AppError.OrderOutcomeUnknown("520", Some(ref))))
        _ = when(f.trades.recoverPendingEntry(any[MarketState], eqTo(marked)))
          .thenReturn(IO.raiseError(AppError.BrokerUnavailable("order pending")), IO.pure(Some(recoveredFill)))
        _            <- f.startup *> f.drain
        _            <- f.store.set(Map((Users.uid, Markets.gbpeur) -> initialState.copy(pendingOrder = Some(original))))
        _            <- fail.set(true)
        _            <- f.dispatch(Action.RetryPendingOrder(Users.uid, Markets.gbpeur, requestedAt, 1)) *> f.round
        markerRetry  <- f.queue.getAndSet(Nil)
        _            <- fail.set(false)
        _            <- f.dispatch(nextCandle) *> f.round
        _            <- f.queue.update(_ ++ markerRetry) *> f.round
        afterMarker  <- f.state
        _            <- f.round
        stillPending <- f.state
        _            <- f.drain
        settled      <- f.state
      yield (f, markerRetry, afterMarker, stillPending, settled)).asserting { (f, markerRetry, afterMarker, stillPending, settled) =>
        markerRetry mustBe List(Action.Retried(Action.StorePendingOrder(Users.uid, Markets.gbpeur, marked), 1))
        afterMarker.pendingOrder mustBe Some(marked)
        stillPending.pendingOrder mustBe Some(marked)
        settled.pendingOrder mustBe None
        settled.currentPosition mustBe Some(recoveredPosition)
        verify(f.trades, times(1)).retryPendingOrder(any[MarketState], eqTo(requestedAt))
        verify(f.trades, times(2)).recoverPendingEntry(any[MarketState], eqTo(marked))
        succeed
      }
    }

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

    "process detected signals and evaluate rules under one pair lock" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val updated                                     = openStateForExit
      val close                                       = Trades.order.copy(order = TradeOrder.Exit(Markets.gbpeur, None))
      val placement: Action.StateUpdate               = Action.ProcessTradeOrderPlacement(close, PendingSettlement.Direct)
      val signal                                      = Signals.trend(Direction.Upward)
      val batch                                       = Processing.batch(List(signal))

      when(marksvc.findPendingOrders).thenReturnIO(Nil)
      when(monsvc.rescheduleAll).thenReturnUnit
      when(marksvc.processSignals(Users.uid, Markets.gbpeur, batch)).thenReturnSome(updated)
      when(tradesvc.processMarketStateUpdate(updated)).thenReturnSome(placement)
      when(marksvc.processTradeOrderPlacement(close, PendingSettlement.Direct)).thenReturnUnit

      val result = for
        queue <- Ref.of[IO, List[Action]](List(Action.ResumePendingOrders))
        dispatcher = drainingDispatcher(queue)
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _         <- drainAll(processor, queue)
        _         <- dispatcher.dispatch(Action.ProcessSignals(Users.uid, Markets.gbpeur, batch))
        _         <- processor.run.compile.drain
      yield ()

      result.asserting { _ =>
        verify(marksvc).processSignals(Users.uid, Markets.gbpeur, batch)
        verify(tradesvc).processMarketStateUpdate(updated)
        verify(marksvc).processTradeOrderPlacement(close, PendingSettlement.Direct)
        verifyPairLock(tradesvc)
        succeed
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

    "retry only the state write after a rule closes a position with a known entry price" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val state                                       = openStateForExit
      val dispatcher                                  = MockActionDispatcher[IO]
      val close                                       = Trades.order.copy(order = TradeOrder.Exit(Markets.gbpeur, None))
      val placement: Action.StateUpdate               = Action.ProcessTradeOrderPlacement(close, PendingSettlement.Direct)
      val evaluate                                    = Action.ProcessMarketStateUpdate(Users.uid, Markets.gbpeur)
      when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturnIO(state)
      when(tradesvc.processMarketStateUpdate(state)).thenReturnSome(placement)
      when(marksvc.processTradeOrderPlacement(close, PendingSettlement.Direct)).thenReturn(IO.raiseError(new RuntimeException("offline")))
      (for
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _         <- dispatcher.dispatch(evaluate)
        _         <- processor.run.compile.drain
      yield ()).asserting { _ =>
        dispatcher.submittedActions.toList mustBe List(evaluate, Action.Retried(placement, 1))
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
      when(tradesvc.processMarketStateUpdate(repaired)).thenReturnNone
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
        _         <- dispatcher.dispatch(Action.ProcessTradeOrderPlacement(Trades.order, PendingSettlement.Direct))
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
      when(marksvc.findPendingOrders).thenReturnIO(List(pendingState))
      when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturnIO(pendingState)
      when(tradesvc.recoverPendingEntry(pendingState, pendingClose)).thenReturnIO(None)
      when(marksvc.resumePendingOrder(Users.uid, Markets.gbpeur, requestedAt)).thenReturnUnit
      when(monsvc.rescheduleAll).thenReturnUnit
      (for
        queue <- Ref.of[IO, List[Action]](List(Action.ResumePendingOrders))
        dispatcher = drainingDispatcher(queue)
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _         <- drainAll(processor, queue)
      yield ()).asserting { _ =>
        verify(marksvc).findPendingOrders
        verify(marksvc).resumePendingOrder(Users.uid, Markets.gbpeur, requestedAt)
        verify(tradesvc).recoverPendingEntry(pendingState, pendingClose)
        verify(monsvc).rescheduleAll
        verifyPairLock(tradesvc)
        succeed
      }
    }

    "apply a recovered fill directly under the pair lock instead of expiring the pending entry" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val dispatcher                                  = MockActionDispatcher[IO]
      val state                                       = pendingState.copy(currentPosition = None, pendingOrder = Some(pendingEntry))
      val recoveredState                              = state.copy(
        currentPosition = Some(PositionState(TradeOrder.Position.Buy, Trades.ts, Some(BigDecimal("1.15")))),
        pendingOrder = None
      )
      when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturn(IO.pure(state), IO.pure(recoveredState))
      when(tradesvc.recoverPendingEntry(state, pendingEntry)).thenReturnSome(Trades.order)
      when(marksvc.processTradeOrderPlacement(Trades.order, PendingSettlement.Settled(requestedAt))).thenReturnUnit
      when(tradesvc.evaluateExitRules(recoveredState)).thenReturnNone
      (for
        _         <- dispatcher.dispatch(Action.ResumePendingOrder(Users.uid, Markets.gbpeur, requestedAt))
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _         <- processor.run.compile.drain
      yield ()).asserting { _ =>
        verify(tradesvc).recoverPendingEntry(state, pendingEntry)
        verify(marksvc).processTradeOrderPlacement(Trades.order, PendingSettlement.Settled(requestedAt))
        verify(tradesvc).evaluateExitRules(recoveredState)
        verify(marksvc, never).resumePendingOrder(Users.uid, Markets.gbpeur, requestedAt)
        verifyPairLock(tradesvc)
        dispatcher.submittedActions.toList mustBe List(Action.ResumePendingOrder(Users.uid, Markets.gbpeur, requestedAt))
      }
    }

    "mark pending entries for reconciliation on startup before rescheduling monitors without blocking on broker calls" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val dispatcher                                  = MockActionDispatcher[IO]
      val entryState                                  = pendingState.copy(currentPosition = None, pendingOrder = Some(pendingEntry))
      val otherOrder                                  = pendingClose.at(requestedAt.plusSeconds(10))
      val otherState                                  = Markets.state.copy(currencyPair = Markets.gbpusd, pendingOrder = Some(otherOrder))
      when(marksvc.findPendingOrders).thenReturnIO(List(entryState, otherState))
      when(marksvc.markForReconciliation(Users.uid, Markets.gbpeur, requestedAt)).thenReturnUnit
      (for
        _         <- dispatcher.dispatch(Action.ResumePendingOrders)
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _         <- processor.run.compile.drain
      yield ()).asserting { _ =>
        verify(marksvc).markForReconciliation(Users.uid, Markets.gbpeur, requestedAt)
        verify(marksvc, never).markForReconciliation(Users.uid, Markets.gbpusd, otherOrder.requestedAt)
        verifyPairLock(tradesvc)
        dispatcher.submittedActions.toList mustBe List(
          Action.ResumePendingOrders,
          Action.ResumePendingOrder(Users.uid, Markets.gbpeur, requestedAt),
          Action.ResumePendingOrder(Users.uid, Markets.gbpusd, otherOrder.requestedAt),
          Action.RescheduleAllMonitors
        )
      }
    }

    "recover a filled pending entry after a failed startup lookup and evaluate exit rules after restoring the position" in
      (for
        f <- recoveryFixture(initialState)
        _ = when(f.trades.recoverPendingEntry(any[MarketState], eqTo(reconcileOrder)))
          .thenReturn(IO.raiseError(AppError.BrokerUnavailable("503")), IO.pure(Some(recoveredFill)))
        // Startup marks the entry for reconciliation and queues ResumePendingOrder + RescheduleAllMonitors.
        _ <- f.startup
        // Round 1: ResumePendingOrder fails with 503 and queues Action.Retried; RescheduleAllMonitors succeeds.
        _           <- f.round
        queuedRetry <- f.queue.getAndSet(Nil)
        // A newer candle arrives before the retry runs — it must NOT erase the reconciliation obligation or evaluate rules.
        _                <- f.dispatch(nextCandle) *> f.round
        afterNewCandle   <- f.state
        afterCandleQueue <- f.queue.get
        // Round 2: drain the queued recovery retry; exit evaluation runs directly under the same pair lock after committing the fill.
        _          <- f.queue.update(_ ++ queuedRetry) *> f.round
        finalState <- f.state
        remaining  <- f.queue.get
      yield (f, afterNewCandle, afterCandleQueue, finalState, remaining)).asserting {
        (f, afterNewCandle, afterCandleQueue, finalState, remaining) =>
          afterNewCandle.pendingOrder mustBe Some(reconcileOrder)
          afterCandleQueue mustBe Nil
          remaining mustBe Nil
          finalState.pendingOrder mustBe None
          finalState.currentPosition mustBe Some(recoveredPosition)
          verify(f.trades, times(2)).recoverPendingEntry(any[MarketState], eqTo(reconcileOrder))
          verify(f.trades).evaluateExitRules(finalState)
          verify(f.trades, never).processMarketStateUpdate(any[MarketState])
          succeed
      }

    "preserve a pending entry when a newer candle arrives while startup lookup is still in flight" in
      (for
        lookupPaused <- Deferred[IO, Unit]
        allowLookup  <- Deferred[IO, Unit]
        f            <- recoveryFixture(initialState, InMemoryMarketStateRepository.suspendedFindPending(_, lookupPaused, allowLookup))
        _ = when(f.trades.recoverPendingEntry(any[MarketState], eqTo(reconcileOrder))).thenReturnSome(recoveredFill)
        // Start startup in the background and wait until its initial pending-order lookup is suspended.
        _            <- f.dispatch(Action.ResumePendingOrders)
        startupFiber <- f.round.start
        _            <- lookupPaused.get
        // No candle can run until the snapshot has been prepared, including on manually triggered monitors.
        _             <- f.dispatch(nextCandle)
        candle        <- f.round.start
        _             <- f.queue.get.iterateUntil(_.isEmpty)
        duringStartup <- f.state
        // Resume startup lookup and drain all queued actions without removing any.
        _          <- allowLookup.complete(())
        _          <- startupFiber.joinWithNever
        _          <- candle.joinWithNever
        _          <- f.drain
        finalState <- f.state
      yield (f, duringStartup, finalState)).asserting { (f, duringStartup, finalState) =>
        duringStartup mustBe initialState
        finalState.pendingOrder mustBe None
        finalState.currentPosition mustBe Some(recoveredPosition)
        verify(f.trades, times(1)).recoverPendingEntry(any[MarketState], eqTo(reconcileOrder))
        verify(f.trades, times(1)).evaluateExitRules(finalState)
        verify(f.trades, never).processMarketStateUpdate(any[MarketState])
        verify(f.monitors).rescheduleAll
        succeed
      }

    "leave an entry created after the startup snapshot on its own retry path" in {
      val flat  = initialState.copy(pendingOrder = None)
      val entry = PendingOrder.Open(requestedAt, Trades.account, EntrySignal(TradeOrder.Position.Buy, Some(initialTime), Some(0L)))
      (for
        paused  <- Deferred[IO, Unit]
        release <- Deferred[IO, Unit]
        f       <- recoveryFixture(flat, InMemoryMarketStateRepository.suspendedFindPending(_, paused, release))
        _       <- f.dispatch(Action.ResumePendingOrders)
        startup <- f.round.start
        _       <- paused.get
        _       <- f.market.storePendingOrder(Users.uid, Markets.gbpeur, entry)
        retries <- f.queue.getAndSet(List(Action.ProcessSignals(Users.uid, Markets.gbpeur, Processing.batch(Nil))))
        poll    <- f.round.start
        _       <- f.queue.get.iterateUntil(_.isEmpty)
        _       <- release.complete(()) *> startup.joinWithNever *> poll.joinWithNever
        state   <- f.state
      yield (state, retries)).asserting { (state, retries) =>
        state.pendingOrder mustBe Some(entry)
        retries mustBe List(Action.RetryPendingOrder(Users.uid, Markets.gbpeur, requestedAt, 1))
      }
    }

    "submit a post-recovery exit only once without overlapping a queued normal evaluation" in
      (for
        f <- tradingFixture(exitStrategy(Rule.Condition.TrendChangedTo(Direction.Downward)), initialState)
        _ = when(f.broker.find(Trades.broker, NonEmptyList.one(Markets.gbpeur)))
          .thenReturn(IO.raiseError(AppError.BrokerUnavailable("503")), IO.pure(List(Trades.openedOrder)))
        _ = when(f.orders.findLatestBy(Users.uid, Markets.gbpeur)).thenReturnNone
        _ = when(f.broker.findEntryExecutions(Trades.broker, Markets.gbpeur, TradeOrder.Position.Buy)).thenReturnIO(List(Trades.execution))
        _          <- f.startup *> f.round
        retry      <- f.queue.getAndSet(Nil)
        _          <- f.candle(newerCandle, Direction.Downward, 1)
        _          <- f.queue.update(_ ++ retry) *> f.drain
        finalState <- f.state
      yield (f, finalState)).asserting { (f, finalState) =>
        verify(f.broker).submit(Trades.broker, TradeOrder.Exit(Markets.gbpeur, Some(BigDecimal(Markets.priceRange.close))))
        verify(f.broker, times(1)).submit(eqTo(Trades.broker), any[TradeOrder])
        finalState.currentPosition mustBe None
        finalState.pendingOrder mustBe None
      }

    List(
      ("an unchanged confirmation", Direction.Downward, false, false),
      ("an unrelated price change after the reversal", Direction.Downward, true, false),
      ("a reversal on the second candle", Direction.Upward, true, false),
      ("a level exit on both candles", Direction.Downward, true, true)
    ).foreach { (description, firstDirection, priceChanges, levelExit) =>
      s"submit one protective exit after delayed evaluation with $description" in {
        val first          = Markets.ts.plusSeconds(3600)
        val second         = first.plusSeconds(3600)
        val exitSignal     = if levelExit then Rule.Condition.trendIsDownward else Rule.Condition.TrendChangedTo(Direction.Downward)
        val condition      = Rule.Condition.allOf(exitSignal, Rule.Condition.PositionOpenFor(1.hour))
        val expectedCandle = if firstDirection == Direction.Downward then first else second
        val fill           = OrderPlacementResult.filled(Trades.execution.copy(transactionId = "45"))
        (for
          brokerDown <- Ref.of[IO, Boolean](true)
          submitted  <- Ref.of[IO, Int](0)
          f          <- tradingFixture(exitStrategy(condition))
          // Keep the broker unavailable while both candles arrive so retries overlap after it recovers.
          _ = when(f.broker.submit(eqTo(Trades.broker), any[TradeOrder])).thenAnswer { _ =>
            brokerDown.get.flatMap { down =>
              if down then IO.raiseError(AppError.BrokerUnavailable("503"))
              else submitted.update(_ + 1).as(fill)
            }
          }
          _       <- f.startup *> f.drain
          _       <- f.candle(first, firstDirection, 1)
          delayed <- f.queue.getAndSet(Nil)
          _       <- f.candle(second, Direction.Downward, if priceChanges then 2 else 1)
          later   <- f.queue.get
          // Broker recovers; process the earlier delayed retry before any retry from the second candle.
          _     <- brokerDown.set(false)
          _     <- f.queue.set(delayed) *> f.round
          _     <- f.queue.update(_ ++ later) *> f.drain
          state <- f.state
          count <- submitted.get
        yield (f, state, count)).asserting { (f, state, count) =>
          count mustBe 1
          verify(f.orders, times(1)).save(argThat[TradeOrderPlacement](o => o.trigger.flatMap(_.signalCandle).contains(expectedCandle)))
          verify(f.orders, times(1)).save(any[TradeOrderPlacement])
          state.currentPosition mustBe None
        }
      }
    }

    "store one guarded close when overlapping exit evaluations find the market closed" in
      (for
        f <- tradingFixture(exitStrategy(Rule.Condition.trendIsDownward))
        _ = when(f.broker.submit(eqTo(Trades.broker), any[TradeOrder])).thenReturnIO(OrderPlacementResult.MarketClosed(List("10")))
        _       <- f.startup *> f.drain
        _       <- f.candle(newerCandle, Direction.Downward, 1)
        retries <- f.queue.getAndSet(Nil)
        _       <- f.candle(newerCandle.plusSeconds(3600), Direction.Downward, 2)
        later   <- f.queue.get
        state   <- f.state
      yield (f, state, retries, later)).asserting { (f, state, retries, later) =>
        verify(f.broker, times(1)).submit(eqTo(Trades.broker), any[TradeOrder])
        state.pendingOrder.map(_.action) mustBe Some(TradeAction.ClosePosition)
        retries mustBe List(Action.RetryPendingOrder(Users.uid, Markets.gbpeur, state.pendingOrder.get.requestedAt, 1))
        later mustBe Nil
      }

    "keep a confirmed reversal position tracked and retry only the failed writes when order and status persistence fail" in {
      val sellSide   = TradeOrder.Position.Sell
      val strategy   = TradeStrategy(List(Rule(TradeAction.OpenShort, Rule.Condition.trendIsDownward)), Nil)
      val openOrder  = Settings.trade.trading.toOrder(sellSide, Markets.gbpeur, Markets.priceRange.close)
      val sellOpened = Trades.openedOrder.copy(position = sellSide, openPrice = BigDecimal("1.21"), volume = Settings.trade.trading.volume)
      val sellFill   = OrderPlacementResult.filled(Trades.execution.copy(time = newerCandle.plusSeconds(5), transactionId = "45"))
      (for
        f <- tradingFixture(strategy)
        _ = when(f.broker.find(Trades.broker, NonEmptyList.one(Markets.gbpeur)))
          .thenReturn(IO.pure(List(Trades.openedOrder)), IO.pure(List(sellOpened)))
        _ = when(
          f.broker.submit(
            eqTo(Trades.broker),
            eqTo(
              openOrder.copy(
                position = openOrder.position.asFlip,
                expectedTradeIds = Some(NonEmptyList.fromListUnsafe(Trades.openedOrder.tradeIds))
              )
            )
          )
        ).thenReturnIO(sellFill)
        // Confirming the Sell fill encounters DB failures on both status and order writes, then succeeds on retry.
        _ = when(f.statuses.save(argThat[TradeOrderPlacement](_.order == openOrder), eqTo(OrderPlacementStatus.Success)))
          .thenReturn(IO.raiseError(new RuntimeException("status db offline")), IO.unit)
        _ = when(f.orders.save(argThat[TradeOrderPlacement](_.order == openOrder)))
          .thenReturn(IO.raiseError(new RuntimeException("order db offline")), IO.unit)
        _          <- f.startup *> f.drain
        _          <- f.candle(newerCandle, Direction.Downward, 1)
        afterFlip  <- f.state
        queued     <- f.queue.get
        _          <- f.drain
        finalState <- f.state
      yield (f, afterFlip, queued, finalState)).asserting { (f, afterFlip, queued, finalState) =>
        val expectedPosition = Some(PositionState(sellSide, newerCandle.plusSeconds(5), Some(BigDecimal("1.21"))))
        afterFlip.currentPosition mustBe expectedPosition
        finalState.currentPosition mustBe expectedPosition
        finalState.pendingOrder mustBe None
        (queued.map(_.logName) must contain).allOf(
          s"SaveOrderStatus(${Users.uid}/${Markets.gbpeur})",
          s"SaveTradeOrder(${Users.uid}/${Markets.gbpeur})"
        )
        verify(f.broker, times(1)).submit(
          eqTo(Trades.broker),
          eqTo(
            openOrder.copy(
              position = openOrder.position.asFlip,
              expectedTradeIds = Some(NonEmptyList.fromListUnsafe(Trades.openedOrder.tradeIds))
            )
          )
        )
        verify(f.broker, never).submit(eqTo(Trades.broker), argThat[TradeOrder](_.isInstanceOf[TradeOrder.Exit]))
        verify(f.orders, times(2)).save(argThat[TradeOrderPlacement](_.order == openOrder))
        verify(f.statuses, times(2)).save(argThat[TradeOrderPlacement](_.order == openOrder), eqTo(OrderPlacementStatus.Success))
        succeed
      }
    }

    "retry only the market state write when saving a confirmed reversal position fails transiently" in {
      val sellSide   = TradeOrder.Position.Sell
      val strategy   = TradeStrategy(List(Rule(TradeAction.OpenShort, Rule.Condition.trendIsDownward)), Nil)
      val openOrder  = Settings.trade.trading.toOrder(sellSide, Markets.gbpeur, Markets.priceRange.close)
      val sellOpened = Trades.openedOrder.copy(position = sellSide, openPrice = BigDecimal("1.21"), volume = Settings.trade.trading.volume)
      val sellFill   = OrderPlacementResult.filled(Trades.execution.copy(time = newerCandle.plusSeconds(5), transactionId = "45"))
      (for
        failSaves <- Ref.of[IO, Boolean](false)
        f         <- tradingFixture(strategy, repoWrapper = InMemoryMarketStateRepository.failingSave(_, failSaves))
        _ = when(f.broker.find(Trades.broker, NonEmptyList.one(Markets.gbpeur)))
          .thenReturn(IO.pure(List(Trades.openedOrder)), IO.pure(List(sellOpened)))
        // Flip the DB failure flag right as the Sell order fills so ProcessSignals succeeds but committing the Sell placement fails once.
        _ = when(
          f.broker.submit(
            eqTo(Trades.broker),
            eqTo(
              openOrder.copy(
                position = openOrder.position.asFlip,
                expectedTradeIds = Some(NonEmptyList.fromListUnsafe(Trades.openedOrder.tradeIds))
              )
            )
          )
        )
          .thenReturn(failSaves.set(true).as(sellFill))
        _          <- f.startup *> f.drain
        _          <- f.candle(newerCandle, Direction.Downward, 1)
        queued     <- f.queue.get
        _          <- failSaves.set(false) *> f.drain
        finalState <- f.state
      yield (f, queued, finalState)).asserting { (f, queued, finalState) =>
        queued.map(_.logName) mustBe List(s"ProcessTradeOrderPlacement(${Users.uid}/${Markets.gbpeur})")
        finalState.currentPosition mustBe Some(PositionState(sellSide, newerCandle.plusSeconds(5), Some(BigDecimal("1.21"))))
        finalState.pendingOrder mustBe None
        verify(f.broker, times(1)).submit(
          eqTo(Trades.broker),
          eqTo(
            openOrder.copy(
              position = openOrder.position.asFlip,
              expectedTradeIds = Some(NonEmptyList.fromListUnsafe(Trades.openedOrder.tradeIds))
            )
          )
        )
        verify(f.broker, never).submit(eqTo(Trades.broker), argThat[TradeOrder](_.isInstanceOf[TradeOrder.Exit]))
        succeed
      }
    }

    List(
      "without close rules"          -> Nil,
      "with an unrelated close rule" -> List(Rule(TradeAction.ClosePosition, Rule.Condition.trendIsUpward))
    ).foreach { case (description, closeRules) =>
      List[Throwable](AppError.BrokerUnavailable("429"), AppError.OrderOutcomeUnknown("520")).foreach { failure =>
        s"recover a failed native flip $description after ${failure.getMessage} without a separate close" in {
          val sellSide   = TradeOrder.Position.Sell
          val strategy   = TradeStrategy(List(Rule(TradeAction.OpenShort, Rule.Condition.trendIsDownward)), closeRules)
          val openOrder  = Settings.trade.trading.toOrder(sellSide, Markets.gbpeur, Markets.priceRange.close)
          val sellFill   = OrderPlacementResult.filled(Trades.execution.copy(time = newerCandle.plusSeconds(5), transactionId = "45"))
          val sellOpened = Trades.openedOrder.copy(position = sellSide)
          (for
            reversed <- Ref.of[IO, Boolean](false)
            attempts <- Ref.of[IO, Int](0)
            f        <- tradingFixture(strategy)
            _ = when(f.broker.find(Trades.broker, NonEmptyList.one(Markets.gbpeur)))
              .thenReturn(reversed.get.map(done => List(if done then sellOpened else Trades.openedOrder)))
            _ = when(
              f.broker.submit(
                eqTo(Trades.broker),
                eqTo(
                  openOrder.copy(
                    position = openOrder.position.asFlip,
                    expectedTradeIds = Some(NonEmptyList.fromListUnsafe(Trades.openedOrder.tradeIds))
                  )
                )
              )
            )
              .thenReturn(attempts.getAndUpdate(_ + 1).flatMap {
                case 0 => IO.raiseError(failure)
                case _ => reversed.set(true).as(sellFill)
              })
            _         <- f.startup *> f.drain
            _         <- f.candle(newerCandle, Direction.Downward, 1)
            pending   <- f.state
            _         <- f.drain
            recovered <- f.state
          yield (f, pending, recovered)).asserting { (f, pending, recovered) =>
            pending.currentPosition.map(_.position) mustBe Some(TradeOrder.Position.Buy)
            pending.pendingOrder.nonEmpty mustBe true
            recovered.currentPosition.map(_.position) mustBe Some(sellSide)
            recovered.pendingOrder mustBe None
            verify(f.broker, times(2)).submit(
              eqTo(Trades.broker),
              eqTo(
                openOrder.copy(
                  position = openOrder.position.asFlip,
                  expectedTradeIds = Some(NonEmptyList.fromListUnsafe(Trades.openedOrder.tradeIds))
                )
              )
            )
            verify(f.broker, never)
              .submit(any[currexx.clients.broker.BrokerParameters], argThat[TradeOrder](_.isInstanceOf[TradeOrder.Exit]))
            succeed
          }
        }
      }
    }

    "preserve a pending entry across a failed startup marker write until recovery marks and reconciles it" in
      (for
        failSaves <- Ref.of[IO, Boolean](true)
        f         <- recoveryFixture(initialState, InMemoryMarketStateRepository.failingSave(_, failSaves))
        _ = when(f.trades.recoverPendingEntry(any[MarketState], eqTo(reconcileOrder))).thenReturnSome(recoveredFill)
        // Startup cannot write the reconciliation marker while MongoDB is down: monitors are NOT scheduled yet.
        _             <- f.startup
        queuedAtStart <- f.queue.getAndSet(Nil)
        // Even if ProcessSignals runs before ResumePendingOrders recovers, it must NOT drop the unmarked entry.
        _           <- failSaves.set(false)
        _           <- f.dispatch(nextCandle)
        _           <- f.queue.update(_ ++ queuedAtStart)
        _           <- f.round
        afterCandle <- f.state
        _           <- f.drain
        finalState  <- f.state
      yield (f, queuedAtStart, afterCandle, finalState)).asserting { (f, queuedAtStart, afterCandle, finalState) =>
        queuedAtStart mustBe List(Action.Retried(Action.ResumePendingOrders, 1))
        afterCandle.pendingOrder mustBe Some(reconcileOrder)
        finalState.pendingOrder mustBe None
        finalState.currentPosition mustBe Some(recoveredPosition)
        verify(f.monitors).rescheduleAll
        verify(f.trades).evaluateExitRules(finalState)
        verify(f.trades, never).processMarketStateUpdate(any[MarketState])
        succeed
      }

    "recover an uncertain entry across a newer candle without resubmitting" in
      (for
        f <- recoveryFixture(initialState.copy(pendingOrder = None))
        _ = when(f.trades.retryPendingOrder(initialState, requestedAt))
          .thenReturn(IO.raiseError(AppError.OrderOutcomeUnknown("no confirmation")))
        _ = when(f.trades.recoverPendingEntry(any[MarketState], eqTo(reconcileOrder)))
          .thenReturn(IO.raiseError(AppError.BrokerUnavailable("503")), IO.pure(Some(recoveredFill)))
        // This order was created after startup, so only live recovery can protect it.
        _              <- f.startup *> f.drain
        _              <- f.store.set(Map((Users.uid, Markets.gbpeur) -> initialState))
        _              <- f.dispatch(Action.RetryPendingOrder(Users.uid, Markets.gbpeur, requestedAt, 1)) *> f.round
        afterOutage    <- f.state
        queuedRecovery <- f.queue.getAndSet(Nil)
        // The next candle must not expire the marked entry before ResumePendingOrder recovers it.
        _              <- f.dispatch(nextCandle) *> f.round
        afterNewCandle <- f.state
        // Run the queued ResumePendingOrder -> fails once with 503, then restores the filled Buy position without resubmitting.
        _          <- f.queue.update(_ ++ queuedRecovery) *> f.drain
        finalState <- f.state
      yield (f, afterOutage, queuedRecovery, afterNewCandle, finalState)).asserting {
        (f, afterOutage, queuedRecovery, afterNewCandle, finalState) =>
          afterOutage.pendingOrder mustBe Some(reconcileOrder)
          queuedRecovery mustBe List(Action.ResumePendingOrder(Users.uid, Markets.gbpeur, requestedAt))
          afterNewCandle.pendingOrder mustBe Some(reconcileOrder)
          finalState.pendingOrder mustBe None
          finalState.currentPosition mustBe Some(recoveredPosition)
          verify(f.trades, times(1)).retryPendingOrder(any[MarketState], any[Instant])
          verify(f.trades, times(2)).recoverPendingEntry(any[MarketState], eqTo(reconcileOrder))
          verify(f.trades, times(1)).evaluateExitRules(finalState)
          verify(f.trades, never).processMarketStateUpdate(any[MarketState])
          succeed
      }

    "log an error and still dispatch recovery when persisting the reconciliation marker fails on an uncertain entry" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val dispatcher                                  = MockActionDispatcher[IO]
      val underlying                                  = summon[Logger[IO]]
      val state                                       = pendingState.copy(currentPosition = None, pendingOrder = Some(pendingEntry))
      val retry                                       = Action.RetryPendingOrder(Users.uid, Markets.gbpeur, requestedAt, 1)
      when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturnIO(state)
      when(tradesvc.retryPendingOrder(state, requestedAt)).thenReturn(IO.raiseError(AppError.OrderOutcomeUnknown("no confirmation")))
      when(marksvc.markForReconciliation(Users.uid, Markets.gbpeur, requestedAt))
        .thenReturn(IO.raiseError(new RuntimeException("database is unreachable")))
      (for
        events <- Ref.of[IO, List[String]](Nil)
        errors <- Ref.of[IO, List[String]](Nil)
        logger = new Logger[IO]:
          export underlying.{debug, info, trace, warn}
          def error(message: => String): IO[Unit]               = errors.update(_ :+ message)
          def error(t: Throwable)(message: => String): IO[Unit] = error(message)
        _         <- dispatcher.dispatch(retry)
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)(using recordingSleeps(events), logger)
        _         <- processor.run.compile.drain
        logged    <- errors.get
      yield logged).asserting { logged =>
        logged must have size 1
        logged.head must include("failed to persist reconciliation marker")
        logged.head must include("verify the broker position manually")
        dispatcher.submittedActions.toList mustBe List(retry, Action.ResumePendingOrder(Users.uid, Markets.gbpeur, requestedAt))
      }
    }

    "evaluate a delayed exit only for the same position and revision" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val olderCandle                                 = Markets.ts
      val newerCandle                                 = Markets.ts.plusSeconds(3600)
      val openState                                   = Markets.state.copy(
        currentPosition = Some(PositionState(TradeOrder.Position.Buy, olderCandle, Some(BigDecimal("1.15")))),
        lastTimeStateCandle = Some(newerCandle),
        configRevision = Some(2L)
      )
      val flatState = openState.copy(currentPosition = None)
      val original  = openState.copy(lastTimeStateCandle = Some(olderCandle))
      val delayed   = Action.ProcessMarketStateUpdate(Users.uid, Markets.gbpeur, Some(olderCandle), Some(2L), Some(original))
      val reopened  = openState.copy(lastPlacement = Some(currexx.core.market.PlacementMark(newerCandle)))
      when(tradesvc.evaluateExitRules(original)).thenReturnNone
      (for
        queue <- Ref.of[IO, List[Action]](Nil)
        dispatcher = drainingDispatcher(queue)
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _         <- List(openState, flatState, reopened, openState.copy(configRevision = Some(3L))).traverse_ { state =>
          IO(when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturnIO(state)) *>
            dispatcher.dispatch(delayed) *> processor.run.compile.drain
        }
      yield ()).asserting { _ =>
        verify(tradesvc, times(1)).evaluateExitRules(original)
        verify(tradesvc, never).processMarketStateUpdate(any[MarketState])
        verifyPairLock(tradesvc, count = 4)
        succeed
      }
    }

    "defer monitor scheduling and retry pending-order recovery persistently when startup lookup fails" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val dispatcher                                  = MockActionDispatcher[IO]
      when(marksvc.findPendingOrders).thenReturn(IO.raiseError(new RuntimeException("database is unreachable")))
      (for
        _         <- dispatcher.dispatch(Action.ResumePendingOrders)
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _         <- processor.run.compile.drain
      yield ()).asserting { _ =>
        dispatcher.submittedActions.toList mustBe List(
          Action.ResumePendingOrders,
          Action.Retried(Action.ResumePendingOrders, 1)
        )
      }
    }

    val resumeEntry = Action.ResumePendingOrder(Users.uid, Markets.gbpeur, requestedAt)
    List[(String, Throwable)](
      ("retry only the lookup on a temporary outage", AppError.BrokerUnavailable("503")),
      ("retain an order while authorization is unavailable", AppError.AccessDenied("401")),
      ("retain an order while trade settings are missing", AppError.NotSetup("Trade"))
    ).foreach { (description, error) =>
      s"$description during restart reconciliation" in {
        val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
        val dispatcher                                  = MockActionDispatcher[IO]
        val state = pendingState.copy(currentPosition = None, pendingOrder = Some(pendingEntry.toReconcile))
        when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturnIO(state)
        when(tradesvc.recoverPendingEntry(state, pendingEntry.toReconcile)).thenReturn(IO.raiseError(error))
        (for
          _         <- dispatcher.dispatch(resumeEntry)
          processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
          _         <- processor.run.compile.drain
        yield ()).asserting { _ =>
          verify(tradesvc).recoverPendingEntry(state, pendingEntry.toReconcile)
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
      when(marksvc.markForReconciliation(Users.uid, Markets.gbpeur, requestedAt)).thenReturnUnit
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
        val saveOrder                                   = Action.SaveTradeOrder(Trades.order)
        val saveStatus                                  = Action.SaveOrderStatus(Trades.order, OrderPlacementStatus.Success)
        // Past the five attempts that any other action is given, and past the point where the delay stops growing
        val failing = List(
          store,
          Action.Retried(settle, 5),
          Action.Retried(resume, 40),
          Action.Retried(saveOrder, 5),
          Action.Retried(saveStatus, 40),
          Action.ResumePendingOrders
        )
        when(marksvc.storePendingOrder(Users.uid, Markets.gbpeur, pendingClose)).thenReturn(IO.raiseError(error))
        when(marksvc.processTradeOrderPlacement(Trades.order, settled)).thenReturn(IO.raiseError(error))
        when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturnIO(pendingState)
        when(tradesvc.recoverPendingEntry(pendingState, pendingClose)).thenReturnIO(None)
        when(marksvc.resumePendingOrder(Users.uid, Markets.gbpeur, requestedAt)).thenReturn(IO.raiseError(error))
        when(tradesvc.saveTradeOrder(Trades.order)).thenReturn(IO.raiseError(error))
        when(tradesvc.saveOrderStatus(Trades.order, OrderPlacementStatus.Success)).thenReturn(IO.raiseError(error))
        when(marksvc.findPendingOrders).thenReturn(IO.raiseError(error))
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
          recorded.sorted mustBe List("sleep 300s", "sleep 300s", "sleep 32s", "sleep 32s")
          dispatcher.submittedActions.toList must contain theSameElementsAs (failing ++ List(
            Action.Retried(store, 1),
            Action.Retried(settle, 6),
            Action.Retried(resume, 41),
            Action.Retried(saveOrder, 6),
            Action.Retried(saveStatus, 41),
            Action.Retried(Action.ResumePendingOrders, 1)
          ))
        }
      }
    }

    List[(String, AppError)](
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

    "retry ResumePendingOrder while trade settings are missing but not retry StorePendingOrder on NotSetup" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val dispatcher                                  = MockActionDispatcher[IO]
      val store                                       = Action.StorePendingOrder(Users.uid, Markets.gbpeur, pendingClose)
      val resume                                      = Action.ResumePendingOrder(Users.uid, Markets.gbpeur, requestedAt)
      when(marksvc.storePendingOrder(Users.uid, Markets.gbpeur, pendingClose)).thenReturn(IO.raiseError(AppError.NotSetup("Trade")))
      when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturnIO(pendingState)
      when(tradesvc.recoverPendingEntry(pendingState, pendingClose)).thenReturn(IO.raiseError(AppError.NotSetup("Trade")))
      (for
        _         <- dispatcher.dispatch(store)
        _         <- dispatcher.dispatch(resume)
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)
        _         <- processor.run.compile.drain
      yield ()).asserting { _ =>
        dispatcher.submittedActions.toList mustBe List(store, resume, Action.Retried(resume, 1))
      }
    }

    "wait for the delay of the attempt before sending a pending order again" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val dispatcher                                  = MockActionDispatcher[IO]
      (for
        events <- Ref.of[IO, List[String]](Nil)
        _ = when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturn(events.update(_ :+ "state").as(pendingState))
        _ = when(tradesvc.retryPendingOrder(pendingState, requestedAt)).thenReturn(
          events.update(_ :+ "retry").as(RetryResult.NothingToRetry)
        )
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
            entered.complete(()).void >> release.get >> events.update(_ :+ "retry finished").as(RetryResult.NothingToRetry)
          )
          _ = when(tradesvc.processMarketStateUpdate(state)).thenReturn(
            events.update(_ :+ "evaluated") >> evaluated.complete(()).as(None)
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
      ("retain an exit during price feed authorization failures", IO.raiseError(AppError.AccessDenied("401")), next)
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

    "mark an uncertain entry for reconciliation and schedule persistent recovery without resubmitting" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val dispatcher                                  = MockActionDispatcher[IO]
      val state                                       = pendingState.copy(currentPosition = None, pendingOrder = Some(pendingEntry))
      when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturnIO(state)
      when(tradesvc.retryPendingOrder(state, requestedAt)).thenReturn(IO.raiseError(AppError.OrderOutcomeUnknown("no confirmation")))
      when(marksvc.markForReconciliation(Users.uid, Markets.gbpeur, requestedAt)).thenReturnUnit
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
        verify(tradesvc).retryPendingOrder(state, requestedAt)
        verify(marksvc).markForReconciliation(Users.uid, Markets.gbpeur, requestedAt)
        verifyPairLock(tradesvc)
        dispatcher.submittedActions.toList mustBe List(retry, reconcile)
      }
    }

    "apply a settled retry under the pair lock and retry only its write when that fails" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val settlement                                  = PendingSettlement.Settled(requestedAt)
      when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturnIO(pendingState)
      when(tradesvc.retryPendingOrder(pendingState, requestedAt)).thenReturnIO(RetryResult.Settled(Trades.order))
      when(marksvc.processTradeOrderPlacement(Trades.order, settlement))
        .thenReturn(IO.raiseError(new RuntimeException("database is unreachable")), IO.unit)
      (for
        events <- Ref.of[IO, List[String]](Nil)
        queue  <- Ref.of[IO, List[Action]](List(retry))
        dispatcher = drainingDispatcher(queue)
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)(using
          recordingSleeps(events),
          summon[Logger[IO]]
        )
        _        <- drainAll(processor, queue)
        recorded <- events.get
      yield recorded).asserting { recorded =>
        recorded mustBe List("sleep 240s", "sleep 2s")
        verify(tradesvc, times(1)).retryPendingOrder(pendingState, requestedAt)
        verify(marksvc, times(2)).processTradeOrderPlacement(Trades.order, settlement)
        // One lock covers the retry and the first write, the other covers the repeated write
        verifyPairLock(tradesvc, count = 2)
        succeed
      }
    }

    "retry only the discard and never resubmit when discarding a rejected pending order fails transiently" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      when(marksvc.getState(Users.uid, Markets.gbpeur)).thenReturnIO(pendingState)
      when(tradesvc.retryPendingOrder(pendingState, requestedAt))
        .thenReturn(IO.raiseError(AppError.ClientFailure("oanda", "Open position returned 400")))
      when(marksvc.discardPendingOrder(Users.uid, Markets.gbpeur, requestedAt))
        .thenReturn(
          IO.raiseError(new RuntimeException("database is unreachable")),
          IO.raiseError(new RuntimeException("database is still unreachable")),
          IO.unit
        )
      (for
        events <- Ref.of[IO, List[String]](Nil)
        queue  <- Ref.of[IO, List[Action]](List(retry))
        dispatcher = drainingDispatcher(queue)
        processor <- makeProcessor(dispatcher, monsvc, sigsvc, marksvc, tradesvc, settvc)(using
          recordingSleeps(events),
          summon[Logger[IO]]
        )
        _        <- drainAll(processor, queue)
        recorded <- events.get
        leftover <- queue.get
      yield (recorded, leftover)).asserting { case (recorded, leftover) =>
        recorded mustBe List("sleep 240s", "sleep 2s")
        leftover mustBe Nil
        verify(tradesvc, times(1)).retryPendingOrder(pendingState, requestedAt)
        verify(marksvc, times(3)).discardPendingOrder(Users.uid, Markets.gbpeur, requestedAt)
        verifyPairLock(tradesvc, count = 3)
        succeed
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
      when(tradesvc.closeOpenOrders(Users.uid, Markets.gbpeur))
        .thenReturn(IO.raiseError(new RuntimeException("broker is unreachable")))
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
      val placement = Action.ProcessTradeOrderPlacement(Trades.order, PendingSettlement.Direct)
      placement.logName mustBe s"ProcessTradeOrderPlacement($uid/$cp)"
      Action.Retried(placement, 1).logName mustBe placement.logName
      Action.SaveOrderStatus(Trades.order, OrderPlacementStatus.Success).logName mustBe s"SaveOrderStatus($uid/$cp)"
      Action.SaveTradeOrder(Trades.order).logName mustBe s"SaveTradeOrder($uid/$cp)"
      Action.CloseOpenOrders(uid, cp).logName mustBe s"CloseOpenOrders($uid/$cp)"
      Action.CloseAllOpenOrders(uid).logName mustBe s"CloseAllOpenOrders($uid)"
      Action.EvaluateExitRules(uid, cp).logName mustBe s"EvaluateExitRules($uid/$cp)"
      Action.StorePendingOrder(uid, cp, pendingClose).logName mustBe s"StorePendingOrder($uid/$cp)"
      Action.ProcessMarketData(uid, Markets.timeSeriesData).logName mustBe s"ProcessMarketData($uid/$cp)"
      Action.FetchMarketData(uid, pairs, Interval.H1, CandleCount.Default).logName mustBe s"FetchMarketData($uid/[$cp,${Markets.gbpusd}])"
    }

    "give up an action that keeps no pending order after five retries" in {
      val (monsvc, sigsvc, marksvc, tradesvc, settvc) = mocks
      val dispatcher                                  = MockActionDispatcher[IO]
      val placement                                   = Action.ProcessTradeOrderPlacement(Trades.order, PendingSettlement.Direct)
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

  private case class RecoveryFixture(
      processor: ActionProcessor[IO],
      queue: Ref[IO, List[Action]],
      store: Ref[IO, Map[(UserId, CurrencyPair), MarketState]],
      market: MarketService[IO],
      trades: TradeService[IO],
      monitors: MonitorService[IO]
  ):
    def dispatch(action: Action): IO[Unit] = queue.update(_ :+ action)
    def round: IO[Unit]                    = processor.run.compile.drain
    def drain: IO[Unit]                    = drainAll(processor, queue)
    def startup: IO[Unit]                  = dispatch(Action.ResumePendingOrders) *> round
    def state: IO[MarketState]             = market.getState(Users.uid, Markets.gbpeur)

  private def recoveryFixture(
      initial: MarketState,
      repoWrapper: MarketStateRepository[IO] => MarketStateRepository[IO] = identity
  ): IO[RecoveryFixture] =
    given Clock[IO]                         = Clock.mock[IO](initialTime)
    val (monitors, signals, _, trades, set) = mocks
    when(trades.evaluateExitRules(any[MarketState])).thenReturnNone
    when(monitors.rescheduleAll).thenReturnUnit
    for
      queue <- Ref.of[IO, List[Action]](Nil)
      dispatcher = drainingDispatcher(queue)
      (store, baseRepo) <- InMemoryMarketStateRepository.make(initial)
      market            <- MarketService.make[IO](repoWrapper(baseRepo), dispatcher, Processing.fixed)
      events            <- Ref.of[IO, List[String]](Nil)
      processor <- makeProcessor(dispatcher, monitors, signals, market, trades, set)(using recordingSleeps(events), summon[Logger[IO]])
    yield RecoveryFixture(processor, queue, store, market, trades, monitors)

  private case class TradingFixture(
      processor: ActionProcessor[IO],
      queue: Ref[IO, List[Action]],
      market: MarketService[IO],
      broker: BrokerClient[IO],
      orders: TradeOrderRepository[IO],
      statuses: OrderStatusRepository[IO]
  ):
    def dispatch(action: Action): IO[Unit]                                = queue.update(_ :+ action)
    def round: IO[Unit]                                                   = processor.run.compile.drain
    def drain: IO[Unit]                                                   = drainAll(processor, queue)
    def startup: IO[Unit]                                                 = dispatch(Action.ResumePendingOrders) *> round
    def state: IO[MarketState]                                            = market.getState(Users.uid, Markets.gbpeur)
    def candle(time: Instant, direction: Direction, price: Int): IO[Unit] =
      val batch = Processing.batch(
        List(
          Signals.make(Users.uid, time, Markets.gbpeur, Condition.TrendLevel(direction)),
          Signals.make(Users.uid, time, Markets.gbpeur, Condition.ValueUpdated(ValueRole.Price, BigDecimal(price)))
        )
      )
      dispatch(Action.ProcessSignals(Users.uid, Markets.gbpeur, batch)) *> round

  private def exitStrategy(condition: Rule.Condition): TradeStrategy =
    TradeStrategy(List(Rule(TradeAction.OpenShort, condition)), List(Rule(TradeAction.ClosePosition, condition)))

  private def tradingFixture(
      strategy: TradeStrategy,
      initial: MarketState = openStateForExit,
      repoWrapper: MarketStateRepository[IO] => MarketStateRepository[IO] = identity
  ): IO[TradingFixture] =
    given Clock[IO]                         = Clock.mock[IO](Markets.ts.plusSeconds(7200))
    val (monitors, signals, _, _, settings) = mocks
    val runtime  = Processing.runtime(uid => Processing.fixed.load(uid).map(_.copy(trade = Some(Settings.trade.copy(strategy = strategy)))))
    val orders   = mock[TradeOrderRepository[IO]]
    val statuses = mock[OrderStatusRepository[IO]]
    val broker   = mock[BrokerClient[IO]]
    val data     = mock[MarketDataClient[IO]]
    when(orders.save(any[TradeOrderPlacement])).thenReturnUnit
    when(statuses.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
    when(data.latestPrice(Markets.gbpeur)).thenReturnIO(Markets.priceRange)
    when(broker.submit(eqTo(Trades.broker), any[TradeOrder]))
      .thenReturnIO(OrderPlacementResult.filled(Trades.execution.copy(transactionId = "45")))
    when(monitors.rescheduleAll).thenReturnUnit
    for
      queue <- Ref.of[IO, List[Action]](Nil)
      dispatcher = drainingDispatcher(queue)
      (_, baseRepo) <- InMemoryMarketStateRepository.make(initial)
      market        <- MarketService.make[IO](repoWrapper(baseRepo), dispatcher, runtime)
      trade         <- TradeService.make[IO](orders, statuses, broker, data, dispatcher, runtime)
      events        <- Ref.of[IO, List[String]](Nil)
      processor     <- ActionProcessor
        .make[IO](dispatcher, monitors, signals, market, trade, settings)(using recordingSleeps(events), summon[Logger[IO]])
    yield TradingFixture(processor, queue, market, broker, orders, statuses)

  private def openStateForExit = initialState.copy(
    currentPosition = Some(PositionState(TradeOrder.Position.Buy, Markets.ts, Some(BigDecimal("1.15")))),
    pendingOrder = None
  )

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
      _ = when(trades.withPairLock(any[UserId], any[CurrencyPair])(any[IO[Unit]])).thenAnswer { call =>
        val key  = call.getArgument[UserId](0) -> call.getArgument[CurrencyPair](1)
        val body = call.getArgument[IO[Unit]](2)
        val note = onContention.fold(IO.unit)(d => active.get.flatMap(held => IO.whenA(held.contains(key))(d.complete(()).void)))
        note >> mutex.lock(key).surround(active.update(_ + key).bracket(_ => body)(_ => active.update(_ - key)))
      }
      processor <- ActionProcessor.make[IO](dispatcher, monitors, signals, markets, trades, settings)
    yield processor

  // Records each sleep in place of waiting for it, so that a retry delay of minutes is observed without the wait
  private def recordingSleeps(events: Ref[IO, List[String]]): Temporal[IO] =
    val io = IO.asyncForIO
    new Temporal[IO]:
      export io.{canceled, cede, deferred, flatMap, forceR, handleErrorWith, monotonic, never, onCancel, pure, raiseError}
      export io.{realTime, ref, start, tailRecM, uncancelable, unique}
      def sleep(time: FiniteDuration): IO[Unit] = events.update(_ :+ s"sleep ${time.toSeconds}s")

  def mocks: (MonitorService[IO], SignalService[IO], MarketService[IO], TradeService[IO], SettingsService[IO]) =
    (mock[MonitorService[IO]], mock[SignalService[IO]], mock[MarketService[IO]], mock[TradeService[IO]], mock[SettingsService[IO]])

  private def drainingDispatcher(queue: Ref[IO, List[Action]]): ActionDispatcher[IO] =
    new ActionDispatcher[IO]:
      override def dispatch(action: Action): IO[Unit] = queue.update(_ :+ action)
      override def actions: fs2.Stream[IO, Action]    = fs2.Stream.eval(queue.getAndSet(Nil)).flatMap(fs2.Stream.emits)

  private def drainAll(processor: ActionProcessor[IO], queue: Ref[IO, List[Action]], maxRounds: Int = 10): IO[Unit] =
    queue.get.flatMap {
      case Nil                 => IO.unit
      case _ if maxRounds <= 0 => IO.raiseError(new IllegalStateException("action queue did not drain"))
      case _                   => processor.run.compile.drain *> drainAll(processor, queue, maxRounds - 1)
    }
}
