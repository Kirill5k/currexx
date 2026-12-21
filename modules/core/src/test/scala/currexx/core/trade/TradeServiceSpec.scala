package currexx.core.trade

import currexx.core.fixtures.Processing
import cats.data.NonEmptyList
import cats.effect.{Deferred, IO, Ref, Temporal}
import currexx.clients.broker.{BrokerClient, BrokerParameters}
import currexx.clients.data.MarketDataClient
import currexx.core.MockActionDispatcher
import currexx.core.common.action.{Action, ActionDispatcher}
import currexx.core.common.http.SearchParams
import currexx.core.fixtures.{Markets, Settings, Trades, Users}
import currexx.core.market.{MarketProfile, MarketState, Reading}
import currexx.core.settings.{SignalSettings, StrategyConfiguration, StrategyRuntime}
import currexx.core.trade.TradeService.make as makeService
import currexx.core.trade.db.{OrderStatusRepository, TradeOrderRepository}
import kirill5k.common.cats.test.IOWordSpec
import currexx.domain.errors.AppError
import currexx.domain.market.{
  CandleCount,
  CurrencyPair,
  Interval,
  OpenedTradeOrder,
  OrderExecution,
  OrderPlacementResult,
  OrderPlacementStatus,
  OrderRef,
  TradeOrder
}
import currexx.domain.monitor.Limits
import currexx.domain.signal.{Direction, IndicatorId}
import currexx.domain.user.UserId
import kirill5k.common.cats.Clock
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.time.Instant
import scala.concurrent.duration.*

class TradeServiceSpec extends IOWordSpec {
  given Logger[IO] = Slf4jLogger.getLogger[IO]

  private val exitExecution = Trades.execution.copy(orderId = "44", transactionId = "45")
  private val entryFill     = OrderPlacementResult.filled(Trades.execution)
  private val exitFill      = OrderPlacementResult.filled(exitExecution)
  private val pendingOrder  = OrderPlacementResult.Pending(OrderRef("client-order-id", Some("42")))
  // The broker's position once an entry for Trades.openedOrder has filled
  private val filledPosition = BrokerPosition.from(Trades.openedOrder)

  // The refusal identifies the trades to retry, even if a prior position lookup reported different IDs.
  private val guardedTrades    = NonEmptyList.of("41", "43")
  private val heldTrades       = guardedTrades.toList
  private val marketClosedExit = OrderPlacementResult.MarketClosed(heldTrades)

  private val unsuccessfulCloses: List[(String, Either[Throwable, OrderPlacementResult])] = List(
    "cancelled"     -> Right(OrderPlacementResult.Cancelled("MARKET_HALTED")),
    "market-closed" -> Right(marketClosedExit),
    "pending"       -> Right(pendingOrder),
    "failed"        -> Left(new RuntimeException("Close response could not be confirmed"))
  )

  private val unsuccessfulFirstCloses =
    unsuccessfulCloses :+ ("market-closed without trade IDs" -> Right(OrderPlacementResult.MarketClosed()))

  "A TradeService" when {
    val now         = Instant.now()
    given Clock[IO] = Clock.mock[IO](now)

    "the shared pair lock" should {
      val cp    = Markets.gbpeur
      val pairs = NonEmptyList.of(cp, Markets.gbpusd, cp)

      "allow other users and pairs to proceed and release the lock on cancellation" in {
        val (runtime, orders, statuses, broker, data, disp) = mocks
        (for
          svc     <- makeService(orders, statuses, broker, data, disp, runtime)
          entered <- Deferred[IO, Unit]
          hold = svc.withPairLock(Users.uid, cp)(entered.complete(()).void >> IO.never[Unit])
          _ <- hold.background.use { _ =>
            entered.get >> svc.withPairLock(Users.uid2, cp)(IO.unit) >> svc.withPairLock(Users.uid, Markets.gbpusd)(IO.unit)
          }
          result <- svc.withPairLock(Users.uid, cp)(IO.pure(42))
        yield result).asserting(_ mustBe 42)
      }

      List[(String, TradeService[IO] => IO[Unit])](
        "manual placement" -> (_.placeOrder(Users.uid, Trades.order.order, false)),
        "single close"     -> (_.closeOpenOrders(Users.uid, cp)),
        "close all"        -> (_.closeOpenOrders(Users.uid)),
        "profit check"     -> (_.closeOrderIfProfitIsOutsideRange(Users.uid, pairs, Limits(None, Some(10), None, None)))
      ).foreach { (name, run) =>
        s"serialize $name with an in-flight retry of the same pair" in {
          val (runtime, orders, statuses, broker, data, disp) = mocks
          when(runtime.loadTradeSettings(Users.uid)).thenReturnIO(Settings.trade)
          when(orders.getAllTradedCurrencies(Users.uid)).thenReturnIO(List(cp))
          when(orders.findLatestBy(Users.uid, cp)).thenReturnNone
          when(broker.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(Nil)
          when(broker.submit(Trades.broker, Trades.order.order)).thenReturnIO(entryFill)
          when(statuses.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
          when(orders.save(any[TradeOrderPlacement])).thenReturnUnit

          (for
            svc       <- makeService(orders, statuses, broker, data, disp, runtime)
            completed <- svc.withPairLock(Users.uid, cp)(run(svc).as(true).timeoutTo(100.millis, IO.pure(false)))
            _         <- run(svc)
          yield completed).asserting(_ mustBe false)
        }
      }
    }

    "strategy validation scope" should {
      "keep manual orders, broker lookup and profit exits available with an invalid strategy" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(Settings.trade)
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(entryFill)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(Nil)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit
        when(runtime.load(any[UserId])).thenReturn(IO.raiseError(AppError.FailedValidation("Invalid strategy")))
        (for
          svc      <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          position <- svc.findBrokerPosition(Users.uid, Markets.gbpeur)
          _ <- svc.closeOrderIfProfitIsOutsideRange(Users.uid, NonEmptyList.one(Markets.gbpeur), Limits(Some(-10), Some(10), None, None))
          _ <- svc.placeOrder(Users.uid, TradeOrder.Enter(TradeOrder.Position.Buy, Markets.gbpeur, 1.3, 0.1), false)
        yield position).asserting(_ mustBe BrokerPosition.Flat)
      }

      "skip evaluation while the state and configuration revisions differ" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val settings                                                              =
          Settings.trade.copy(strategy = TradeStrategy(Nil, List(Rule(TradeAction.ClosePosition, Rule.Condition.trendIsUpward))))
        when(runtime.load(any[UserId])).thenReturn(Processing.fixed.load(Users.uid).map(_.copy(trade = Some(settings))))
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturn(IO.raiseError(new AssertionError("stale state reached trading")))
        (for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.processMarketStateUpdate(Markets.state.copy(configRevision = Some(1L), sources = Processing.sources))
        yield ()).asserting { _ =>
          verifyNoInteractions(orderRepo, orderStatusRepo, brokerClient, dataClient)
          disp.submittedActions mustBe empty
        }
      }
      "skip evaluation while indicator definitions differ at the same revision" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val settings                                                              =
          Settings.trade.copy(strategy = TradeStrategy(Nil, List(Rule(TradeAction.ClosePosition, Rule.Condition.trendIsUpward))))
        when(runtime.load(any[UserId])).thenReturn(Processing.fixed.load(Users.uid).map(_.copy(trade = Some(settings))))
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturn(IO.raiseError(new AssertionError("stale state reached trading")))
        (for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _ <- svc.processMarketStateUpdate(Markets.state.copy(configRevision = Some(0L), sources = Processing.sources - IndicatorId.Trend))
        yield ()).asserting { _ =>
          verifyNoInteractions(orderRepo, orderStatusRepo, brokerClient, dataClient)
          disp.submittedActions mustBe empty
        }
      }
      "raise NotSetup when trade settings are missing" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(runtime.load(any[UserId])).thenReturn(Processing.fixed.load(Users.uid).map(_.copy(trade = None)))
        (for
          svc    <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          result <- svc.processMarketStateUpdate(Markets.state.copy(configRevision = Some(0L), sources = Processing.sources)).attempt
        yield result).asserting { result =>
          result mustBe Left(AppError.NotSetup("Trade"))
          verifyNoInteractions(orderRepo, orderStatusRepo, brokerClient, dataClient)
          disp.submittedActions mustBe empty
        }
      }

    }

    "fetchMarketData" should {
      "request the configured candle count for every pair and dispatch the returned data" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, _) = mocks
        val disp                                                               = mock[ActionDispatcher[IO]]
        when(disp.dispatch(any[Action])).thenReturnUnit
        val count = CandleCount.from(250).toOption.get
        val pairs = NonEmptyList.of(Markets.gbpeur, Markets.gbpusd)
        pairs.toList.foreach { pair =>
          when(dataClient.timeSeriesData(pair, Interval.H1, count))
            .thenReturnIO(Markets.timeSeriesData.copy(currencyPair = pair))
        }

        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.fetchMarketData(Users.uid, pairs, Interval.H1, count)
        yield ()

        result.asserting { _ =>
          pairs.toList.foreach(pair => verify(dataClient).timeSeriesData(pair, Interval.H1, count))
          verifyNoMoreInteractions(dataClient)
          pairs.toList.foreach { pair =>
            verify(disp).dispatch(Action.ProcessMarketData(Users.uid, Markets.timeSeriesData.copy(currencyPair = pair)))
          }
          verifyNoMoreInteractions(disp)
          succeed
        }
      }

      "continue fetching remaining pairs when one pair fails on market-data feeds" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val count                                                                 = CandleCount.Default
        val pairs                                                                 = NonEmptyList.of(Markets.gbpeur, Markets.gbpusd)
        val gbpUsdData = Markets.timeSeriesData.copy(currencyPair = Markets.gbpusd)

        val result = for
          startedSecond <- Deferred[IO, Unit]
          failedFirst   <- Deferred[IO, Unit]
          _ = when(dataClient.timeSeriesData(Markets.gbpeur, Interval.H1, count))
            .thenReturn(
              startedSecond.get *> failedFirst.complete(()).void *>
                IO.raiseError(AppError.MarketDataUnavailable("twelve-data", "HTTP 400: Bad Request"))
            )
          _ = when(dataClient.timeSeriesData(Markets.gbpusd, Interval.H1, count))
            .thenReturn(startedSecond.complete(()).void *> failedFirst.get.as(gbpUsdData))
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.fetchMarketData(Users.uid, pairs, Interval.H1, count)
        yield ()

        result.asserting { _ =>
          disp.submittedActions mustBe List(Action.ProcessMarketData(Users.uid, gbpUsdData))
        }
      }
    }

    "getAllOrders" should {
      "return all orders from the repository" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(orderRepo.getAll(any[UserId], any[SearchParams])).thenReturnIO(List(Trades.order))

        val result = for
          svc    <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          orders <- svc.getAllOrders(Users.uid, SearchParams(None, Some(Trades.ts)))
        yield orders

        result.asserting { res =>
          verify(orderRepo).getAll(Users.uid, SearchParams(None, Some(Trades.ts)))
          verifyNoInteractions(runtime, brokerClient, dataClient)
          disp.submittedActions mustBe empty
          res mustBe List(Trades.order)
        }
      }
    }

    "placeOrder" should {
      for
        (fillDescription, brokerResult) <- List(
          "their execution"                  -> entryFill,
          "a fill without execution details" -> OrderPlacementResult.FilledWithoutExecution(Some("42"))
        )
        (positionDescription, positionLookup, brokerPosition) <- List(
          ("the broker's position", IO.pure(List(Trades.openedOrder)), filledPosition),
          ("a flat broker position", IO.pure(Nil), BrokerPosition.Flat),
          ("a broker position without an average price", IO.pure(List(Trades.openedOrder.copy(openPrice = 0))), BrokerPosition.Unknown),
          ("an unreadable broker position", IO.raiseError(new RuntimeException("Positions unavailable")), BrokerPosition.Unknown)
        )
      do
        s"submit order placements and record $fillDescription with $positionDescription" in {
          val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(Settings.trade)
          when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(brokerResult)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturn(positionLookup)
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
          when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

          val order  = TradeOrder.Enter(TradeOrder.Position.Buy, Markets.gbpeur, 1.3, 0.1)
          val result = for
            svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
            _   <- svc.placeOrder(Users.uid, order, false)
          yield ()

          result.asserting { res =>
            val placedOrder =
              TradeOrderPlacement(Users.uid, order, Settings.trade.broker.account, now, brokerResult.executions, Some(brokerPosition))
            verifyNoInteractions(dataClient)
            verify(runtime).loadTradeSettings(Users.uid)
            verify(brokerClient).submit(Trades.broker, order)
            verify(brokerClient).find(Trades.broker, NonEmptyList.one(Markets.gbpeur))
            verify(orderStatusRepo).save(placedOrder, OrderPlacementStatus.Success)
            verify(orderRepo, never).findLatestBy(any[UserId], any[CurrencyPair])
            verify(orderRepo).save(placedOrder)
            disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placedOrder, PendingSettlement.Direct))
            res mustBe ()
          }
        }

      "save cancelled entry status and fail when broker rejects the requested order" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val cancelReason                                                          = "Insufficient funds"
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(Settings.trade)
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(OrderPlacementResult.Cancelled(cancelReason))
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

        val order  = TradeOrder.Enter(TradeOrder.Position.Buy, Markets.gbpeur, 1.3, 0.1)
        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.placeOrder(Users.uid, order, false)
        yield ()

        result.attempt.asserting { res =>
          val placedOrder = TradeOrderPlacement(Users.uid, order, Settings.trade.broker.account, now)
          verifyNoInteractions(dataClient)
          verify(runtime).loadTradeSettings(Users.uid)
          verify(brokerClient).submit(Trades.broker, order)
          verify(orderStatusRepo).save(placedOrder, OrderPlacementStatus.Cancelled(cancelReason))
          verify(orderRepo, never).save(any[TradeOrderPlacement])
          verify(orderRepo, never).findLatestBy(any[UserId], any[CurrencyPair])
          disp.submittedActions mustBe empty
          res mustBe Left(AppError.OrderPlacementCancelled(Markets.gbpeur, cancelReason))
        }
      }

      "dispatch market state update when broker returns no-position status" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(Settings.trade)
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(OrderPlacementResult.NoPosition)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

        val order  = TradeOrder.Exit(Markets.gbpeur, Some(BigDecimal(1.3)))
        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.placeOrder(Users.uid, order, false)
        yield ()

        result.asserting { res =>
          val placedOrder = TradeOrderPlacement(Users.uid, order, Settings.trade.broker.account, now)
          verifyNoInteractions(dataClient)
          verify(runtime).loadTradeSettings(Users.uid)
          verify(brokerClient).submit(Trades.broker, order)
          verify(orderStatusRepo).save(placedOrder, OrderPlacementStatus.NoPosition)
          verify(orderRepo, never).save(any[TradeOrderPlacement])
          verify(orderRepo, never).findLatestBy(any[UserId], any[CurrencyPair])
          disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placedOrder, PendingSettlement.Direct))
          res mustBe ()
        }
      }

      List(OrderPlacementResult.Cancelled("MARKET_HALTED"), pendingOrder).foreach { brokerResult =>
        s"record ${brokerResult.status} exits without persisting or publishing an exit" in {
          val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val order                                                                 = TradeOrder.Exit(Markets.gbpeur, Some(BigDecimal(1.3)))
          val placedOrder = TradeOrderPlacement(Users.uid, order, Settings.trade.broker.account, now)
          when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(Settings.trade)
          when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(brokerResult)
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

          val result = for
            svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
            _   <- svc.placeOrder(Users.uid, order, false)
          yield ()

          result.attempt.asserting { res =>
            brokerResult match
              case OrderPlacementResult.Cancelled(reason) => res mustBe Left(AppError.OrderPlacementCancelled(Markets.gbpeur, reason))
              case _                                      => res mustBe Right(())
            verify(brokerClient).submit(Settings.trade.broker, order)
            verify(orderStatusRepo).save(placedOrder, brokerResult.status)
            verifyNoInteractions(orderRepo, dataClient)
            disp.submittedActions mustBe empty
          }
        }
      }

      "continue persisting and publishing pending entries without an execution" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val order       = TradeOrder.Enter(TradeOrder.Position.Buy, Markets.gbpeur, 1.3, 0.1)
        val placedOrder = TradeOrderPlacement(Users.uid, order, Settings.trade.broker.account, now)
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(Settings.trade)
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(pendingOrder)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.placeOrder(Users.uid, order, false)
        yield ()

        result.asserting { _ =>
          verify(brokerClient).submit(Settings.trade.broker, order)
          verify(orderStatusRepo).save(placedOrder, OrderPlacementStatus.Pending)
          verify(orderRepo).save(placedOrder)
          verifyNoInteractions(dataClient)
          disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placedOrder, PendingSettlement.Direct))
        }
      }

      unsuccessfulCloses.foreach { case (description, closeResult) =>
        s"not submit an entry after a $description prerequisite close" in {
          val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val order           = TradeOrder.Enter(TradeOrder.Position.Sell, Markets.gbpeur, 1.3, 0.1)
          val exitOrder       = TradeOrder.Exit(Markets.gbpeur, Some(BigDecimal(Markets.priceRange.close)))
          val placedExitOrder = Trades.order.copy(time = now, order = exitOrder)
          when(runtime.loadTradeSettings(Users.uid)).thenReturnIO(Settings.trade)
          when(orderRepo.findLatestBy(any[UserId], any[CurrencyPair])).thenReturnSome(Trades.order)
          when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
          when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturn(IO.fromEither(closeResult))
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

          val result = for
            svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
            _   <- svc.placeOrder(Users.uid, order, true)
          yield ()

          result.attempt.asserting { res =>
            closeResult match
              case Right(OrderPlacementResult.Cancelled(reason)) =>
                res mustBe Left(AppError.OrderPlacementBlocked(Markets.gbpeur, s"prerequisite close was cancelled by broker: $reason"))
              case Right(OrderPlacementResult.MarketClosed(_)) =>
                res mustBe Left(
                  AppError.OrderPlacementBlocked(Markets.gbpeur, "prerequisite close was refused because the market is closed")
                )
              case Right(OrderPlacementResult.Pending(_)) =>
                res mustBe Left(AppError.OrderPlacementBlocked(Markets.gbpeur, "prerequisite close is still pending"))
              case Left(error)  => res mustBe Left(error)
              case Right(other) => fail(s"Unexpected prerequisite-close status: $other")
            verify(runtime).loadTradeSettings(Users.uid)
            verify(brokerClient).submit(Trades.broker, exitOrder)
            verifyNoMoreInteractions(brokerClient)
            closeResult match
              case Right(brokerResult) => verify(orderStatusRepo).save(placedExitOrder, brokerResult.status)
              case Left(_)             => verifyNoInteractions(orderStatusRepo)
            verify(orderRepo, never).save(any[TradeOrderPlacement])
            // The caller is told, so nothing is stored to be sent again
            disp.submittedActions mustBe empty
          }
        }
      }

      "use current broker credentials for a prerequisite close instead of stale credentials on the stored entry" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val rotated                                                               = BrokerParameters.Oanda("rotated-key", true, "account")
        val order       = TradeOrder.Enter(TradeOrder.Position.Sell, Markets.gbpeur, 1.3, 0.1)
        val exitOrder   = TradeOrder.Exit(Markets.gbpeur, Some(BigDecimal(Markets.priceRange.close)))
        val placedExit  = TradeOrderPlacement(Users.uid, exitOrder, rotated.account, now, List(exitExecution))
        val placedOrder = TradeOrderPlacement(Users.uid, order, rotated.account, now, List(Trades.execution), Some(filledPosition))
        when(runtime.loadTradeSettings(Users.uid)).thenReturnIO(Settings.trade.copy(broker = rotated))
        when(orderRepo.findLatestBy(Users.uid, Markets.gbpeur)).thenReturnSome(Trades.order)
        when(dataClient.latestPrice(Markets.gbpeur)).thenReturnIO(Markets.priceRange)
        when(brokerClient.submit(rotated, exitOrder)).thenReturnIO(exitFill)
        when(brokerClient.submit(rotated, order)).thenReturnIO(entryFill)
        when(brokerClient.find(rotated, NonEmptyList.one(Markets.gbpeur))).thenReturnIO(List(Trades.openedOrder))
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

        (for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.placeOrder(Users.uid, order, true)
        yield ()).asserting { _ =>
          verify(brokerClient).submit(rotated, exitOrder)
          verify(brokerClient).submit(rotated, order)
          verify(orderRepo).save(placedExit)
          verify(orderRepo).save(placedOrder)
          disp.submittedActions mustBe List(
            Action.ProcessTradeOrderPlacement(placedExit, PendingSettlement.Direct),
            Action.ProcessTradeOrderPlacement(placedOrder, PendingSettlement.Direct)
          )
        }
      }

      "submit a prerequisite close without a reference price when the quote lookup fails" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val order       = TradeOrder.Enter(TradeOrder.Position.Sell, Markets.gbpeur, 1.3, 0.1)
        val exitOrder   = TradeOrder.Exit(Markets.gbpeur, None)
        val placedExit  = TradeOrderPlacement(Users.uid, exitOrder, Trades.account, now, List(exitExecution))
        val placedOrder = TradeOrderPlacement(Users.uid, order, Trades.account, now, List(Trades.execution), Some(filledPosition))
        when(runtime.loadTradeSettings(Users.uid)).thenReturnIO(Settings.trade)
        when(orderRepo.findLatestBy(Users.uid, Markets.gbpeur)).thenReturnSome(Trades.order)
        when(dataClient.latestPrice(Markets.gbpeur)).thenReturn(IO.raiseError(new RuntimeException("Prices unavailable")))
        when(brokerClient.submit(Trades.broker, exitOrder)).thenReturnIO(exitFill)
        when(brokerClient.submit(Trades.broker, order)).thenReturnIO(entryFill)
        when(brokerClient.find(Trades.broker, NonEmptyList.one(Markets.gbpeur))).thenReturnIO(List(Trades.openedOrder))
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

        (for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.placeOrder(Users.uid, order, true)
        yield ()).asserting { _ =>
          verify(dataClient).latestPrice(Markets.gbpeur)
          verify(brokerClient).submit(Trades.broker, exitOrder)
          verify(brokerClient).submit(Trades.broker, order)
          verify(orderRepo).save(placedExit)
          verify(orderRepo).save(placedOrder)
          disp.submittedActions mustBe List(
            Action.ProcessTradeOrderPlacement(placedExit, PendingSettlement.Direct),
            Action.ProcessTradeOrderPlacement(placedOrder, PendingSettlement.Direct)
          )
        }
      }

      "fail without storing a pending order when the market is closed for the requested entry" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val order = TradeOrder.Enter(TradeOrder.Position.Buy, Markets.gbpeur, 1.3, 0.1)
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(Settings.trade)
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(OrderPlacementResult.MarketClosed())
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.placeOrder(Users.uid, order, false)
        yield ()

        result.attempt.asserting { res =>
          res mustBe Left(AppError.OrderPlacementCancelled(Markets.gbpeur, "market is closed"))
          verify(orderStatusRepo).save(
            TradeOrderPlacement(Users.uid, order, Settings.trade.broker.account, now),
            OrderPlacementStatus.MarketClosed
          )
          verify(orderRepo, never).save(any[TradeOrderPlacement])
          disp.submittedActions mustBe empty
        }
      }

      List(exitFill, OrderPlacementResult.NoPosition).foreach { closeResult =>
        s"submit an entry after a ${closeResult.status} prerequisite close" in {
          val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val order           = TradeOrder.Enter(TradeOrder.Position.Sell, Markets.gbpeur, 1.3, 0.1)
          val exitOrder       = TradeOrder.Exit(Markets.gbpeur, Some(BigDecimal(Markets.priceRange.close)))
          val placedExitOrder = Trades.order.copy(time = now, order = exitOrder, executions = closeResult.executions)
          val placedOrder     =
            TradeOrderPlacement(Users.uid, order, Settings.trade.broker.account, now, List(Trades.execution), Some(filledPosition))
          when(orderRepo.findLatestBy(any[UserId], any[CurrencyPair])).thenReturnSome(Trades.order)
          when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
          when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(Settings.trade)
          when(brokerClient.submit(Trades.broker, exitOrder)).thenReturnIO(closeResult)
          when(brokerClient.submit(Settings.trade.broker, order)).thenReturnIO(entryFill)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
            .thenReturnIO(List(Trades.openedOrder))
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
          when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

          val result = for
            svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
            _   <- svc.placeOrder(Users.uid, order, true)
          yield ()

          result.asserting { _ =>
            verify(brokerClient).submit(Trades.broker, exitOrder)
            verify(brokerClient).submit(Settings.trade.broker, order)
            verify(orderStatusRepo).save(placedExitOrder, closeResult.status)
            verify(orderStatusRepo).save(placedOrder, OrderPlacementStatus.Success)
            if closeResult == exitFill then verify(orderRepo).save(placedExitOrder)
            else verify(orderRepo, never).save(placedExitOrder)
            verify(orderRepo).save(placedOrder)
            disp.submittedActions mustBe List(
              Action.ProcessTradeOrderPlacement(placedExitOrder, PendingSettlement.Direct),
              Action.ProcessTradeOrderPlacement(placedOrder, PendingSettlement.Direct)
            )
          }
        }
      }

      List(
        "no orders"     -> None,
        "a latest exit" -> Some(Trades.order.copy(order = TradeOrder.Exit(Markets.gbpeur, Some(BigDecimal(1.5)))))
      ).foreach { case (description, latestOrder) =>
        s"submit an entry without closing when there is $description" in {
          val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(Settings.trade)
          when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(entryFill)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
            .thenReturnIO(List(Trades.openedOrder))
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
          when(orderRepo.findLatestBy(any[UserId], any[CurrencyPair])).thenReturnIO(latestOrder)
          when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

          val order  = TradeOrder.Enter(TradeOrder.Position.Buy, Markets.gbpeur, BigDecimal(1.3), BigDecimal(0.1))
          val result = for
            svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
            _   <- svc.placeOrder(Users.uid, order, true)
          yield ()

          result.asserting { res =>
            val placedOrder = TradeOrderPlacement(Users.uid, order, Trades.account, now, List(Trades.execution), Some(filledPosition))
            verifyNoInteractions(dataClient)
            verify(runtime).loadTradeSettings(Users.uid)
            verify(brokerClient).submit(Trades.broker, order)
            verify(brokerClient).find(Trades.broker, NonEmptyList.one(Markets.gbpeur))
            verifyNoMoreInteractions(brokerClient)
            verify(orderRepo).findLatestBy(Users.uid, Markets.gbpeur)
            verify(orderRepo).save(placedOrder)
            disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placedOrder, PendingSettlement.Direct))
            res mustBe ()
          }
        }
      }
    }

    "closeOpenOrders" should {
      "not do anything when there are no orders" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(orderRepo.findLatestBy(any[UserId], any[CurrencyPair])).thenReturnNone

        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.closeOpenOrders(Users.uid, Markets.gbpeur)
        yield ()

        result.asserting { res =>
          verify(orderRepo).findLatestBy(Users.uid, Markets.gbpeur)
          verifyNoInteractions(runtime, brokerClient, dataClient)
          disp.submittedActions mustBe empty
          res mustBe ()
        }
      }

      "not do anything when latest order is exit" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(orderRepo.findLatestBy(any[UserId], any[CurrencyPair]))
          .thenReturnSome(Trades.order.copy(order = TradeOrder.Exit(Markets.gbpeur, Some(BigDecimal(1.5)))))

        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.closeOpenOrders(Users.uid, Markets.gbpeur)
        yield ()

        result.asserting { res =>
          verify(orderRepo).findLatestBy(Users.uid, Markets.gbpeur)
          verifyNoInteractions(runtime, brokerClient, dataClient)
          disp.submittedActions mustBe empty
          res mustBe ()
        }
      }

      "close existing order with current broker credentials" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val rotated                                                               = BrokerParameters.Oanda("rotated-key", true, "account")
        when(runtime.loadTradeSettings(Users.uid)).thenReturnIO(Settings.trade.copy(broker = rotated))
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
        when(orderRepo.findLatestBy(any[UserId], any[CurrencyPair])).thenReturnSome(Trades.order)
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(exitFill)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.closeOpenOrders(Users.uid, Markets.gbpeur)
        yield ()

        result.asserting { res =>
          val exitOrder   = TradeOrder.Exit(Markets.gbpeur, Some(BigDecimal(Markets.priceRange.close)))
          val placedOrder = TradeOrderPlacement(Users.uid, exitOrder, rotated.account, now, List(exitExecution))
          verify(runtime).loadTradeSettings(Users.uid)
          verify(dataClient).latestPrice(Markets.gbpeur)
          verify(orderRepo).findLatestBy(Users.uid, Markets.gbpeur)
          verify(brokerClient).submit(rotated, exitOrder)
          verifyNoMoreInteractions(brokerClient)
          verify(orderStatusRepo).save(placedOrder, OrderPlacementStatus.Success)
          verify(orderRepo).save(placedOrder)
          disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placedOrder, PendingSettlement.Direct))
          res mustBe ()
        }
      }

      "record a MarketClosed order status on an initial close" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val exitOrder = TradeOrder.Exit(Markets.gbpeur, Some(BigDecimal(Markets.priceRange.close)))
        when(runtime.loadTradeSettings(Users.uid)).thenReturnIO(Settings.trade)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
        when(orderRepo.findLatestBy(any[UserId], any[CurrencyPair])).thenReturnSome(Trades.order)
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(marketClosedExit)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.closeOpenOrders(Users.uid, Markets.gbpeur)
        yield ()

        result.asserting { _ =>
          verify(orderStatusRepo).save(Trades.order.copy(time = now, order = exitOrder), OrderPlacementStatus.MarketClosed)
          verify(orderRepo, never).save(any[TradeOrderPlacement])
          disp.submittedActions mustBe List(
            Action.StorePendingOrder(
              Users.uid,
              Markets.gbpeur,
              PendingOrder.Close(now, Trades.account, ExitGuard(guardedTrades, exitOrder.price), trigger = None)
            )
          )
        }
      }

      "obtain traded currencies and close all open orders" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(orderRepo.getAllTradedCurrencies(any[UserId])).thenReturnIO(List(Markets.gbpeur, Markets.gbpusd))
        when(orderRepo.findLatestBy(any[UserId], any[CurrencyPair])).thenReturnNone

        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.closeOpenOrders(Users.uid)
        yield ()

        result.asserting { res =>
          verify(orderRepo).getAllTradedCurrencies(Users.uid)
          verify(orderRepo).findLatestBy(Users.uid, Markets.gbpusd)
          verify(orderRepo).findLatestBy(Users.uid, Markets.gbpeur)
          verifyNoInteractions(runtime, brokerClient, dataClient)
          disp.submittedActions mustBe empty
          res mustBe ()
        }
      }

      unsuccessfulFirstCloses.foreach { case (description, closeResult) =>
        s"hold a refused close only if the market is closed and the broker returns trade IDs: $description" in {
          val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val exitOrder = TradeOrder.Exit(Markets.gbpeur, Some(BigDecimal(Markets.priceRange.close)))
          when(runtime.loadTradeSettings(Users.uid)).thenReturnIO(Settings.trade)
          when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
          when(orderRepo.findLatestBy(any[UserId], any[CurrencyPair])).thenReturnSome(Trades.order)
          when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturn(IO.fromEither(closeResult))
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

          val result = for
            svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
            res <- svc.closeOpenOrders(Users.uid, Markets.gbpeur).attempt
          yield res

          result.asserting { res =>
            res mustBe closeResult.map(_ => ())
            verify(brokerClient).submit(Trades.broker, exitOrder)
            verifyNoMoreInteractions(brokerClient)
            closeResult match
              case Right(brokerResult) =>
                verify(orderStatusRepo).save(Trades.order.copy(time = now, order = exitOrder), brokerResult.status)
              case Left(_) => verifyNoInteractions(orderStatusRepo)
            verify(orderRepo, never).save(any[TradeOrderPlacement])
            disp.submittedActions mustBe Option
              .when(closeResult == Right(marketClosedExit))(
                Action.StorePendingOrder(
                  Users.uid,
                  Markets.gbpeur,
                  // No rule asked for a manual close, so the order that is held has no trigger
                  PendingOrder.Close(now, Trades.account, ExitGuard(guardedTrades, exitOrder.price), trigger = None)
                )
              )
              .toList
          }
        }
      }

      "close without a reference price when the quote lookup fails" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val exitOrder                                                             = TradeOrder.Exit(Markets.gbpeur, None)
        val placedExit = TradeOrderPlacement(Users.uid, exitOrder, Trades.account, now, List(exitExecution))
        when(runtime.loadTradeSettings(Users.uid)).thenReturnIO(Settings.trade)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturn(IO.raiseError(new RuntimeException("Prices unavailable")))
        when(orderRepo.findLatestBy(any[UserId], any[CurrencyPair])).thenReturnSome(Trades.order)
        when(brokerClient.submit(Trades.broker, exitOrder)).thenReturnIO(exitFill)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

        (for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.closeOpenOrders(Users.uid, Markets.gbpeur)
        yield ()).asserting { _ =>
          verify(dataClient).latestPrice(Markets.gbpeur)
          verify(brokerClient).submit(Trades.broker, exitOrder)
          verify(orderStatusRepo).save(placedExit, OrderPlacementStatus.Success)
          verify(orderRepo).save(placedExit)
          disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placedExit, PendingSettlement.Direct))
        }
      }

      "hold a market-closed close without a reference price when the quote lookup fails" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val exitOrder                                                             = TradeOrder.Exit(Markets.gbpeur, None)
        val unplacedExit = TradeOrderPlacement(Users.uid, exitOrder, Trades.account, now)
        when(runtime.loadTradeSettings(Users.uid)).thenReturnIO(Settings.trade)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturn(IO.raiseError(new RuntimeException("Prices unavailable")))
        when(orderRepo.findLatestBy(any[UserId], any[CurrencyPair])).thenReturnSome(Trades.order)
        when(brokerClient.submit(Trades.broker, exitOrder)).thenReturnIO(marketClosedExit)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

        (for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.closeOpenOrders(Users.uid, Markets.gbpeur)
        yield ()).asserting { _ =>
          verify(brokerClient).submit(Trades.broker, exitOrder)
          verify(orderStatusRepo).save(unplacedExit, OrderPlacementStatus.MarketClosed)
          verify(orderRepo, never).save(any[TradeOrderPlacement])
          disp.submittedActions mustBe List(
            Action.StorePendingOrder(
              Users.uid,
              Markets.gbpeur,
              PendingOrder.Close(now, Trades.account, ExitGuard(guardedTrades, None), trigger = None)
            )
          )
        }
      }

      "fail without storing anything when the orders on record cannot be read" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val error                                                                 = new RuntimeException("Orders unavailable")
        when(orderRepo.findLatestBy(any[UserId], any[CurrencyPair])).thenReturn(IO.raiseError(error))

        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          res <- svc.closeOpenOrders(Users.uid, Markets.gbpeur).attempt
        yield res

        result.asserting { res =>
          res mustBe Left(error)
          verifyNoInteractions(brokerClient, dataClient)
          disp.submittedActions mustBe empty
        }
      }
    }

    "findBrokerPosition" should
      List(
        ("the broker's position", IO.pure(List(Trades.openedOrder)), filledPosition),
        ("a flat broker position", IO.pure(Nil), BrokerPosition.Flat),
        ("a broker position without an average price", IO.pure(List(Trades.openedOrder.copy(openPrice = 0))), BrokerPosition.Unknown),
        ("an unreadable broker position", IO.raiseError(new RuntimeException("Positions unavailable")), BrokerPosition.Unknown)
      ).foreach { case (description, positionLookup, expected) =>
        s"return $description" in {
          val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(Settings.trade)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturn(positionLookup)

          val result = for
            svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
            res <- svc.findBrokerPosition(Users.uid, Markets.gbpeur)
          yield res

          result.asserting { res =>
            verify(runtime).loadTradeSettings(Users.uid)
            verify(brokerClient).find(Trades.broker, NonEmptyList.one(Markets.gbpeur))
            verifyNoMoreInteractions(brokerClient)
            verifyNoInteractions(orderRepo, orderStatusRepo, dataClient)
            disp.submittedActions mustBe empty
            res mustBe expected
          }
        }
      }

    "closeOrderIfProfitIsOutsideRange" should {
      "submit close order if profit is above max" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(Settings.trade)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(Trades.openedOrder))
        when(dataClient.latestPrice(Markets.gbpeur)).thenReturnIO(Markets.priceRange)
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(exitFill)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

        val cps    = NonEmptyList.of(Markets.gbpeur)
        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.closeOrderIfProfitIsOutsideRange(Users.uid, cps, Limits(None, Some(10), None, None))
        yield ()

        result.asserting { res =>
          val exitOrder   = TradeOrder.Exit(Markets.gbpeur, Some(BigDecimal(Markets.priceRange.close)))
          val placedOrder = TradeOrderPlacement(Users.uid, exitOrder, Trades.account, now, List(exitExecution))
          verify(runtime).loadTradeSettings(Users.uid)
          verify(brokerClient).find(Trades.broker, cps)
          verify(dataClient).latestPrice(Markets.gbpeur)
          verify(brokerClient).submit(Trades.broker, exitOrder)
          verify(orderStatusRepo).save(placedOrder, OrderPlacementStatus.Success)
          verify(orderRepo).save(placedOrder)
          disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placedOrder, PendingSettlement.Direct))
          res mustBe ()
        }
      }

      "submit close order if profit is below min" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(Settings.trade)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
          .thenReturnIO(List(Trades.openedOrder.copy(profit = -100)))
        when(dataClient.latestPrice(Markets.gbpeur)).thenReturnIO(Markets.priceRange)
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(exitFill)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

        val cps    = NonEmptyList.of(Markets.gbpeur)
        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.closeOrderIfProfitIsOutsideRange(Users.uid, cps, Limits(Some(-10), Some(10), None, None))
        yield ()

        result.asserting { res =>
          val exitOrder   = TradeOrder.Exit(Markets.gbpeur, Some(BigDecimal(Markets.priceRange.close)))
          val placedOrder = TradeOrderPlacement(Users.uid, exitOrder, Trades.account, now, List(exitExecution))
          verify(runtime).loadTradeSettings(Users.uid)
          verify(brokerClient).find(Trades.broker, cps)
          verify(dataClient).latestPrice(Markets.gbpeur)
          verify(brokerClient).submit(Trades.broker, exitOrder)
          verify(orderStatusRepo).save(placedOrder, OrderPlacementStatus.Success)
          verify(orderRepo).save(placedOrder)
          disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placedOrder, PendingSettlement.Direct))
          res mustBe ()
        }
      }

      "not do anything if profit is within range" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(Settings.trade)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
          .thenReturnIO(List(Trades.openedOrder.copy(profit = 0)))

        val cps    = NonEmptyList.of(Markets.gbpeur)
        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.closeOrderIfProfitIsOutsideRange(Users.uid, cps, Limits(Some(-10), Some(10), None, None))
        yield ()

        result.asserting { res =>
          verifyNoInteractions(dataClient, orderRepo)
          verify(runtime).loadTradeSettings(Users.uid)
          verify(brokerClient).find(Trades.broker, cps)
          verifyNoMoreInteractions(brokerClient)
          disp.submittedActions mustBe empty
          res mustBe ()
        }
      }

      "not do anything if there are no opened positions" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(Settings.trade)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(Nil)

        val cps    = NonEmptyList.of(Markets.gbpeur)
        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.closeOrderIfProfitIsOutsideRange(Users.uid, cps, Limits(Some(-10), Some(10), None, None))
        yield ()

        result.asserting { res =>
          verifyNoInteractions(dataClient, orderRepo)
          verify(runtime).loadTradeSettings(Users.uid)
          verify(brokerClient).find(Trades.broker, cps)
          verifyNoMoreInteractions(brokerClient)
          disp.submittedActions mustBe empty
          res mustBe ()
        }
      }

      "propagate a failed profit exit without creating a pending order" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val error                                                                 = new RuntimeException("Broker unavailable")
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(Settings.trade)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(Trades.openedOrder))
        when(dataClient.latestPrice(Markets.gbpeur)).thenReturnIO(Markets.priceRange)
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturn(IO.raiseError(error))

        (for
          svc    <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          result <- svc
            .closeOrderIfProfitIsOutsideRange(Users.uid, NonEmptyList.one(Markets.gbpeur), Limits(None, Some(10), None, None))
            .attempt
        yield result).asserting { result =>
          result mustBe Left(error)
          verifyNoInteractions(orderRepo, orderStatusRepo)
          disp.submittedActions mustBe empty
        }
      }

      "fetch a live quote for profit exit and close without a reference price if the quote fails" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val eurOrder                                                              = Trades.openedOrder
        val usdOrder  = Trades.openedOrder.copy(currencyPair = Markets.gbpusd, openPrice = BigDecimal("1.25"))
        val liveQuote = Markets.priceRange.copy(close = 3.5)
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(Settings.trade)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
          .thenReturnIO(List(eurOrder, usdOrder))
        when(dataClient.latestPrice(Markets.gbpeur)).thenReturnIO(liveQuote)
        when(dataClient.latestPrice(Markets.gbpusd)).thenReturn(IO.raiseError(AppError.MarketDataUnavailable("twelve-data", "HTTP 400")))
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(exitFill)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

        val cps    = NonEmptyList.of(Markets.gbpeur, Markets.gbpusd)
        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.closeOrderIfProfitIsOutsideRange(Users.uid, cps, Limits(None, Some(10), None, None))
        yield ()

        result.asserting { _ =>
          val eurExit = TradeOrder.Exit(Markets.gbpeur, Some(BigDecimal("3.5")))
          val usdExit = TradeOrder.Exit(Markets.gbpusd, None)
          verify(brokerClient).find(Trades.broker, cps)
          verify(dataClient).latestPrice(Markets.gbpeur)
          verify(dataClient).latestPrice(Markets.gbpusd)
          verify(brokerClient).submit(Trades.broker, eurExit)
          verify(brokerClient).submit(Trades.broker, usdExit)
          succeed
        }
      }

      unsuccessfulFirstCloses.filter(_._2.isRight).foreach { case (description, closeResult) =>
        s"use only the trade IDs from a market-closed profit exit and continue with the other pairs: $description" in {
          val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val refusedExit = TradeOrder.Exit(Markets.gbpeur, Some(BigDecimal(Markets.priceRange.close)))
          val filledExit  = TradeOrder.Exit(Markets.gbpusd, Some(BigDecimal(Markets.priceRange.close)))
          val placedExit  = TradeOrderPlacement(Users.uid, filledExit, Trades.account, now, List(exitExecution))
          when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(Settings.trade)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
            .thenReturnIO(List(Trades.openedOrder, Trades.openedOrder.copy(currencyPair = Markets.gbpusd)))
          when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
          when(brokerClient.submit(Trades.broker, refusedExit)).thenReturn(IO.fromEither(closeResult))
          when(brokerClient.submit(Trades.broker, filledExit)).thenReturnIO(exitFill)
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
          when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

          val cps    = NonEmptyList.of(Markets.gbpeur, Markets.gbpusd)
          val result = for
            svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
            res <- svc.closeOrderIfProfitIsOutsideRange(Users.uid, cps, Limits(None, Some(10), None, None)).attempt
          yield res

          result.asserting { res =>
            res mustBe closeResult.map(_ => ())
            verify(brokerClient).find(Trades.broker, cps)
            verify(brokerClient).submit(Trades.broker, refusedExit)
            verify(brokerClient).submit(Trades.broker, filledExit)
            verifyNoMoreInteractions(brokerClient)
            verify(orderRepo).save(placedExit)
            verify(orderRepo, never).save(TradeOrderPlacement(Users.uid, refusedExit, Trades.account, now))
            disp.submittedActions mustBe Option
              .when(closeResult == Right(marketClosedExit))(
                Action.StorePendingOrder(
                  Users.uid,
                  Markets.gbpeur,
                  // No rule asked for a profit-limit close, so the order that is held has no trigger
                  PendingOrder.Close(now, Trades.account, ExitGuard(guardedTrades, refusedExit.price), trigger = None)
                )
              )
              .toList :+ Action.ProcessTradeOrderPlacement(placedExit, PendingSettlement.Direct)
          }
        }
      }
    }

    "processMarketStateUpdate" should {
      val marketProfile = MarketProfile().updated(IndicatorId.Trend, Reading.Trend(Direction.Downward, Markets.ts))
      val state         = Markets.state
        .copy(
          configRevision = Some(0L),
          sources = Processing.sources,
          lastTimeStateCandle = Some(Markets.ts),
          currentPosition = Markets.state.currentPosition.map(_.copy(openPrice = Some(BigDecimal(1.2))))
        )
        .copy(previousProfile = Some(marketProfile))

      // What an order that the rules of `state` asked for is recorded as having been made by
      def ruleTrigger(action: TradeAction): Option[OrderTrigger] =
        Some(OrderTrigger(action, state.lastTimeStateCandle, state.configRevision))

      // What an action is stored as when the rules of `state` signalled it and the broker did not confirm it
      val signalledGuard = ExitGuard(guardedTrades, Some(BigDecimal(Markets.priceRange.close)))

      def signalledOpen(side: TradeOrder.Position): PendingOrder.Open =
        PendingOrder.Open(now, Trades.account, EntrySignal(side, state.lastTimeStateCandle, state.configRevision))

      def signalled(action: TradeAction): PendingOrder = action match
        case TradeAction.ClosePosition => PendingOrder.Close(now, Trades.account, signalledGuard, ruleTrigger(action))
        case TradeAction.OpenLong      => signalledOpen(TradeOrder.Position.Buy)
        case TradeAction.OpenShort     => signalledOpen(TradeOrder.Position.Sell)
        case TradeAction.FlipToLong    =>
          PendingOrder.Flip(
            now,
            Trades.account,
            signalledGuard,
            EntrySignal(TradeOrder.Position.Buy, state.lastTimeStateCandle, state.configRevision)
          )
        case TradeAction.FlipToShort =>
          PendingOrder.Flip(
            now,
            Trades.account,
            signalledGuard,
            EntrySignal(TradeOrder.Position.Sell, state.lastTimeStateCandle, state.configRevision)
          )

      "not do anything when no rules are triggered" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(Settings.trade)

        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.processMarketStateUpdate(state)
        yield ()

        result.asserting { res =>
          verify(runtime).loadTradeSettings(state.userId)
          verifyNoInteractions(orderRepo, brokerClient, dataClient)
          disp.submittedActions mustBe empty
          res mustBe ()
        }
      }

      "open a new long position when not in trade and open-long rule is triggered" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val openLongRule = Rule(TradeAction.OpenLong, Rule.Condition.TrendIs(Direction.Upward))
        val settings     = Settings.trade.copy(strategy = TradeStrategy(List(openLongRule), Nil))
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
          .thenReturn(IO.pure(Nil), IO.pure(List(Trades.openedOrder)))
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(entryFill)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

        val tradeState = state.copy(currentPosition = None)
        val result     = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.processMarketStateUpdate(tradeState)
        yield ()

        result.asserting { res =>
          val order       = settings.trading.toOrder(TradeOrder.Position.Buy, state.currencyPair, Markets.priceRange.close)
          val placedOrder = TradeOrderPlacement(
            Users.uid,
            order,
            Trades.account,
            now,
            List(Trades.execution),
            Some(filledPosition),
            ruleTrigger(TradeAction.OpenLong)
          )

          verify(runtime).loadTradeSettings(state.userId)
          verify(dataClient).latestPrice(state.currencyPair)
          verify(brokerClient, times(2)).find(settings.broker, NonEmptyList.one(state.currencyPair))
          verify(brokerClient).submit(settings.broker, order)
          verify(orderStatusRepo).save(placedOrder, OrderPlacementStatus.Success)
          verify(orderRepo).save(placedOrder)
          disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placedOrder, PendingSettlement.Direct))
          res mustBe ()
        }
      }

      "time out a stalled quote fetch on fresh entry rule evaluation so the pair lock is not held indefinitely" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val openRule = Rule(TradeAction.OpenLong, Rule.Condition.TrendIs(Direction.Upward))
        val settings = Settings.trade.copy(strategy = TradeStrategy(List(openRule), Nil))
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturn(IO.never)

        val result = for
          sleeps <- Ref.of[IO, List[FiniteDuration]](Nil)
          svc    <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)(using
            recordingSleeps(sleeps),
            summon[Clock[IO]],
            summon[Logger[IO]]
          )
          res      <- svc.processMarketStateUpdate(state.copy(currentPosition = None)).attempt
          recorded <- sleeps.get
        yield (res, recorded)

        result.asserting { case (res, recorded) =>
          res.isLeft mustBe true
          res.left.toOption.get mustBe a[java.util.concurrent.TimeoutException]
          recorded mustBe List(10.seconds)
          verifyNoInteractions(brokerClient, orderRepo, orderStatusRepo)
          disp.submittedActions mustBe empty
        }
      }

      "time out a stalled quote fetch on a close rule and still close without a reference price" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val closeRule   = Rule(TradeAction.ClosePosition, Rule.Condition.PositionIs(TradeOrder.Position.Buy))
        val settings    = Settings.trade.copy(strategy = TradeStrategy(Nil, List(closeRule)))
        val exitOrder   = TradeOrder.Exit(state.currencyPair, None)
        val placedOrder =
          TradeOrderPlacement(Users.uid, exitOrder, Trades.account, now, List(exitExecution), trigger = ruleTrigger(closeRule.action))
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturn(IO.never)
        when(brokerClient.submit(settings.broker, exitOrder)).thenReturnIO(exitFill)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

        val result = for
          sleeps <- Ref.of[IO, List[FiniteDuration]](Nil)
          svc    <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)(using
            recordingSleeps(sleeps),
            summon[Clock[IO]],
            summon[Logger[IO]]
          )
          update   <- svc.processMarketStateUpdate(state)
          recorded <- sleeps.get
        yield (recorded, update)

        result.asserting { (recorded, update) =>
          recorded mustBe List(10.seconds)
          verify(brokerClient).submit(settings.broker, exitOrder)
          verify(orderStatusRepo).save(placedOrder, OrderPlacementStatus.Success)
          verify(orderRepo).save(placedOrder)
          update mustBe Some(Action.ProcessTradeOrderPlacement(placedOrder, PendingSettlement.Direct))
          disp.submittedActions mustBe empty
        }
      }

      "close a long position when in trade and close-long rule is triggered" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val closeRule = Rule(TradeAction.ClosePosition, Rule.Condition.PositionIs(TradeOrder.Position.Buy))
        val settings  = Settings.trade.copy(strategy = TradeStrategy(Nil, List(closeRule)))
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(exitFill)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

        val result = for
          svc    <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          update <- svc.processMarketStateUpdate(state)
        yield update

        result.asserting { update =>
          val order       = TradeOrder.Exit(state.currencyPair, Some(BigDecimal(Markets.priceRange.close)))
          val placedOrder =
            TradeOrderPlacement(Users.uid, order, Trades.account, now, List(exitExecution), trigger = ruleTrigger(closeRule.action))

          verify(runtime).loadTradeSettings(state.userId)
          verify(dataClient).latestPrice(state.currencyPair)
          verify(brokerClient).submit(settings.broker, order)
          verifyNoMoreInteractions(brokerClient)
          verify(orderStatusRepo).save(placedOrder, OrderPlacementStatus.Success)
          verify(orderRepo).save(placedOrder)
          update mustBe Some(Action.ProcessTradeOrderPlacement(placedOrder, PendingSettlement.Direct))
          disp.submittedActions mustBe empty
        }
      }

      List(
        (TradeOrder.Position.Buy, TradeAction.OpenShort, TradeOrder.Position.Sell),
        (TradeOrder.Position.Sell, TradeAction.OpenLong, TradeOrder.Position.Buy)
      ).foreach { case (initialPosition, openAction, targetPosition) =>
        val flipAction = if targetPosition == TradeOrder.Position.Buy then TradeAction.FlipToLong else TradeAction.FlipToShort
        // The position that the flip closes, as the broker reports it
        val heldPosition = Trades.openedOrder.copy(position = initialPosition)

        unsuccessfulFirstCloses.foreach { case (description, closeResult) =>
          s"stop $flipAction before opening and hold it only for a market-closed exit with trade IDs: $description" in {
            val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
            val openRule        = Rule(openAction, Rule.Condition.TrendIs(Direction.Upward))
            val settings        = Settings.trade.copy(strategy = TradeStrategy(List(openRule), Nil))
            val tradeState      = state.copy(currentPosition = state.currentPosition.map(_.copy(position = initialPosition)))
            val exitOrder       = TradeOrder.Exit(state.currencyPair, Some(BigDecimal(Markets.priceRange.close)))
            val placedExitOrder = TradeOrderPlacement(Users.uid, exitOrder, settings.broker.account, now, trigger = ruleTrigger(flipAction))
            when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
            when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
            when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(heldPosition))
            when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturn(IO.fromEither(closeResult))
            when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

            val result = for
              svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
              _   <- svc.processMarketStateUpdate(tradeState)
            yield ()

            result.attempt.asserting { res =>
              res mustBe closeResult.map(_ => ())
              verify(brokerClient).find(settings.broker, NonEmptyList.one(state.currencyPair))
              verify(brokerClient).submit(settings.broker, exitOrder)
              verifyNoMoreInteractions(brokerClient)
              closeResult match
                case Right(brokerResult) => verify(orderStatusRepo).save(placedExitOrder, brokerResult.status)
                case Left(_)             => verifyNoInteractions(orderStatusRepo)
              verifyNoInteractions(orderRepo)
              disp.submittedActions mustBe Option
                .when(closeResult == Right(marketClosedExit))(
                  Action.StorePendingOrder(Users.uid, state.currencyPair, signalled(flipAction))
                )
                .toList
            }
          }
        }

        s"propagate a position lookup error before flipping from $initialPosition to $targetPosition" in {
          val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val openRule   = Rule(openAction, Rule.Condition.TrendIs(Direction.Upward))
          val settings   = Settings.trade.copy(strategy = TradeStrategy(List(openRule), Nil))
          val tradeState = state.copy(currentPosition = state.currentPosition.map(_.copy(position = initialPosition)))
          when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
          when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
            .thenReturn(IO.raiseError(new RuntimeException("Positions unavailable")))

          val result = for
            svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
            res <- svc.processMarketStateUpdate(tradeState).attempt
          yield res

          result.asserting { res =>
            res.left.map(_.getMessage) mustBe Left("Positions unavailable")
            verify(brokerClient, never).submit(any[BrokerParameters], any[TradeOrder])
            verifyNoInteractions(orderRepo, orderStatusRepo)
            disp.submittedActions mustBe empty
          }
        }

        List(exitFill, OrderPlacementResult.NoPosition).foreach { closeResult =>
          val closeStatus = closeResult.status
          List(entryFill, pendingOrder).foreach { entryResult =>
            s"publish only the ${entryResult.status} entry of $flipAction after a $closeStatus close" in {
              val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
              val openRule        = Rule(openAction, Rule.Condition.TrendIs(Direction.Upward))
              val settings        = Settings.trade.copy(strategy = TradeStrategy(List(openRule), Nil))
              val tradeState      = state.copy(currentPosition = state.currentPosition.map(_.copy(position = initialPosition)))
              val exitOrder       = TradeOrder.Exit(state.currencyPair, Some(BigDecimal(Markets.priceRange.close)))
              val placedExitOrder =
                TradeOrderPlacement(
                  Users.uid,
                  exitOrder,
                  settings.broker.account,
                  now,
                  closeResult.executions,
                  trigger = ruleTrigger(flipAction)
                )
              val openOrder       = settings.trading.toOrder(targetPosition, state.currencyPair, Markets.priceRange.close)
              val openedOrder     = Trades.openedOrder.copy(position = targetPosition)
              val brokerPosition  = Option.when(entryResult == entryFill)(BrokerPosition.from(openedOrder))
              val placedOpenOrder =
                TradeOrderPlacement(
                  Users.uid,
                  openOrder,
                  settings.broker.account,
                  now,
                  entryResult.executions,
                  brokerPosition,
                  ruleTrigger(flipAction)
                )
              when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
              when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
              when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
                .thenReturn(IO.pure(Nil), IO.pure(List(openedOrder)))
              when(brokerClient.submit(settings.broker, exitOrder)).thenReturnIO(closeResult)
              when(brokerClient.submit(settings.broker, openOrder)).thenReturnIO(entryResult)
              when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
              when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

              val result = for
                svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
                _   <- svc.processMarketStateUpdate(tradeState)
              yield ()

              result.asserting { _ =>
                verify(brokerClient).submit(settings.broker, exitOrder)
                verify(brokerClient).submit(settings.broker, openOrder)
                verify(orderStatusRepo).save(placedExitOrder, closeStatus)
                verify(orderStatusRepo).save(placedOpenOrder, entryResult.status)
                if closeStatus == OrderPlacementStatus.Success then verify(orderRepo).save(placedExitOrder)
                else verify(orderRepo, never).save(placedExitOrder)
                verify(orderRepo).save(placedOpenOrder)
                disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placedOpenOrder, PendingSettlement.Direct))
              }
            }
          }

          // The pair is left flat: no entry is held for a later attempt
          List[(String, Either[Throwable, OrderPlacementResult])](
            "cancelled"     -> Right(OrderPlacementResult.Cancelled("MARKET_HALTED")),
            "market-closed" -> Right(OrderPlacementResult.MarketClosed()),
            "rate-limited"  -> Left(AppError.BrokerUnavailable("HTTP 429")),
            "failed"        -> Left(new RuntimeException("Entry response could not be confirmed"))
          ).foreach { case (description, entryResult) =>
            s"publish the $closeStatus exit when the flip from $initialPosition to $targetPosition has a $description entry" in {
              val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
              val openRule        = Rule(openAction, Rule.Condition.TrendIs(Direction.Upward))
              val settings        = Settings.trade.copy(strategy = TradeStrategy(List(openRule), Nil))
              val tradeState      = state.copy(currentPosition = state.currentPosition.map(_.copy(position = initialPosition)))
              val exitOrder       = TradeOrder.Exit(state.currencyPair, Some(BigDecimal(Markets.priceRange.close)))
              val placedExitOrder =
                TradeOrderPlacement(
                  Users.uid,
                  exitOrder,
                  settings.broker.account,
                  now,
                  closeResult.executions,
                  trigger = ruleTrigger(flipAction)
                )
              val openOrder       = settings.trading.toOrder(targetPosition, state.currencyPair, Markets.priceRange.close)
              val placedOpenOrder =
                TradeOrderPlacement(Users.uid, openOrder, settings.broker.account, now, trigger = ruleTrigger(flipAction))
              when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
              when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
              when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(Nil)
              when(brokerClient.submit(settings.broker, exitOrder)).thenReturnIO(closeResult)
              when(brokerClient.submit(settings.broker, openOrder)).thenReturn(IO.fromEither(entryResult))
              when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
              when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

              val result = for
                svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
                _   <- svc.processMarketStateUpdate(tradeState)
              yield ()

              result.attempt.asserting { res =>
                res mustBe entryResult.map(_ => ())
                verify(brokerClient).find(settings.broker, NonEmptyList.one(state.currencyPair))
                verify(brokerClient).submit(settings.broker, exitOrder)
                verify(brokerClient).submit(settings.broker, openOrder)
                verifyNoMoreInteractions(brokerClient)
                verify(orderStatusRepo).save(placedExitOrder, closeStatus)
                entryResult match
                  case Right(brokerResult) => verify(orderStatusRepo).save(placedOpenOrder, brokerResult.status)
                  case Left(_)             => verifyNoMoreInteractions(orderStatusRepo)
                if closeStatus == OrderPlacementStatus.Success then verify(orderRepo).save(placedExitOrder)
                else verify(orderRepo, never).save(placedExitOrder)
                verify(orderRepo, never).save(placedOpenOrder)
                disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placedExitOrder, PendingSettlement.Direct))
              }
            }
          }
        }

        s"recover the filled $targetPosition entry after its reversal from $initialPosition cannot be recorded" in {
          val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val openRule        = Rule(openAction, Rule.Condition.TrendIs(Direction.Upward))
          val settings        = Settings.trade.copy(strategy = TradeStrategy(List(openRule), Nil))
          val tradeState      = state.copy(currentPosition = state.currentPosition.map(_.copy(position = initialPosition)))
          val exitOrder       = TradeOrder.Exit(state.currencyPair, Some(BigDecimal(Markets.priceRange.close)))
          val placedExitOrder =
            TradeOrderPlacement(Users.uid, exitOrder, settings.broker.account, now, List(exitExecution), trigger = ruleTrigger(flipAction))
          val openOrder   = settings.trading.toOrder(targetPosition, state.currencyPair, Markets.priceRange.close)
          val openedOrder = Trades.openedOrder.copy(position = targetPosition, volume = settings.trading.volume)
          // The entry as the flip placed it, and as the next evaluation records it when it finds the position open at the broker
          val placedOpenOrder = TradeOrderPlacement(
            Users.uid,
            openOrder,
            settings.broker.account,
            now,
            List(Trades.execution),
            Some(BrokerPosition.from(openedOrder)),
            ruleTrigger(flipAction)
          )
          val foundOpenOrder = placedOpenOrder.copy(trigger = None)
          val recordingError = new RuntimeException("Entry could not be saved")
          when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
          when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
            .thenReturn(IO.pure(Nil), IO.pure(List(openedOrder)))
          when(brokerClient.findEntryExecutions(any[BrokerParameters], any[CurrencyPair], any[TradeOrder.Position]))
            .thenReturnIO(List(Trades.execution))
          when(brokerClient.submit(settings.broker, exitOrder)).thenReturnIO(exitFill)
          when(brokerClient.submit(settings.broker, openOrder)).thenReturnIO(entryFill)
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
          when(orderRepo.save(placedExitOrder)).thenReturnUnit
          when(orderRepo.save(placedOpenOrder)).thenReturn(IO.raiseError(recordingError))
          when(orderRepo.save(foundOpenOrder)).thenReturnUnit

          val result = for
            svc         <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
            firstResult <- svc.processMarketStateUpdate(tradeState).attempt
            exitActions <- IO(disp.submittedActions.toList)
            _           <- svc.processMarketStateUpdate(tradeState.copy(currentPosition = None))
          yield (firstResult, exitActions)

          result.asserting { case (firstResult, exitActions) =>
            firstResult mustBe Left(recordingError)
            exitActions mustBe List(Action.ProcessTradeOrderPlacement(placedExitOrder, PendingSettlement.Direct))
            // Before the entry, after its fill, and again when the retry finds the position open
            verify(brokerClient, times(3)).find(settings.broker, NonEmptyList.one(state.currencyPair))
            verify(brokerClient).submit(settings.broker, exitOrder)
            verify(brokerClient).submit(settings.broker, openOrder)
            verify(brokerClient).findEntryExecutions(settings.broker, state.currencyPair, targetPosition)
            verifyNoMoreInteractions(brokerClient)
            verify(orderStatusRepo).save(placedExitOrder, OrderPlacementStatus.Success)
            verify(orderStatusRepo).save(placedOpenOrder, OrderPlacementStatus.Success)
            verify(orderStatusRepo).save(foundOpenOrder, OrderPlacementStatus.Success)
            verify(orderRepo).save(placedExitOrder)
            verify(orderRepo).save(placedOpenOrder)
            verify(orderRepo).save(foundOpenOrder)
            disp.submittedActions mustBe List(
              Action.ProcessTradeOrderPlacement(placedExitOrder, PendingSettlement.Direct),
              Action.ProcessTradeOrderPlacement(foundOpenOrder, PendingSettlement.Direct)
            )
          }
        }

        List[(String, IO[List[OrderExecution]], List[OrderExecution])](
          ("with its executions", IO.pure(List(Trades.execution)), List(Trades.execution)),
          ("without executions", IO.pure(Nil), Nil),
          ("when its executions cannot be retrieved", IO.raiseError(AppError.ClientFailure("oanda", "get-transaction returned 401")), Nil)
        ).foreach { case (description, lookup, executions) =>
          s"record an already open $targetPosition position $description instead of flipping from $initialPosition again" in {
            val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
            val openRule    = Rule(openAction, Rule.Condition.TrendIs(Direction.Upward))
            val settings    = Settings.trade.copy(strategy = TradeStrategy(List(openRule), Nil))
            val tradeState  = state.copy(currentPosition = state.currentPosition.map(_.copy(position = initialPosition)))
            val openedOrder = Trades.openedOrder.copy(
              currencyPair = state.currencyPair,
              position = targetPosition,
              openPrice = BigDecimal("2.5"),
              volume = settings.trading.volume * 2
            )
            val filledOrder     = TradeOrder.Enter(targetPosition, state.currencyPair, openedOrder.openPrice, openedOrder.volume)
            val placedOpenOrder =
              TradeOrderPlacement(
                Users.uid,
                filledOrder,
                settings.broker.account,
                now,
                executions,
                Some(BrokerPosition.from(openedOrder))
              )
            when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
            when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
            when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(openedOrder))
            when(brokerClient.findEntryExecutions(any[BrokerParameters], any[CurrencyPair], any[TradeOrder.Position])).thenReturn(lookup)
            when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
            when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

            val result = for
              svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
              _   <- svc.processMarketStateUpdate(tradeState)
            yield ()

            result.asserting { _ =>
              verify(brokerClient).find(settings.broker, NonEmptyList.one(state.currencyPair))
              verify(brokerClient).findEntryExecutions(settings.broker, state.currencyPair, targetPosition)
              verifyNoMoreInteractions(brokerClient)
              verify(orderStatusRepo).save(placedOpenOrder, OrderPlacementStatus.Success)
              verify(orderRepo).save(placedOpenOrder)
              disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placedOpenOrder, PendingSettlement.Direct))
            }
          }
        }
      }

      "do nothing when in long position and open-long rule is triggered" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val openLongRule = Rule(TradeAction.OpenLong, Rule.Condition.TrendIs(Direction.Upward))
        val settings     = Settings.trade.copy(strategy = TradeStrategy(List(openLongRule), Nil))
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)

        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.processMarketStateUpdate(state)
        yield ()

        result.asserting { res =>
          verify(runtime).loadTradeSettings(state.userId)
          verifyNoInteractions(orderRepo, brokerClient, dataClient)
          disp.submittedActions mustBe empty
          res mustBe ()
        }
      }

      unsuccessfulFirstCloses.foreach { case (description, closeResult) =>
        s"hold a rule exit only if the market is closed and the broker returns trade IDs: $description" in {
          val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val closeRule = Rule(TradeAction.ClosePosition, Rule.Condition.PositionIs(TradeOrder.Position.Buy))
          val settings  = Settings.trade.copy(strategy = TradeStrategy(Nil, List(closeRule)))
          val exitOrder = TradeOrder.Exit(state.currencyPair, Some(BigDecimal(Markets.priceRange.close)))
          when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
          when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
          when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturn(IO.fromEither(closeResult))
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

          val result = for
            svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
            res <- svc.processMarketStateUpdate(state).attempt
          yield res

          result.asserting { res =>
            res mustBe closeResult.map(_ =>
              Option.when(closeResult == Right(marketClosedExit))(
                Action.StorePendingOrder(Users.uid, state.currencyPair, signalled(TradeAction.ClosePosition))
              )
            )
            verify(brokerClient).submit(settings.broker, exitOrder)
            verifyNoMoreInteractions(brokerClient)
            closeResult match
              case Right(brokerResult) =>
                val placedExit =
                  TradeOrderPlacement(Users.uid, exitOrder, settings.broker.account, now, trigger = ruleTrigger(closeRule.action))
                verify(orderStatusRepo).save(placedExit, brokerResult.status)
              case Left(_) => verifyNoInteractions(orderStatusRepo)
            verifyNoInteractions(orderRepo)
            disp.submittedActions mustBe empty
          }
        }
      }

      List(TradeAction.ClosePosition, TradeAction.FlipToShort).foreach { action =>
        s"keep the original trades of a $action when the close response is lost" in {
          val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val condition                                                             = Rule.Condition.PositionIs(TradeOrder.Position.Buy)
          val strategy = if action == TradeAction.ClosePosition then TradeStrategy(Nil, List(Rule(action, condition)))
          else TradeStrategy(List(Rule(TradeAction.OpenShort, condition)), Nil)
          val exit    = TradeOrder.Exit(state.currencyPair, Some(BigDecimal(Markets.priceRange.close)))
          val unknown = AppError.CloseOutcomeUnknown(guardedTrades, "timeout")
          when(runtime.loadTradeSettings(Users.uid)).thenReturnIO(Settings.trade.copy(strategy = strategy))
          when(dataClient.latestPrice(state.currencyPair)).thenReturnIO(Markets.priceRange)
          when(brokerClient.find(Trades.broker, NonEmptyList.one(state.currencyPair))).thenReturnIO(List(Trades.openedOrder))
          when(brokerClient.submit(Trades.broker, exit)).thenReturn(IO.raiseError(unknown))

          (for
            svc    <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
            update <- svc.processMarketStateUpdate(state)
          yield update).asserting { update =>
            verify(brokerClient).submit(Trades.broker, exit)
            verifyNoInteractions(orderRepo, orderStatusRepo)
            val expected = Action.StorePendingOrder(Users.uid, state.currencyPair, signalled(action))
            update mustBe Option.when(action == TradeAction.ClosePosition)(expected)
            disp.submittedActions mustBe Option.when(action == TradeAction.FlipToShort)(expected).toList
          }
        }
      }

      "close without a reference price when a rule exit quote lookup fails" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val closeRule   = Rule(TradeAction.ClosePosition, Rule.Condition.PositionIs(TradeOrder.Position.Buy))
        val exitOrder   = TradeOrder.Exit(state.currencyPair, None)
        val placedOrder =
          TradeOrderPlacement(Users.uid, exitOrder, Trades.account, now, List(exitExecution), trigger = ruleTrigger(closeRule.action))
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(Settings.trade.copy(strategy = TradeStrategy(Nil, List(closeRule))))
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturn(IO.raiseError(new RuntimeException("Prices unavailable")))
        when(brokerClient.submit(Trades.broker, exitOrder)).thenReturnIO(exitFill)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

        (for
          svc    <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          update <- svc.processMarketStateUpdate(state)
        yield update).asserting { update =>
          verify(brokerClient).submit(Trades.broker, exitOrder)
          verify(orderStatusRepo).save(placedOrder, OrderPlacementStatus.Success)
          verify(orderRepo).save(placedOrder)
          update mustBe Some(Action.ProcessTradeOrderPlacement(placedOrder, PendingSettlement.Direct))
          disp.submittedActions mustBe empty
        }
      }

      "hold a market-closed rule exit without a reference price when the quote lookup fails" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val closeRule    = Rule(TradeAction.ClosePosition, Rule.Condition.PositionIs(TradeOrder.Position.Buy))
        val exitOrder    = TradeOrder.Exit(state.currencyPair, None)
        val unplacedExit = TradeOrderPlacement(Users.uid, exitOrder, Trades.account, now, trigger = ruleTrigger(closeRule.action))
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(Settings.trade.copy(strategy = TradeStrategy(Nil, List(closeRule))))
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturn(IO.raiseError(new RuntimeException("Prices unavailable")))
        when(brokerClient.submit(Trades.broker, exitOrder)).thenReturnIO(marketClosedExit)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

        (for
          svc    <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          update <- svc.processMarketStateUpdate(state)
        yield update).asserting { update =>
          verify(brokerClient).submit(Trades.broker, exitOrder)
          verify(orderStatusRepo).save(unplacedExit, OrderPlacementStatus.MarketClosed)
          verify(orderRepo, never).save(any[TradeOrderPlacement])
          disp.submittedActions mustBe empty
          update mustBe Some(
            Action.StorePendingOrder(
              Users.uid,
              state.currencyPair,
              PendingOrder.Close(now, Trades.account, ExitGuard(guardedTrades, None), trigger = ruleTrigger(closeRule.action))
            )
          )
        }
      }

      List[(String, IO[List[OpenedTradeOrder]], Boolean)](
        ("the target side is open", IO.pure(List(Trades.openedOrder)), true),
        ("the broker is flat", IO.pure(Nil), false),
        ("the other side is open", IO.pure(List(Trades.openedOrder.copy(position = TradeOrder.Position.Sell))), false),
        ("the position read fails", IO.raiseError(AppError.BrokerUnavailable("HTTP 503")), false)
      ).foreach { (description, position, recovered) =>
        s"check an uncertain fresh entry without submitting again when $description" in {
          val (runtime, orders, statuses, broker, data, disp) = mocks
          val rule                                            = Rule(TradeAction.OpenLong, Rule.Condition.TrendIs(Direction.Upward))
          val unknown                                         = AppError.OrderOutcomeUnknown("inconclusive order lookups")
          val placed = Trades.order.copy(time = now, executions = List(Trades.execution), brokerPosition = Some(filledPosition))
          val pairs  = NonEmptyList.one(state.currencyPair)
          when(runtime.loadTradeSettings(Users.uid)).thenReturnIO(Settings.trade.copy(strategy = TradeStrategy(List(rule), Nil)))
          when(data.latestPrice(state.currencyPair)).thenReturnIO(Markets.priceRange)
          when(broker.find(Trades.broker, pairs)).thenReturn(IO.pure(Nil), position)
          when(broker.submit(Trades.broker, placed.order)).thenReturn(IO.raiseError(unknown))
          when(broker.findEntryExecutions(Trades.broker, state.currencyPair, TradeOrder.Position.Buy)).thenReturnIO(placed.executions)
          when(statuses.save(placed, OrderPlacementStatus.Success)).thenReturnUnit
          when(orders.save(placed)).thenReturnUnit

          (for
            svc    <- makeService(orders, statuses, broker, data, disp, runtime)
            result <- svc.processMarketStateUpdate(state.copy(currentPosition = None)).attempt
          yield result).asserting { result =>
            verify(broker, times(2)).find(Trades.broker, pairs)
            verify(broker).submit(Trades.broker, placed.order)
            if recovered then
              verify(broker).findEntryExecutions(Trades.broker, state.currencyPair, TradeOrder.Position.Buy)
              verify(orders).save(placed)
              disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placed, PendingSettlement.Direct))
            else
              verifyNoInteractions(orders, statuses)
              disp.submittedActions mustBe empty
            verifyNoMoreInteractions(broker)
            result mustBe (if recovered then Right(None) else Left(unknown))
          }
        }
      }

      "hold a new entry when the broker reports the market closed" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val openLongRule = Rule(TradeAction.OpenLong, Rule.Condition.TrendIs(Direction.Upward))
        val settings     = Settings.trade.copy(strategy = TradeStrategy(List(openLongRule), Nil))
        val order        = settings.trading.toOrder(TradeOrder.Position.Buy, state.currencyPair, Markets.priceRange.close)
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(Nil)
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(OrderPlacementResult.MarketClosed())
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.processMarketStateUpdate(state.copy(currentPosition = None))
        yield ()

        result.asserting { _ =>
          verify(brokerClient).submit(settings.broker, order)
          val refused = TradeOrderPlacement(Users.uid, order, settings.broker.account, now, trigger = ruleTrigger(openLongRule.action))
          verify(orderStatusRepo).save(refused, OrderPlacementStatus.MarketClosed)
          verifyNoInteractions(orderRepo)
          // Held with the candle and the configuration that signalled it, which is all it may be sent again under
          disp.submittedActions mustBe List(Action.StorePendingOrder(Users.uid, state.currencyPair, signalled(TradeAction.OpenLong)))
        }
      }

      "drop a new entry that the broker cancels for any other reason" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val openLongRule = Rule(TradeAction.OpenLong, Rule.Condition.TrendIs(Direction.Upward))
        val settings     = Settings.trade.copy(strategy = TradeStrategy(List(openLongRule), Nil))
        val order        = settings.trading.toOrder(TradeOrder.Position.Buy, state.currencyPair, Markets.priceRange.close)
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(Nil)
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder]))
          .thenReturnIO(OrderPlacementResult.Cancelled("INSUFFICIENT_MARGIN"))
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.processMarketStateUpdate(state.copy(currentPosition = None))
        yield ()

        result.asserting { _ =>
          val cancelled = TradeOrderPlacement(Users.uid, order, settings.broker.account, now, trigger = ruleTrigger(openLongRule.action))
          verify(orderStatusRepo).save(cancelled, OrderPlacementStatus.Cancelled("INSUFFICIENT_MARGIN"))
          verifyNoInteractions(orderRepo)
          disp.submittedActions mustBe empty
        }
      }

      List(TradeAction.ClosePosition, TradeAction.FlipToLong, TradeAction.FlipToShort).foreach { pendingAction =>
        s"not evaluate rules while a $pendingAction is pending" in {
          val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val closeRule = Rule(TradeAction.ClosePosition, Rule.Condition.PositionIs(TradeOrder.Position.Buy))
          val openRule  = Rule(TradeAction.OpenLong, Rule.Condition.TrendIs(Direction.Upward))
          val held      = signalled(pendingAction).at(now.minusSeconds(60))
          when(runtime.loadTradeSettings(any[UserId]))
            .thenReturnIO(Settings.trade.copy(strategy = TradeStrategy(List(openRule), List(closeRule))))

          val result = for
            svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
            // In a position the close rule fires, and flat the open rule does
            _ <- svc.processMarketStateUpdate(state.copy(pendingOrder = Some(held)))
            _ <- svc.processMarketStateUpdate(state.copy(currentPosition = None, pendingOrder = Some(held)))
          yield ()

          result.asserting { _ =>
            verifyNoInteractions(orderRepo, orderStatusRepo, brokerClient, dataClient)
            disp.submittedActions mustBe empty
          }
        }
      }

      "keep evaluating rules while only an entry is held" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val openLongRule = Rule(TradeAction.OpenLong, Rule.Condition.TrendIs(Direction.Upward))
        val settings     = Settings.trade.copy(strategy = TradeStrategy(List(openLongRule), Nil))
        val order        = settings.trading.toOrder(TradeOrder.Position.Buy, state.currencyPair, Markets.priceRange.close)
        val placedOrder  = TradeOrderPlacement(
          Users.uid,
          order,
          Trades.account,
          now,
          List(Trades.execution),
          Some(filledPosition),
          ruleTrigger(TradeAction.OpenLong)
        )
        val held = signalled(TradeAction.OpenLong).at(now.minusSeconds(60))
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
          .thenReturn(IO.pure(Nil), IO.pure(List(Trades.openedOrder)))
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(entryFill)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.processMarketStateUpdate(state.copy(currentPosition = None, pendingOrder = Some(held)))
        yield ()

        result.asserting { _ =>
          verify(brokerClient).submit(settings.broker, order)
          disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placedOrder, PendingSettlement.Direct))
        }
      }
    }

    "evaluateExitRules" should {
      val previousUp = MarketProfile().updated(IndicatorId.Trend, Reading.Trend(Direction.Upward, now.minusSeconds(3600)))
      val currentDn  = MarketProfile().updated(IndicatorId.Trend, Reading.Trend(Direction.Downward, now))
      val baseConfig = StrategyConfiguration.from(Settings.global).toOption.get
      val baseState  = Markets.state.copy(
        currentPosition =
          Some(currexx.core.market.PositionState(TradeOrder.Position.Buy, now.minusSeconds(1800), Some(BigDecimal("1.15")))),
        profile = currentDn,
        previousProfile = Some(previousUp),
        lastTimeStateCandle = Some(now),
        configRevision = Some(baseConfig.revision),
        sources = baseConfig.sources
      )
      val closeOnDown = Rule(
        TradeAction.ClosePosition,
        Rule.Condition.AllOf(List(Rule.Condition.PositionIs(TradeOrder.Position.Buy), Rule.Condition.TrendChangedTo(Direction.Downward)))
      )
      val openShortOnDown = Rule(TradeAction.OpenShort, Rule.Condition.TrendChangedTo(Direction.Downward))

      "execute a matching close rule without evaluating open rules" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val settings = Settings.trade.copy(strategy = TradeStrategy(List(openShortOnDown), List(closeOnDown)))
        val config   = baseConfig.copy(trade = Some(settings))
        val exit     = TradeOrder.Exit(Markets.gbpeur, Some(BigDecimal(Markets.priceRange.close)))
        val trigger  = Some(OrderTrigger(TradeAction.ClosePosition, Some(now), Some(config.revision)))
        val placed   = TradeOrderPlacement(Users.uid, exit, Trades.account, now, List(exitExecution), trigger = trigger)
        when(runtime.load(Users.uid)).thenReturnIO(config)
        when(dataClient.latestPrice(Markets.gbpeur)).thenReturnIO(Markets.priceRange)
        when(brokerClient.submit(settings.broker, exit)).thenReturnIO(exitFill)
        when(orderStatusRepo.save(placed, OrderPlacementStatus.Success)).thenReturnUnit
        when(orderRepo.save(placed)).thenReturnUnit

        (for
          svc    <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          update <- svc.evaluateExitRules(baseState)
        yield update).asserting { update =>
          verify(brokerClient).submit(settings.broker, exit)
          verifyNoMoreInteractions(brokerClient)
          update mustBe Some(Action.ProcessTradeOrderPlacement(placed, PendingSettlement.Direct))
          disp.submittedActions mustBe empty
        }
      }

      "not execute open or flip rules when no close rule matches" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val settings = Settings.trade.copy(strategy = TradeStrategy(List(openShortOnDown), Nil))
        val config   = baseConfig.copy(trade = Some(settings))
        when(runtime.load(Users.uid)).thenReturnIO(config)

        (for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.evaluateExitRules(baseState)
        yield ()).asserting { _ =>
          verifyNoInteractions(brokerClient, orderRepo, orderStatusRepo, dataClient)
          disp.submittedActions mustBe empty
        }
      }

      "skip evaluation when flat, configuration changed, or a pending order blocks evaluation" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val settings = Settings.trade.copy(strategy = TradeStrategy(Nil, List(closeOnDown)))
        val config   = baseConfig.copy(trade = Some(settings))
        val blocking = PendingOrder.Open(now.minusSeconds(60), Trades.account, EntrySignal(TradeOrder.Position.Buy)).toReconcile
        when(runtime.load(Users.uid)).thenReturnIO(config)

        (for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          _   <- svc.evaluateExitRules(baseState.copy(currentPosition = None))
          _   <- svc.evaluateExitRules(baseState.copy(configRevision = Some(config.revision + 1)))
          _   <- svc.evaluateExitRules(baseState.copy(pendingOrder = Some(blocking)))
        yield ()).asserting { _ =>
          verifyNoInteractions(brokerClient, orderRepo, orderStatusRepo, dataClient)
          disp.submittedActions mustBe empty
        }
      }
    }

    "recoverPendingEntry" should {
      val entry: PendingOrder.Open = PendingOrder.Open(now.minusSeconds(60), Trades.account, EntrySignal(TradeOrder.Position.Buy))
      val flip: PendingOrder.Flip  = PendingOrder.Flip(
        now.minusSeconds(60),
        Trades.account,
        ExitGuard(guardedTrades, Some(BigDecimal(Markets.priceRange.close))),
        EntrySignal(TradeOrder.Position.Buy)
      )
      val state  = Markets.state.copy(currentPosition = None, pendingOrder = Some(entry))
      val pairs  = NonEmptyList.one(Markets.gbpeur)
      val saved  = Trades.order.copy(time = now, executions = List(Trades.execution))
      val placed = saved.copy(brokerPosition = Some(filledPosition))

      "replay an already recorded fill without recording or submitting it twice" in {
        val (runtime, orders, statuses, broker, data, disp) = mocks
        when(runtime.loadTradeSettings(Users.uid)).thenReturnIO(Settings.trade)
        when(broker.find(Trades.broker, pairs)).thenReturnIO(List(Trades.openedOrder))
        when(orders.findLatestBy(Users.uid, Markets.gbpeur)).thenReturnSome(saved)

        (for
          svc       <- makeService(orders, statuses, broker, data, disp, runtime)
          recovered <- svc.recoverPendingEntry(state, entry)
        yield recovered).asserting { recovered =>
          recovered mustBe Some(placed)
          verify(broker).find(Trades.broker, pairs)
          verify(orders).findLatestBy(Users.uid, Markets.gbpeur)
          verifyNoMoreInteractions(broker, orders)
          verifyNoInteractions(statuses, data)
          disp.submittedActions mustBe empty
        }
      }

      "reconstruct the missing entry of a filled flip from the broker" in {
        val (runtime, orders, statuses, broker, data, disp) = mocks
        when(runtime.loadTradeSettings(Users.uid)).thenReturnIO(Settings.trade)
        when(broker.find(Trades.broker, pairs)).thenReturnIO(List(Trades.openedOrder))
        when(orders.findLatestBy(Users.uid, Markets.gbpeur)).thenReturnSome(saved.copy(time = entry.requestedAt.minusSeconds(1)))
        when(broker.findEntryExecutions(Trades.broker, Markets.gbpeur, TradeOrder.Position.Buy)).thenReturnIO(saved.executions)
        when(statuses.save(placed, OrderPlacementStatus.Success)).thenReturnUnit
        when(orders.save(placed)).thenReturnUnit

        (for
          svc       <- makeService(orders, statuses, broker, data, disp, runtime)
          recovered <- svc.recoverPendingEntry(state.copy(pendingOrder = Some(flip)), flip)
        yield recovered).asserting { recovered =>
          recovered mustBe Some(placed)
          verify(broker).find(Trades.broker, pairs)
          verify(broker).findEntryExecutions(Trades.broker, Markets.gbpeur, TradeOrder.Position.Buy)
          verifyNoMoreInteractions(broker)
          verify(statuses).save(placed, OrderPlacementStatus.Success)
          verify(orders).save(placed)
          disp.submittedActions mustBe empty
        }
      }

      "fail with NotSetup when trade settings are missing so an unchecked pending entry is not expired" in {
        val (runtime, orders, statuses, broker, data, disp) = mocks
        when(runtime.loadTradeSettings(Users.uid)).thenReturn(IO.raiseError(AppError.NotSetup("Trade")))

        (for
          svc        <- makeService(orders, statuses, broker, data, disp, runtime)
          flipRes    <- svc.recoverPendingEntry(state.copy(pendingOrder = Some(flip)), flip).attempt
          plainEntry <- svc.recoverPendingEntry(state, entry).attempt
        yield (flipRes, plainEntry)).asserting { (flipRes, plainEntry) =>
          flipRes mustBe Left(AppError.NotSetup("Trade"))
          plainEntry mustBe Left(AppError.NotSetup("Trade"))
          verifyNoInteractions(broker, orders, statuses, data)
          succeed
        }
      }

      "skip rule evaluation and not resubmit while a reconcile-only order awaits broker confirmation" in {
        val (runtime, orders, statuses, broker, data, disp) = mocks
        val config                                          = StrategyConfiguration.from(Settings.global).toOption.get
        val reconcileState                                  = Markets.state.copy(
          currentPosition = None,
          configRevision = Some(config.revision),
          sources = config.sources,
          pendingOrder = Some(entry.toReconcile)
        )
        when(runtime.load(Users.uid)).thenReturnIO(config)

        (for
          svc   <- makeService(orders, statuses, broker, data, disp, runtime)
          _     <- svc.processMarketStateUpdate(reconcileState)
          retry <- svc.retryPendingOrder(reconcileState, entry.requestedAt)
        yield retry).asserting { retry =>
          retry mustBe RetryResult.Done
          verifyNoInteractions(broker, orders, statuses, data)
          disp.submittedActions mustBe empty
        }
      }

      "replay an already recorded exit for a pending flip when the broker is flat" in {
        val (runtime, orders, statuses, broker, data, disp) = mocks
        val savedExit                                       = TradeOrderPlacement(
          Users.uid,
          TradeOrder.Exit(Markets.gbpeur, Some(BigDecimal(Markets.priceRange.close))),
          Trades.account,
          now,
          List(exitExecution)
        )
        when(runtime.loadTradeSettings(Users.uid)).thenReturnIO(Settings.trade)
        when(broker.find(Trades.broker, pairs)).thenReturnIO(Nil)
        when(orders.findLatestBy(Users.uid, Markets.gbpeur)).thenReturnSome(savedExit)

        (for
          svc       <- makeService(orders, statuses, broker, data, disp, runtime)
          recovered <- svc.recoverPendingEntry(state.copy(pendingOrder = Some(flip)), flip)
        yield recovered).asserting { recovered =>
          recovered mustBe Some(savedExit)
          verify(broker).find(Trades.broker, pairs)
          verify(orders).findLatestBy(Users.uid, Markets.gbpeur)
          verifyNoMoreInteractions(broker, orders)
          verifyNoInteractions(statuses, data)
          disp.submittedActions mustBe empty
        }
      }

      "return none for a pending flip when the broker is flat and no matching exit is on record" in {
        val (runtime, orders, statuses, broker, data, disp) = mocks
        when(runtime.loadTradeSettings(Users.uid)).thenReturnIO(Settings.trade)
        when(broker.find(Trades.broker, pairs)).thenReturnIO(Nil)
        when(orders.findLatestBy(Users.uid, Markets.gbpeur)).thenReturnSome(saved.copy(time = flip.requestedAt.minusSeconds(1)))

        (for
          svc       <- makeService(orders, statuses, broker, data, disp, runtime)
          recovered <- svc.recoverPendingEntry(state.copy(pendingOrder = Some(flip)), flip)
        yield recovered).asserting { recovered =>
          recovered mustBe None
          verify(broker).find(Trades.broker, pairs)
          verify(orders).findLatestBy(Users.uid, Markets.gbpeur)
          verifyNoMoreInteractions(broker, orders)
          verifyNoInteractions(statuses, data)
          disp.submittedActions mustBe empty
        }
      }

      List("flat" -> Nil, "short" -> List(Trades.openedOrder.copy(position = TradeOrder.Position.Sell))).foreach { (side, positions) =>
        s"never submit a missing long entry when the broker is $side" in {
          val (runtime, orders, statuses, broker, data, disp) = mocks
          when(runtime.loadTradeSettings(Users.uid)).thenReturnIO(Settings.trade)
          when(broker.find(Trades.broker, pairs)).thenReturnIO(positions)

          (for
            svc       <- makeService(orders, statuses, broker, data, disp, runtime)
            recovered <- svc.recoverPendingEntry(state, entry)
          yield recovered).asserting { recovered =>
            recovered mustBe None
            verify(broker).find(Trades.broker, pairs)
            verifyNoMoreInteractions(broker)
            verifyNoInteractions(orders, statuses, data)
            disp.submittedActions mustBe empty
          }
        }
      }

      "ignore an order from a different account without checking its replacement" in {
        val (runtime, orders, statuses, broker, data, disp) = mocks
        val other                                           = entry.copy(account = Trades.account.copy(id = "old"))
        when(runtime.loadTradeSettings(Users.uid)).thenReturnIO(Settings.trade)

        (for
          svc       <- makeService(orders, statuses, broker, data, disp, runtime)
          recovered <- svc.recoverPendingEntry(state.copy(pendingOrder = Some(other)), other)
        yield recovered).asserting { recovered =>
          recovered mustBe None
          verifyNoInteractions(broker, orders, statuses, data)
          disp.submittedActions mustBe empty
        }
      }
    }

    "retryPendingOrder" should {
      val requestedAt = now.minusSeconds(90)
      val settings    = Settings.trade
      val state       = Markets.state.copy(
        configRevision = Some(0L),
        sources = Processing.sources,
        lastTimeStateCandle = Some(Markets.ts),
        currentPosition = Markets.state.currentPosition.map(_.copy(openPrice = Some(BigDecimal(1.2))))
      )
      val exitOrder   = TradeOrder.Exit(state.currencyPair, Some(BigDecimal(Markets.priceRange.close)))
      val exitGuard   = ExitGuard(guardedTrades, exitOrder.price)
      val newerCandle = Some(Markets.ts.plusSeconds(3600))

      def pendingOpen(side: TradeOrder.Position): PendingOrder.Open =
        PendingOrder.Open(requestedAt, Trades.account, EntrySignal(side, state.lastTimeStateCandle, state.configRevision))

      // What an order sent again is recorded as having been made by: the rule that asked for the order in the first place
      def retried(action: TradeAction): Option[OrderTrigger] =
        Some(OrderTrigger(action, state.lastTimeStateCandle, state.configRevision))

      // The order as the rules of `state` signalled it. Its exit is held for the trades of the position that was open then.
      def pending(action: TradeAction): PendingOrder = action match
        case TradeAction.ClosePosition => PendingOrder.Close(requestedAt, Trades.account, exitGuard, retried(action))
        case TradeAction.OpenLong      => pendingOpen(TradeOrder.Position.Buy)
        case TradeAction.OpenShort     => pendingOpen(TradeOrder.Position.Sell)
        case TradeAction.FlipToLong    =>
          PendingOrder.Flip(
            requestedAt,
            Trades.account,
            exitGuard,
            EntrySignal(TradeOrder.Position.Buy, state.lastTimeStateCandle, state.configRevision)
          )
        case TradeAction.FlipToShort =>
          PendingOrder.Flip(
            requestedAt,
            Trades.account,
            exitGuard,
            EntrySignal(TradeOrder.Position.Sell, state.lastTimeStateCandle, state.configRevision)
          )

      def holding(action: TradeAction): MarketState = state.copy(pendingOrder = Some(pending(action)))

      val pendingLong = holding(TradeAction.OpenLong).copy(currentPosition = None)

      // A placement made by a retry names the pending order that it was made for
      def settling(placement: TradeOrderPlacement): Action =
        Action.ProcessTradeOrderPlacement(placement, PendingSettlement.Settled(requestedAt))

      "send a guarded close using the original reference price without calling the price feed" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val exit = TradeOrder.Exit(state.currencyPair, Some(BigDecimal("1.23")))
        // No rule made this close (it was a manual or a profit-limit one), so the order sent again has no trigger either
        val held   = PendingOrder.Close(requestedAt, Trades.account, ExitGuard(guardedTrades, exit.price))
        val placed = TradeOrderPlacement(Users.uid, exit, settings.broker.account, now, exitFill.executions)
        when(runtime.loadTradeSettings(Users.uid)).thenReturnIO(settings)
        when(brokerClient.closeIfUnchanged(settings.broker, exit, guardedTrades)).thenReturnIO(exitFill)
        when(orderStatusRepo.save(placed, OrderPlacementStatus.Success)).thenReturnUnit
        when(orderRepo.save(placed)).thenReturnUnit

        (for
          svc    <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          result <- svc.retryPendingOrder(state.copy(pendingOrder = Some(held)), requestedAt)
        yield result).asserting { result =>
          result mustBe RetryResult.Done
          verify(brokerClient).closeIfUnchanged(settings.broker, exit, guardedTrades)
          verifyNoMoreInteractions(brokerClient)
          verifyNoInteractions(dataClient)
          disp.submittedActions mustBe List(settling(placed))
        }
      }

      "send a guarded close without a reference price when none was stored, without calling the price feed" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val exit                                                                  = TradeOrder.Exit(state.currencyPair, None)
        val held   = PendingOrder.Close(requestedAt, Trades.account, ExitGuard(guardedTrades, None))
        val placed = TradeOrderPlacement(Users.uid, exit, settings.broker.account, now, exitFill.executions)
        when(runtime.loadTradeSettings(Users.uid)).thenReturnIO(settings)
        when(brokerClient.closeIfUnchanged(settings.broker, exit, guardedTrades)).thenReturnIO(exitFill)
        when(orderStatusRepo.save(placed, OrderPlacementStatus.Success)).thenReturnUnit
        when(orderRepo.save(placed)).thenReturnUnit

        (for
          svc    <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          result <- svc.retryPendingOrder(state.copy(pendingOrder = Some(held)), requestedAt)
        yield result).asserting { result =>
          result mustBe RetryResult.Done
          verify(brokerClient).closeIfUnchanged(settings.broker, exit, guardedTrades)
          verifyNoMoreInteractions(brokerClient)
          verifyNoInteractions(dataClient)
          disp.submittedActions mustBe List(settling(placed))
        }
      }

      "send only a guarded close for a flip if the price feed is unavailable after the close" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val exit = TradeOrder.Exit(state.currencyPair, Some(BigDecimal("1.23")))
        val held = PendingOrder.Flip(
          requestedAt,
          Trades.account,
          ExitGuard(guardedTrades, exit.price),
          EntrySignal(TradeOrder.Position.Sell, state.lastTimeStateCandle, state.configRevision)
        )
        val placed =
          TradeOrderPlacement(
            Users.uid,
            exit,
            settings.broker.account,
            now,
            exitFill.executions,
            trigger = retried(TradeAction.FlipToShort)
          )
        when(runtime.loadTradeSettings(Users.uid)).thenReturnIO(settings)
        when(brokerClient.find(settings.broker, NonEmptyList.one(state.currencyPair))).thenReturnIO(List(Trades.openedOrder))
        when(dataClient.latestPrice(state.currencyPair)).thenReturn(IO.raiseError(AppError.AccessDenied("feed unavailable")))
        when(brokerClient.closeIfUnchanged(settings.broker, exit, guardedTrades)).thenReturnIO(exitFill)
        when(orderStatusRepo.save(placed, OrderPlacementStatus.Success)).thenReturnUnit
        when(orderRepo.save(placed)).thenReturnUnit

        (for
          svc    <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          result <- svc.retryPendingOrder(state.copy(pendingOrder = Some(held)), requestedAt)
        yield result).asserting { result =>
          result mustBe RetryResult.Done
          verify(brokerClient).find(settings.broker, NonEmptyList.one(state.currencyPair))
          verify(brokerClient).closeIfUnchanged(settings.broker, exit, guardedTrades)
          verifyNoMoreInteractions(brokerClient)
          disp.submittedActions mustBe List(settling(placed))
        }
      }

      List[(String, MarketState)](
        "no pending order"                            -> state,
        "an order that was requested at another time" ->
          state.copy(pendingOrder = Some(pending(TradeAction.ClosePosition).at(requestedAt.plusSeconds(1))))
      ).foreach { case (description, current) =>
        s"stop when the state holds $description" in {
          val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks

          val result = for
            svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
            res <- svc.retryPendingOrder(current, requestedAt)
          yield res

          result.asserting { res =>
            res mustBe RetryResult.Done
            verifyNoInteractions(runtime, orderRepo, orderStatusRepo, brokerClient, dataClient)
            disp.submittedActions mustBe empty
          }
        }
      }

      List(exitFill, OrderPlacementResult.NoPosition).foreach { closeResult =>
        s"publish the exit for its pending order and stop once the broker returns ${closeResult.status}" in {
          val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val placedExit                                                            =
            TradeOrderPlacement(
              Users.uid,
              exitOrder,
              settings.broker.account,
              now,
              closeResult.executions,
              trigger = retried(TradeAction.ClosePosition)
            )
          when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
          when(brokerClient.closeIfUnchanged(settings.broker, exitOrder, guardedTrades)).thenReturnIO(closeResult)
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
          when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

          val result = for
            svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
            res <- svc.retryPendingOrder(holding(TradeAction.ClosePosition), requestedAt)
          yield res

          result.asserting { res =>
            res mustBe RetryResult.Done
            verify(brokerClient).closeIfUnchanged(settings.broker, exitOrder, guardedTrades)
            verifyNoMoreInteractions(brokerClient)
            verifyNoInteractions(dataClient)
            verify(orderStatusRepo).save(placedExit, closeResult.status)
            if closeResult == exitFill then verify(orderRepo).save(placedExit) else verifyNoInteractions(orderRepo)
            // The write that applies the placement to the market state also removes the pending order that it names
            disp.submittedActions mustBe List(settling(placedExit))
          }
        }
      }

      val unsuccessfulRetries =
        unsuccessfulCloses :+ ("blocked" -> Left(AppError.OrderPlacementBlocked(state.currencyPair, "position changed")))
      unsuccessfulRetries.foreach { case (description, closeResult) =>
        s"handle a $description guarded close without scheduling another attempt" in {
          val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
          when(brokerClient.closeIfUnchanged(settings.broker, exitOrder, guardedTrades)).thenReturn(IO.fromEither(closeResult))
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

          val result = for
            svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
            res <- svc.retryPendingOrder(holding(TradeAction.ClosePosition), requestedAt).attempt
          yield res

          result.asserting { res =>
            verify(brokerClient).closeIfUnchanged(settings.broker, exitOrder, guardedTrades)
            verifyNoMoreInteractions(brokerClient)
            verifyNoInteractions(orderRepo, dataClient)
            closeResult match
              case Left(error) =>
                res mustBe Left(error)
                verifyNoInteractions(orderStatusRepo)
                disp.submittedActions mustBe empty
              case Right(OrderPlacementResult.MarketClosed(_)) =>
                res mustBe Right(RetryResult.MarketClosed)
                verifyNoInteractions(orderStatusRepo)
                disp.submittedActions mustBe empty
              case Right(refused) =>
                res mustBe Right(RetryResult.Discard)
                val placedExit =
                  TradeOrderPlacement(Users.uid, exitOrder, settings.broker.account, now, trigger = retried(TradeAction.ClosePosition))
                verify(orderStatusRepo).save(placedExit, refused.status)
                disp.submittedActions mustBe empty
          }
        }
      }

      "propagate a trade settings lookup failure without dispatching any actions" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val error                                                                 = new RuntimeException("Settings unavailable")
        when(runtime.loadTradeSettings(any[UserId])).thenReturn(IO.raiseError(error))

        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          res <- svc.retryPendingOrder(holding(TradeAction.ClosePosition), requestedAt).attempt
        yield res

        result.asserting { res =>
          res mustBe Left(error)
          verifyNoInteractions(brokerClient, dataClient, orderRepo, orderStatusRepo)
          disp.submittedActions mustBe empty
        }
      }

      "record the close that is left of a flip as the flip that the rules asked for" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        // The entry was removed when the flip was stored, so the state holds a close
        val reduced    = pending(TradeAction.FlipToShort).withoutEntry
        val placedExit =
          TradeOrderPlacement(
            Users.uid,
            exitOrder,
            settings.broker.account,
            now,
            List(exitExecution),
            trigger = retried(TradeAction.FlipToShort)
          )
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
        when(brokerClient.closeIfUnchanged(settings.broker, exitOrder, guardedTrades)).thenReturnIO(exitFill)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          res <- svc.retryPendingOrder(state.copy(pendingOrder = reduced), requestedAt)
        yield res

        result.asserting { res =>
          res mustBe RetryResult.Done
          reduced.map(_.action) mustBe Some(TradeAction.ClosePosition)
          verify(brokerClient).closeIfUnchanged(settings.broker, exitOrder, guardedTrades)
          verifyNoMoreInteractions(brokerClient)
          verifyNoInteractions(dataClient)
          verify(orderStatusRepo).save(placedExit, OrderPlacementStatus.Success)
          disp.submittedActions mustBe List(settling(placedExit))
        }
      }

      List(TradeAction.ClosePosition, TradeAction.FlipToShort).foreach { action =>
        s"send only the guarded exit of a pending $action under a strategy that no longer loads" in {
          val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          // A flip that is reduced to its close is still recorded as the flip
          val placedExit =
            TradeOrderPlacement(Users.uid, exitOrder, settings.broker.account, now, List(exitExecution), trigger = retried(action))
          when(runtime.load(any[UserId])).thenReturn(IO.raiseError(AppError.FailedValidation("Invalid strategy")))
          when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
          when(brokerClient.closeIfUnchanged(settings.broker, exitOrder, guardedTrades)).thenReturnIO(exitFill)
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
          when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

          val result = for
            svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
            res <- svc.retryPendingOrder(holding(action), requestedAt)
          yield res

          result.asserting { res =>
            res mustBe RetryResult.Done
            verify(brokerClient).closeIfUnchanged(settings.broker, exitOrder, guardedTrades)
            verifyNoMoreInteractions(brokerClient)
            verifyNoInteractions(dataClient)
            disp.submittedActions mustBe List(settling(placedExit))
          }
        }
      }

      List[(String, BrokerParameters)](
        "another account"                 -> BrokerParameters.Oanda("key", true, "another-account"),
        "the live account of the same id" -> BrokerParameters.Oanda("key", false, "account")
      ).foreach { case (description, configured) =>
        List(TradeAction.ClosePosition, TradeAction.FlipToShort, TradeAction.OpenLong).foreach { action =>
          s"discard a pending $action instead of sending it to $description" in {
            val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
            val current = if action == TradeAction.OpenLong then pendingLong else holding(action)
            when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings.copy(broker = configured))

            val result = for
              svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
              res <- svc.retryPendingOrder(current, requestedAt)
            yield res

            result.asserting { res =>
              res mustBe RetryResult.Discard
              verifyNoInteractions(brokerClient, dataClient, orderRepo, orderStatusRepo)
              disp.submittedActions mustBe empty
            }
          }
        }
      }

      "send a pending exit with the credentials that its account has now" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val rotated                                                               = BrokerParameters.Oanda("rotated-key", true, "account")
        val placedExit                                                            =
          TradeOrderPlacement(Users.uid, exitOrder, rotated.account, now, List(exitExecution), trigger = retried(TradeAction.ClosePosition))
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings.copy(broker = rotated))
        when(brokerClient.closeIfUnchanged(rotated, exitOrder, guardedTrades)).thenReturnIO(exitFill)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          res <- svc.retryPendingOrder(holding(TradeAction.ClosePosition), requestedAt)
        yield res

        result.asserting { res =>
          res mustBe RetryResult.Done
          verify(brokerClient).closeIfUnchanged(rotated, exitOrder, guardedTrades)
          verifyNoMoreInteractions(brokerClient)
          verifyNoInteractions(dataClient)
          disp.submittedActions mustBe List(settling(placedExit))
        }
      }

      "propagate a position lookup failure before retrying a flip" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val error                                                                 = new RuntimeException("Positions unavailable")
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
        when(brokerClient.find(settings.broker, NonEmptyList.one(state.currencyPair))).thenReturn(IO.raiseError(error))

        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          res <- svc.retryPendingOrder(holding(TradeAction.FlipToShort), requestedAt).attempt
        yield res

        result.asserting { res =>
          res mustBe Left(error)
          verify(brokerClient).find(settings.broker, NonEmptyList.one(state.currencyPair))
          verifyNoMoreInteractions(brokerClient)
          verifyNoInteractions(orderRepo, orderStatusRepo, dataClient)
          disp.submittedActions mustBe empty
        }
      }

      List(
        (TradeAction.FlipToShort, TradeOrder.Position.Sell, TradeOrder.Position.Buy),
        (TradeAction.FlipToLong, TradeOrder.Position.Buy, TradeOrder.Position.Sell)
      ).foreach { case (flipAction, targetPosition, initialPosition) =>
        val openOrder    = settings.trading.toOrder(targetPosition, state.currencyPair, Markets.priceRange.close)
        val openedOrder  = Trades.openedOrder.copy(position = targetPosition, tradeIds = List("47"))
        val heldPosition = Trades.openedOrder.copy(position = initialPosition)
        // The state still has the position that the flip is to close
        val flipping = holding(flipAction).copy(currentPosition = state.currentPosition.map(_.copy(position = initialPosition)))

        s"return MarketClosed without calling the price feed when the guarded exit of $flipAction is refused again" in {
          val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
          // The position lookup checks the side only; the guarded exit checks the original IDs.
          when(brokerClient.find(settings.broker, NonEmptyList.one(state.currencyPair)))
            .thenReturnIO(List(heldPosition.copy(tradeIds = Nil)))
          when(brokerClient.closeIfUnchanged(settings.broker, exitOrder, guardedTrades)).thenReturnIO(marketClosedExit)

          val result = for
            svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
            res <- svc.retryPendingOrder(flipping, requestedAt)
          yield res

          result.asserting { res =>
            res mustBe RetryResult.MarketClosed
            verify(brokerClient).find(settings.broker, NonEmptyList.one(state.currencyPair))
            verify(brokerClient).closeIfUnchanged(settings.broker, exitOrder, guardedTrades)
            verifyNoMoreInteractions(brokerClient)
            verifyNoInteractions(orderRepo, orderStatusRepo, dataClient)
            disp.submittedActions mustBe empty
          }
        }

        List[(OrderPlacementResult, List[OpenedTradeOrder])](
          exitFill                        -> List(heldPosition),
          OrderPlacementResult.NoPosition -> Nil
        ).foreach { case (closeResult, position) =>
          s"open the $targetPosition side of a held $flipAction once its close returns ${closeResult.status}" in {
            val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
            val placedExit                                                            =
              TradeOrderPlacement(Users.uid, exitOrder, settings.broker.account, now, closeResult.executions, trigger = retried(flipAction))
            val placedOpen =
              TradeOrderPlacement(
                Users.uid,
                openOrder,
                settings.broker.account,
                now,
                List(Trades.execution),
                Some(BrokerPosition.from(openedOrder)),
                retried(flipAction)
              )
            when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
            when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
            when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
              .thenReturn(IO.pure(position), IO.pure(List(openedOrder)))
            when(brokerClient.closeIfUnchanged(settings.broker, exitOrder, guardedTrades)).thenReturnIO(closeResult)
            when(brokerClient.submit(settings.broker, openOrder)).thenReturnIO(entryFill)
            when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
            when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

            val result = for
              svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
              res <- svc.retryPendingOrder(flipping, requestedAt)
            yield res

            result.asserting { res =>
              res mustBe RetryResult.Done
              verify(brokerClient, times(2)).find(settings.broker, NonEmptyList.one(state.currencyPair))
              verify(brokerClient).closeIfUnchanged(settings.broker, exitOrder, guardedTrades)
              verify(brokerClient).submit(settings.broker, openOrder)
              verifyNoMoreInteractions(brokerClient)
              if closeResult == exitFill then verify(orderStatusRepo).save(placedExit, OrderPlacementStatus.Success)
              else verify(orderStatusRepo, never).save(placedExit, OrderPlacementStatus.NoPosition)
              verify(orderStatusRepo).save(placedOpen, OrderPlacementStatus.Success)
              verify(orderRepo).save(placedOpen)
              disp.submittedActions mustBe List(settling(placedOpen))
            }
          }

          val placedExit =
            TradeOrderPlacement(Users.uid, exitOrder, settings.broker.account, now, closeResult.executions, trigger = retried(flipAction))
          val rateLimited = AppError.BrokerUnavailable("HTTP 429")
          val rejected    = AppError.ClientFailure("oanda", "400")
          // An entry that the broker cannot take yet publishes nothing: the flip stays stored and its next retry enters again
          List[(String, IO[OrderPlacementResult], Either[Throwable, RetryResult], List[Action])](
            ("keep the flip on a market closure", IO.pure(OrderPlacementResult.MarketClosed()), Right(RetryResult.MarketClosed), Nil),
            ("keep the flip on a rate limit", IO.raiseError(rateLimited), Left(rateLimited), Nil),
            ("settle only the exit on a permanent rejection", IO.raiseError(rejected), Right(RetryResult.Done), List(settling(placedExit)))
          ).foreach { (description, refusal, expected, published) =>
            s"$description after the ${closeResult.status} exit of a pending $flipAction" in {
              val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
              when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
              when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
              when(brokerClient.find(settings.broker, NonEmptyList.one(state.currencyPair))).thenReturnIO(position)
              when(brokerClient.closeIfUnchanged(settings.broker, exitOrder, guardedTrades)).thenReturnIO(closeResult)
              when(brokerClient.submit(settings.broker, openOrder)).thenReturn(refusal)
              if closeResult == exitFill then
                when(orderStatusRepo.save(placedExit, OrderPlacementStatus.Success)).thenReturnUnit
                val _ = when(orderRepo.save(placedExit)).thenReturnUnit

              val result = for
                svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
                res <- svc.retryPendingOrder(flipping, requestedAt).attempt
              yield res

              result.asserting { res =>
                res mustBe expected
                verify(brokerClient).find(settings.broker, NonEmptyList.one(state.currencyPair))
                verify(brokerClient).closeIfUnchanged(settings.broker, exitOrder, guardedTrades)
                verify(brokerClient).submit(settings.broker, openOrder)
                verifyNoMoreInteractions(brokerClient)
                if closeResult == exitFill then
                  verify(orderStatusRepo).save(placedExit, OrderPlacementStatus.Success)
                  val _ = verify(orderRepo).save(placedExit)
                verifyNoMoreInteractions(orderRepo, orderStatusRepo)
                disp.submittedActions mustBe published
              }
            }
          }
        }

        List[(String, MarketState)](
          "after the configuration has changed" -> flipping.copy(configRevision = Some(1L)),
          "once the state has a newer candle"   -> flipping.copy(lastTimeStateCandle = newerCandle)
        ).foreach { case (description, current) =>
          s"send only the close of a held $flipAction $description" in {
            val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
            val placedExit                                                            =
              TradeOrderPlacement(Users.uid, exitOrder, settings.broker.account, now, List(exitExecution), trigger = retried(flipAction))
            when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
            when(brokerClient.closeIfUnchanged(settings.broker, exitOrder, guardedTrades)).thenReturnIO(exitFill)
            when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
            when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

            val result = for
              svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
              res <- svc.retryPendingOrder(current, requestedAt)
            yield res

            result.asserting { res =>
              res mustBe RetryResult.Done
              verify(brokerClient).closeIfUnchanged(settings.broker, exitOrder, guardedTrades)
              verifyNoMoreInteractions(brokerClient)
              verifyNoInteractions(dataClient)
              disp.submittedActions mustBe List(settling(placedExit))
            }
          }
        }

        s"propagate a configuration lookup failure without sending either leg of a held $flipAction" in {
          val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val error                                                                 = new RuntimeException("Configuration unavailable")
          when(runtime.load(any[UserId])).thenReturn(IO.raiseError(error))
          when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)

          val result = for
            svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
            res <- svc.retryPendingOrder(flipping, requestedAt).attempt
          yield res

          result.asserting { res =>
            res mustBe Left(error)
            // Reducing the flip to its close would lose an entry that may still be valid
            verifyNoInteractions(brokerClient, dataClient, orderRepo, orderStatusRepo)
            disp.submittedActions mustBe empty
          }
        }

        s"record the $targetPosition side of a held $flipAction that is open at the broker but not in the state" in {
          val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val filledOrder = TradeOrder.Enter(targetPosition, state.currencyPair, openedOrder.openPrice, openedOrder.volume)
          val recovered   =
            TradeOrderPlacement(
              Users.uid,
              filledOrder,
              settings.broker.account,
              now,
              List(Trades.execution),
              Some(BrokerPosition.from(openedOrder))
            )
          when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(openedOrder))
          when(brokerClient.findEntryExecutions(any[BrokerParameters], any[CurrencyPair], any[TradeOrder.Position]))
            .thenReturnIO(List(Trades.execution))
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
          when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

          val result = for
            svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
            res <- svc.retryPendingOrder(flipping, requestedAt)
          yield res

          result.asserting { res =>
            res mustBe RetryResult.Done
            verify(brokerClient).find(settings.broker, NonEmptyList.one(state.currencyPair))
            verify(brokerClient).findEntryExecutions(settings.broker, state.currencyPair, targetPosition)
            verifyNoMoreInteractions(brokerClient)
            verifyNoInteractions(dataClient)
            verify(orderStatusRepo).save(recovered, OrderPlacementStatus.Success)
            verify(orderRepo).save(recovered)
            disp.submittedActions mustBe List(settling(recovered))
          }
        }

        s"discard a held $flipAction whose $targetPosition side the state already holds" in {
          val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val flipped = flipping.copy(currentPosition = state.currentPosition.map(_.copy(position = targetPosition)))
          when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(openedOrder))

          val result = for
            svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
            res <- svc.retryPendingOrder(flipped, requestedAt)
          yield res

          result.asserting { res =>
            res mustBe RetryResult.Discard
            verify(brokerClient).find(settings.broker, NonEmptyList.one(state.currencyPair))
            verifyNoMoreInteractions(brokerClient)
            // Recording the position again would add a second order for the same entry
            verifyNoInteractions(orderRepo, orderStatusRepo, dataClient)
            disp.submittedActions mustBe empty
          }
        }

        s"propagate the failure to save a filled $flipAction entry without settling the pending flip" in {
          val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val error                                                                 = new RuntimeException("Entry could not be saved")
          val placedExit                                                            =
            TradeOrderPlacement(Users.uid, exitOrder, settings.broker.account, now, List(exitExecution), trigger = retried(flipAction))
          val placedOpen = TradeOrderPlacement(
            Users.uid,
            openOrder,
            settings.broker.account,
            now,
            List(Trades.execution),
            Some(BrokerPosition.from(openedOrder)),
            retried(flipAction)
          )
          when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
          when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
            .thenReturn(IO.pure(List(heldPosition)), IO.pure(List(openedOrder)))
          when(brokerClient.closeIfUnchanged(settings.broker, exitOrder, guardedTrades)).thenReturnIO(exitFill)
          when(brokerClient.submit(settings.broker, openOrder)).thenReturnIO(entryFill)
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
          when(orderRepo.save(placedExit)).thenReturnUnit
          when(orderRepo.save(placedOpen)).thenReturn(IO.raiseError(error))

          val result = for
            svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
            res <- svc.retryPendingOrder(flipping, requestedAt).attempt
          yield res

          result.asserting { res =>
            res mustBe Left(error)
            verify(brokerClient).closeIfUnchanged(settings.broker, exitOrder, guardedTrades)
            verify(brokerClient).submit(settings.broker, openOrder)
            verify(orderRepo).save(placedExit)
            verify(orderRepo).save(placedOpen)
            disp.submittedActions mustBe empty
          }
        }
      }

      "send a held entry again and publish it for its pending order once it fills" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val order       = settings.trading.toOrder(TradeOrder.Position.Buy, state.currencyPair, Markets.priceRange.close)
        val placedOrder =
          TradeOrderPlacement(
            Users.uid,
            order,
            settings.broker.account,
            now,
            List(Trades.execution),
            Some(filledPosition),
            retried(TradeAction.OpenLong)
          )
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
          .thenReturn(IO.pure(Nil), IO.pure(List(Trades.openedOrder)))
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(entryFill)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          res <- svc.retryPendingOrder(pendingLong, requestedAt)
        yield res

        result.asserting { res =>
          res mustBe RetryResult.Done
          verify(brokerClient).submit(settings.broker, order)
          verify(orderStatusRepo).save(placedOrder, OrderPlacementStatus.Success)
          verify(orderRepo).save(placedOrder)
          disp.submittedActions mustBe List(settling(placedOrder))
        }
      }

      "return MarketClosed without scheduling another attempt when a held entry is refused again" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val order = settings.trading.toOrder(TradeOrder.Position.Buy, state.currencyPair, Markets.priceRange.close)
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(Nil)
        when(brokerClient.submit(settings.broker, order)).thenReturnIO(OrderPlacementResult.MarketClosed())

        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          res <- svc.retryPendingOrder(pendingLong, requestedAt)
        yield res

        result.asserting { res =>
          res mustBe RetryResult.MarketClosed
          verify(brokerClient).submit(settings.broker, order)
          verifyNoInteractions(orderRepo, orderStatusRepo)
          disp.submittedActions mustBe empty
        }
      }

      "discard a held entry that the broker now cancels for another reason" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val order = settings.trading.toOrder(TradeOrder.Position.Buy, state.currencyPair, Markets.priceRange.close)
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(Nil)
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder]))
          .thenReturnIO(OrderPlacementResult.Cancelled("INSUFFICIENT_MARGIN"))
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          res <- svc.retryPendingOrder(pendingLong, requestedAt)
        yield res

        result.asserting { res =>
          res mustBe RetryResult.Discard
          val cancelled = TradeOrderPlacement(Users.uid, order, settings.broker.account, now, trigger = retried(TradeAction.OpenLong))
          verify(orderStatusRepo).save(cancelled, OrderPlacementStatus.Cancelled("INSUFFICIENT_MARGIN"))
          verifyNoInteractions(orderRepo)
          disp.submittedActions mustBe empty
        }
      }

      List[(String, MarketState)](
        "after its indicators have changed"            -> pendingLong.copy(sources = Processing.sources - IndicatorId.Trend),
        "after the configuration revision has changed" -> pendingLong.copy(configRevision = Some(1L)),
        "once the state has a newer candle"            -> pendingLong.copy(lastTimeStateCandle = newerCandle)
      ).foreach { case (description, current) =>
        s"discard a held entry $description" in {
          val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)

          val result = for
            svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
            res <- svc.retryPendingOrder(current, requestedAt)
          yield res

          result.asserting { res =>
            res mustBe RetryResult.Discard
            verifyNoInteractions(brokerClient, dataClient, orderRepo, orderStatusRepo)
            disp.submittedActions mustBe empty
          }
        }
      }

      "discard a held entry under a strategy that no longer loads" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(runtime.load(any[UserId])).thenReturn(IO.raiseError(AppError.FailedValidation("Invalid strategy")))
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)

        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          res <- svc.retryPendingOrder(pendingLong, requestedAt)
        yield res

        result.asserting { res =>
          res mustBe RetryResult.Discard
          verifyNoInteractions(brokerClient, dataClient, orderRepo, orderStatusRepo)
          disp.submittedActions mustBe empty
        }
      }

      "propagate a configuration lookup failure without sending or discarding a held entry" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val error                                                                 = new RuntimeException("Configuration unavailable")
        when(runtime.load(any[UserId])).thenReturn(IO.raiseError(error))
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)

        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          res <- svc.retryPendingOrder(pendingLong, requestedAt).attempt
        yield res

        result.asserting { res =>
          res mustBe Left(error)
          verifyNoInteractions(brokerClient, dataClient, orderRepo, orderStatusRepo)
          disp.submittedActions mustBe empty
        }
      }

      for
        (action, opposite) <- List(
          TradeAction.OpenLong  -> TradeOrder.Position.Sell,
          TradeAction.OpenShort -> TradeOrder.Position.Buy
        )
        (source, currentPosition, brokerPositions) <- List(
          ("state", Some(Markets.positionState.copy(position = opposite)), Nil),
          ("broker", None, List(Trades.openedOrder.copy(position = opposite)))
        )
      do
        s"discard a pending $action without submitting an order when the $source holds the opposite position" in {
          val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val current = holding(action).copy(currentPosition = currentPosition)
          when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
          when(brokerClient.find(settings.broker, NonEmptyList.one(state.currencyPair))).thenReturnIO(brokerPositions)

          val result = for
            svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
            res <- svc.retryPendingOrder(current, requestedAt)
          yield res

          result.asserting { res =>
            res mustBe RetryResult.Discard
            verify(brokerClient, never).submit(any[BrokerParameters], any[TradeOrder])
            verify(brokerClient, never).closeIfUnchanged(any[BrokerParameters], any[TradeOrder.Exit], any[NonEmptyList[String]])
            verifyNoInteractions(orderRepo, orderStatusRepo, dataClient)
            disp.submittedActions mustBe empty
          }
        }

      "record a held entry that is open at the broker but not in the state" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val opened                                                                = Trades.openedOrder
        val filledOrder = TradeOrder.Enter(opened.position, state.currencyPair, opened.openPrice, opened.volume)
        val recovered   =
          TradeOrderPlacement(Users.uid, filledOrder, settings.broker.account, now, List(Trades.execution), Some(filledPosition))
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(opened))
        when(brokerClient.findEntryExecutions(any[BrokerParameters], any[CurrencyPair], any[TradeOrder.Position]))
          .thenReturnIO(List(Trades.execution))
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          res <- svc.retryPendingOrder(pendingLong, requestedAt)
        yield res

        result.asserting { res =>
          res mustBe RetryResult.Done
          verify(brokerClient).find(settings.broker, NonEmptyList.one(state.currencyPair))
          verify(brokerClient).findEntryExecutions(settings.broker, state.currencyPair, opened.position)
          verifyNoMoreInteractions(brokerClient)
          verifyNoInteractions(dataClient)
          verify(orderRepo).save(recovered)
          disp.submittedActions mustBe List(settling(recovered))
        }
      }

      "discard a held entry whose position the state already holds" in {
        val (runtime, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(runtime.loadTradeSettings(any[UserId])).thenReturnIO(settings)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(Trades.openedOrder))

        val result = for
          svc <- makeService(orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          res <- svc.retryPendingOrder(holding(TradeAction.OpenLong), requestedAt)
        yield res

        result.asserting { res =>
          res mustBe RetryResult.Discard
          verify(brokerClient).find(settings.broker, NonEmptyList.one(state.currencyPair))
          verifyNoMoreInteractions(brokerClient)
          verifyNoInteractions(orderRepo, orderStatusRepo, dataClient)
          disp.submittedActions mustBe empty
        }
      }
    }
  }

  private def recordingSleeps(sleeps: Ref[IO, List[FiniteDuration]]): Temporal[IO] =
    val io = IO.asyncForIO
    new Temporal[IO]:
      export io.{canceled, cede, deferred, flatMap, forceR, handleErrorWith, monotonic, never, onCancel, pure, raiseError}
      export io.{realTime, ref, start, tailRecM, uncancelable, unique}
      def sleep(time: FiniteDuration): IO[Unit] = sleeps.update(_ :+ time)

  def mocks: (
      StrategyRuntime[IO],
      TradeOrderRepository[IO],
      OrderStatusRepository[IO],
      BrokerClient[IO],
      MarketDataClient[IO],
      MockActionDispatcher[IO]
  ) =
    val runtime = mock[StrategyRuntime[IO]]
    when(runtime.load(any[UserId])).thenAnswer { call =>
      val uid = call.getArgument[UserId](0)
      IO.defer(runtime.loadTradeSettings(uid)).map { settings =>
        StrategyConfiguration(0L, Processing.sources, Some(SignalSettings(Processing.indicators)), Some(settings))
      }
    }
    (
      runtime,
      mock[TradeOrderRepository[IO]],
      mock[OrderStatusRepository[IO]],
      mock[BrokerClient[IO]],
      mock[MarketDataClient[IO]],
      MockActionDispatcher[IO]
    )
}
