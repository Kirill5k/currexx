package currexx.core.trade

import currexx.core.fixtures.Processing
import cats.data.NonEmptyList
import cats.effect.IO
import currexx.clients.broker.{BrokerClient, BrokerParameters}
import currexx.clients.data.MarketDataClient
import currexx.core.MockActionDispatcher
import currexx.core.common.action.{Action, ActionDispatcher}
import currexx.core.settings.StrategyRuntime
import currexx.core.common.http.SearchParams
import currexx.core.fixtures.{Markets, Settings, Trades, Users}
import currexx.core.market.{MarketProfile, MarketState, Reading}
import currexx.core.trade.db.{OrderStatusRepository, TradeOrderRepository, TradeSettingsRepository}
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

class TradeServiceSpec extends IOWordSpec {
  given Logger[IO] = Slf4jLogger.getLogger[IO]

  private val exitExecution = Trades.execution.copy(orderId = "44", transactionId = "45")
  private val entryFill     = OrderPlacementResult.filled(Trades.execution)
  private val exitFill      = OrderPlacementResult.filled(exitExecution)
  private val pendingOrder  = OrderPlacementResult.Pending(OrderRef("client-order-id", Some("42")))
  // The broker's position once an entry for Trades.openedOrder has filled
  private val filledPosition = BrokerPosition.Open(Trades.openedOrder.position, Trades.openedOrder.openPrice)

  private val unsuccessfulCloses: List[(String, Either[Throwable, OrderPlacementResult])] = List(
    "cancelled"     -> Right(OrderPlacementResult.Cancelled("MARKET_HALTED")),
    "market-closed" -> Right(OrderPlacementResult.MarketClosed),
    "pending"       -> Right(pendingOrder),
    "failed"        -> Left(new RuntimeException("Close response could not be confirmed"))
  )

  // The trades of the position that an exit is sent for, which a pending order keeps
  private val heldTrades = Trades.openedOrder.tradeIds

  "A TradeService" when {
    val now         = Instant.now()
    given Clock[IO] = Clock.mock[IO](now)

    "strategy validation scope" should {
      "keep manual orders, broker lookup and profit exits available with an invalid strategy" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(settRepo.get(any[UserId])).thenReturnIO(Settings.trade)
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(entryFill)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(Nil)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit
        val invalid = Processing.runtime(_ => IO.raiseError(AppError.FailedValidation("Invalid strategy")))
        (for
          svc      <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, invalid)
          position <- svc.findBrokerPosition(Users.uid, Markets.gbpeur)
          _ <- svc.closeOrderIfProfitIsOutsideRange(Users.uid, NonEmptyList.one(Markets.gbpeur), Limits(Some(-10), Some(10), None, None))
          _ <- svc.placeOrder(Users.uid, TradeOrder.Enter(TradeOrder.Position.Buy, Markets.gbpeur, 1.3, 0.1), false)
        yield position).asserting(_ mustBe BrokerPosition.Flat)
      }

      "skip evaluation while the state and configuration revisions differ" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val settings                                                               =
          Settings.trade.copy(strategy = TradeStrategy(Nil, List(Rule(TradeAction.ClosePosition, Rule.Condition.trendIsUpward))))
        val runtime = Processing.runtime(uid => Processing.fixed.load(uid).map(_.copy(trade = Some(settings))))
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturn(IO.raiseError(new AssertionError("stale state reached trading")))
        (for
          svc <- makeService(
            settRepo,
            orderRepo,
            orderStatusRepo,
            brokerClient,
            dataClient,
            disp,
            runtime
          )
          _ <- svc.processMarketStateUpdate(Markets.state.copy(configRevision = Some(1L), sources = Processing.sources))
        yield ()).asserting { _ =>
          verifyNoInteractions(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient)
          disp.submittedActions mustBe empty
        }
      }
      "skip evaluation while indicator definitions differ at the same revision" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val settings                                                               =
          Settings.trade.copy(strategy = TradeStrategy(Nil, List(Rule(TradeAction.ClosePosition, Rule.Condition.trendIsUpward))))
        val runtime = Processing.runtime(uid => Processing.fixed.load(uid).map(_.copy(trade = Some(settings))))
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturn(IO.raiseError(new AssertionError("stale state reached trading")))
        (for
          svc <- makeService(
            settRepo,
            orderRepo,
            orderStatusRepo,
            brokerClient,
            dataClient,
            disp,
            runtime
          )
          _ <- svc.processMarketStateUpdate(Markets.state.copy(configRevision = Some(0L), sources = Processing.sources - IndicatorId.Trend))
        yield ()).asserting { _ =>
          verifyNoInteractions(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient)
          disp.submittedActions mustBe empty
        }
      }
      "raise NotSetup when trade settings are missing" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val runtime = Processing.runtime(uid => Processing.fixed.load(uid).map(_.copy(trade = None)))
        (for
          svc    <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, runtime)
          result <- svc.processMarketStateUpdate(Markets.state.copy(configRevision = Some(0L), sources = Processing.sources)).attempt
        yield result).asserting { result =>
          result mustBe Left(AppError.NotSetup("Trade"))
          verifyNoInteractions(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient)
          disp.submittedActions mustBe empty
        }
      }

    }

    "fetchMarketData" should {
      "request the configured candle count for every pair and dispatch the returned data" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, _) = mocks
        val disp                                                                = mock[ActionDispatcher[IO]]
        when(disp.dispatch(any[Action])).thenReturnUnit
        val count = CandleCount.from(250).toOption.get
        val pairs = NonEmptyList.of(Markets.gbpeur, Markets.gbpusd)
        pairs.toList.foreach { pair =>
          when(dataClient.timeSeriesData(pair, Interval.H1, count))
            .thenReturnIO(Markets.timeSeriesData.copy(currencyPair = pair))
        }

        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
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
    }

    "getAllOrders" should {
      "return all orders from the repository" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(orderRepo.getAll(any[UserId], any[SearchParams])).thenReturnIO(List(Trades.order))

        val result = for
          svc    <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          orders <- svc.getAllOrders(Users.uid, SearchParams(None, Some(Trades.ts)))
        yield orders

        result.asserting { res =>
          verify(orderRepo).getAll(Users.uid, SearchParams(None, Some(Trades.ts)))
          verifyNoInteractions(settRepo, brokerClient, dataClient)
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
          val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          when(settRepo.get(any[UserId])).thenReturnIO(Settings.trade)
          when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(brokerResult)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturn(positionLookup)
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
          when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

          val order  = TradeOrder.Enter(TradeOrder.Position.Buy, Markets.gbpeur, 1.3, 0.1)
          val result = for
            svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
            _   <- svc.placeOrder(Users.uid, order, false)
          yield ()

          result.asserting { res =>
            val placedOrder =
              TradeOrderPlacement(Users.uid, order, Settings.trade.broker, now, brokerResult.executions, Some(brokerPosition))
            verifyNoInteractions(dataClient)
            verify(settRepo).get(Users.uid)
            verify(brokerClient).submit(Trades.broker, order)
            verify(brokerClient).find(Trades.broker, NonEmptyList.one(Markets.gbpeur))
            verify(orderStatusRepo).save(placedOrder, OrderPlacementStatus.Success)
            verify(orderRepo, never).findLatestBy(any[UserId], any[CurrencyPair])
            verify(orderRepo).save(placedOrder)
            disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placedOrder))
            res mustBe ()
          }
        }

      "save cancelled entry status and fail when broker rejects the requested order" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val cancelReason                                                           = "Insufficient funds"
        when(settRepo.get(any[UserId])).thenReturnIO(Settings.trade)
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(OrderPlacementResult.Cancelled(cancelReason))
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

        val order  = TradeOrder.Enter(TradeOrder.Position.Buy, Markets.gbpeur, 1.3, 0.1)
        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          _   <- svc.placeOrder(Users.uid, order, false)
        yield ()

        result.attempt.asserting { res =>
          val placedOrder = TradeOrderPlacement(Users.uid, order, Settings.trade.broker, now)
          verifyNoInteractions(dataClient)
          verify(settRepo).get(Users.uid)
          verify(brokerClient).submit(Trades.broker, order)
          verify(orderStatusRepo).save(placedOrder, OrderPlacementStatus.Cancelled(cancelReason))
          verify(orderRepo, never).save(any[TradeOrderPlacement])
          verify(orderRepo, never).findLatestBy(any[UserId], any[CurrencyPair])
          disp.submittedActions mustBe empty
          res mustBe Left(AppError.OrderPlacementCancelled(Markets.gbpeur, cancelReason))
        }
      }

      "dispatch market state update when broker returns no-position status" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(settRepo.get(any[UserId])).thenReturnIO(Settings.trade)
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(OrderPlacementResult.NoPosition)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

        val order  = TradeOrder.Exit(Markets.gbpeur, 1.3)
        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          _   <- svc.placeOrder(Users.uid, order, false)
        yield ()

        result.asserting { res =>
          val placedOrder = TradeOrderPlacement(Users.uid, order, Settings.trade.broker, now)
          verifyNoInteractions(dataClient)
          verify(settRepo).get(Users.uid)
          verify(brokerClient).submit(Trades.broker, order)
          verify(orderStatusRepo).save(placedOrder, OrderPlacementStatus.NoPosition)
          verify(orderRepo, never).save(any[TradeOrderPlacement])
          verify(orderRepo, never).findLatestBy(any[UserId], any[CurrencyPair])
          disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placedOrder))
          res mustBe ()
        }
      }

      List(OrderPlacementResult.Cancelled("MARKET_HALTED"), pendingOrder).foreach { brokerResult =>
        s"record ${brokerResult.status} exits without persisting or publishing an exit" in {
          val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val order                                                                  = TradeOrder.Exit(Markets.gbpeur, 1.3)
          val placedOrder = TradeOrderPlacement(Users.uid, order, Settings.trade.broker, now)
          when(settRepo.get(any[UserId])).thenReturnIO(Settings.trade)
          when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(brokerResult)
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

          val result = for
            svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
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
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val order       = TradeOrder.Enter(TradeOrder.Position.Buy, Markets.gbpeur, 1.3, 0.1)
        val placedOrder = TradeOrderPlacement(Users.uid, order, Settings.trade.broker, now)
        when(settRepo.get(any[UserId])).thenReturnIO(Settings.trade)
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(pendingOrder)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          _   <- svc.placeOrder(Users.uid, order, false)
        yield ()

        result.asserting { _ =>
          verify(brokerClient).submit(Settings.trade.broker, order)
          verify(orderStatusRepo).save(placedOrder, OrderPlacementStatus.Pending)
          verify(orderRepo).save(placedOrder)
          verifyNoInteractions(dataClient)
          disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placedOrder))
        }
      }

      unsuccessfulCloses.foreach { case (description, closeResult) =>
        s"not submit an entry after a $description prerequisite close" in {
          val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val order           = TradeOrder.Enter(TradeOrder.Position.Sell, Markets.gbpeur, 1.3, 0.1)
          val exitOrder       = TradeOrder.Exit(Markets.gbpeur, Markets.priceRange.close)
          val placedExitOrder = Trades.order.copy(time = now, order = exitOrder)
          when(orderRepo.findLatestBy(any[UserId], any[CurrencyPair])).thenReturnSome(Trades.order)
          when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
          when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturn(IO.fromEither(closeResult))
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

          val result = for
            svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
            _   <- svc.placeOrder(Users.uid, order, true)
          yield ()

          result.attempt.asserting { res =>
            closeResult match
              case Right(OrderPlacementResult.Cancelled(reason)) =>
                res mustBe Left(AppError.OrderPlacementBlocked(Markets.gbpeur, s"prerequisite close was cancelled by broker: $reason"))
              case Right(OrderPlacementResult.MarketClosed) =>
                res mustBe Left(
                  AppError.OrderPlacementBlocked(Markets.gbpeur, "prerequisite close was refused because the market is closed")
                )
              case Right(OrderPlacementResult.Pending(_)) =>
                res mustBe Left(AppError.OrderPlacementBlocked(Markets.gbpeur, "prerequisite close is still pending"))
              case Left(error)  => res mustBe Left(error)
              case Right(other) => fail(s"Unexpected prerequisite-close status: $other")
            verify(brokerClient).submit(Trades.broker, exitOrder)
            verifyNoMoreInteractions(brokerClient)
            closeResult match
              case Right(brokerResult) => verify(orderStatusRepo).save(placedExitOrder, brokerResult.status)
              case Left(_)             => verifyNoInteractions(orderStatusRepo)
            verify(orderRepo, never).save(any[TradeOrderPlacement])
            verifyNoInteractions(settRepo)
            // The caller is told, so nothing is stored to be sent again
            disp.submittedActions mustBe empty
          }
        }
      }

      "fail without storing a pending order when the market is closed for the requested entry" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val order = TradeOrder.Enter(TradeOrder.Position.Buy, Markets.gbpeur, 1.3, 0.1)
        when(settRepo.get(any[UserId])).thenReturnIO(Settings.trade)
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(OrderPlacementResult.MarketClosed)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          _   <- svc.placeOrder(Users.uid, order, false)
        yield ()

        result.attempt.asserting { res =>
          res mustBe Left(AppError.OrderPlacementCancelled(Markets.gbpeur, "market is closed"))
          verify(orderStatusRepo).save(TradeOrderPlacement(Users.uid, order, Settings.trade.broker, now), OrderPlacementStatus.MarketClosed)
          verify(orderRepo, never).save(any[TradeOrderPlacement])
          disp.submittedActions mustBe empty
        }
      }

      List(exitFill, OrderPlacementResult.NoPosition).foreach { closeResult =>
        s"submit an entry after a ${closeResult.status} prerequisite close" in {
          val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val order           = TradeOrder.Enter(TradeOrder.Position.Sell, Markets.gbpeur, 1.3, 0.1)
          val exitOrder       = TradeOrder.Exit(Markets.gbpeur, Markets.priceRange.close)
          val placedExitOrder = Trades.order.copy(time = now, order = exitOrder, executions = closeResult.executions)
          val placedOrder = TradeOrderPlacement(Users.uid, order, Settings.trade.broker, now, List(Trades.execution), Some(filledPosition))
          when(orderRepo.findLatestBy(any[UserId], any[CurrencyPair])).thenReturnSome(Trades.order)
          when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
          when(settRepo.get(any[UserId])).thenReturnIO(Settings.trade)
          when(brokerClient.submit(Trades.broker, exitOrder)).thenReturnIO(closeResult)
          when(brokerClient.submit(Settings.trade.broker, order)).thenReturnIO(entryFill)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(Trades.openedOrder))
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
          when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

          val result = for
            svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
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
              Action.ProcessTradeOrderPlacement(placedExitOrder),
              Action.ProcessTradeOrderPlacement(placedOrder)
            )
          }
        }
      }

      List(
        "no orders"     -> None,
        "a latest exit" -> Some(Trades.order.copy(order = TradeOrder.Exit(Markets.gbpeur, 1.5)))
      ).foreach { case (description, latestOrder) =>
        s"submit an entry without closing when there is $description" in {
          val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          when(settRepo.get(any[UserId])).thenReturnIO(Settings.trade)
          when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(entryFill)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(Trades.openedOrder))
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
          when(orderRepo.findLatestBy(any[UserId], any[CurrencyPair])).thenReturnIO(latestOrder)
          when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

          val order  = TradeOrder.Enter(TradeOrder.Position.Buy, Markets.gbpeur, BigDecimal(1.3), BigDecimal(0.1))
          val result = for
            svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
            _   <- svc.placeOrder(Users.uid, order, true)
          yield ()

          result.asserting { res =>
            val placedOrder = TradeOrderPlacement(Users.uid, order, Trades.broker, now, List(Trades.execution), Some(filledPosition))
            verifyNoInteractions(dataClient)
            verify(settRepo).get(Users.uid)
            verify(brokerClient).submit(Trades.broker, order)
            verify(brokerClient).find(Trades.broker, NonEmptyList.one(Markets.gbpeur))
            verifyNoMoreInteractions(brokerClient)
            verify(orderRepo).findLatestBy(Users.uid, Markets.gbpeur)
            verify(orderRepo).save(placedOrder)
            disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placedOrder))
            res mustBe ()
          }
        }
      }
    }

    "closeOpenOrders" should {
      "not do anything when there are no orders" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(orderRepo.findLatestBy(any[UserId], any[CurrencyPair])).thenReturnNone

        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          _   <- svc.closeOpenOrders(Users.uid, Markets.gbpeur)
        yield ()

        result.asserting { res =>
          verify(orderRepo).findLatestBy(Users.uid, Markets.gbpeur)
          verifyNoInteractions(settRepo, brokerClient, dataClient)
          disp.submittedActions mustBe empty
          res mustBe ()
        }
      }

      "not do anything when latest order is exit" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(orderRepo.findLatestBy(any[UserId], any[CurrencyPair]))
          .thenReturnSome(Trades.order.copy(order = TradeOrder.Exit(Markets.gbpeur, 1.5)))

        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          _   <- svc.closeOpenOrders(Users.uid, Markets.gbpeur)
        yield ()

        result.asserting { res =>
          verify(orderRepo).findLatestBy(Users.uid, Markets.gbpeur)
          verifyNoInteractions(settRepo, brokerClient, dataClient)
          disp.submittedActions mustBe empty
          res mustBe ()
        }
      }

      "close existing order" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
        when(orderRepo.findLatestBy(any[UserId], any[CurrencyPair])).thenReturnSome(Trades.order)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(Trades.openedOrder))
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(exitFill)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          _   <- svc.closeOpenOrders(Users.uid, Markets.gbpeur)
        yield ()

        result.asserting { res =>
          val exitOrder   = TradeOrder.Exit(Markets.gbpeur, Markets.priceRange.close)
          val placedOrder = TradeOrderPlacement(Users.uid, exitOrder, Trades.broker, now, List(exitExecution))
          verifyNoInteractions(settRepo)
          verify(dataClient).latestPrice(Markets.gbpeur)
          verify(orderRepo).findLatestBy(Users.uid, Markets.gbpeur)
          verify(brokerClient).find(Trades.broker, NonEmptyList.one(Markets.gbpeur))
          verify(brokerClient).submit(Trades.broker, exitOrder)
          verify(orderStatusRepo).save(placedOrder, OrderPlacementStatus.Success)
          verify(orderStatusRepo).save(placedOrder, OrderPlacementStatus.Success)
          verify(orderRepo).save(placedOrder)
          disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placedOrder))
          res mustBe ()
        }
      }

      "obtain traded currencies and close all open orders" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(orderRepo.getAllTradedCurrencies(any[UserId])).thenReturnIO(List(Markets.gbpeur, Markets.gbpusd))
        when(orderRepo.findLatestBy(any[UserId], any[CurrencyPair])).thenReturnNone

        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          _   <- svc.closeOpenOrders(Users.uid)
        yield ()

        result.asserting { res =>
          verify(orderRepo).getAllTradedCurrencies(Users.uid)
          verify(orderRepo).findLatestBy(Users.uid, Markets.gbpusd)
          verify(orderRepo).findLatestBy(Users.uid, Markets.gbpeur)
          verifyNoInteractions(settRepo, brokerClient, dataClient)
          disp.submittedActions mustBe empty
          res mustBe ()
        }
      }

      unsuccessfulCloses.foreach { case (description, closeResult) =>
        s"hold only a market-closed refusal after a $description close" in {
          val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val exitOrder = TradeOrder.Exit(Markets.gbpeur, Markets.priceRange.close)
          when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
          when(orderRepo.findLatestBy(any[UserId], any[CurrencyPair])).thenReturnSome(Trades.order)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(Trades.openedOrder))
          when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturn(IO.fromEither(closeResult))
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

          val result = for
            svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
            res <- svc.closeOpenOrders(Users.uid, Markets.gbpeur).attempt
          yield res

          result.asserting { res =>
            res mustBe closeResult.map(_ => ())
            verify(brokerClient).submit(Trades.broker, exitOrder)
            closeResult match
              case Right(brokerResult) =>
                verify(orderStatusRepo).save(Trades.order.copy(time = now, order = exitOrder), brokerResult.status)
              case Left(_) => verifyNoInteractions(orderStatusRepo)
            verify(orderRepo, never).save(any[TradeOrderPlacement])
            // Held for the account of the entry on record and for the trades that were open when it was requested
            disp.submittedActions mustBe Option
              .when(closeResult == Right(OrderPlacementResult.MarketClosed))(
                Action.StorePendingOrder(
                  Users.uid,
                  Markets.gbpeur,
                  PendingOrder(TradeAction.ClosePosition, now, "market is closed", Trades.account, heldTrades)
                )
              )
              .toList
          }
        }
      }

      "propagate a price lookup error without creating a pending close" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturn(IO.raiseError(new RuntimeException("Prices unavailable")))
        when(orderRepo.findLatestBy(any[UserId], any[CurrencyPair])).thenReturnSome(Trades.order)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(Trades.openedOrder))

        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          res <- svc.closeOpenOrders(Users.uid, Markets.gbpeur).attempt
        yield res

        result.asserting { res =>
          res.left.map(_.getMessage) mustBe Left("Prices unavailable")
          verify(brokerClient, never).submit(any[BrokerParameters], any[TradeOrder])
          verifyNoInteractions(orderStatusRepo)
          disp.submittedActions mustBe empty
        }
      }

      "send the close when the position cannot be read, and hold it for its account alone" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val exitOrder = TradeOrder.Exit(Markets.gbpeur, Markets.priceRange.close)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
        when(orderRepo.findLatestBy(any[UserId], any[CurrencyPair])).thenReturnSome(Trades.order)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
          .thenReturn(IO.raiseError(new RuntimeException("Positions unavailable")))
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(OrderPlacementResult.MarketClosed)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          _   <- svc.closeOpenOrders(Users.uid, Markets.gbpeur)
        yield ()

        result.asserting { _ =>
          verify(brokerClient).submit(Trades.broker, exitOrder)
          disp.submittedActions mustBe List(
            Action.StorePendingOrder(
              Users.uid,
              Markets.gbpeur,
              PendingOrder(TradeAction.ClosePosition, now, "market is closed", Trades.account)
            )
          )
        }
      }

      "fail without storing anything when the orders on record cannot be read" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val error                                                                  = new RuntimeException("Orders unavailable")
        when(orderRepo.findLatestBy(any[UserId], any[CurrencyPair])).thenReturn(IO.raiseError(error))

        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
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
          val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          when(settRepo.get(any[UserId])).thenReturnIO(Settings.trade)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturn(positionLookup)

          val result = for
            svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
            res <- svc.findBrokerPosition(Users.uid, Markets.gbpeur)
          yield res

          result.asserting { res =>
            verify(settRepo).get(Users.uid)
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
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(settRepo.get(any[UserId])).thenReturnIO(Settings.trade)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(Trades.openedOrder))
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(exitFill)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

        val cps    = NonEmptyList.of(Markets.gbpeur)
        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          _   <- svc.closeOrderIfProfitIsOutsideRange(Users.uid, cps, Limits(None, Some(10), None, None))
        yield ()

        result.asserting { res =>
          val exitOrder   = TradeOrder.Exit(Markets.gbpeur, Markets.priceRange.close)
          val placedOrder = TradeOrderPlacement(Users.uid, exitOrder, Trades.broker, now, List(exitExecution))
          verifyNoInteractions(dataClient)
          verify(settRepo).get(Users.uid)
          verify(brokerClient).find(Trades.broker, cps)
          verify(brokerClient).submit(Trades.broker, exitOrder)
          verify(orderStatusRepo).save(placedOrder, OrderPlacementStatus.Success)
          verify(orderRepo).save(placedOrder)
          disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placedOrder))
          res mustBe ()
        }
      }

      "submit close order if profit is below min" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(settRepo.get(any[UserId])).thenReturnIO(Settings.trade)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
          .thenReturnIO(List(Trades.openedOrder.copy(profit = -100)))
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(exitFill)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

        val cps    = NonEmptyList.of(Markets.gbpeur)
        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          _   <- svc.closeOrderIfProfitIsOutsideRange(Users.uid, cps, Limits(Some(-10), Some(10), None, None))
        yield ()

        result.asserting { res =>
          val exitOrder   = TradeOrder.Exit(Markets.gbpeur, Markets.priceRange.close)
          val placedOrder = TradeOrderPlacement(Users.uid, exitOrder, Trades.broker, now, List(exitExecution))
          verifyNoInteractions(dataClient)
          verify(settRepo).get(Users.uid)
          verify(brokerClient).find(Trades.broker, cps)
          verify(brokerClient).submit(Trades.broker, exitOrder)
          verify(orderStatusRepo).save(placedOrder, OrderPlacementStatus.Success)
          verify(orderRepo).save(placedOrder)
          disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placedOrder))
          res mustBe ()
        }
      }

      "not do anything if profit is within range" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(settRepo.get(any[UserId])).thenReturnIO(Settings.trade)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
          .thenReturnIO(List(Trades.openedOrder.copy(profit = 0)))

        val cps    = NonEmptyList.of(Markets.gbpeur)
        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          _   <- svc.closeOrderIfProfitIsOutsideRange(Users.uid, cps, Limits(Some(-10), Some(10), None, None))
        yield ()

        result.asserting { res =>
          verifyNoInteractions(dataClient, orderRepo)
          verify(settRepo).get(Users.uid)
          verify(brokerClient).find(Trades.broker, cps)
          verifyNoMoreInteractions(brokerClient)
          disp.submittedActions mustBe empty
          res mustBe ()
        }
      }

      "not do anything if there are no opened positions" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(settRepo.get(any[UserId])).thenReturnIO(Settings.trade)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(Nil)

        val cps    = NonEmptyList.of(Markets.gbpeur)
        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          _   <- svc.closeOrderIfProfitIsOutsideRange(Users.uid, cps, Limits(Some(-10), Some(10), None, None))
        yield ()

        result.asserting { res =>
          verifyNoInteractions(dataClient, orderRepo)
          verify(settRepo).get(Users.uid)
          verify(brokerClient).find(Trades.broker, cps)
          verifyNoMoreInteractions(brokerClient)
          disp.submittedActions mustBe empty
          res mustBe ()
        }
      }

      "propagate a failed profit exit without creating a pending order" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val error                                                                  = new RuntimeException("Broker unavailable")
        when(settRepo.get(any[UserId])).thenReturnIO(Settings.trade)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(Trades.openedOrder))
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturn(IO.raiseError(error))

        (for
          svc    <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          result <- svc
            .closeOrderIfProfitIsOutsideRange(Users.uid, NonEmptyList.one(Markets.gbpeur), Limits(None, Some(10), None, None))
            .attempt
        yield result).asserting { result =>
          result mustBe Left(error)
          verifyNoInteractions(orderRepo, orderStatusRepo)
          disp.submittedActions mustBe empty
        }
      }

      unsuccessfulCloses.filter(_._2.isRight).foreach { case (description, closeResult) =>
        s"hold only a market-closed $description profit exit and carry on with the other pairs" in {
          val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val refusedExit = TradeOrder.Exit(Markets.gbpeur, Markets.priceRange.close)
          val filledExit  = TradeOrder.Exit(Markets.gbpusd, Markets.priceRange.close)
          val placedExit  = TradeOrderPlacement(Users.uid, filledExit, Trades.broker, now, List(exitExecution))
          when(settRepo.get(any[UserId])).thenReturnIO(Settings.trade)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
            .thenReturnIO(List(Trades.openedOrder, Trades.openedOrder.copy(currencyPair = Markets.gbpusd)))
          when(brokerClient.submit(Trades.broker, refusedExit)).thenReturn(IO.fromEither(closeResult))
          when(brokerClient.submit(Trades.broker, filledExit)).thenReturnIO(exitFill)
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
          when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

          val cps    = NonEmptyList.of(Markets.gbpeur, Markets.gbpusd)
          val result = for
            svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
            res <- svc.closeOrderIfProfitIsOutsideRange(Users.uid, cps, Limits(None, Some(10), None, None)).attempt
          yield res

          result.asserting { res =>
            res mustBe closeResult.map(_ => ())
            verify(brokerClient).submit(Trades.broker, refusedExit)
            verify(brokerClient).submit(Trades.broker, filledExit)
            verify(orderRepo).save(placedExit)
            verify(orderRepo, never).save(TradeOrderPlacement(Users.uid, refusedExit, Trades.broker, now))
            disp.submittedActions mustBe Option
              .when(closeResult == Right(OrderPlacementResult.MarketClosed))(
                Action.StorePendingOrder(
                  Users.uid,
                  Markets.gbpeur,
                  PendingOrder(TradeAction.ClosePosition, now, "market is closed", Trades.account, heldTrades)
                )
              )
              .toList :+ Action.ProcessTradeOrderPlacement(placedExit)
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

      // What an action is stored as when the rules of `state` signalled it and the broker did not confirm it
      def signalled(action: TradeAction, reason: String, tradeIds: List[String] = Nil): PendingOrder =
        PendingOrder(action, now, reason, Trades.account, tradeIds, state.lastTimeStateCandle, state.configRevision)

      "not do anything when no rules are triggered" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(settRepo.get(any[UserId])).thenReturnIO(Settings.trade)

        val result = for
          svc <- makeService(
            settRepo,
            orderRepo,
            orderStatusRepo,
            brokerClient,
            dataClient,
            disp,
            Processing.trades(settRepo)
          )
          _ <- svc.processMarketStateUpdate(state)
        yield ()

        result.asserting { res =>
          verify(settRepo).get(state.userId)
          verifyNoInteractions(orderRepo, brokerClient, dataClient)
          disp.submittedActions mustBe empty
          res mustBe ()
        }
      }

      "open a new long position when not in trade and open-long rule is triggered" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val openLongRule = Rule(TradeAction.OpenLong, Rule.Condition.TrendIs(Direction.Upward))
        val settings     = Settings.trade.copy(strategy = TradeStrategy(List(openLongRule), Nil))
        when(settRepo.get(any[UserId])).thenReturnIO(settings)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
          .thenReturn(IO.pure(Nil), IO.pure(List(Trades.openedOrder)))
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(entryFill)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

        val tradeState = state.copy(currentPosition = None)
        val result     = for
          svc <- makeService(
            settRepo,
            orderRepo,
            orderStatusRepo,
            brokerClient,
            dataClient,
            disp,
            Processing.trades(settRepo)
          )
          _ <- svc.processMarketStateUpdate(tradeState)
        yield ()

        result.asserting { res =>
          val order       = settings.trading.toOrder(TradeOrder.Position.Buy, state.currencyPair, Markets.priceRange.close)
          val placedOrder = TradeOrderPlacement(Users.uid, order, Trades.broker, now, List(Trades.execution), Some(filledPosition))

          verify(settRepo).get(state.userId)
          verify(dataClient).latestPrice(state.currencyPair)
          verify(brokerClient, times(2)).find(settings.broker, NonEmptyList.one(state.currencyPair))
          verify(brokerClient).submit(settings.broker, order)
          verify(orderStatusRepo).save(placedOrder, OrderPlacementStatus.Success)
          verify(orderRepo).save(placedOrder)
          disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placedOrder))
          res mustBe ()
        }
      }

      "close a long position when in trade and close-long rule is triggered" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val closeRule = Rule(TradeAction.ClosePosition, Rule.Condition.PositionIs(TradeOrder.Position.Buy))
        val settings  = Settings.trade.copy(strategy = TradeStrategy(Nil, List(closeRule)))
        when(settRepo.get(any[UserId])).thenReturnIO(settings)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(Trades.openedOrder))
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(exitFill)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

        val result = for
          svc <- makeService(
            settRepo,
            orderRepo,
            orderStatusRepo,
            brokerClient,
            dataClient,
            disp,
            Processing.trades(settRepo)
          )
          _ <- svc.processMarketStateUpdate(state)
        yield ()

        result.asserting { res =>
          val order       = TradeOrder.Exit(state.currencyPair, Markets.priceRange.close)
          val placedOrder = TradeOrderPlacement(Users.uid, order, Trades.broker, now, List(exitExecution))

          verify(settRepo).get(state.userId)
          verify(dataClient).latestPrice(state.currencyPair)
          verify(brokerClient).find(settings.broker, NonEmptyList.one(state.currencyPair))
          verify(brokerClient).submit(settings.broker, order)
          verifyNoMoreInteractions(brokerClient)
          verify(orderStatusRepo).save(placedOrder, OrderPlacementStatus.Success)
          verify(orderRepo).save(placedOrder)
          disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placedOrder))
          res mustBe ()
        }
      }

      List(
        (TradeOrder.Position.Buy, TradeAction.OpenShort, TradeOrder.Position.Sell),
        (TradeOrder.Position.Sell, TradeAction.OpenLong, TradeOrder.Position.Buy)
      ).foreach { case (initialPosition, openAction, targetPosition) =>
        val flipAction = if targetPosition == TradeOrder.Position.Buy then TradeAction.FlipToLong else TradeAction.FlipToShort
        // The position that the flip closes, as the broker reports it
        val heldPosition = Trades.openedOrder.copy(position = initialPosition)

        unsuccessfulCloses.foreach { case (description, closeResult) =>
          s"hold only a market-closed flip from $initialPosition to $targetPosition after a $description close, without opening" in {
            val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
            val openRule        = Rule(openAction, Rule.Condition.TrendIs(Direction.Upward))
            val settings        = Settings.trade.copy(strategy = TradeStrategy(List(openRule), Nil))
            val tradeState      = state.copy(currentPosition = state.currentPosition.map(_.copy(position = initialPosition)))
            val exitOrder       = TradeOrder.Exit(state.currencyPair, Markets.priceRange.close)
            val placedExitOrder = TradeOrderPlacement(Users.uid, exitOrder, settings.broker, now)
            when(settRepo.get(any[UserId])).thenReturnIO(settings)
            when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
            when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(heldPosition))
            when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturn(IO.fromEither(closeResult))
            when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

            val result = for
              svc <- makeService(
                settRepo,
                orderRepo,
                orderStatusRepo,
                brokerClient,
                dataClient,
                disp,
                Processing.trades(settRepo)
              )
              _ <- svc.processMarketStateUpdate(tradeState)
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
                .when(closeResult == Right(OrderPlacementResult.MarketClosed))(
                  Action.StorePendingOrder(Users.uid, state.currencyPair, signalled(flipAction, "market is closed", heldTrades))
                )
                .toList
            }
          }
        }

        s"propagate a position lookup error before flipping from $initialPosition to $targetPosition" in {
          val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val openRule   = Rule(openAction, Rule.Condition.TrendIs(Direction.Upward))
          val settings   = Settings.trade.copy(strategy = TradeStrategy(List(openRule), Nil))
          val tradeState = state.copy(currentPosition = state.currentPosition.map(_.copy(position = initialPosition)))
          when(settRepo.get(any[UserId])).thenReturnIO(settings)
          when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
            .thenReturn(IO.raiseError(new RuntimeException("Positions unavailable")))

          val result = for
            svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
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
            s"publish only the ${entryResult.status} entry when flipping from $initialPosition to $targetPosition after a $closeStatus close" in {
              val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
              val openRule        = Rule(openAction, Rule.Condition.TrendIs(Direction.Upward))
              val settings        = Settings.trade.copy(strategy = TradeStrategy(List(openRule), Nil))
              val tradeState      = state.copy(currentPosition = state.currentPosition.map(_.copy(position = initialPosition)))
              val exitOrder       = TradeOrder.Exit(state.currencyPair, Markets.priceRange.close)
              val placedExitOrder = TradeOrderPlacement(Users.uid, exitOrder, settings.broker, now, closeResult.executions)
              val openOrder       = settings.trading.toOrder(targetPosition, state.currencyPair, Markets.priceRange.close)
              val openedOrder     = Trades.openedOrder.copy(position = targetPosition)
              val brokerPosition  = Option.when(entryResult == entryFill)(BrokerPosition.from(openedOrder))
              val placedOpenOrder = TradeOrderPlacement(Users.uid, openOrder, settings.broker, now, entryResult.executions, brokerPosition)
              when(settRepo.get(any[UserId])).thenReturnIO(settings)
              when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
              when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
                .thenReturn(IO.pure(Nil), IO.pure(List(openedOrder)))
              when(brokerClient.submit(settings.broker, exitOrder)).thenReturnIO(closeResult)
              when(brokerClient.submit(settings.broker, openOrder)).thenReturnIO(entryResult)
              when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
              when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

              val result = for
                svc <- makeService(
                  settRepo,
                  orderRepo,
                  orderStatusRepo,
                  brokerClient,
                  dataClient,
                  disp,
                  Processing.trades(settRepo)
                )
                _ <- svc.processMarketStateUpdate(tradeState)
              yield ()

              result.asserting { _ =>
                verify(brokerClient).submit(settings.broker, exitOrder)
                verify(brokerClient).submit(settings.broker, openOrder)
                verify(orderStatusRepo).save(placedExitOrder, closeStatus)
                verify(orderStatusRepo).save(placedOpenOrder, entryResult.status)
                if closeStatus == OrderPlacementStatus.Success then verify(orderRepo).save(placedExitOrder)
                else verify(orderRepo, never).save(placedExitOrder)
                verify(orderRepo).save(placedOpenOrder)
                disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placedOpenOrder))
              }
            }
          }

          List[(String, Either[Throwable, OrderPlacementResult])](
            "cancelled" -> Right(OrderPlacementResult.Cancelled("MARKET_HALTED")),
            "failed"    -> Left(new RuntimeException("Entry response could not be confirmed"))
          ).foreach { case (description, entryResult) =>
            s"publish the $closeStatus exit when the flip from $initialPosition to $targetPosition has a $description entry" in {
              val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
              val openRule        = Rule(openAction, Rule.Condition.TrendIs(Direction.Upward))
              val settings        = Settings.trade.copy(strategy = TradeStrategy(List(openRule), Nil))
              val tradeState      = state.copy(currentPosition = state.currentPosition.map(_.copy(position = initialPosition)))
              val exitOrder       = TradeOrder.Exit(state.currencyPair, Markets.priceRange.close)
              val placedExitOrder = TradeOrderPlacement(Users.uid, exitOrder, settings.broker, now, closeResult.executions)
              val openOrder       = settings.trading.toOrder(targetPosition, state.currencyPair, Markets.priceRange.close)
              val placedOpenOrder = TradeOrderPlacement(Users.uid, openOrder, settings.broker, now)
              when(settRepo.get(any[UserId])).thenReturnIO(settings)
              when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
              when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(Nil)
              when(brokerClient.submit(settings.broker, exitOrder)).thenReturnIO(closeResult)
              when(brokerClient.submit(settings.broker, openOrder)).thenReturn(IO.fromEither(entryResult))
              when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
              when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

              val result = for
                svc <- makeService(
                  settRepo,
                  orderRepo,
                  orderStatusRepo,
                  brokerClient,
                  dataClient,
                  disp,
                  Processing.trades(settRepo)
                )
                _ <- svc.processMarketStateUpdate(tradeState)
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
                disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placedExitOrder))
              }
            }
          }

          s"keep the flip from $initialPosition to $targetPosition pending, without publishing its $closeStatus exit, when the market closes before its entry" in {
            val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
            val openRule        = Rule(openAction, Rule.Condition.TrendIs(Direction.Upward))
            val settings        = Settings.trade.copy(strategy = TradeStrategy(List(openRule), Nil))
            val tradeState      = state.copy(currentPosition = state.currentPosition.map(_.copy(position = initialPosition)))
            val exitOrder       = TradeOrder.Exit(state.currencyPair, Markets.priceRange.close)
            val placedExitOrder = TradeOrderPlacement(Users.uid, exitOrder, settings.broker, now, closeResult.executions)
            val openOrder       = settings.trading.toOrder(targetPosition, state.currencyPair, Markets.priceRange.close)
            val placedOpenOrder = TradeOrderPlacement(Users.uid, openOrder, settings.broker, now)
            when(settRepo.get(any[UserId])).thenReturnIO(settings)
            when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
            when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(heldPosition))
            when(brokerClient.submit(settings.broker, exitOrder)).thenReturnIO(closeResult)
            when(brokerClient.submit(settings.broker, openOrder)).thenReturnIO(OrderPlacementResult.MarketClosed)
            when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
            when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

            val result = for
              svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
              _   <- svc.processMarketStateUpdate(tradeState)
            yield ()

            result.asserting { _ =>
              verify(brokerClient).submit(settings.broker, exitOrder)
              verify(brokerClient).submit(settings.broker, openOrder)
              verify(orderStatusRepo).save(placedExitOrder, closeStatus)
              verify(orderStatusRepo).save(placedOpenOrder, OrderPlacementStatus.MarketClosed)
              verify(orderRepo, never).save(placedOpenOrder)
              // The exit is not published: the flip is still to open its entry, which is sent while the state is as the rules saw it
              disp.submittedActions mustBe List(
                Action.StorePendingOrder(Users.uid, state.currencyPair, signalled(flipAction, "market is closed", heldTrades))
              )
            }
          }
        }

        s"recover the filled $targetPosition entry after its reversal from $initialPosition cannot be recorded" in {
          val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val openRule        = Rule(openAction, Rule.Condition.TrendIs(Direction.Upward))
          val settings        = Settings.trade.copy(strategy = TradeStrategy(List(openRule), Nil))
          val tradeState      = state.copy(currentPosition = state.currentPosition.map(_.copy(position = initialPosition)))
          val exitOrder       = TradeOrder.Exit(state.currencyPair, Markets.priceRange.close)
          val placedExitOrder = TradeOrderPlacement(Users.uid, exitOrder, settings.broker, now, List(exitExecution))
          val openOrder       = settings.trading.toOrder(targetPosition, state.currencyPair, Markets.priceRange.close)
          val openedOrder     = Trades.openedOrder.copy(position = targetPosition, volume = settings.trading.volume)
          val placedOpenOrder =
            TradeOrderPlacement(Users.uid, openOrder, settings.broker, now, List(Trades.execution), Some(BrokerPosition.from(openedOrder)))
          val recordingError = new RuntimeException("Entry could not be saved")
          when(settRepo.get(any[UserId])).thenReturnIO(settings)
          when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
            .thenReturn(IO.pure(Nil), IO.pure(List(openedOrder)))
          when(brokerClient.findEntryExecutions(any[BrokerParameters], any[CurrencyPair], any[TradeOrder.Position]))
            .thenReturnIO(List(Trades.execution))
          when(brokerClient.submit(settings.broker, exitOrder)).thenReturnIO(exitFill)
          when(brokerClient.submit(settings.broker, openOrder)).thenReturnIO(entryFill)
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
          when(orderRepo.save(placedExitOrder)).thenReturnUnit
          when(orderRepo.save(placedOpenOrder)).thenReturn(IO.raiseError(recordingError), IO.unit)

          val result = for
            svc <- makeService(
              settRepo,
              orderRepo,
              orderStatusRepo,
              brokerClient,
              dataClient,
              disp,
              Processing.trades(settRepo)
            )
            firstResult <- svc.processMarketStateUpdate(tradeState).attempt
            exitActions <- IO(disp.submittedActions.toList)
            _           <- svc.processMarketStateUpdate(tradeState.copy(currentPosition = None))
          yield (firstResult, exitActions)

          result.asserting { case (firstResult, exitActions) =>
            firstResult mustBe Left(recordingError)
            exitActions mustBe List(Action.ProcessTradeOrderPlacement(placedExitOrder))
            // Before the entry, after its fill, and again when the retry finds the position open
            verify(brokerClient, times(3)).find(settings.broker, NonEmptyList.one(state.currencyPair))
            verify(brokerClient).submit(settings.broker, exitOrder)
            verify(brokerClient).submit(settings.broker, openOrder)
            verify(brokerClient).findEntryExecutions(settings.broker, state.currencyPair, targetPosition)
            verifyNoMoreInteractions(brokerClient)
            verify(orderStatusRepo).save(placedExitOrder, OrderPlacementStatus.Success)
            verify(orderStatusRepo, times(2)).save(placedOpenOrder, OrderPlacementStatus.Success)
            verify(orderRepo).save(placedExitOrder)
            verify(orderRepo, times(2)).save(placedOpenOrder)
            disp.submittedActions mustBe List(
              Action.ProcessTradeOrderPlacement(placedExitOrder),
              Action.ProcessTradeOrderPlacement(placedOpenOrder)
            )
          }
        }

        List[(String, IO[List[OrderExecution]], List[OrderExecution])](
          ("with its executions", IO.pure(List(Trades.execution)), List(Trades.execution)),
          ("without executions", IO.pure(Nil), Nil),
          ("when its executions cannot be retrieved", IO.raiseError(AppError.ClientFailure("oanda", "get-transaction returned 401")), Nil)
        ).foreach { case (description, lookup, executions) =>
          s"record an already open $targetPosition position $description instead of flipping from $initialPosition again" in {
            val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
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
              TradeOrderPlacement(Users.uid, filledOrder, settings.broker, now, executions, Some(BrokerPosition.Open(targetPosition, 2.5)))
            when(settRepo.get(any[UserId])).thenReturnIO(settings)
            when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
            when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(openedOrder))
            when(brokerClient.findEntryExecutions(any[BrokerParameters], any[CurrencyPair], any[TradeOrder.Position])).thenReturn(lookup)
            when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
            when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

            val result = for
              svc <- makeService(
                settRepo,
                orderRepo,
                orderStatusRepo,
                brokerClient,
                dataClient,
                disp,
                Processing.trades(settRepo)
              )
              _ <- svc.processMarketStateUpdate(tradeState)
            yield ()

            result.asserting { _ =>
              verify(brokerClient).find(settings.broker, NonEmptyList.one(state.currencyPair))
              verify(brokerClient).findEntryExecutions(settings.broker, state.currencyPair, targetPosition)
              verifyNoMoreInteractions(brokerClient)
              verify(orderStatusRepo).save(placedOpenOrder, OrderPlacementStatus.Success)
              verify(orderRepo).save(placedOpenOrder)
              disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placedOpenOrder))
            }
          }
        }
      }

      "do nothing when in long position and open-long rule is triggered" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val openLongRule = Rule(TradeAction.OpenLong, Rule.Condition.TrendIs(Direction.Upward))
        val settings     = Settings.trade.copy(strategy = TradeStrategy(List(openLongRule), Nil))
        when(settRepo.get(any[UserId])).thenReturnIO(settings)

        val result = for
          svc <- makeService(
            settRepo,
            orderRepo,
            orderStatusRepo,
            brokerClient,
            dataClient,
            disp,
            Processing.trades(settRepo)
          )
          _ <- svc.processMarketStateUpdate(state)
        yield ()

        result.asserting { res =>
          verify(settRepo).get(state.userId)
          verifyNoInteractions(orderRepo, brokerClient, dataClient)
          disp.submittedActions mustBe empty
          res mustBe ()
        }
      }

      unsuccessfulCloses.foreach { case (description, closeResult) =>
        s"hold only a market-closed rule exit after a $description close" in {
          val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val closeRule = Rule(TradeAction.ClosePosition, Rule.Condition.PositionIs(TradeOrder.Position.Buy))
          val settings  = Settings.trade.copy(strategy = TradeStrategy(Nil, List(closeRule)))
          val exitOrder = TradeOrder.Exit(state.currencyPair, Markets.priceRange.close)
          when(settRepo.get(any[UserId])).thenReturnIO(settings)
          when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(Trades.openedOrder))
          when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturn(IO.fromEither(closeResult))
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

          val result = for
            svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
            res <- svc.processMarketStateUpdate(state).attempt
          yield res

          result.asserting { res =>
            res mustBe closeResult.map(_ => ())
            verify(brokerClient).find(settings.broker, NonEmptyList.one(state.currencyPair))
            verify(brokerClient).submit(settings.broker, exitOrder)
            verifyNoMoreInteractions(brokerClient)
            closeResult match
              case Right(brokerResult) =>
                verify(orderStatusRepo).save(TradeOrderPlacement(Users.uid, exitOrder, settings.broker, now), brokerResult.status)
              case Left(_) => verifyNoInteractions(orderStatusRepo)
            verifyNoInteractions(orderRepo)
            disp.submittedActions mustBe Option
              .when(closeResult == Right(OrderPlacementResult.MarketClosed))(
                Action.StorePendingOrder(
                  Users.uid,
                  state.currencyPair,
                  signalled(TradeAction.ClosePosition, "market is closed", heldTrades)
                )
              )
              .toList
          }
        }
      }

      "propagate a rule exit price lookup error without creating a pending order" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val closeRule = Rule(TradeAction.ClosePosition, Rule.Condition.PositionIs(TradeOrder.Position.Buy))
        when(settRepo.get(any[UserId])).thenReturnIO(Settings.trade.copy(strategy = TradeStrategy(Nil, List(closeRule))))
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturn(IO.raiseError(new RuntimeException("Prices unavailable")))
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(Trades.openedOrder))

        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          res <- svc.processMarketStateUpdate(state).attempt
        yield res

        result.asserting { res =>
          res.left.map(_.getMessage) mustBe Left("Prices unavailable")
          verify(brokerClient, never).submit(any[BrokerParameters], any[TradeOrder])
          verifyNoInteractions(orderRepo, orderStatusRepo)
          disp.submittedActions mustBe empty
        }
      }

      "send the close signalled by a rule when the position cannot be read, and hold it for its account alone" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val closeRule = Rule(TradeAction.ClosePosition, Rule.Condition.PositionIs(TradeOrder.Position.Buy))
        val settings  = Settings.trade.copy(strategy = TradeStrategy(Nil, List(closeRule)))
        val exitOrder = TradeOrder.Exit(state.currencyPair, Markets.priceRange.close)
        when(settRepo.get(any[UserId])).thenReturnIO(settings)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
          .thenReturn(IO.raiseError(new RuntimeException("Positions unavailable")))
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(OrderPlacementResult.MarketClosed)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          _   <- svc.processMarketStateUpdate(state)
        yield ()

        result.asserting { _ =>
          verify(brokerClient).submit(settings.broker, exitOrder)
          disp.submittedActions mustBe List(
            Action.StorePendingOrder(Users.uid, state.currencyPair, signalled(TradeAction.ClosePosition, "market is closed"))
          )
        }
      }

      "hold a new entry when the broker reports the market closed" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val openLongRule = Rule(TradeAction.OpenLong, Rule.Condition.TrendIs(Direction.Upward))
        val settings     = Settings.trade.copy(strategy = TradeStrategy(List(openLongRule), Nil))
        val order        = settings.trading.toOrder(TradeOrder.Position.Buy, state.currencyPair, Markets.priceRange.close)
        when(settRepo.get(any[UserId])).thenReturnIO(settings)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(Nil)
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(OrderPlacementResult.MarketClosed)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          _   <- svc.processMarketStateUpdate(state.copy(currentPosition = None))
        yield ()

        result.asserting { _ =>
          verify(brokerClient).submit(settings.broker, order)
          verify(orderStatusRepo).save(TradeOrderPlacement(Users.uid, order, settings.broker, now), OrderPlacementStatus.MarketClosed)
          verifyNoInteractions(orderRepo)
          // Held with the candle and the configuration that signalled it, which is all it may be sent again under
          disp.submittedActions mustBe List(
            Action.StorePendingOrder(Users.uid, state.currencyPair, signalled(TradeAction.OpenLong, "market is closed"))
          )
        }
      }

      "drop a new entry that the broker cancels for any other reason" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val openLongRule = Rule(TradeAction.OpenLong, Rule.Condition.TrendIs(Direction.Upward))
        val settings     = Settings.trade.copy(strategy = TradeStrategy(List(openLongRule), Nil))
        val order        = settings.trading.toOrder(TradeOrder.Position.Buy, state.currencyPair, Markets.priceRange.close)
        when(settRepo.get(any[UserId])).thenReturnIO(settings)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(Nil)
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder]))
          .thenReturnIO(OrderPlacementResult.Cancelled("INSUFFICIENT_MARGIN"))
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          _   <- svc.processMarketStateUpdate(state.copy(currentPosition = None))
        yield ()

        result.asserting { _ =>
          verify(orderStatusRepo)
            .save(TradeOrderPlacement(Users.uid, order, settings.broker, now), OrderPlacementStatus.Cancelled("INSUFFICIENT_MARGIN"))
          verifyNoInteractions(orderRepo)
          disp.submittedActions mustBe empty
        }
      }

      List(TradeAction.ClosePosition, TradeAction.FlipToLong, TradeAction.FlipToShort).foreach { pendingAction =>
        s"not evaluate rules while a $pendingAction is pending" in {
          val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val closeRule = Rule(TradeAction.ClosePosition, Rule.Condition.PositionIs(TradeOrder.Position.Buy))
          val openRule  = Rule(TradeAction.OpenLong, Rule.Condition.TrendIs(Direction.Upward))
          val held      = signalled(pendingAction, "market is closed", heldTrades).copy(requestedAt = now.minusSeconds(60))
          when(settRepo.get(any[UserId])).thenReturnIO(Settings.trade.copy(strategy = TradeStrategy(List(openRule), List(closeRule))))

          val result = for
            svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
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
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val openLongRule = Rule(TradeAction.OpenLong, Rule.Condition.TrendIs(Direction.Upward))
        val settings     = Settings.trade.copy(strategy = TradeStrategy(List(openLongRule), Nil))
        val order        = settings.trading.toOrder(TradeOrder.Position.Buy, state.currencyPair, Markets.priceRange.close)
        val placedOrder  = TradeOrderPlacement(Users.uid, order, Trades.broker, now, List(Trades.execution), Some(filledPosition))
        val held         = signalled(TradeAction.OpenLong, "market is closed").copy(requestedAt = now.minusSeconds(60))
        when(settRepo.get(any[UserId])).thenReturnIO(settings)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
          .thenReturn(IO.pure(Nil), IO.pure(List(Trades.openedOrder)))
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(entryFill)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          _   <- svc.processMarketStateUpdate(state.copy(currentPosition = None, pendingOrder = Some(held)))
        yield ()

        result.asserting { _ =>
          verify(brokerClient).submit(settings.broker, order)
          disp.submittedActions mustBe List(Action.ProcessTradeOrderPlacement(placedOrder))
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
      val exitOrder   = TradeOrder.Exit(state.currencyPair, Markets.priceRange.close)
      val nextAttempt = Action.RetryPendingOrder(Users.uid, state.currencyPair, requestedAt, 4)
      val discard     = Action.DiscardPendingOrder(Users.uid, state.currencyPair, requestedAt)
      val newerCandle = Some(Markets.ts.plusSeconds(3600))

      // The order as the rules of `state` signalled it. Its exit is held for the trades of the position that was open then.
      def pending(action: TradeAction): PendingOrder =
        val order =
          PendingOrder(action, requestedAt, "market is closed", Trades.account, Nil, state.lastTimeStateCandle, state.configRevision)
        if order.hasExit then order.copy(tradeIds = heldTrades) else order

      def holding(action: TradeAction): MarketState = state.copy(pendingOrder = Some(pending(action)))

      // A placement made by a retry names the pending order that it was made for
      def settling(placement: TradeOrderPlacement): Action = Action.ProcessTradeOrderPlacement(placement, Some(requestedAt))

      List[(String, MarketState)](
        "no pending order"                            -> state,
        "an order that was requested at another time" ->
          state.copy(pendingOrder = Some(pending(TradeAction.ClosePosition).copy(requestedAt = requestedAt.plusSeconds(1))))
      ).foreach { case (description, current) =>
        s"stop when the state holds $description" in {
          val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks

          val result = for
            svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
            _   <- svc.retryPendingOrder(current, requestedAt, 3)
          yield ()

          result.asserting { _ =>
            verifyNoInteractions(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient)
            disp.submittedActions mustBe empty
          }
        }
      }

      List[(OrderPlacementResult, List[OpenedTradeOrder])](
        exitFill                        -> List(Trades.openedOrder),
        OrderPlacementResult.NoPosition -> Nil
      ).foreach { case (closeResult, position) =>
        s"publish the exit for its pending order and stop once the broker returns ${closeResult.status}" in {
          val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val placedExit = TradeOrderPlacement(Users.uid, exitOrder, settings.broker, now, closeResult.executions)
          when(settRepo.get(any[UserId])).thenReturnIO(settings)
          when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(position)
          when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(closeResult)
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
          when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

          val result = for
            svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
            _   <- svc.retryPendingOrder(holding(TradeAction.ClosePosition), requestedAt, 3)
          yield ()

          result.asserting { _ =>
            verify(brokerClient).find(settings.broker, NonEmptyList.one(state.currencyPair))
            verify(brokerClient).submit(settings.broker, exitOrder)
            verifyNoMoreInteractions(brokerClient)
            verify(orderStatusRepo).save(placedExit, closeResult.status)
            if closeResult == exitFill then verify(orderRepo).save(placedExit) else verifyNoInteractions(orderRepo)
            // The write that applies the placement to the market state also removes the pending order that it names
            disp.submittedActions mustBe List(settling(placedExit))
          }
        }
      }

      unsuccessfulCloses.foreach { case (description, closeResult) =>
        s"handle another $description close of a market-closed order" in {
          val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          when(settRepo.get(any[UserId])).thenReturnIO(settings)
          when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(Trades.openedOrder))
          when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturn(IO.fromEither(closeResult))
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

          val result = for
            svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
            res <- svc.retryPendingOrder(holding(TradeAction.ClosePosition), requestedAt, 3).attempt
          yield res

          result.asserting { res =>
            res mustBe Right(())
            verify(brokerClient).submit(settings.broker, exitOrder)
            verifyNoInteractions(orderRepo)
            closeResult match
              case Right(OrderPlacementResult.Cancelled(_) | OrderPlacementResult.Pending(_)) =>
                verify(orderStatusRepo).save(
                  TradeOrderPlacement(Users.uid, exitOrder, settings.broker, now),
                  closeResult.toOption.get.status
                )
                disp.submittedActions mustBe List(discard)
              case _ =>
                verifyNoInteractions(orderStatusRepo)
                disp.submittedActions mustBe List(nextAttempt)
          }
        }
      }

      "dispatch the next attempt when the trade settings cannot be read" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(settRepo.get(any[UserId])).thenReturn(IO.raiseError(new RuntimeException("Settings unavailable")))

        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          res <- svc.retryPendingOrder(holding(TradeAction.ClosePosition), requestedAt, 3).attempt
        yield res

        result.asserting { res =>
          res mustBe Right(())
          verifyNoInteractions(brokerClient, dataClient, orderRepo, orderStatusRepo)
          disp.submittedActions mustBe List(nextAttempt)
        }
      }

      "send a pending exit again under a strategy that no longer loads" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val placedExit = TradeOrderPlacement(Users.uid, exitOrder, settings.broker, now, List(exitExecution))
        val invalid    = Processing.runtime(_ => IO.raiseError(AppError.FailedValidation("Invalid strategy")))
        when(settRepo.get(any[UserId])).thenReturnIO(settings)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(Trades.openedOrder))
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(exitFill)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, invalid)
          _   <- svc.retryPendingOrder(holding(TradeAction.ClosePosition), requestedAt, 3)
          _   <- svc.retryPendingOrder(holding(TradeAction.FlipToShort), requestedAt, 3)
        yield ()

        result.asserting { _ =>
          // The flip is sent as a close only: its entry belongs to a strategy that can no longer be read
          verify(brokerClient, times(2)).find(settings.broker, NonEmptyList.one(state.currencyPair))
          verify(brokerClient, times(2)).submit(settings.broker, exitOrder)
          verifyNoMoreInteractions(brokerClient)
          disp.submittedActions mustBe List.fill(2)(settling(placedExit))
        }
      }

      List[(String, List[String])](
        "is made of other trades"        -> List("51"),
        "has trades added to it"         -> (heldTrades :+ "51"),
        "is reported without its trades" -> Nil
      ).foreach { case (description, trades) =>
        List(TradeAction.ClosePosition, TradeAction.FlipToShort).foreach { action =>
          s"discard a pending $action instead of closing a position that $description" in {
            val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
            when(settRepo.get(any[UserId])).thenReturnIO(settings)
            when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
            when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
              .thenReturnIO(List(Trades.openedOrder.copy(tradeIds = trades)))

            val result = for
              svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
              _   <- svc.retryPendingOrder(holding(action), requestedAt, 3)
            yield ()

            result.asserting { _ =>
              verify(brokerClient).find(settings.broker, NonEmptyList.one(state.currencyPair))
              verifyNoMoreInteractions(brokerClient)
              verifyNoInteractions(orderRepo, orderStatusRepo)
              disp.submittedActions mustBe List(discard)
            }
          }
        }
      }

      "send a pending exit for the trades that are left of its position" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val placedExit = TradeOrderPlacement(Users.uid, exitOrder, settings.broker, now, List(exitExecution))
        val held       = pending(TradeAction.ClosePosition).copy(tradeIds = List("41", "43"))
        when(settRepo.get(any[UserId])).thenReturnIO(settings)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(Trades.openedOrder))
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(exitFill)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          _   <- svc.retryPendingOrder(state.copy(pendingOrder = Some(held)), requestedAt, 3)
        yield ()

        result.asserting { _ =>
          verify(brokerClient).submit(settings.broker, exitOrder)
          disp.submittedActions mustBe List(settling(placedExit))
        }
      }

      List(TradeAction.ClosePosition, TradeAction.FlipToShort).foreach { action =>
        s"not send a pending $action that is held for particular trades while the position cannot be read" in {
          val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          when(settRepo.get(any[UserId])).thenReturnIO(settings)
          when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
            .thenReturn(IO.raiseError(new RuntimeException("Positions unavailable")))

          val result = for
            svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
            _   <- svc.retryPendingOrder(holding(action), requestedAt, 3)
          yield ()

          result.asserting { _ =>
            verify(brokerClient, never).submit(any[BrokerParameters], any[TradeOrder])
            verifyNoInteractions(orderRepo, orderStatusRepo)
            disp.submittedActions mustBe List(nextAttempt)
          }
        }
      }

      List[(String, IO[List[OpenedTradeOrder]])](
        "cannot be read"        -> IO.raiseError(new RuntimeException("Positions unavailable")),
        "is made of any trades" -> IO.pure(List(Trades.openedOrder.copy(tradeIds = List("51"))))
      ).foreach { case (description, position) =>
        s"send a pending exit that is held for its account alone when the position $description" in {
          val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val placedExit = TradeOrderPlacement(Users.uid, exitOrder, settings.broker, now, List(exitExecution))
          val held       = pending(TradeAction.ClosePosition).copy(tradeIds = Nil)
          when(settRepo.get(any[UserId])).thenReturnIO(settings)
          when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturn(position)
          when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(exitFill)
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
          when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

          val result = for
            svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
            _   <- svc.retryPendingOrder(state.copy(pendingOrder = Some(held)), requestedAt, 3)
          yield ()

          result.asserting { _ =>
            verify(brokerClient).submit(settings.broker, exitOrder)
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
            val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
            when(settRepo.get(any[UserId])).thenReturnIO(settings.copy(broker = configured))

            val result = for
              svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
              _   <- svc.retryPendingOrder(holding(action), requestedAt, 3)
            yield ()

            result.asserting { _ =>
              verifyNoInteractions(brokerClient, dataClient, orderRepo, orderStatusRepo)
              disp.submittedActions mustBe List(discard)
            }
          }
        }
      }

      "send a pending exit with the credentials that its account has now" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val rotated                                                                = BrokerParameters.Oanda("rotated-key", true, "account")
        val placedExit = TradeOrderPlacement(Users.uid, exitOrder, rotated, now, List(exitExecution))
        when(settRepo.get(any[UserId])).thenReturnIO(settings.copy(broker = rotated))
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(Trades.openedOrder))
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(exitFill)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          _   <- svc.retryPendingOrder(holding(TradeAction.ClosePosition), requestedAt, 3)
        yield ()

        result.asserting { _ =>
          verify(brokerClient).find(rotated, NonEmptyList.one(state.currencyPair))
          verify(brokerClient).submit(rotated, exitOrder)
          disp.submittedActions mustBe List(settling(placedExit))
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

        List[(OrderPlacementResult, List[OpenedTradeOrder])](
          exitFill                        -> List(heldPosition),
          OrderPlacementResult.NoPosition -> Nil
        ).foreach { case (closeResult, position) =>
          s"open the $targetPosition side of a held $flipAction once its close returns ${closeResult.status}" in {
            val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
            val placedExit = TradeOrderPlacement(Users.uid, exitOrder, settings.broker, now, closeResult.executions)
            val placedOpen =
              TradeOrderPlacement(
                Users.uid,
                openOrder,
                settings.broker,
                now,
                List(Trades.execution),
                Some(BrokerPosition.from(openedOrder))
              )
            when(settRepo.get(any[UserId])).thenReturnIO(settings)
            when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
            when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
              .thenReturn(IO.pure(position), IO.pure(List(openedOrder)))
            when(brokerClient.submit(settings.broker, exitOrder)).thenReturnIO(closeResult)
            when(brokerClient.submit(settings.broker, openOrder)).thenReturnIO(entryFill)
            when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
            when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

            val result = for
              svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
              _   <- svc.retryPendingOrder(flipping, requestedAt, 3)
            yield ()

            result.asserting { _ =>
              verify(brokerClient).submit(settings.broker, exitOrder)
              verify(brokerClient).submit(settings.broker, openOrder)
              // A flip whose close already went through finds no position on every later attempt, which is not recorded each time
              if closeResult == exitFill then verify(orderStatusRepo).save(placedExit, OrderPlacementStatus.Success)
              else verify(orderStatusRepo, never).save(placedExit, OrderPlacementStatus.NoPosition)
              verify(orderStatusRepo).save(placedOpen, OrderPlacementStatus.Success)
              verify(orderRepo).save(placedOpen)
              disp.submittedActions mustBe List(settling(placedOpen))
            }
          }
        }

        s"keep a held $flipAction pending while the market is still closed for its entry" in {
          val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          when(settRepo.get(any[UserId])).thenReturnIO(settings)
          when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(Nil)
          when(brokerClient.submit(settings.broker, exitOrder)).thenReturnIO(OrderPlacementResult.NoPosition)
          when(brokerClient.submit(settings.broker, openOrder)).thenReturnIO(OrderPlacementResult.MarketClosed)

          val result = for
            svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
            _   <- svc.retryPendingOrder(flipping, requestedAt, 3)
          yield ()

          result.asserting { _ =>
            verify(brokerClient).submit(settings.broker, openOrder)
            verifyNoInteractions(orderRepo, orderStatusRepo)
            disp.submittedActions mustBe List(nextAttempt)
          }
        }

        List[(String, MarketState)](
          "after the configuration has changed" -> flipping.copy(configRevision = Some(1L)),
          "once the state has a newer candle"   -> flipping.copy(lastTimeStateCandle = newerCandle)
        ).foreach { case (description, current) =>
          s"send only the close of a held $flipAction $description" in {
            val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
            val placedExit = TradeOrderPlacement(Users.uid, exitOrder, settings.broker, now, List(exitExecution))
            when(settRepo.get(any[UserId])).thenReturnIO(settings)
            when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
            when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(heldPosition))
            when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(exitFill)
            when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
            when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

            val result = for
              svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
              _   <- svc.retryPendingOrder(current, requestedAt, 3)
            yield ()

            result.asserting { _ =>
              verify(brokerClient).find(settings.broker, NonEmptyList.one(state.currencyPair))
              verify(brokerClient).submit(settings.broker, exitOrder)
              verifyNoMoreInteractions(brokerClient)
              disp.submittedActions mustBe List(settling(placedExit))
            }
          }
        }

        s"dispatch the next attempt of a held $flipAction, sending nothing, when the configuration cannot be read" in {
          val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val unreadable = Processing.runtime(_ => IO.raiseError(new RuntimeException("Configuration unavailable")))
          when(settRepo.get(any[UserId])).thenReturnIO(settings)

          val result = for
            svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, unreadable)
            _   <- svc.retryPendingOrder(flipping, requestedAt, 3)
          yield ()

          result.asserting { _ =>
            // Reducing the flip to its close would lose an entry that may still be valid
            verifyNoInteractions(brokerClient, dataClient, orderRepo, orderStatusRepo)
            disp.submittedActions mustBe List(nextAttempt)
          }
        }

        s"record the $targetPosition side of a held $flipAction that is open at the broker but not in the state" in {
          val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val filledOrder = TradeOrder.Enter(targetPosition, state.currencyPair, openedOrder.openPrice, openedOrder.volume)
          val recovered   =
            TradeOrderPlacement(
              Users.uid,
              filledOrder,
              settings.broker,
              now,
              List(Trades.execution),
              Some(BrokerPosition.from(openedOrder))
            )
          when(settRepo.get(any[UserId])).thenReturnIO(settings)
          when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(openedOrder))
          when(brokerClient.findEntryExecutions(any[BrokerParameters], any[CurrencyPair], any[TradeOrder.Position]))
            .thenReturnIO(List(Trades.execution))
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
          when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

          val result = for
            svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
            _   <- svc.retryPendingOrder(flipping, requestedAt, 3)
          yield ()

          result.asserting { _ =>
            verify(brokerClient, never).submit(any[BrokerParameters], any[TradeOrder])
            verify(orderStatusRepo).save(recovered, OrderPlacementStatus.Success)
            verify(orderRepo).save(recovered)
            disp.submittedActions mustBe List(settling(recovered))
          }
        }

        s"discard a held $flipAction whose $targetPosition side the state already holds" in {
          val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val flipped = flipping.copy(currentPosition = state.currentPosition.map(_.copy(position = targetPosition)))
          when(settRepo.get(any[UserId])).thenReturnIO(settings)
          when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(openedOrder))

          val result = for
            svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
            _   <- svc.retryPendingOrder(flipped, requestedAt, 3)
          yield ()

          result.asserting { _ =>
            verify(brokerClient).find(settings.broker, NonEmptyList.one(state.currencyPair))
            verifyNoMoreInteractions(brokerClient)
            // Recording the position again would add a second order for the same entry
            verifyNoInteractions(orderRepo, orderStatusRepo)
            disp.submittedActions mustBe List(discard)
          }
        }
      }

      List(TradeAction.FlipToLong, TradeAction.FlipToShort).foreach { action =>
        s"recover a filled $action after saving its entry fails during a retry" in {
          val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          val target     = if action == TradeAction.FlipToLong then TradeOrder.Position.Buy else TradeOrder.Position.Sell
          val initial    = if target == TradeOrder.Position.Buy then TradeOrder.Position.Sell else TradeOrder.Position.Buy
          val flipping   = holding(action).copy(currentPosition = state.currentPosition.map(_.copy(position = initial)))
          val opened     = Trades.openedOrder.copy(position = target, tradeIds = List("new-trade"))
          val openOrder  = settings.trading.toOrder(target, state.currencyPair, Markets.priceRange.close)
          val placedExit = TradeOrderPlacement(Users.uid, exitOrder, settings.broker, now, List(exitExecution))
          val placedOpen =
            TradeOrderPlacement(Users.uid, openOrder, settings.broker, now, List(Trades.execution), Some(BrokerPosition.from(opened)))
          when(settRepo.get(any[UserId])).thenReturnIO(settings)
          when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
          when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
            .thenReturn(IO.pure(List(Trades.openedOrder.copy(position = initial))), IO.pure(List(opened)))
          when(brokerClient.findEntryExecutions(any[BrokerParameters], any[CurrencyPair], any[TradeOrder.Position]))
            .thenReturnIO(List(Trades.execution))
          when(brokerClient.submit(settings.broker, exitOrder)).thenReturnIO(exitFill)
          when(brokerClient.submit(settings.broker, openOrder)).thenReturnIO(entryFill)
          when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
          when(orderRepo.save(placedExit)).thenReturnUnit
          when(orderRepo.save(placedOpen)).thenReturn(IO.raiseError(new RuntimeException("Entry could not be saved")), IO.unit)

          (for
            svc          <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
            _            <- svc.retryPendingOrder(flipping, requestedAt, 3)
            afterFailure <- IO(disp.submittedActions.toList)
            _            <- svc.retryPendingOrder(flipping, requestedAt, 4)
          yield afterFailure).asserting { afterFailure =>
            // No exit placement may clear the pending flip while its filled entry still needs recording.
            afterFailure mustBe List(nextAttempt)
            verify(brokerClient).submit(settings.broker, exitOrder)
            verify(brokerClient).submit(settings.broker, openOrder)
            verify(orderRepo, times(2)).save(placedOpen)
            disp.submittedActions mustBe List(nextAttempt, settling(placedOpen))
          }
        }
      }

      "send a held entry again and publish it for its pending order once it fills" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val order       = settings.trading.toOrder(TradeOrder.Position.Buy, state.currencyPair, Markets.priceRange.close)
        val placedOrder = TradeOrderPlacement(Users.uid, order, settings.broker, now, List(Trades.execution), Some(filledPosition))
        when(settRepo.get(any[UserId])).thenReturnIO(settings)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]]))
          .thenReturn(IO.pure(Nil), IO.pure(List(Trades.openedOrder)))
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(entryFill)
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          _   <- svc.retryPendingOrder(holding(TradeAction.OpenLong).copy(currentPosition = None), requestedAt, 3)
        yield ()

        result.asserting { _ =>
          verify(brokerClient).submit(settings.broker, order)
          verify(orderStatusRepo).save(placedOrder, OrderPlacementStatus.Success)
          verify(orderRepo).save(placedOrder)
          disp.submittedActions mustBe List(settling(placedOrder))
        }
      }

      "keep a held entry pending while the market is still closed" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(settRepo.get(any[UserId])).thenReturnIO(settings)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(Nil)
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder])).thenReturnIO(OrderPlacementResult.MarketClosed)

        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          _   <- svc.retryPendingOrder(holding(TradeAction.OpenLong).copy(currentPosition = None), requestedAt, 3)
        yield ()

        result.asserting { _ =>
          verifyNoInteractions(orderRepo, orderStatusRepo)
          disp.submittedActions mustBe List(nextAttempt)
        }
      }

      "discard a held entry that the broker now cancels for another reason" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val order = settings.trading.toOrder(TradeOrder.Position.Buy, state.currencyPair, Markets.priceRange.close)
        when(settRepo.get(any[UserId])).thenReturnIO(settings)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(Nil)
        when(brokerClient.submit(any[BrokerParameters], any[TradeOrder]))
          .thenReturnIO(OrderPlacementResult.Cancelled("INSUFFICIENT_MARGIN"))
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit

        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          _   <- svc.retryPendingOrder(holding(TradeAction.OpenLong).copy(currentPosition = None), requestedAt, 3)
        yield ()

        result.asserting { _ =>
          verify(orderStatusRepo)
            .save(TradeOrderPlacement(Users.uid, order, settings.broker, now), OrderPlacementStatus.Cancelled("INSUFFICIENT_MARGIN"))
          verifyNoInteractions(orderRepo)
          // No placement comes of a cancelled entry, so nothing else would take the order off the state
          disp.submittedActions mustBe List(discard)
        }
      }

      List[(String, MarketState)](
        "after its indicators have changed" -> holding(TradeAction.OpenLong).copy(sources = Processing.sources - IndicatorId.Trend),
        "after the configuration revision has changed" -> holding(TradeAction.OpenLong).copy(configRevision = Some(1L)),
        "once the state has a newer candle"            -> holding(TradeAction.OpenLong).copy(lastTimeStateCandle = newerCandle)
      ).foreach { case (description, current) =>
        s"discard a held entry $description" in {
          val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
          when(settRepo.get(any[UserId])).thenReturnIO(settings)

          val result = for
            svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
            _   <- svc.retryPendingOrder(current.copy(currentPosition = None), requestedAt, 3)
          yield ()

          result.asserting { _ =>
            verifyNoInteractions(brokerClient, dataClient, orderRepo, orderStatusRepo)
            disp.submittedActions mustBe List(discard)
          }
        }
      }

      "discard a held entry under a strategy that no longer loads" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val invalid = Processing.runtime(_ => IO.raiseError(AppError.FailedValidation("Invalid strategy")))
        when(settRepo.get(any[UserId])).thenReturnIO(settings)

        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, invalid)
          _   <- svc.retryPendingOrder(holding(TradeAction.OpenLong).copy(currentPosition = None), requestedAt, 3)
        yield ()

        result.asserting { _ =>
          verifyNoInteractions(brokerClient, dataClient, orderRepo, orderStatusRepo)
          disp.submittedActions mustBe List(discard)
        }
      }

      "dispatch the next attempt of a held entry when the configuration cannot be read" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val unreadable = Processing.runtime(_ => IO.raiseError(new RuntimeException("Configuration unavailable")))
        when(settRepo.get(any[UserId])).thenReturnIO(settings)

        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, unreadable)
          _   <- svc.retryPendingOrder(holding(TradeAction.OpenLong).copy(currentPosition = None), requestedAt, 3)
        yield ()

        result.asserting { _ =>
          // The entry may still be valid, so it is neither sent unchecked nor given up
          verifyNoInteractions(brokerClient, dataClient, orderRepo, orderStatusRepo)
          disp.submittedActions mustBe List(nextAttempt)
        }
      }

      "record a held entry that is open at the broker but not in the state" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        val opened                                                                 = Trades.openedOrder
        val filledOrder = TradeOrder.Enter(opened.position, state.currencyPair, opened.openPrice, opened.volume)
        val recovered   = TradeOrderPlacement(Users.uid, filledOrder, settings.broker, now, List(Trades.execution), Some(filledPosition))
        when(settRepo.get(any[UserId])).thenReturnIO(settings)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(opened))
        when(brokerClient.findEntryExecutions(any[BrokerParameters], any[CurrencyPair], any[TradeOrder.Position]))
          .thenReturnIO(List(Trades.execution))
        when(orderStatusRepo.save(any[TradeOrderPlacement], any[OrderPlacementStatus])).thenReturnUnit
        when(orderRepo.save(any[TradeOrderPlacement])).thenReturnUnit

        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          _   <- svc.retryPendingOrder(holding(TradeAction.OpenLong).copy(currentPosition = None), requestedAt, 3)
        yield ()

        result.asserting { _ =>
          verify(brokerClient, never).submit(any[BrokerParameters], any[TradeOrder])
          verify(orderRepo).save(recovered)
          disp.submittedActions mustBe List(settling(recovered))
        }
      }

      "discard a held entry whose position the state already holds" in {
        val (settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp) = mocks
        when(settRepo.get(any[UserId])).thenReturnIO(settings)
        when(dataClient.latestPrice(any[CurrencyPair])).thenReturnIO(Markets.priceRange)
        when(brokerClient.find(any[BrokerParameters], any[NonEmptyList[CurrencyPair]])).thenReturnIO(List(Trades.openedOrder))

        val result = for
          svc <- makeService(settRepo, orderRepo, orderStatusRepo, brokerClient, dataClient, disp, Processing.trades(settRepo))
          _   <- svc.retryPendingOrder(holding(TradeAction.OpenLong), requestedAt, 3)
        yield ()

        result.asserting { _ =>
          verify(brokerClient).find(settings.broker, NonEmptyList.one(state.currencyPair))
          verifyNoMoreInteractions(brokerClient)
          verifyNoInteractions(orderRepo, orderStatusRepo)
          disp.submittedActions mustBe List(discard)
        }
      }
    }
  }

  private def makeService(
      settings: TradeSettingsRepository[IO],
      orders: TradeOrderRepository[IO],
      statuses: OrderStatusRepository[IO],
      broker: BrokerClient[IO],
      data: MarketDataClient[IO],
      dispatcher: ActionDispatcher[IO],
      runtime: StrategyRuntime[IO]
  )(using Clock[IO]): IO[TradeService[IO]] =
    TradeService.make[IO](
      settings,
      orders,
      statuses,
      broker,
      data,
      dispatcher,
      runtime
    )

  def mocks: (
      TradeSettingsRepository[IO],
      TradeOrderRepository[IO],
      OrderStatusRepository[IO],
      BrokerClient[IO],
      MarketDataClient[IO],
      MockActionDispatcher[IO]
  ) =
    (
      mock[TradeSettingsRepository[IO]],
      mock[TradeOrderRepository[IO]],
      mock[OrderStatusRepository[IO]],
      mock[BrokerClient[IO]],
      mock[MarketDataClient[IO]],
      MockActionDispatcher[IO]
    )
}
