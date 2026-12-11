package currexx.backtest.services

import cats.effect.Temporal
import cats.syntax.flatMap.*
import cats.syntax.foldable.*
import cats.syntax.functor.*
import cats.syntax.traverse.*
import currexx.backtest.{OrderStats, OrderStatsCollector, RiskSettings, TestSettings}
import currexx.core.common.action.{Action, ActionDispatcher}
import currexx.core.common.http.SearchParams
import currexx.core.common.logging.Logger
import currexx.core.market.MarketService
import currexx.core.settings.{StrategyConfiguration, StrategyRuntime}
import currexx.domain.user.UserId
import currexx.core.signal.{SignalDetector, SignalService}
import currexx.core.trade.{TradeOrderPlacement, TradeService}
import currexx.domain.market.{CurrencyPair, MarketTimeSeriesData}
import fs2.Pipe

final class TestServices[F[_]] private (
    private val signalService: SignalService[F],
    private val marketService: MarketService[F],
    private val tradeService: TradeService[F],
    private val appState: ApplicationState[F]
)(using
    F: Temporal[F]
) {

  def reset(newSettings: TestSettings): F[Unit] =
    appState.reset(newSettings)

  private def collectPendingActions(pf: PartialFunction[Action, F[Unit]]): F[Unit] =
    for
      actions <- appState.dispatcherQueue.tryTakeN(None)
      _       <- actions.collect(pf).sequence
    yield ()

  def processMarketData(signalDetector: SignalDetector): Pipe[F, MarketTimeSeriesData, Unit] =
    _.zipWithPrevious.evalMap {
      case (None, _) =>
        // The first window only primes the simulator; there is no next-bar fill for it yet.
        F.unit

      case (Some(signalData), currentData) => processBar(signalData, ExecutionInput.from(signalData, currentData), signalDetector)
    }

  // The signal bar's orders fill at the open of the execution bar. When the market closed in between, the signal bar is
  // evaluated at its own end, where the broker refuses its orders, and the orders that were held are sent at the reopen.
  private[services] def processBar(
      signalData: MarketTimeSeriesData,
      current: ExecutionInput,
      signalDetector: SignalDetector
  ): F[Unit] =
    current.closure match
      case None          => appState.prepareExecution(current) >> processSignalBar(signalData, signalDetector)
      case Some(closure) =>
        for
          _ <- appState.prepareClosure(closure)
          _ <- processSignalBar(signalData, signalDetector)
          _ <- appState.prepareExecution(current)
          _ <- sendPendingOrder(signalData.currencyPair)
        yield ()

  private def processSignalBar(signalData: MarketTimeSeriesData, signalDetector: SignalDetector): F[Unit] =
    for
      userId <- appState.userIdRef.get
      _      <- signalService.processMarketData(userId, signalData, signalDetector)
      _      <- collectPendingActions { case Action.ProcessSignals(uid, cp, batch) =>
        marketService.processSignals(uid, cp, batch)
      }
      _ <- collectPendingActions { case Action.ProcessMarketStateUpdate(uid, cp) =>
        marketService.getState(uid, cp).flatMap(tradeService.processMarketStateUpdate)
      }
      _ <- collectPendingActions {
        case Action.ProcessTradeOrderPlacement(top, settles) => marketService.processTradeOrderPlacement(top, settles)
        // Only a closed market leaves an order unplaced here: with the market open every order fills
        case Action.StorePendingOrder(uid, cp, order) => marketService.storePendingOrder(uid, cp, order)
      }
    yield ()

  // Stands in for the retries of the live application, whose next attempt after the reopen is the one that goes through
  private def sendPendingOrder(cp: CurrencyPair): F[Unit] =
    for
      userId <- appState.userIdRef.get
      state  <- marketService.getState(userId, cp)
      _      <- state.pendingOrder.traverse_(order => tradeService.retryPendingOrder(state, order.requestedAt, attempt = 1))
      _      <- collectPendingActions {
        case Action.ProcessTradeOrderPlacement(top, settles)    => marketService.processTradeOrderPlacement(top, settles)
        case Action.DiscardPendingOrder(uid, pair, requestedAt) => marketService.discardPendingOrder(uid, pair, requestedAt)
      }
    yield ()

  def getOrderStats(riskSettings: RiskSettings = RiskSettings()): F[OrderStats] =
    for
      orders     <- loadAllOrders
      marks      <- appState.marketMarksRef.get
      dataWindow <- appState.dataWindowRef.get
      stats      <- F.fromEither(
        OrderStatsCollector.collect(
          orders.map(order => order.copy(time = appState.accountingTime(order.time))),
          marks.reverse,
          riskSettings,
          dataWindow
        )
      )
    yield stats

  private def loadAllOrders: F[List[TradeOrderPlacement]] =
    appState.userIdRef.get.flatMap(userId => tradeService.getAllOrders(userId, SearchParams(None, None, None)))

  def getAllOrders: F[List[TradeOrderPlacement]] = loadAllOrders
}

object TestServices:
  def make[F[_]: Temporal](settings: TestSettings): F[TestServices[F]] =
    given Logger[F] = Logger.noop[F]
    for
      appState   <- ApplicationState.make[F](settings)
      dispatcher <- ActionDispatcher.make[F](appState.dispatcherQueue)

      runtime = new StrategyRuntime[F]:
        def load(uid: UserId): F[StrategyConfiguration] = appState.configurationRef.get

      clock = TestClock[F](appState.clockRef)

      market <- MarketService.make[F](
        stateRepo = TestMarketStateRepository[F](appState.marketStateRef)(using Temporal[F], clock),
        dispatcher = dispatcher,
        runtime = runtime
      )

      clients = TestClients[F](
        TestBrokerClient[F](clock, appState.brokerPositionsRef, appState.marketOpenRef),
        TestMarketDataClient[F](appState.dataRef)
      )

      trade <- TradeService.make[F](
        settingsRepo = new TestTradeSettingsRepository[F](appState.tradeSettingsRef),
        orderRepository = new TestTradeOrderRepository[F](appState.tradeOrdersRef),
        orderStatusRepository = new TestOrderStatusRepository[F](),
        clients.broker,
        clients.data,
        dispatcher,
        runtime
      )(using
        Temporal[F],
        clock
      )

      signal <- SignalService.make[F](TestSignalRepository[F], runtime, dispatcher)(using Temporal[F], clock)
    yield TestServices[F](signal, market, trade, appState)
