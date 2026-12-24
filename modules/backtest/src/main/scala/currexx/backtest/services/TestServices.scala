package currexx.backtest.services

import cats.effect.Temporal
import cats.syntax.flatMap.*
import cats.syntax.foldable.*
import cats.syntax.functor.*
import currexx.backtest.{DataWindow, MarketMarks, OrderStats, OrderStatsCollector, RiskSettings, TestSettings}
import currexx.core.common.action.Action
import currexx.core.common.http.SearchParams
import currexx.core.common.logging.Logger
import currexx.core.market.{MarketService, MarketState}
import currexx.core.settings.{StrategyConfiguration, StrategyRuntime, TradeSettings}
import currexx.core.signal.{SignalDetector, SignalService}
import currexx.core.trade.{PendingSettlement, RetryResult, TradeOrderPlacement, TradeService}
import currexx.domain.errors.AppError
import currexx.domain.market.{CurrencyPair, MarketTimeSeriesData}
import currexx.domain.user.UserId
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

  private def processPendingActions(process: Action => F[Unit]): F[Unit] =
    appState.pendingActionsRef.getAndSet(Nil).flatMap {
      case Nil           => F.unit
      case action :: Nil => process(action)
      case newestFirst   => newestFirst.reverse.traverse_(process)
    }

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
    processBar(signalData, current, signalDetector, appState.prepareExecution(current))

  /** A bar of a prepared period, whose marks and window are known beforehand. */
  private[services] def processPreparedBar(
      signalData: MarketTimeSeriesData,
      current: ExecutionInput,
      signalDetector: SignalDetector
  ): F[Unit] =
    processBar(signalData, current, signalDetector, appState.stageExecution(current))

  private def processBar(
      signalData: MarketTimeSeriesData,
      current: ExecutionInput,
      signalDetector: SignalDetector,
      stage: F[Unit]
  ): F[Unit] =
    current.closure match
      case None          => stage >> processSignalBar(signalData, signalDetector)
      case Some(closure) =>
        for
          _ <- appState.prepareClosure(closure)
          _ <- processSignalBar(signalData, signalDetector)
          _ <- stage
          _ <- sendPendingOrder(signalData.currencyPair)
        yield ()

  private def processSignalBar(signalData: MarketTimeSeriesData, signalDetector: SignalDetector): F[Unit] =
    for
      userId <- appState.userIdRef.get
      _      <- signalService.processMarketData(userId, signalData, signalDetector)
      _      <- processPendingActions {
        case Action.ProcessSignals(uid, cp, batch) =>
          marketService
            .processSignals(uid, cp, batch)
            .flatMap(_.traverse_(state => tradeService.processMarketStateUpdate(state).flatMap(_.traverse_(applyOrder))))
        case _ => F.unit
      }
    yield ()

  private def applyOrder(action: Action.StateUpdate): F[Unit] = action match {
    case Action.ProcessTradeOrderPlacement(top, settlement) => marketService.processTradeOrderPlacement(top, settlement)
    case Action.StorePendingOrder(uid, cp, order)           => marketService.storePendingOrder(uid, cp, order)
  }

  // Stands in for the retries of the live application, whose next attempt after the reopen is the one that goes through
  private def sendPendingOrder(cp: CurrencyPair): F[Unit] =
    for
      userId <- appState.userIdRef.get
      state  <- marketService.getState(userId, cp)
      _      <- state.pendingOrder.traverse_ { order =>
        tradeService.retryPendingOrder(state, order.requestedAt).flatMap {
          case RetryResult.Settled(placement) =>
            marketService.processTradeOrderPlacement(placement, PendingSettlement.Settled(order.requestedAt))
          case RetryResult.Discard =>
            marketService.discardPendingOrder(userId, cp, order.requestedAt)
          case RetryResult.MarketClosed | RetryResult.NothingToRetry =>
            F.unit
        }
      }
    yield ()

  def getOrderStats(riskSettings: RiskSettings = RiskSettings()): F[OrderStats] =
    for
      orders     <- getAccountedOrders
      marks      <- appState.marketMarksRef.get
      dataWindow <- appState.dataWindowRef.get
      stats      <- F.fromEither(OrderStatsCollector.collect(orders, marks.reverse, riskSettings, dataWindow))
    yield stats

  private[services] def getOrderStats(marks: MarketMarks, dataWindow: DataWindow): F[OrderStats] =
    getAccountedOrders.flatMap(orders => F.fromEither(OrderStatsCollector.collect(orders, marks, RiskSettings(), Some(dataWindow))))

  private def getAccountedOrders: F[List[TradeOrderPlacement]] =
    getAllOrders.map {
      _.map { order =>
        // Use the broker fill timestamp so a reversal entry whose placement time advances by 1ms still accounts at the bar open.
        val fillTime = order.executions.map(_.time).minOption.getOrElse(order.time)
        order.copy(time = appState.accountingTime(fillTime))
      }
    }

  def getAllOrders: F[List[TradeOrderPlacement]] =
    appState.userIdRef.get.flatMap(userId => tradeService.getAllOrders(userId, SearchParams(None, None, None)))

  // What the strategy currently believes about the market, for tests that replay data bar by bar
  private[backtest] def marketState: F[MarketState] = appState.marketStateRef.get
}

object TestServices:
  def make[F[_]: Temporal](settings: TestSettings): F[TestServices[F]] =
    given Logger[F] = Logger.noop[F]
    for
      appState <- ApplicationState.make[F](settings)
      dispatcher = TestActionDispatcher[F](appState.pendingActionsRef)

      runtime = new StrategyRuntime[F]:
        def load(uid: UserId): F[StrategyConfiguration]      = appState.configurationRef.get
        def loadTradeSettings(uid: UserId): F[TradeSettings] =
          load(uid).flatMap(config => Temporal[F].fromOption(config.trade, AppError.NotSetup("Trade")))

      clock = TestClock[F](appState.clockRef)

      market <- MarketService.make[F](
        stateRepo = TestMarketStateRepository[F](appState.marketStateRef)(using Temporal[F], clock),
        dispatcher = dispatcher,
        runtime = runtime
      )

      trade <- TradeService.make[F](
        orderRepository = new TestTradeOrderRepository[F](appState.tradeOrdersRef),
        orderStatusRepository = new TestOrderStatusRepository[F](),
        brokerClient = TestBrokerClient[F](
          clock,
          appState.brokerPositionsRef,
          appState.marketOpenRef,
          appState.tradeSequenceRef,
          appState.dataRef
        ),
        marketDataClient = TestMarketDataClient[F](appState.dataRef),
        dispatcher = dispatcher,
        runtime = runtime
      )(using
        Temporal[F],
        clock
      )

      signal <- SignalService.make[F](TestSignalRepository[F], runtime, dispatcher)(using Temporal[F], clock)
    yield TestServices[F](signal, market, trade, appState)
