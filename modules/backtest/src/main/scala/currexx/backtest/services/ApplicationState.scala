package currexx.backtest.services

import cats.MonadThrow
import cats.data.NonEmptyList
import cats.effect.{Ref, Temporal}
import cats.effect.std.Queue
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import currexx.backtest.{DataWindow, MarketMark, TestSettings}
import currexx.core.common.action.Action
import currexx.core.market.MarketState
import currexx.core.settings.{GlobalSettings, StrategyConfiguration, TradeSettings}
import currexx.core.trade.TradeOrderPlacement
import currexx.domain.market.{CurrencyPair, MarketTimeSeriesData, OpenedTradeOrder}
import currexx.domain.user.UserId
import kirill5k.common.syntax.time.*

import java.time.Instant
import scala.collection.mutable.ListBuffer
import scala.concurrent.duration.*

// What the simulator sees while the market is closed after the signal bar: that bar's own prices, at the time it was fetched
final private[services] case class ClosureInput(data: MarketTimeSeriesData, time: Instant)

final private[services] case class ExecutionInput(
    data: MarketTimeSeriesData,
    mark: MarketMark,
    window: DataWindow,
    time: Instant,
    // Present when the market was closed between the signal bar and the execution bar
    closure: Option[ClosureInput] = None
)

private[services] object ExecutionInput:
  val fetchTimeOffset: FiniteDuration = 100.seconds

  // The execution bar normally opens when the signal bar ends. A later open means the market was closed in between,
  // so the signal bar is evaluated at its own end and its orders wait for the execution bar.
  def from(signalData: MarketTimeSeriesData, currentData: MarketTimeSeriesData): ExecutionInput =
    val signalBarEnd = signalData.latestTime.plus(signalData.interval.toDuration)
    val closure = Option.when(currentData.latestTime.isAfter(signalBarEnd))(ClosureInput(signalData, signalBarEnd.plus(fetchTimeOffset)))
    from(currentData).copy(closure = closure)

  def from(currentData: MarketTimeSeriesData): ExecutionInput =
    val currentBar = currentData.prices.head
    // An order fills as the bar opens, when its open is the only thing known about it. Its range, close and volume are withheld,
    // so nothing that runs at the fill can read them by accident.
    val executionBar  = currentBar.copy(high = currentBar.open, low = currentBar.open, close = currentBar.open, volume = 0)
    val executionData = currentData.copy(prices = NonEmptyList(executionBar, currentData.prices.tail))
    val executionTime = currentBar.time.plus(fetchTimeOffset)
    val closeMark     = MarketMark(
      price = BigDecimal(currentBar.close),
      // A bar's end is exclusive: a close at midnight belongs to the preceding day/month.
      observedAt = currentBar.time.plus(currentData.interval.toDuration).minusNanos(1)
    )
    ExecutionInput(executionData, closeMark, DataWindow(currentBar.time, closeMark.observedAt), executionTime)

final class ApplicationState[F[_]](
    val marketStateRef: Ref[F, MarketState],
    val configurationRef: Ref[F, StrategyConfiguration],
    val tradeSettingsRef: Ref[F, TradeSettings],
    val tradeOrdersRef: Ref[F, ListBuffer[TradeOrderPlacement]],
    val clockRef: Ref[F, Option[Instant]],
    val dataRef: Ref[F, Option[MarketTimeSeriesData]],
    val marketMarksRef: Ref[F, List[MarketMark]],
    val dataWindowRef: Ref[F, Option[DataWindow]],
    val dispatcherQueue: Queue[F, Action],
    val userIdRef: Ref[F, UserId],
    val brokerPositionsRef: Ref[F, Map[CurrencyPair, OpenedTradeOrder]],
    val marketOpenRef: Ref[F, Boolean],
    val tradeSequenceRef: Ref[F, Long]
)(using F: MonadThrow[F]) {

  // The simulator clock includes a fetch delay; accounting uses the open at which the order actually filled.
  def accountingTime(time: Instant): Instant = time.minusNanos(ExecutionInput.fetchTimeOffset.toNanos)

  // Stages the current bar for execution: orders fill at the bar's open (the rest of the bar is overwritten with it),
  // records the real close for equity accounting, and advances the clock to the
  // fetch time. Signals still run against the fully closed previous candle, so fills never use a close
  // that is only known retrospectively.
  def prepareExecution(currentData: MarketTimeSeriesData): F[Unit] =
    prepareExecution(ExecutionInput.from(currentData))

  private[services] def prepareExecution(input: ExecutionInput): F[Unit] =
    for
      _ <- marketMarksRef.update(input.mark :: _)
      _ <- dataRef.set(Some(input.data))
      _ <- clockRef.set(Some(input.time))
      _ <- dataWindowRef.update(_.fold(Some(input.window))(window => Some(window.union(input.window))))
      _ <- marketOpenRef.set(true)
    yield ()

  // Stages the signal bar on its own, with the market closed: its close was already marked when it was the execution bar,
  // and no order can fill until the next bar opens.
  private[services] def prepareClosure(input: ClosureInput): F[Unit] =
    for
      _ <- dataRef.set(Some(input.data))
      _ <- clockRef.set(Some(input.time))
      _ <- marketOpenRef.set(false)
    yield ()

  def reset(newSettings: TestSettings): F[Unit] =
    for
      configuration <- F.fromEither(
        StrategyConfiguration.from(GlobalSettings(newSettings.userId, Some(newSettings.signal), Some(newSettings.trade), None))
      )
      _ <- configurationRef.update(old => configuration.copy(revision = old.revision + 1))
      _ <- marketStateRef.set(newSettings.marketState)
      _ <- tradeSettingsRef.set(newSettings.trade)
      _ <- tradeOrdersRef.set(ListBuffer.empty[TradeOrderPlacement])
      _ <- clockRef.set(None)
      _ <- dataRef.set(None)
      _ <- marketMarksRef.set(Nil)
      _ <- dataWindowRef.set(None)
      _ <- dispatcherQueue.tryTakeN(None).void
      _ <- userIdRef.set(newSettings.userId)
      _ <- brokerPositionsRef.set(Map.empty)
      _ <- marketOpenRef.set(true)
      _ <- tradeSequenceRef.set(0L)
    yield ()
}

object ApplicationState {
  def make[F[_]: Temporal](settings: TestSettings): F[ApplicationState[F]] =
    for
      configuration <- Temporal[F].fromEither(
        StrategyConfiguration.from(GlobalSettings(settings.userId, Some(settings.signal), Some(settings.trade), None))
      )
      configurationRef <- Ref.of[F, StrategyConfiguration](configuration)
      dispatcherQueue  <- Queue.bounded[F, Action](1024)
      clockRef         <- Ref.of[F, Option[Instant]](None)
      dataRef          <- Ref.of[F, Option[MarketTimeSeriesData]](None)
      marketMarksRef   <- Ref.of[F, List[MarketMark]](Nil)
      dataWindowRef    <- Ref.of[F, Option[DataWindow]](None)
      marketStateRef   <- Ref.of[F, MarketState](settings.marketState)
      tradeSettingsRef <- Ref.of[F, TradeSettings](settings.trade)
      tradeOrdersRef   <- Ref.of[F, ListBuffer[TradeOrderPlacement]](ListBuffer.empty)
      userIdRef        <- Ref.of[F, UserId](settings.userId)
      brokerPositions  <- Ref.of[F, Map[CurrencyPair, OpenedTradeOrder]](Map.empty)
      marketOpenRef    <- Ref.of[F, Boolean](true)
      tradeSequenceRef <- Ref.of[F, Long](0L)
    yield ApplicationState[F](
      marketStateRef = marketStateRef,
      configurationRef = configurationRef,
      tradeSettingsRef = tradeSettingsRef,
      tradeOrdersRef = tradeOrdersRef,
      clockRef = clockRef,
      dataRef = dataRef,
      marketMarksRef = marketMarksRef,
      dataWindowRef = dataWindowRef,
      dispatcherQueue = dispatcherQueue,
      userIdRef = userIdRef,
      brokerPositionsRef = brokerPositions,
      marketOpenRef = marketOpenRef,
      tradeSequenceRef = tradeSequenceRef
    )
}
