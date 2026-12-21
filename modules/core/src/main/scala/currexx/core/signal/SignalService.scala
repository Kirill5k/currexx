package currexx.core.signal

import cats.data.NonEmptyList
import cats.effect.Concurrent
import cats.syntax.applicative.*
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import currexx.core.common.action.{Action, ActionDispatcher}
import currexx.core.common.http.SearchParams
import currexx.core.settings.StrategyRuntime
import currexx.core.signal.db.SignalRepository
import currexx.domain.errors.AppError
import currexx.domain.market.MarketTimeSeriesData
import currexx.domain.signal.{CombinationLogic, Indicator, IndicatorId}
import currexx.domain.user.UserId
import kirill5k.common.cats.Clock
import org.typelevel.log4cats.Logger

trait SignalService[F[_]]:
  def getAll(uid: UserId, sp: SearchParams): F[List[Signal]]
  def processMarketData(uid: UserId, data: MarketTimeSeriesData, detector: SignalDetector = SignalDetector.pure): F[Unit]

final private class LiveSignalService[F[_]](
    private val signalRepo: SignalRepository[F],
    private val runtime: StrategyRuntime[F],
    private val dispatcher: ActionDispatcher[F]
)(using F: Concurrent[F], clock: Clock[F], logger: Logger[F])
    extends SignalService[F]:
  def getAll(uid: UserId, sp: SearchParams): F[List[Signal]] = signalRepo.getAll(uid, sp)

  def processMarketData(uid: UserId, data: MarketTimeSeriesData, detector: SignalDetector): F[Unit] =
    for
      config   <- runtime.load(uid)
      settings <- F.fromOption(config.signal, AppError.NotSetup("Signal"))
      gap      <- clock.durationBetweenNowAnd(data.latestTime)
      fresh                                 = gap < data.interval.toDuration * 2
      (activeIndicators, volumeUnavailable) = selectIndicators(
        settings.indicators,
        missingVolume = fresh && data.prices.forall(_.volume <= 0d)
      )
      signals = if fresh then activeIndicators.flatMap(detector.detect(uid, data)) else Nil
      _ <- F.unlessA(fresh)(logger.info(s"skipping signal detection for stale candle ${data.latestTime}"))
      batch = SignalBatch(
        interval = data.interval,
        revision = config.revision,
        candleTime = data.latestTime,
        closureGap = SignalBatch.closureGap(data),
        sources = config.sources,
        signals = signals,
        unavailable = if fresh then SignalBatch.unavailable(config.sources, data.prices.size) else Set.empty,
        missingVolume = volumeUnavailable,
        detected = fresh
      )
      // A level repeats on every candle and can be recomputed from the candles, so only what happened is kept.
      origin = SignalOrigin(feed = data.source, candleCount = data.prices.size, configRevision = config.revision)
      _ <- F.whenA(batch.events.nonEmpty)(signalRepo.saveAll(batch.events, origin))
      _ <- dispatcher.dispatch(Action.ProcessSignals(uid, data.currencyPair, batch))
    yield ()

  private def selectIndicators(indicators: List[Indicator], missingVolume: Boolean): (List[Indicator], Set[IndicatorId]) =
    if !missingVolume then (indicators, Set.empty)
    else
      val (kept, dropped) = indicators.map(stripVolumeIndicators).unzip
      (kept.flatten, dropped.flatten.toSet)

  private def stripVolumeIndicators(indicator: Indicator): (Option[Indicator], Set[IndicatorId]) =
    indicator match
      case c: Indicator.Composite =>
        c.combinator match
          case CombinationLogic.All if c.indicators.exists(_.requiresVolume) =>
            // Dropping an All composite stops its non-volume siblings from running too, so mark every leaf unavailable.
            (None, c.leaves.flatMap(_.resolvedId).toSet)
          case _ =>
            val (remaining, dropped) = selectIndicators(c.indicators.toList, missingVolume = true)
            (NonEmptyList.fromList(remaining).map(nel => c.copy(indicators = nel)), dropped)
      case other if other.requiresVolume => (None, other.resolvedId.toSet)
      case other                         => (Some(other), Set.empty)

object SignalService:
  def make[F[_]: {Concurrent, Clock, Logger}](
      signalRepo: SignalRepository[F],
      runtime: StrategyRuntime[F],
      dispatcher: ActionDispatcher[F]
  ): F[SignalService[F]] =
    LiveSignalService(signalRepo, runtime, dispatcher).pure[F]
