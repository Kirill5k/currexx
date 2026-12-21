package currexx.core.signal

import currexx.domain.market.{Interval, MarketTimeSeriesData}
import currexx.domain.signal.{Indicator, IndicatorId}
import kirill5k.common.syntax.time.*

import java.time.Instant
import scala.concurrent.duration.FiniteDuration

/** A complete candle result, including the absence of emitted events. */
final case class SignalBatch(
    interval: Interval,
    revision: Long,
    candleTime: Instant,
    closureGap: Option[FiniteDuration],
    sources: Map[IndicatorId, Indicator],
    // What changed on this candle, together with the levels that restate a reading on a candle where it did not change
    signals: List[Signal],
    // Readings the candle window was too short to produce. They are withdrawn rather than left at their last value.
    unavailable: Set[IndicatorId] = Set.empty,
    // Readings skipped because the market-data feed returned zero volume. Withdrawn just like short-window readings.
    missingVolume: Set[IndicatorId] = Set.empty,
    // False when signal detection was skipped (e.g. a stale candle), distinguishing it from a fresh candle with no events.
    detected: Boolean = true
):
  /** What happened on this candle, without the levels that every candle restates. */
  lazy val events: List[Signal] = signals.filterNot(_.condition.isLevel)

  /** All readings withdrawn on this candle, whether due to a short window or zero volume. */
  def allUnavailable: Set[IndicatorId] = unavailable ++ missingVolume

object SignalBatch:
  def unavailable(sources: Map[IndicatorId, Indicator], candles: Int): Set[IndicatorId] =
    sources.collect { case (id, source) if source.requiredCandles > candles => id }.toSet

  def closureGap(data: MarketTimeSeriesData): Option[FiniteDuration] =
    val interval = data.interval.toDuration
    data.prices.tail.headOption.map(_.time.durationBetween(data.latestTime)).filter(_ > interval * 2).map(_ - interval)
