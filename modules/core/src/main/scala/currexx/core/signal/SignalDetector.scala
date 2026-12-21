package currexx.core.signal

import com.github.benmanes.caffeine.cache.{Cache, Caffeine}
import currexx.calculations.Statistics
import currexx.domain.market.{CurrencyPair, Interval, MarketTimeSeriesData}
import currexx.domain.signal.{CombinationLogic, Condition, Indicator, ValueTransformation as VT}

import java.time.Instant
import currexx.domain.user.UserId

trait SignalDetector:
  def detect(uid: UserId, data: MarketTimeSeriesData)(indicator: Indicator): List[Signal]

final private class PureSignalDetector extends SignalDetector {
  private def makeSignal(uid: UserId, window: NumericalWindow, indicator: Indicator)(cond: Condition): Signal =
    val data = window.data
    Signal(
      userId = uid,
      currencyPair = data.currencyPair,
      interval = data.interval,
      condition = cond,
      triggeredBy = indicator,
      time = data.latestTime
    )

  override def detect(uid: UserId, data: MarketTimeSeriesData)(indicator: Indicator): List[Signal] =
    detect(uid, new NumericalWindow(data))(indicator)

  private def detect(uid: UserId, window: NumericalWindow)(indicator: Indicator): List[Signal] =
    indicator match
      case named: Indicator.Named                   => detect(uid, window)(named.indicator).map(_.copy(triggeredBy = named))
      case vt: Indicator.ValueTracking              => detectValue(uid, window, vt).toList
      case tcd: Indicator.TrendChangeDetection      => detectTrendChange(uid, window, tcd).toList
      case tc: Indicator.ThresholdCrossing          => detectThresholdCrossing(uid, window, tc).toList
      case lc: Indicator.LinesCrossing              => detectLinesCrossing(uid, window, lc).toList
      case kc: Indicator.KeltnerChannel             => detectBarrierCrossing(uid, window, kc).toList
      case vrd: Indicator.VolatilityRegimeDetection => detectVolatilityRegime(uid, window, vrd).toList
      case c: Indicator.Composite                   => detectComposite(uid, window, c)
      case plc: Indicator.PriceLineCrossing         => detectPriceLineCrossing(uid, window, plc).toList
      case bb: Indicator.BollingerBands             => detectBollingerBandsCrossing(uid, window, bb).toList

  private def detectThresholdCrossing(
      uid: UserId,
      window: NumericalWindow,
      indicator: Indicator.ThresholdCrossing
  ): Option[Signal] =
    val source      = ValueTransformer.extractFrom(window, indicator.source)
    val transformed = ValueTransformer.transformTo(source, window, indicator.transformation, 2)
    // A candle without a crossing still says which zone the value is in, so the stored zone does not depend on a crossing being seen.
    Condition
      .thresholdCrossing(transformed, indicator.lowerBoundary, indicator.upperBoundary)
      .orElse(Condition.thresholdLevel(transformed, indicator.lowerBoundary, indicator.upperBoundary))
      .map(makeSignal(uid, window, indicator))

  private def detectTrendChange(
      uid: UserId,
      window: NumericalWindow,
      indicator: Indicator.TrendChangeDetection
  ): Option[Signal] =
    val source      = ValueTransformer.extractFrom(window, indicator.source)
    val transformed = ValueTransformer.transformTo(source, window, indicator.transformation)
    // A candle without a reversal still reports the prevailing trend direction so state stays aligned across missed candles.
    Condition
      .trendDirectionChange(transformed)
      .orElse(Condition.trendLevel(transformed))
      .map(makeSignal(uid, window, indicator))

  private def detectLinesCrossing(
      uid: UserId,
      window: NumericalWindow,
      indicator: Indicator.LinesCrossing
  ): Option[Signal] =
    val source = ValueTransformer.extractFrom(window, indicator.source)
    val line1  = ValueTransformer.transformTo(source, window, indicator.line1Transformation, 2)
    val line2  = ValueTransformer.transformTo(source, window, indicator.line2Transformation, 2)
    Condition
      .linesCrossing(line1, line2)
      .map(makeSignal(uid, window, indicator))

  private def detectBarrierCrossing(
      uid: UserId,
      window: NumericalWindow,
      indicator: Indicator.KeltnerChannel
  ): Option[Signal] =
    val priceLine              = ValueTransformer.extractFrom(window, indicator.source)
    val middleBand             = ValueTransformer.transformTo(priceLine, window, indicator.middleBand, 2)
    val atrLine                = ValueTransformer.averageTrueRange(window.closings, window, indicator.atrLength)
    val (upperBand, lowerBand) = bands(middleBand, atrLine, indicator.atrMultiplier)
    Condition
      .bandCrossing(priceLine, upperBand, lowerBand)
      .map(makeSignal(uid, window, indicator))

  // Reports the regime on every candle the window can cover, so the stored reading is right whether or not its last change was seen.
  // A window too short for the averages reports nothing; SignalBatch.unavailable then withdraws the reading.
  private def detectVolatilityRegime(
      uid: UserId,
      window: NumericalWindow,
      indicator: Indicator.VolatilityRegimeDetection
  ): Option[Signal] =
    val candles = window.closings.length
    if candles < indicator.requiredCandles then None
    else
      // The oldest candles have no ATR. They are left out, so that only ATR values are averaged.
      val candlesWithAtr = candles - VT.atrWarmUp(indicator.atrLength)
      val atrLine        = ValueTransformer.averageTrueRange(window.closings, window, indicator.atrLength, candlesWithAtr)
      // The newest candle's average, and the one of the candle before it to tell a change of regime
      val atrMaLine = ValueTransformer.transformTo(atrLine, window, indicator.smoothingType, 2)
      Condition
        .volatilityRegime(atrLine, atrMaLine)
        .map(makeSignal(uid, window, indicator))

  private def detectValue(
      uid: UserId,
      window: NumericalWindow,
      indicator: Indicator.ValueTracking
  ): Option[Signal] = {
    val source      = ValueTransformer.extractFrom(window, indicator.source)
    val transformed = ValueTransformer.transformTo(source, window, indicator.transformation, 1)
    transformed.headOption
      .filter(java.lang.Double.isFinite)
      .map { latestValue =>
        makeSignal(uid, window, indicator)(Condition.ValueUpdated(indicator.role, BigDecimal.valueOf(latestValue)))
      }
  }

  private def detectComposite(uid: UserId, window: NumericalWindow, composite: Indicator.Composite): List[Signal] =
    val children = composite.indicators.toList.map(detect(uid, window))
    composite.combinator match
      case CombinationLogic.Any => children.flatten
      case CombinationLogic.All =>
        // A level says where an indicator stands, not that it fired: it does not open the gate and is not held back by it.
        val allFired = children.forall(_.exists(!_.condition.isLevel))
        if allFired then children.flatten else children.flatten.filter(_.condition.isLevel)

  private def detectPriceLineCrossing(
      uid: UserId,
      window: NumericalWindow,
      plc: Indicator.PriceLineCrossing
  ): Option[Signal] =
    val priceLine = ValueTransformer.extractFrom(window, plc.source)
    val otherLine = ValueTransformer.transformTo(priceLine, window, plc.transformation, 2)
    Condition.priceCrossedLine(priceLine, otherLine, plc.role).map(makeSignal(uid, window, plc))

  private def detectBollingerBandsCrossing(
      uid: UserId,
      window: NumericalWindow,
      indicator: Indicator.BollingerBands
  ): Option[Signal] =
    val priceLine              = ValueTransformer.extractFrom(window, indicator.source)
    val middleBandLine         = ValueTransformer.transformTo(priceLine, window, indicator.middleBand, 2)
    val stdDevLine             = Statistics.standardDeviation(priceLine, indicator.stdDevLength, 2)
    val (upperBand, lowerBand) = bands(middleBandLine, stdDevLine, indicator.stdDevMultiplier)
    Condition
      .bandCrossing(priceLine, upperBand, lowerBand)
      .map(makeSignal(uid, window, indicator))

  // bandCrossing reads only the latest two points.
  private def bands(middle: Array[Double], width: Array[Double], multiplier: Double): (Array[Double], Array[Double]) = {
    val size  = math.min(2, math.min(middle.length, width.length))
    val upper = new Array[Double](size)
    val lower = new Array[Double](size)
    var i     = 0
    while (i < size) {
      val offset = width(i) * multiplier
      upper(i) = middle(i) + offset
      lower(i) = middle(i) - offset
      i += 1
    }
    (upper, lower)
  }

}

final private case class CacheKey(
    currencyPair: CurrencyPair,
    interval: Interval,
    latestTime: Instant,
    candleCount: Int,
    indicator: Indicator
)

final private class CachedSignalDetector(
    private val cache: Cache[CacheKey, List[Signal]]
) extends SignalDetector {
  private val detector = new PureSignalDetector()

  override def detect(uid: UserId, data: MarketTimeSeriesData)(indicator: Indicator): List[Signal] =
    val key = CacheKey(data.currencyPair, data.interval, data.latestTime, data.prices.size, indicator)
    cache.get(key, _ => detector.detect(uid, data)(indicator)).map(_.copy(userId = uid))
}

object SignalDetector:
  def pure: SignalDetector = PureSignalDetector()

  def cached: SignalDetector = cached(maxSizeMB = 1024)

  def cached(maxSizeMB: Int): SignalDetector =
    // Use entry-count eviction: accurately sizing an Indicator/Signal object graph
    // requires a heap-walking tool. A flat byte estimate ignores the key (which contains
    // a deep Indicator ADT) and the Signal's own Indicator + Condition fields, so
    // maximumWeight would give a false bound. Instead, cap by entry count.
    // Each entry is (CurrencyPair, Interval, Instant, candle count, Indicator) → Option[Signal].
    // In practice there are O(monitors × indicators) distinct keys per time tick,
    // so 100 000 entries comfortably covers real-world loads within a few hundred MB.
    val maxEntries = (maxSizeMB * 1024L * 1024L) / 1024 // ~1 KB per entry as a rough heuristic
    val cache      = Caffeine
      .newBuilder()
      .maximumSize(maxEntries)
      .build[CacheKey, List[Signal]]()
    CachedSignalDetector(cache)
