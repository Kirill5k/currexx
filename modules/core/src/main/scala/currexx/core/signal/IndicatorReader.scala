package currexx.core.signal

import currexx.domain.market.MarketTimeSeriesData
import currexx.domain.signal.{CombinationLogic, Condition, Indicator}
import currexx.domain.user.UserId

/** One indicator bound to its lines. They are looked up once, so reading a window only compares values. */
private[signal] trait IndicatorReader:
  def read(uid: UserId, data: MarketTimeSeriesData, window: Int): List[Signal]

private[signal] object IndicatorReader {
  import IndicatorLines.{Conditions, Values}

  def make(indicator: Indicator, lines: IndicatorLines): IndicatorReader = make(indicator, lines, None)

  // `owner` is the outermost Named indicator, which its signals are attributed to
  private def make(indicator: Indicator, lines: IndicatorLines, owner: Option[Indicator]): IndicatorReader =
    indicator match
      case named: Indicator.Named => make(named.indicator, lines, owner.orElse(Some(named)))
      case c: Indicator.Composite => composite(c.indicators.toList.map(make(_, lines, owner)), c.combinator)
      case leaf                   => single(conditions(leaf, lines), owner.getOrElse(leaf))

  private def single(conditions: Conditions, triggeredBy: Indicator): IndicatorReader = (uid, data, window) =>
    conditions.at(window) match
      case Some(condition) => List(Signal(uid, data.currencyPair, data.interval, condition, triggeredBy, data.latestTime))
      case None            => Nil

  private def composite(readers: List[IndicatorReader], combinator: CombinationLogic): IndicatorReader = combinator match
    case CombinationLogic.Any => (uid, data, window) => readers.flatMap(_.read(uid, data, window))
    case CombinationLogic.All =>
      (uid, data, window) =>
        val children = readers.map(_.read(uid, data, window))
        // A level says where an indicator stands, not that it fired: it does not open the gate and is not held back by it.
        val allFired = children.forall(_.exists(!_.condition.isLevel))
        if allFired then children.flatten else children.flatten.filter(_.condition.isLevel)

  private def conditions(leaf: Indicator, lines: IndicatorLines): Conditions = leaf match
    case vt: Indicator.ValueTracking =>
      val line = lines.transformed(vt.source, vt.transformation)
      window =>
        line
          .at(window)
          .headOption
          .filter(java.lang.Double.isFinite)
          .map(value => Condition.ValueUpdated(vt.role, BigDecimal.valueOf(value)))
    case tcd: Indicator.TrendChangeDetection => lines.trend(tcd.source, tcd.transformation)
    case tc: Indicator.ThresholdCrossing     =>
      val line = lines.transformed(tc.source, tc.transformation)
      window =>
        val values = line.at(window)
        // A candle without a crossing still says which zone the value is in, so the stored zone does not depend on a crossing being seen.
        Condition
          .thresholdCrossing(values, tc.lowerBoundary, tc.upperBoundary)
          .orElse(Condition.thresholdLevel(values, tc.lowerBoundary, tc.upperBoundary))
    case lc: Indicator.LinesCrossing =>
      val line1 = lines.transformed(lc.source, lc.line1Transformation)
      val line2 = lines.transformed(lc.source, lc.line2Transformation)
      window => Condition.linesCrossing(line1.at(window), line2.at(window))
    case kc: Indicator.KeltnerChannel =>
      channel(lines.prices(kc.source), lines.transformed(kc.source, kc.middleBand), lines.averageTrueRange(kc.atrLength), kc.atrMultiplier)
    case bb: Indicator.BollingerBands =>
      channel(
        lines.prices(bb.source),
        lines.transformed(bb.source, bb.middleBand),
        lines.standardDeviation(bb.source, bb.stdDevLength),
        bb.stdDevMultiplier
      )
    case vrd: Indicator.VolatilityRegimeDetection => lines.volatilityRegime(vrd)
    case plc: Indicator.PriceLineCrossing         =>
      val price = lines.prices(plc.source)
      val other = lines.transformed(plc.source, plc.transformation)
      window => Condition.priceCrossedLine(price.at(window), other.at(window), plc.role)
    case Indicator.Named(_, _) | Indicator.Composite(_, _) => _ => None

  private def channel(price: Values, middle: Values, width: Values, multiplier: Double): Conditions = window =>
    val (upper, lower) = bands(middle.at(window), width.at(window), multiplier)
    Condition.bandCrossing(price.at(window), upper, lower)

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
