package currexx.core.signal

import currexx.calculations.Statistics
import currexx.domain.signal.{Condition, Indicator, ValueSource, ValueTransformation as VT}

/** The lines that indicators are read from, over a series of candle windows. A reading names its window by position.
  *
  * Only what a condition can depend on is offered: the newest two values of a line, or the verdict where it takes the whole line.
  */
private[signal] trait IndicatorLines:
  import IndicatorLines.*

  def prices(source: ValueSource): Values
  def transformed(source: ValueSource, transformation: VT): Values
  def averageTrueRange(length: Int): Values
  def standardDeviation(source: ValueSource, length: Int): Values
  def trend(source: ValueSource, transformation: VT): Conditions
  def volatilityRegime(indicator: Indicator.VolatilityRegimeDetection): Conditions

private[signal] object IndicatorLines {
  // Not Function1, which would box every window position
  trait Values:
    def at(window: Int): Array[Double]
  trait Conditions:
    def at(window: Int): Option[Condition]

  /** Lines of a single window, computed when they are read. */
  def of(window: NumericalWindow): IndicatorLines = new IndicatorLines {
    override def prices(source: ValueSource): Values = _ => window.source(source)

    override def transformed(source: ValueSource, transformation: VT): Values = _ => computeTransformed(window, source, transformation)

    override def averageTrueRange(length: Int): Values = _ => computeAtr(window, length)

    override def standardDeviation(source: ValueSource, length: Int): Values = _ => computeStdDev(window, source, length)

    override def trend(source: ValueSource, transformation: VT): Conditions = _ => computeTrend(window, source, transformation)

    override def volatilityRegime(indicator: Indicator.VolatilityRegimeDetection): Conditions = _ => computeRegime(window, indicator)
  }

  def computeTransformed(window: NumericalWindow, source: ValueSource, transformation: VT): Array[Double] =
    ValueTransformer.transformTo(ValueTransformer.extractFrom(window, source), window, transformation, 2)

  def computeAtr(window: NumericalWindow, length: Int): Array[Double] =
    ValueTransformer.averageTrueRange(window.closings, window, length, 2)

  def computeStdDev(window: NumericalWindow, source: ValueSource, length: Int): Array[Double] =
    Statistics.standardDeviation(ValueTransformer.extractFrom(window, source), length, 2)

  def computeTrend(window: NumericalWindow, source: ValueSource, transformation: VT): Option[Condition] =
    val line = ValueTransformer.transformTo(ValueTransformer.extractFrom(window, source), window, transformation)
    // A candle without a reversal still reports the prevailing trend direction so state stays aligned across missed candles.
    Condition.trendDirectionChange(line).orElse(Condition.trendLevel(line))

  // Reports the regime on every candle the window can cover, so the stored reading is right whether or not its last change was seen.
  // A window too short for the averages reports nothing; SignalBatch.unavailable then withdraws the reading.
  def computeRegime(window: NumericalWindow, indicator: Indicator.VolatilityRegimeDetection): Option[Condition] =
    val candles = window.closings.length
    if candles < indicator.requiredCandles then None
    else
      // The oldest candles have no ATR. They are left out, so that only ATR values are averaged.
      val candlesWithAtr = candles - VT.atrWarmUp(indicator.atrLength)
      val atrLine        = ValueTransformer.averageTrueRange(window.closings, window, indicator.atrLength, candlesWithAtr)
      // The newest candle's average, and the one of the candle before it to tell a change of regime
      val atrMaLine = ValueTransformer.transformTo(atrLine, window, indicator.smoothingType, 2)
      Condition.volatilityRegime(atrLine, atrMaLine)
}
