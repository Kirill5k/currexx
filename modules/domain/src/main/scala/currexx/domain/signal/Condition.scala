package currexx.domain.signal

import cats.data.NonEmptyList
import currexx.domain.types.EnumType
import io.circe.derivation.{Configuration, ConfiguredCodec}

object VolatilityRegime extends EnumType[VolatilityRegime](() => VolatilityRegime.values)
enum VolatilityRegime:
  case High, Low

object Direction extends EnumType[Direction](() => Direction.values)
enum Direction:
  case Upward, Downward, Still

object Boundary extends EnumType[Boundary](() => Boundary.values)
enum Boundary:
  case Upper, Lower

enum Condition derives ConfiguredCodec:
  case Composite(conditions: NonEmptyList[Condition])
  case UpperBandCrossing(direction: Direction)
  case LowerBandCrossing(direction: Direction)
  case LinesCrossing(direction: Direction)
  case ThresholdCrossing(threshold: BigDecimal, value: BigDecimal, direction: Direction, boundary: Boundary)
  // The boundary the value stands at or beyond, or none while it is between the two
  case ThresholdLevel(value: BigDecimal, boundary: Option[Boundary])
  case TrendDirectionChange(from: Direction, to: Direction, previousTrendLength: Option[Int] = None)
  case VolatilityRegimeChange(from: Option[VolatilityRegime], to: VolatilityRegime)
  case VolatilityLevel(regime: VolatilityRegime)
  case ValueUpdated(role: ValueRole, value: BigDecimal)
  case PriceCrossedLine(lineRole: ValueRole, direction: Direction)

  /** A level says where an indicator stands on a candle on which nothing about it changed. It keeps the stored reading right when the
    * change itself was never seen, and is not kept as a signal.
    */
  def isLevel: Boolean = this match
    case _: VolatilityLevel | _: ThresholdLevel => true
    case _                                      => false

object Condition {
  given Configuration = Configuration.default
    .withDiscriminator("kind")
    .withKebabCaseConstructorNames

  /** Detects if a crossover occurred between two time-series lines on the most recent data point.
    *
    * This function provides a general-purpose utility for identifying crossover events. The interpretation of the crossover (e.g., as a
    * buy/sell signal) is left to the caller.
    *
    * The direction of the cross is reported from the perspective of `line1`:
    *   - `Upward` cross: `line1` has crossed from being below `line2` to being at or above `line2`.
    *   - `Downward` cross: `line1` has crossed from being above `line2` to being at or below `line2`.
    *
    * Example Use Case: A classic moving average crossover signal could be implemented by the caller like this:
    * {{{
    *   val fastMA = ...
    *   val slowMA = ...
    *   linesCrossing(fastMA, slowMA) match {
    *     case Some(Condition.LinesCrossing(Direction.Upward)) => // Golden Cross -> Potential BUY signal
    *     case Some(Condition.LinesCrossing(Direction.Downward)) => // Death Cross -> Potential SELL signal
    *     case _ => // No signal
    *   }
    * }}}
    *
    * @param line1
    *   The first line (e.g., a fast moving average, or the price line). Data is sorted from latest to earliest.
    * @param line2
    *   The second line (e.g., a slow moving average, or a signal line). Data is sorted from latest to earliest.
    * @return
    *   `Some(Condition.LinesCrossing)` containing the direction of the cross if one occurred. `None` otherwise.
    */
  def linesCrossing(line1: Array[Double], line2: Array[Double]): Option[Condition] =
    crossingDirection(line1, line2).map(Condition.LinesCrossing(_))

  def bandCrossing(line: Array[Double], upperBarrier: Array[Double], lowerBarrier: Array[Double]): Option[Condition] =
    crossingDirection(line, upperBarrier)
      .map(Condition.UpperBandCrossing(_))
      .orElse(crossingDirection(line, lowerBarrier).map(Condition.LowerBandCrossing(_)))

  private def crossingDirection(line1: Array[Double], line2: Array[Double]): Option[Direction] =
    if (line1.length < 2 || line2.length < 2) None
    else if (line1(0) >= line2(0) && line1(1) < line2(1)) Some(Direction.Upward)
    else if (line1(0) <= line2(0) && line1(1) > line2(1)) Some(Direction.Downward)
    else None

  def priceCrossedLine(priceLine: Array[Double], otherLine: Array[Double], lineRole: ValueRole): Option[Condition] =
    crossingDirection(priceLine, otherLine).map(Condition.PriceCrossedLine(lineRole, _))

  /** Detects a significant turn (peak or trough) in a time-series line. This method is more reliable than a simple slope change but has a
    * lag of `lookback` periods.
    *
    * @param line
    *   Values sorted from latest to earliest.
    * @param lookback
    *   The number of periods to look before and after the turn point for confirmation. A higher value means more reliability but more lag.
    *   A common value is 2 or 3.
    * @return
    *   An Option[Condition.TrendDirectionChange] if a significant turn was confirmed `lookback` periods ago, otherwise None.
    */
  def trendDirectionChange(line: Array[Double], lookback: Int = 1): Option[Condition] = {
    require(lookback > 0, "lookback must be positive")
    val windowSize = 2L * lookback + 1
    if (line.length < windowSize) None
    else {
      val candidate = line(lookback)
      var isPeak    = true
      var isTrough  = true
      var i         = 0
      while (i < windowSize && (isPeak || isTrough)) {
        if (i != lookback) {
          isPeak = isPeak && line(i) < candidate
          isTrough = isTrough && line(i) > candidate
        }
        i += 1
      }
      if (isPeak)
        Some(Condition.TrendDirectionChange(Direction.Upward, Direction.Downward, Some(trendLength(line, lookback, Direction.Upward))))
      else if (isTrough)
        Some(Condition.TrendDirectionChange(Direction.Downward, Direction.Upward, Some(trendLength(line, lookback, Direction.Downward))))
      else None
    }
  }

  private def trendLength(line: Array[Double], start: Int, direction: Direction): Int = {
    var i = start
    while (i + 1 < line.length && (if (direction == Direction.Upward) line(i) > line(i + 1) else line(i) < line(i + 1))) i += 1
    i - start + 1
  }

  def thresholdCrossing(line: Array[Double], lowerBoundary: Double, upperBoundary: Double): Option[Condition] =
    if (line.length < 2) None
    else {
      val current  = line(0)
      val previous = line(1)
      // Prioritize entry into the destination zone when one move crosses both boundaries.
      if (current >= upperBoundary && previous < upperBoundary)
        Some(Condition.ThresholdCrossing(BigDecimal.valueOf(upperBoundary), BigDecimal.valueOf(current), Direction.Upward, Boundary.Upper))
      else if (current <= lowerBoundary && previous > lowerBoundary)
        Some(
          Condition.ThresholdCrossing(BigDecimal.valueOf(lowerBoundary), BigDecimal.valueOf(current), Direction.Downward, Boundary.Lower)
        )
      else if (current < upperBoundary && previous >= upperBoundary)
        Some(
          Condition.ThresholdCrossing(BigDecimal.valueOf(upperBoundary), BigDecimal.valueOf(current), Direction.Downward, Boundary.Upper)
        )
      else if (current > lowerBoundary && previous <= lowerBoundary)
        Some(Condition.ThresholdCrossing(BigDecimal.valueOf(lowerBoundary), BigDecimal.valueOf(current), Direction.Upward, Boundary.Lower))
      else None
    }

  /** Where the newest value stands, by the comparisons `thresholdCrossing` makes: a value on a boundary is beyond it, and the upper
    * boundary is looked at first. A crossing therefore leaves the value where the level of the same candle says it is.
    *
    * @param line
    *   Values sorted from latest to earliest.
    * @return
    *   `None` when there is no value, or the newest one is not a number.
    */
  def thresholdLevel(line: Array[Double], lowerBoundary: Double, upperBoundary: Double): Option[Condition] =
    line.headOption.filter(current => !current.isNaN && !current.isInfinite).map { current =>
      val boundary =
        if (current >= upperBoundary) Some(Boundary.Upper)
        else if (current <= lowerBoundary) Some(Boundary.Lower)
        else None
      Condition.ThresholdLevel(BigDecimal.valueOf(current), boundary)
    }

  /** The volatility regime on the newest candle: a change when the candle before it stood in the other regime, and a level otherwise.
    *
    * Both lines run from latest to earliest and hold only complete values. The candle before the newest is compared when both lines have
    * it; without it the regime is reported as a level.
    */
  def volatilityRegime(primaryLine: Array[Double], smoothedLine: Array[Double]): Option[Condition] =
    if (primaryLine.isEmpty || smoothedLine.isEmpty) None
    else {
      def regimeAt(index: Int) = if (primaryLine(index) > smoothedLine(index)) VolatilityRegime.High else VolatilityRegime.Low
      val current              = regimeAt(0)
      val previous             = Option.when(primaryLine.length > 1 && smoothedLine.length > 1)(regimeAt(1))
      Some(
        previous
          .filter(_ != current)
          .fold[Condition](Condition.VolatilityLevel(current))(from => Condition.VolatilityRegimeChange(Some(from), current))
      )
    }
}
