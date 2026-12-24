package currexx.core.signal

import com.github.benmanes.caffeine.cache.{Cache, Caffeine}
import currexx.domain.market.MarketTimeSeriesData
import currexx.domain.signal.{Condition, Indicator, ValueSource, ValueTransformation as VT}
import currexx.domain.user.UserId

import java.util.concurrent.ConcurrentHashMap
import scala.collection.mutable

/** Shares indicator lines between runs over the same candle windows.
  *
  * A search simulates thousands of candidates on the same windows, and many of them read the same moving average. A line is computed once
  * for the whole series and kept, within `maxBytes`, for the candidates that follow. What it reads is what `SignalDetector.pure` reads.
  */
final private class SharedSignalDetector(maxBytes: Long) extends SignalDetector {
  import SharedSignalDetector.*

  private val pure                        = SignalDetector.pure
  private val columns: Cache[Key, Column] = Caffeine
    .newBuilder()
    .maximumWeight(maxBytes)
    .weigher[Key, Column]((_, column) => column.bytes + bytesPerEntry)
    .build[Key, Column]()

  // Verdicts name directions, regimes and trend lengths but no prices, so all lines together have few different ones
  private val verdictsKept = new ConcurrentHashMap[Option[Condition], Option[Condition]]()

  override def detect(uid: UserId, data: MarketTimeSeriesData)(indicator: Indicator): List[Signal] = pure.detect(uid, data)(indicator)

  override def forRun(series: WindowSeries, indicators: List[Indicator]): Int => SignalDetector =
    val lines   = new SeriesLines(series)
    val readers = indicators.map(indicator => indicator -> IndicatorReader.make(indicator, lines))
    window =>
      new SignalDetector:
        override def detect(uid: UserId, data: MarketTimeSeriesData)(indicator: Indicator): List[Signal] =
          // Indicators can be stripped of what needs volume, and what remains is not one of the run's own
          readers.find(_._1 eq indicator) match
            case Some((_, reader)) => reader.read(uid, data, window)
            case None              => pure.detect(uid, data)(indicator)

  final private class SeriesLines(series: WindowSeries) extends IndicatorLines {
    import IndicatorLines.*

    private def column[C <: Column](line: Line)(compute: => C): C = columns.get(Key(series, line), _ => compute).asInstanceOf[C]

    override def prices(source: ValueSource): Values =
      column(Line.Prices(source))(numbers(_.source(source)))

    override def transformed(source: ValueSource, transformation: VT): Values =
      column(Line.Transformed(source, transformation))(numbers(computeTransformed(_, source, transformation)))

    override def averageTrueRange(length: Int): Values =
      column(Line.AverageTrueRange(length))(numbers(computeAtr(_, length)))

    override def standardDeviation(source: ValueSource, length: Int): Values =
      column(Line.StandardDeviation(source, length))(numbers(computeStdDev(_, source, length)))

    override def trend(source: ValueSource, transformation: VT): Conditions =
      column(Line.Trend(source, transformation))(verdicts(computeTrend(_, source, transformation))).inOrder

    override def volatilityRegime(indicator: Indicator.VolatilityRegimeDetection): Conditions =
      column(Line.Regime(indicator))(verdicts(computeRegime(_, indicator))).inOrder

    private def numbers(compute: NumericalWindow => Array[Double]): NumberColumn = {
      val values = new Array[Double](series.size * 2)
      var i      = 0
      while (i < series.size) {
        val line = compute(series.window(i))
        // A missing value compares false with everything, as a line that is too short does
        values(2 * i) = if (line.length > 0) line(0) else Double.NaN
        values(2 * i + 1) = if (line.length > 1) line(1) else Double.NaN
        i += 1
      }
      new NumberColumn(values)
    }

    private def verdicts(compute: NumericalWindow => Option[Condition]): ConditionColumn = {
      val starts   = mutable.ArrayBuilder.ofInt()
      val verdicts = mutable.ArrayBuilder.ofRef[Option[Condition]]()
      var last     = Option.empty[Condition]
      var i        = 0
      while (i < series.size) {
        val verdict = compute(series.window(i))
        if (i == 0 || verdict != last) {
          starts += i
          verdicts += verdictsKept.computeIfAbsent(verdict, identity(_))
          last = verdict
        }
        i += 1
      }
      new ConditionColumn(starts.result(), verdicts.result())
    }
  }
}

private object SharedSignalDetector {
  private enum Line:
    case Prices(source: ValueSource)
    case Transformed(source: ValueSource, transformation: VT)
    case AverageTrueRange(length: Int)
    case StandardDeviation(source: ValueSource, length: Int)
    case Trend(source: ValueSource, transformation: VT)
    case Regime(indicator: Indicator.VolatilityRegimeDetection)

  final private case class Key(series: WindowSeries, line: Line)

  // Roughly what an entry takes besides the arrays of its column
  private val bytesPerEntry = 160

  sealed private trait Column:
    def bytes: Int

  final private class NumberColumn(values: Array[Double]) extends Column with IndicatorLines.Values:
    override def bytes: Int                     = values.length * 8
    override def at(window: Int): Array[Double] = Array(values(2 * window), values(2 * window + 1))

  // A verdict holds for many windows in a row, so only the windows where it changes are kept, each with the verdict from there on
  final private class ConditionColumn(starts: Array[Int], verdicts: Array[Option[Condition]]) extends Column:
    override def bytes: Int = starts.length * 8

    /** For one run. It goes through the windows in order, so the next verdict is looked for from the last one on. */
    def inOrder: IndicatorLines.Conditions = new IndicatorLines.Conditions:
      private var latest                              = 0
      override def at(window: Int): Option[Condition] =
        var i = if (window < starts(latest)) 0 else latest
        while (i + 1 < starts.length && starts(i + 1) <= window) i += 1
        latest = i
        verdicts(i)
}
