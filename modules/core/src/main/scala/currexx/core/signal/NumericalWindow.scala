package currexx.core.signal

import currexx.domain.market.{MarketTimeSeriesData, PriceRange}
import currexx.domain.signal.ValueSource

import java.util.Arrays

/** Numerical inputs of the indicators on one candle window, newest first. Arrays are read-only. */
private[signal] trait NumericalWindow:
  def closings: Array[Double]
  def openings: Array[Double]
  def highs: Array[Double]
  def lows: Array[Double]
  def volumes: Array[Double]
  protected def hl2: Array[Double]
  protected def hlc3: Array[Double]

  final def source(valueSource: ValueSource): Array[Double] = valueSource match {
    case ValueSource.Close => closings
    case ValueSource.Open  => openings
    case ValueSource.HL2   => hl2
    case ValueSource.HLC3  => hlc3
  }

private[signal] object NumericalWindow {
  inline def hl2Of(p: PriceRange): Double  = (p.high + p.low) / 2
  inline def hlc3Of(p: PriceRange): Double = (p.high + p.low + p.close) / 3

  /** The arrays are shared only within one evaluation of an indicator. */
  def of(data: MarketTimeSeriesData): NumericalWindow = new NumericalWindow {
    private val size = data.candleCount

    private inline def extract(inline select: PriceRange => Double): Array[Double] = {
      val result = new Array[Double](size)
      val prices = data.prices.iterator
      var index  = 0
      while (prices.hasNext) {
        result(index) = select(prices.next())
        index += 1
      }
      result
    }

    lazy val closings: Array[Double]       = extract(_.close)
    lazy val openings: Array[Double]       = extract(_.open)
    lazy val highs: Array[Double]          = extract(_.high)
    lazy val lows: Array[Double]           = extract(_.low)
    lazy val volumes: Array[Double]        = extract(_.volume)
    protected lazy val hl2: Array[Double]  = extract(hl2Of(_))
    protected lazy val hlc3: Array[Double] = extract(hlc3Of(_))
  }
}

/** Candle windows of one size that move on by one candle at a time, oldest window first. They are read again and again, so their prices are
  * kept in arrays, from which a window is a slice. Two series are never equal, so lines of different datasets cannot be mixed up.
  */
final class WindowSeries private (newestFirst: Array[PriceRange], windowSize: Int):
  val size: Int = newestFirst.length - windowSize + 1

  private def column(select: PriceRange => Double): Array[Double] = newestFirst.map(select)

  private lazy val allClosings = column(_.close)
  private lazy val allOpenings = column(_.open)
  private lazy val allHighs    = column(_.high)
  private lazy val allLows     = column(_.low)
  private lazy val allVolumes  = column(_.volume)
  private lazy val allHl2      = column(NumericalWindow.hl2Of(_))
  private lazy val allHlc3     = column(NumericalWindow.hlc3Of(_))

  private[signal] def window(position: Int): NumericalWindow = new NumericalWindow {
    private val from = WindowSeries.this.size - 1 - position

    private def slice(all: Array[Double]): Array[Double] = Arrays.copyOfRange(all, from, from + windowSize)

    lazy val closings: Array[Double]       = slice(allClosings)
    lazy val openings: Array[Double]       = slice(allOpenings)
    lazy val highs: Array[Double]          = slice(allHighs)
    lazy val lows: Array[Double]           = slice(allLows)
    lazy val volumes: Array[Double]        = slice(allVolumes)
    protected lazy val hl2: Array[Double]  = slice(allHl2)
    protected lazy val hlc3: Array[Double] = slice(allHlc3)
  }

object WindowSeries:
  /** The series that these consecutive windows make up, if they are of one size and each moves on by one candle. */
  def from(windows: List[MarketTimeSeriesData]): Option[WindowSeries] =
    windows.headOption.flatMap { first =>
      val consecutive = windows.lazyZip(windows.drop(1)).forall((previous, next) => next.prices.tail == previous.prices.init)
      Option.when(consecutive) {
        new WindowSeries((windows.tail.reverse.map(_.prices.head) ::: first.prices.toList).toArray, first.candleCount)
      }
    }
