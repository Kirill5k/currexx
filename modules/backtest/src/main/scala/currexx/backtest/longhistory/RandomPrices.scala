package currexx.backtest.longhistory

import cats.syntax.traverse.*
import currexx.domain.market.PriceRange

import java.util.SplittableRandom

/** Prices nobody can predict, made from real ones. What a strategy earns on them is luck. */
object RandomPrices:

  /** The same candles, each one turned the other way or left alone by the toss of a coin.
    *
    * A candle keeps its time, its volume and the size of its body, wicks and gap, so volatility and trading hours stay as they were. Only
    * its direction is random. The coin depends on the seed and the hour alone: all pairs turn together, and so move with or against each
    * other as much as they really did.
    */
  def copy(candles: Vector[PriceRange], seed: Long): Vector[PriceRange] =
    candles.headOption.fold(candles) { first =>
      candles
        .mapAccumulate((first.open, first.open)) { case ((realClose, copiedClose), candle) =>
          val turned = new SplittableRandom(seed * 1_000_003L + candle.time.getEpochSecond / 3600).nextBoolean()

          def move(from: Double, ratio: Double): Double = if (turned) from / ratio else from * ratio

          val open  = move(copiedClose, candle.open / realClose)
          val close = move(open, candle.close / candle.open)
          // A turned candle reaches as far down as the real one reached up
          val wicks = List(move(open, candle.high / candle.open), move(open, candle.low / candle.open))

          (candle.close, close) -> candle.copy(open = open, high = wicks.max, low = wicks.min, close = close)
        }
        ._2
    }
