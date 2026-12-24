package currexx.backtest.longhistory

import cats.effect.IO
import cats.syntax.traverse.*
import currexx.backtest.MarketDataProvider
import currexx.backtest.MarketDataProvider.Dataset
import currexx.domain.market.PriceRange
import kirill5k.common.cats.test.IOWordSpec

import java.time.Instant

class RandomPricesSpec extends IOWordSpec {
  private def halfYear(pair: String): IO[Vector[PriceRange]] =
    MarketDataProvider.candles[IO](Dataset(s"oanda-historic-data/$pair-1h-2016-01-2016-06.csv"))

  private def body(candle: PriceRange): Double = math.log(candle.close / candle.open)

  /** Whether the copy kept each candle's direction; candles that closed where they opened have none. */
  private def kept(real: Vector[PriceRange], copy: Vector[PriceRange]): Map[Instant, Boolean] =
    real.zip(copy).filter((r, _) => r.close != r.open).map((r, c) => r.time -> (body(r).sign == body(c).sign)).toMap

  "RandomPrices.copy" should {
    "keep every candle's time, volume, body, wicks and gap" in
      halfYear("eur-usd").asserting { real =>
        val copy = RandomPrices.copy(real, seed = 1)

        copy.map(c => (c.time, c.volume)) mustBe real.map(c => (c.time, c.volume))
        real.zip(copy).foreach { (r, c) =>
          body(c).abs mustBe (body(r).abs +- 1e-9)
          math.log(c.high / c.low) mustBe (math.log(r.high / r.low) +- 1e-9)
          c.high must be >= math.max(c.open, c.close) - 1e-9
          c.low must be <= math.min(c.open, c.close) + 1e-9
        }
        def gaps(candles: Vector[PriceRange]): Vector[Double] =
          candles.zip(candles.tail).map((previous, next) => math.log(next.open / previous.close).abs)
        gaps(copy).zip(gaps(real)).foreach((copied, original) => copied mustBe (original +- 1e-9))
        succeed
      }

    "leave no direction to predict" in
      halfYear("eur-usd").asserting { real =>
        (1L to 40L).foreach { seed =>
          val directions = kept(real, RandomPrices.copy(real, seed)).toList.sortBy(_._1).map(_._2)
          val repeated   = directions.zip(directions.tail).count(_ == _)
          // Four standard deviations of a fair coin tossed 3,000 times is 3.7%
          withClue(s"seed $seed: ") {
            directions.count(identity).toDouble / directions.size mustBe (0.5 +- 0.037)
            repeated.toDouble / directions.size mustBe (0.5 +- 0.037)
          }
        }
        succeed
      }

    "turn all pairs in the same hours" in
      List("eur-usd", "usd-cad").traverse(halfYear).asserting { histories =>
        val List(eur, cad) = histories.map(real => kept(real, RandomPrices.copy(real, seed = 7))): @unchecked
        val shared         = eur.keySet.intersect(cad.keySet)

        shared.size must be > 2500
        shared.filter(time => eur(time) != cad(time)) mustBe empty
      }

    "repeat itself for one seed and differ for another" in
      halfYear("eur-usd").asserting { real =>
        RandomPrices.copy(real, seed = 1) mustBe RandomPrices.copy(real, seed = 1)
        RandomPrices.copy(real, seed = 1) must not be RandomPrices.copy(real, seed = 2)
        RandomPrices.copy(Vector.empty, seed = 1) mustBe empty
      }
  }
}
