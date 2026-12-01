package currexx.backtest

import currexx.domain.market.CandleCount
import kirill5k.common.cats.test.IOWordSpec

class BatchBacktesterSpec extends IOWordSpec {
  private val datasets = List(MarketDataProvider.Dataset("eur-usd-1h-walk-forward-full.csv"))

  "BatchBacktester.runOne" should {
    "report the strategy name and requested candle count" in {
      BatchBacktester.runOne("s2", TestStrategy.s2_optimized, datasets, CandleCount.fromUnsafe(219)).asserting { line =>
        line.split("\\s+").take(2).toList mustBe List("s2", "candles=219")
      }
    }

    "reject a window that consumes all 220 fixture candles" in {
      BatchBacktester.runOne("s2", TestStrategy.s2_optimized, datasets, CandleCount.fromUnsafe(220)).attempt.asserting {
        case Left(error: IllegalArgumentException) => error.getMessage must include("Insufficient market-data windows")
        case other                                 => fail(s"Expected insufficient history, got $other")
      }
    }
  }
}
