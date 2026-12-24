package currexx.backtest.longhistory

import cats.effect.IO
import currexx.backtest.MarketDataProvider.Dataset
import currexx.backtest.TestStrategy
import currexx.core.trade.{Rule, TradeAction, TradeStrategy}
import currexx.domain.market.{CandleCount, CurrencyPair, PriceRange}
import currexx.domain.signal.{Direction, Indicator, ValueSource, ValueTransformation as VT}
import kirill5k.common.cats.test.IOWordSpec

import java.time.Instant
import java.time.temporal.ChronoUnit

class LongHistoryTestSpec extends IOWordSpec {
  private val followTrend: TestStrategy = TestStrategy(
    Indicator.TrendChangeDetection(ValueSource.Close, VT.SMA(5)),
    TradeStrategy(
      List(
        Rule(TradeAction.OpenLong, Rule.Condition.TrendChangedTo(Direction.Upward)),
        Rule(TradeAction.OpenShort, Rule.Condition.TrendChangedTo(Direction.Downward))
      ),
      Nil
    )
  )

  private val candleCount = CandleCount.fromUnsafe(20)

  /** A hundred days in which the price swings 2% up and down every ten days: a trend anyone can follow. */
  private val swinging: Vector[PriceRange] = {
    def price(hour: Int): Double = 1.1 * math.exp(0.02 * math.sin(2 * math.Pi * hour / 240))
    Vector.tabulate(100 * 24) { hour =>
      val (open, close) = (price(hour), price(hour + 1))
      PriceRange(open, open.max(close), open.min(close), close, 1000, Instant.parse("2020-01-01T00:00:00Z").plus(hour, ChronoUnit.HOURS))
    }
  }

  private def testOn(candles: Vector[PriceRange]): LongHistoryTest[IO] =
    LongHistoryTest.onHistories[IO](List("eur-usd", "aud-usd").map(pair => Dataset(s"$pair-1h-in-memory.csv") -> candles))

  private def failedRules(result: LongHistoryResult): List[String] = result.checks.filterNot(_.passed).map(_.rule)

  "LongHistoryTest" should {
    "pass a strategy that follows a real trend" in
      testOn(swinging).test(followTrend, candleCount).asserting { result =>
        failedRules(result) mustBe Nil
        result.passed mustBe true
        result.luckierCopies mustBe Some(0)
        result.candleCount mustBe candleCount
        result.profitByYear.keySet mustBe Set(2020)
        result.stressedNetProfit must be < result.netProfit
      }

    "fail the same strategy on random prices, without trying it on more of them" in
      testOn(RandomPrices.copy(swinging, seed = 1000)).test(followTrend, candleCount).asserting { result =>
        failedRules(result) must contain("t-statistic")
        result.passed mustBe false
        result.luckierCopies mustBe None
      }

    "simulate the real prices of every pair" in
      testOn(swinging).simulate(followTrend, candleCount).asserting { stats =>
        stats.map(_._1) mustBe List("EURUSD", "AUDUSD").map(CurrencyPair.fromUnsafe)
        stats.foreach(_._2.total must be > 15)
        succeed
      }
  }

  "The test's rules" should {
    val passed = LongHistoryResultFixture.passed

    "need a t-statistic of 2, a profit at higher costs and at most one luckier random copy" in {
      failedRules(passed) mustBe Nil
      failedRules(passed.copy(tStatistic = 2.0)) mustBe Nil
      failedRules(passed.copy(tStatistic = 1.9999)) mustBe List("t-statistic")
      failedRules(passed.copy(stressedNetProfit = BigDecimal(0))) mustBe List("higher-costs")
      failedRules(passed.copy(luckierCopies = Some(2))) mustBe List("random-prices")
      passed.summary must (include("PASSED").and(include("luckier= 1/40")))
    }

    "not pass a strategy that was never tried on random prices" in {
      val untried = passed.copy(tStatistic = 1.2, luckierCopies = None)
      failedRules(untried) mustBe List("t-statistic")
      untried.summary must (include("failed").and(include("luckier=    -")))
      passed.copy(luckierCopies = None).passed mustBe false
    }

    "measure the average month in its own uncertainty" in {
      LongHistoryTest.tStatistic(List(1, 2, 3).map(BigDecimal(_))) mustBe 3.4641
      LongHistoryTest.tStatistic(List(-1, -2, -3).map(BigDecimal(_))) mustBe -3.4641
      LongHistoryTest.tStatistic(List.fill(12)(BigDecimal(0))) mustBe 0.0
    }
  }
}
