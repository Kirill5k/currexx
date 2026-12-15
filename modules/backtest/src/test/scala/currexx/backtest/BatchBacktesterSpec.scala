package currexx.backtest

import currexx.backtest.types.given
import currexx.clients.broker.BrokerParameters
import currexx.core.trade.TradeOrderPlacement
import currexx.domain.market.{CandleCount, CurrencyPair, TradeOrder}
import currexx.domain.user.UserId
import kirill5k.common.cats.test.IOWordSpec

import java.time.Instant

class BatchBacktesterSpec extends IOWordSpec {
  private val datasets = List(MarketDataProvider.Dataset("eur-usd-1h-walk-forward-full.csv"))
  private val eurUsd   = CurrencyPair.fromUnsafe("EURUSD")
  private val nzdUsd   = CurrencyPair.fromUnsafe("NZDUSD")

  // A long of 1,000 units bought at 1.0, marked at `low` an hour later and at 1.1 at the end
  private def member(pair: CurrencyPair, low: BigDecimal): OrderStats = {
    val start    = Instant.parse("2025-01-01T00:00:00Z")
    val settings = RiskSettings(transactionCosts = TransactionCosts(spreadPips = BigDecimal(0), slippagePipsPerSide = BigDecimal(0)))
    val order    = TradeOrder.Enter(TradeOrder.Position.Buy, pair, BigDecimal(1), BigDecimal("0.01"))
    val marks = List(MarketMark(1, start), MarketMark(low, start.plusSeconds(3600)), MarketMark(BigDecimal("1.1"), start.plusSeconds(7200)))
    OrderStatsCollector
      .collect(List(TradeOrderPlacement(UserId("batch"), order, BrokerParameters.Oanda("key", true, "account"), start)), marks, settings)
      .fold(error => fail(error.getMessage, error), identity)
  }

  "BatchBacktester.demoAccount" should {
    "name the demo account's pairs as the majors without NZD/USD" in {
      BatchBacktester.demoAccountPairs.map(_.toString) mustBe List("AUDUSD", "EURUSD", "GBPUSD", "USDCAD", "USDCHF")
      MarketDataProvider.dukascopy.majors1hSearched.map(_.currencyPair).diff(BatchBacktester.demoAccountPairs) mustBe List(nzdUsd)
    }

    "put the demo account's pairs on one balance and leave NZD/USD out" in {
      val audUsd  = CurrencyPair.fromUnsafe("AUDUSD")
      val perPair = List(
        eurUsd -> member(eurUsd, BigDecimal("0.8")),
        audUsd -> member(audUsd, BigDecimal("0.9")),
        nzdUsd -> member(nzdUsd, BigDecimal("0.5"))
      )
      val demo = BatchBacktester.demoAccount(perPair, BatchBacktester.riskSettings.initialBalance)
      // Only the pairs that were simulated are named, not every pair the demo account trades
      demo.map(_.pairs) mustBe Some(List(audUsd, eurUsd))
      val account = demo.get.stats

      account.initialBalance mustBe BigDecimal(10000)
      account.total mustBe 2
      account.completedTrades.map(_.currencyPair) must contain theSameElementsAs List(audUsd, eurUsd)
      // The two pairs are down 100 and 200 in the same hour, which is 3% of the one balance they share
      account.maxDrawdownPercent mustBe BigDecimal(3)
      account.totalProfit mustBe BigDecimal(200)
    }

    "be no account at all, rather than one that earned nothing, when none of its pairs was simulated" in {
      val perPair = List(nzdUsd -> member(nzdUsd, BigDecimal("0.5")))
      BatchBacktester.demoAccount(perPair, BatchBacktester.riskSettings.initialBalance) mustBe None
      BatchBacktester.demoAccount(Nil, BatchBacktester.riskSettings.initialBalance) mustBe None

      val report = StrategyAnalyser.report("s2", perPair)
      report must include("none of the demo account's pairs was simulated")
      (report must not).include("balance trading")
    }

    "name in the analysis only the pairs that share the balance" in {
      val report =
        StrategyAnalyser.report("s2", List(eurUsd -> member(eurUsd, BigDecimal("0.8")), nzdUsd -> member(nzdUsd, BigDecimal("0.5"))))
      report must include("balance trading EURUSD)")
    }
  }

  "BatchBacktester.runOne" should {
    "report the strategy name and requested candle count" in
      BatchBacktester.runOne("s2", TestStrategy.s2_optimized, datasets, CandleCount.fromUnsafe(219)).asserting { line =>
        line.split("\\s+").take(2).toList mustBe List("s2", "candles=219")
      }

    "end the line with the demo account's net and drawdown, after the pooled figures" in
      BatchBacktester.runOne("s2", TestStrategy.s2_optimized, datasets, CandleCount.fromUnsafe(100)).asserting { line =>
        "(\\w+)=".r.findAllMatchIn(line).map(_.group(1)).toList mustBe
          List("candles", "net", "closed", "forced", "win", "exp", "PF", "DD", "Sharpe", "gross", "costs", "acctNet", "acctDD")
      }

    "reject a window that consumes all 220 fixture candles" in
      BatchBacktester.runOne("s2", TestStrategy.s2_optimized, datasets, CandleCount.fromUnsafe(220)).attempt.asserting {
        case Left(error: IllegalArgumentException) => error.getMessage must include("Insufficient market-data windows")
        case other                                 => fail(s"Expected insufficient history, got $other")
      }
  }
}
