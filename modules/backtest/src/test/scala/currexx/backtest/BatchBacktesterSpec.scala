package currexx.backtest

import currexx.backtest.types.given
import currexx.clients.broker.{Broker, BrokerAccount}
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
      .collect(List(TradeOrderPlacement(UserId("batch"), order, BrokerAccount(Broker.Oanda, "account", true), start)), marks, settings)
      .fold(error => fail(error.getMessage, error), identity)
  }

  "StrategyAnalyser.report" should {
    "put every pair that was simulated on the one account" in {
      val audUsd  = CurrencyPair.fromUnsafe("AUDUSD")
      val perPair = List(
        eurUsd -> member(eurUsd, BigDecimal("0.8")),
        audUsd -> member(audUsd, BigDecimal("0.9")),
        nzdUsd -> member(nzdUsd, BigDecimal("0.5"))
      )
      val report = StrategyAnalyser.report("s2", perPair)

      // The three pairs are down 200, 100 and 500 in the same hour, which is 8% of the one balance they share
      report must include("DD=8.00%  (one 10000.00 balance trading AUDUSD, EURUSD, NZDUSD)")
      // and 2.67% of the three balances the headline pools
      report must include("DD=2.67%  biggestWin")
    }
  }

  "BatchBacktester.runOne" should {
    "report the strategy name and requested candle count" in
      BatchBacktester.runOne("s2", TestStrategy.s2_optimized, datasets, CandleCount.fromUnsafe(219)).asserting { line =>
        line.split("\\s+").take(2).toList mustBe List("s2", "candles=219")
      }

    "end the line with the drawdown of one account trading every pair, after the pooled figures" in
      BatchBacktester.runOne("s2", TestStrategy.s2_optimized, datasets, CandleCount.fromUnsafe(100)).asserting { line =>
        "(\\w+)=".r.findAllMatchIn(line).map(_.group(1)).toList mustBe
          List("candles", "net", "closed", "forced", "win", "exp", "PF", "DD", "Sharpe", "gross", "costs", "acctDD")
      }

    "report the pooled drawdown as the account's when a single pair was simulated" in
      BatchBacktester.runOne("s2", TestStrategy.s2_optimized, datasets, CandleCount.fromUnsafe(100)).asserting { line =>
        def figure(name: String) = s"\\b$name=\\s*([\\d.]+)%".r.findFirstMatchIn(line).map(_.group(1))
        figure("acctDD") must not be empty
        figure("acctDD") mustBe figure("DD")
      }

    "reject a window that consumes all 220 fixture candles" in
      BatchBacktester.runOne("s2", TestStrategy.s2_optimized, datasets, CandleCount.fromUnsafe(220)).attempt.asserting {
        case Left(error: IllegalArgumentException) => error.getMessage must include("Insufficient market-data windows")
        case other                                 => fail(s"Expected insufficient history, got $other")
      }
  }
}
