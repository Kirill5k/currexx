package currexx.backtest

import cats.effect.{IO, IOApp}
import cats.syntax.traverse.*
import currexx.backtest.services.{PeriodSimulation, TestServices}
import currexx.core.signal.SignalDetector
import currexx.domain.market.CandleCount
import fs2.Stream
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

object BatchBacktester extends IOApp.Simple {
  inline given logger: Logger[IO] = Slf4jLogger.getLogger[IO]

  val riskSettings: RiskSettings = RiskSettings()

  // Choose DataProvider.Oanda or DataProvider.Dukascopy before running from the IDE.
  private val dataSource = MarketDataProvider.oanda

  def runOne(
      name: String,
      ts: TestStrategy,
      datasets: List[MarketDataProvider.Dataset],
      candleCount: CandleCount
  ): IO[String] =
    Stream
      .emits(datasets)
      .parEvalMap(6) { dataset =>
        for
          settings = TestSettings.make(dataset.currencyPair, ts.rules, List(ts.indicator))
          services   <- TestServices.make[IO](settings)
          orderStats <- PeriodSimulation.runStream(
            services,
            MarketDataProvider.read[IO](dataset, candleCount),
            SignalDetector.pure,
            riskSettings
          )
        yield orderStats
      }
      .compile
      .toList
      .map { stats =>
        val portfolio = OrderStats.combine(stats)
        // The other figures give every dataset a balance of its own, which makes their drawdown percentage several times smaller than
        // one account trading all of them would see. The trades are the same, so that account's net is the pooled net.
        val accountDD    = OrderStats.combineAsAccount(stats, riskSettings.initialBalance).maxDrawdownPercent
        val winPct       = portfolio.winRate * 100
        val drawdown     = portfolio.maxDrawdownPercent
        val profitFactor = portfolio.profitFactor.fold("    N/A")(pf => f"$pf%7.3f")
        val sharpe       = portfolio.sharpeRatio.toOption.fold("    N/A")(s => f"$s%7.3f")
        f"$name%-25s candles=${candleCount.value}%d net=${portfolio.totalProfit}%10.5f  closed=${portfolio.total}%5d  forced=${portfolio.forcedClosureCount}%2d  " +
          f"win=$winPct%6.2f%%  exp=${portfolio.expectancy}%9.6f  PF=$profitFactor  " +
          f"DD=$drawdown%6.2f%%  Sharpe=$sharpe  gross=${portfolio.preCostProfit}%10.5f  " +
          f"costs=${portfolio.totalCosts}%9.5f  acctDD=$accountDD%6.2f%%"
      }

  /** Report the Dukascopy search years separately and as one continuous run, followed by the period reused for s10_v2 development. */
  override val run: IO[Unit] = List(
    "2023-07..2024-06 (12 months, Dukascopy search period)"                 -> dataSource.majors1h_202307_202406,
    "2024-07..2025-06 (12 months, Dukascopy search period)"                 -> dataSource.majors1h_202407_202506,
    "2023-07..2025-06 (24 months, both search periods as one run per pair)" -> dataSource.majors1hSearched,
    "2025-12..2026-06 (7 months, reused for s10_v2 development)"            -> dataSource.majors1h_202512_202606
  ).traverse { case (label, datasets) =>
    StrategyCatalogue.entries
      .flatTraverse { entry =>
        entry.batchCandleCounts.traverse(count => runOne(entry.name, entry.strategy, datasets, count))
      }
      .map(lines => s"--- $label ---\n${lines.mkString("\n")}")
  }.flatMap { sections =>
    val balance = riskSettings.initialBalance.value
    IO.println(s"""
         |===== BATCH RESULTS (${dataSource.name}, simulation version ${PeriodSimulation.simulationVersion}) =====
         |
         |${sections.mkString("\n\n")}
         |
         |forced - positions still open when the data ran out, liquidated at the final mark price
         |exp - expectancy - Average net profit per closed trade
         |PF - profit factor - Relationship between winning and losing closed trades (1.5 means ${"$"}1.50 won for every ${"$"}1 lost)
         |DD - drawdown - Largest peak-to-trough decline in portfolio equity at candle closes and executions, including open P&L and costs
         |sharpe - Risk-adjusted performance calculated from monthly equity returns and annualized. Higher means returns were more consistent
         |acctDD - drawdown of one $balance account making the same trades on every pair of the section.
         |  Every other figure gives each pair its own $balance balance and pools them
         |""".stripMargin)
  }
}
