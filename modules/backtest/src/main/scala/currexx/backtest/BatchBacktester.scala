package currexx.backtest

import cats.effect.syntax.concurrent.*
import cats.effect.{IO, IOApp}
import cats.syntax.foldable.*
import currexx.backtest.MarketDataProvider.{Dataset, DateRange}
import currexx.backtest.services.PeriodSimulation
import currexx.domain.market.CandleCount

/** Runs every strategy below on every period below, to compare them side by side. */
object BatchBacktester extends IOApp.Simple {

  val strategies: List[StrategyCatalogue.Entry] = StrategyCatalogue.entries

  /** The test years are not here on purpose. Years that are looked at while a strategy is being tuned are no longer a fair test of it. */
  val periods: List[(DateRange, String)] =
    MarketDataProvider.searchedYears
      .split(partMonths = 12)
      .map(_ -> "searched by the optimiser") ++
      List(
        MarketDataProvider.searchedYears          -> "all of the above as one run",
        DateRange.inclusive("2025-12", "2026-06") -> "reused for developing s10_v2"
      )

  private val riskSettings = RiskSettings()

  override def run: IO[Unit] =
    for
      _ <- IO.println(s"===== BATCH RESULTS (Oanda, simulation version ${PeriodSimulation.simulationVersion}) =====")
      runs = strategies.flatMap(entry => entry.batchCandleCounts.map(entry -> _))
      _ <- periods.traverse_ { (period, note) =>
        runs
          .parTraverseN(3)((entry, candleCount) => runOne(entry.name, entry.strategy, MarketDataProvider.majors1h(period), candleCount))
          .flatMap(lines => IO.println(s"\n--- $period (${period.months.size} months, $note) ---\n${lines.mkString("\n")}"))
      }
      _ <- IO.println(legend)
    yield ()

  def runOne(name: String, strategy: TestStrategy, datasets: List[Dataset], candleCount: CandleCount): IO[String] =
    datasets
      .parTraverseN(6) { dataset =>
        PeriodSimulation.runStrategy(strategy, dataset.currencyPair, MarketDataProvider.read[IO](dataset, candleCount), riskSettings)
      }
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

  private def legend: String = {
    val balance = riskSettings.initialBalance.value
    s"""
       |forced - positions still open when the data ran out, liquidated at the final mark price
       |exp - expectancy - Average net profit per closed trade
       |PF - profit factor - Relationship between winning and losing closed trades (1.5 means ${"$"}1.50 won for every ${"$"}1 lost)
       |DD - drawdown - Largest peak-to-trough decline in portfolio equity at candle closes and executions, including open P&L and costs
       |sharpe - Risk-adjusted performance calculated from monthly equity returns and annualized. Higher means returns were more consistent
       |acctDD - drawdown of one $balance account making the same trades on every pair of the section.
       |  Every other figure gives each pair its own $balance balance and pools them
       |
       |All of these months were searched or used to develop a strategy, so good figures here prove nothing.
       |LongHistoryTester tells which strategies also pass on ${MarketDataProvider.testYears}
       |""".stripMargin
  }
}
