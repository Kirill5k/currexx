package currexx.backtest

import cats.effect.{IO, IOApp}
import cats.syntax.traverse.*
import currexx.backtest.services.{PeriodSimulation, TestServices}
import currexx.core.signal.SignalDetector
import currexx.domain.market.{CandleCount, CurrencyPair}
import eu.timepit.refined.types.numeric.PosBigDecimal
import fs2.Stream
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

object BatchBacktester extends IOApp.Simple {
  inline given logger: Logger[IO] = Slf4jLogger.getLogger[IO]

  val riskSettings: RiskSettings = RiskSettings()

  /** The pairs the Oanda demo account trades together on one balance: the majors without NZD/USD. */
  val demoAccountPairs: List[CurrencyPair] = List("AUDUSD", "EURUSD", "GBPUSD", "USDCAD", "USDCHF").map(CurrencyPair.fromUnsafe(_))

  /** One balance trading together those of the demo account's pairs that were simulated. */
  final case class DemoAccount(pairs: List[CurrencyPair], stats: OrderStats)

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
        yield dataset.currencyPair -> orderStats
      }
      .compile
      .toList
      .map { statsPerPair =>
        val portfolio    = OrderStats.combine(statsPerPair.map(_._2))
        val account      = demoAccount(statsPerPair, riskSettings.initialBalance).map(_.stats)
        val accountNet   = account.fold("       N/A")(stats => f"${stats.totalProfit}%10.5f")
        val accountDD    = account.fold("    N/A")(stats => f"${stats.maxDrawdownPercent}%6.2f%%")
        val winPct       = portfolio.winRate * 100
        val drawdown     = portfolio.maxDrawdownPercent
        val profitFactor = portfolio.profitFactor.fold("    N/A")(pf => f"$pf%7.3f")
        val sharpe       = portfolio.sharpeRatio.toOption.fold("    N/A")(s => f"$s%7.3f")
        f"$name%-25s candles=${candleCount.value}%d net=${portfolio.totalProfit}%10.5f  closed=${portfolio.total}%5d  forced=${portfolio.forcedClosureCount}%2d  " +
          f"win=$winPct%6.2f%%  exp=${portfolio.expectancy}%9.6f  PF=$profitFactor  " +
          f"DD=$drawdown%6.2f%%  Sharpe=$sharpe  gross=${portfolio.preCostProfit}%10.5f  " +
          f"costs=${portfolio.totalCosts}%9.5f  acctNet=$accountNet  acctDD=$accountDD"
      }

  /** What the demo account's pairs did to one balance. The other figures give every dataset a balance of its own, which makes their
    * drawdown percentage several times smaller than that account would see.
    *
    * There is no such account when none of its pairs was simulated: that is not an account which earned nothing.
    */
  def demoAccount(statsPerPair: List[(CurrencyPair, OrderStats)], balance: PosBigDecimal): Option[DemoAccount] =
    val traded = statsPerPair.filter((pair, _) => demoAccountPairs.contains(pair))
    Option.when(traded.nonEmpty)(DemoAccount(traded.map(_._1).distinct.sorted, OrderStats.combineAsAccount(traded.map(_._2), balance)))

  /** Report the Dukascopy search years separately and as one continuous run, followed by the period reused for s10_v2 development. */
  override val run: IO[Unit] = List(
    "2023-07..2024-06 (12 months, Dukascopy search period)"                 -> dataSource.majors1h_202307_202406,
    "2024-07..2025-06 (12 months, Dukascopy search period)"                 -> dataSource.majors1h_202407_202506,
    "2023-07..2025-06 (24 months, both search periods as one run per pair)" -> dataSource.majors1hSearched,
    "2025-12..2026-06 (7 months, reused for s10_v2 development)"            -> dataSource.majors1h_202512_202606
  ).traverse { case (label, datasets) =>
    StrategyCatalogue.batch
      .flatTraverse { entry =>
        entry.batchCandleCounts.traverse(count => runOne(entry.name, entry.strategy, datasets, count))
      }
      .map(lines => s"--- $label ---\n${lines.mkString("\n")}")
  }.flatMap { sections =>
    val balance      = riskSettings.initialBalance.value
    val accountPairs = demoAccountPairs.mkString(", ")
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
         |acctNet, acctDD - net and drawdown of one $balance account trading $accountPairs together.
         |  Every other figure gives each pair its own $balance balance and pools them
         |""".stripMargin)
  }
}
