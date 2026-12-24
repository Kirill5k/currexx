package currexx.backtest.optimizer

import currexx.backtest.{CompletedTrade, DataWindow, MarketMark, OrderStats, OrderStatsCollector, RiskRatio, RiskSettings, TransactionCosts}
import currexx.backtest.types.given
import currexx.clients.broker.BrokerParameters
import currexx.core.trade.TradeOrderPlacement
import currexx.domain.market.TradeOrder.{Enter, Exit, Position}
import currexx.domain.market.{Currency, CurrencyPair}
import currexx.domain.user.UserId
import eu.timepit.refined.types.numeric.PosBigDecimal
import org.scalatest.matchers.must.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.time.Instant
import scala.concurrent.duration.*
import scala.language.implicitConversions

class ScoringFunctionSpec extends AnyWordSpec with Matchers {

  private val start = Instant.parse("2025-01-01T00:00:00Z")
  private val pairs = List(
    CurrencyPair(Currency.EUR, Currency.USD),
    CurrencyPair(Currency.GBP, Currency.USD),
    CurrencyPair(Currency.USD, Currency.CAD)
  )

  private def statsFor(
      pair: CurrencyPair,
      netProfits: List[BigDecimal],
      costPerTrade: BigDecimal = BigDecimal(0),
      initialBalance: BigDecimal = BigDecimal(10000),
      invalidOrderCount: Int = 0,
      // Wide enough by default that every trade lands in its own calendar month, which is what gives the monthly
      // return series something to measure. Narrow it to pack a run of trades into a single month.
      spacing: FiniteDuration = 32.days,
      // Absent by default, which leaves anything measured per month falling back on the span of the trades. Supply one
      // to say which months the run was actually offered.
      dataWindow: Option[DataWindow] = None
  ): OrderStats = {
    val trades = netProfits.zipWithIndex.map { case (netProfit, index) =>
      val closedAt = start.plusSeconds(index.toLong * spacing.toSeconds)
      CompletedTrade(
        currencyPair = pair,
        position = Position.Buy,
        openedAt = closedAt.minusSeconds(1.hour.toSeconds),
        closedAt = closedAt,
        entryPrice = BigDecimal(1),
        exitPrice = BigDecimal(1),
        volume = BigDecimal("0.1"),
        grossProfit = netProfit + costPerTrade,
        costs = costPerTrade,
        netProfit = netProfit
      )
    }
    OrderStats.fromTrades(
      trades = trades,
      settings = RiskSettings(initialBalance = PosBigDecimal.unsafeFrom(initialBalance)),
      invalidOrderCount = invalidOrderCount,
      dataWindow = dataWindow
    )
  }

  /** A window covering the twelve calendar months from `start`. */
  private val fullYear = Some(DataWindow(start, start.plusSeconds(360L * 24 * 60 * 60)))

  /** Stats built from trades closing at times given outright, for the cases that turn on where a close lands. */
  private def statsClosingAt(
      pair: CurrencyPair,
      trades: List[(BigDecimal, Instant)],
      dataWindow: Option[DataWindow]
  ): OrderStats =
    OrderStats.fromTrades(
      trades = trades.map { case (netProfit, closedAt) =>
        CompletedTrade(
          currencyPair = pair,
          position = Position.Buy,
          openedAt = closedAt.minusSeconds(1.hour.toSeconds),
          closedAt = closedAt,
          entryPrice = BigDecimal(1),
          exitPrice = BigDecimal(1),
          volume = BigDecimal("0.1"),
          grossProfit = netProfit,
          costs = BigDecimal(0),
          netProfit = netProfit
        )
      },
      settings = RiskSettings(),
      dataWindow = dataWindow
    )

  /** Trades closing ten to the month, which is the rate both scoring functions ask for by default.
    *
    * `statsFor` spaces trades evenly, so its default of one a month puts every fixture built that way permanently below the trade floor.
    * Cases about anything other than sample size need to clear it, and clearing it means trading at the rate rather than reaching some
    * total: `months * 10` trades three days apart.
    */
  private def statsAtFloorRate(pair: CurrencyPair, monthlyProfit: BigDecimal, months: Int): OrderStats =
    statsFor(pair, List.fill(months * 10)(monthlyProfit / 10), spacing = 3.days)

  /** Identical orders earning 300 at the end of March, with the supplied equity path while the position remains open. */
  private def statsMarkedAt(prices: List[(String, String)]): OrderStats = {
    val end          = Instant.parse("2025-03-31T23:00:00Z")
    val userId       = UserId("user-1")
    val brokerParams = BrokerParameters.Oanda("key", true, "account").account
    val orders       = List(
      TradeOrderPlacement(userId, Enter(Position.Buy, pairs.head, BigDecimal(1), BigDecimal(1)), brokerParams, start),
      TradeOrderPlacement(userId, Exit(pairs.head, Some(BigDecimal("1.03"))), brokerParams, end)
    )
    OrderStatsCollector
      .collect(
        orders = orders,
        settings = RiskSettings(
          unitsPerLot = BigDecimal(10000),
          transactionCosts = TransactionCosts(spreadPips = BigDecimal(0), slippagePipsPerSide = BigDecimal(0))
        ),
        dataWindow = Some(DataWindow(start, end)),
        marketMarks = prices.map { case (time, price) => MarketMark(BigDecimal(price), Instant.parse(time)) }
      )
      .fold(error => fail("Marked trade fixture was rejected", error), identity)
  }

  private val permissiveConfig = ScoringFunction.Robust.Config(
    minTradesPerMonth = 1,
    minProfitableDatasetRatio = 1.0,
    maxDrawdownPercent = 100.0
  )

  private def fourMonthStats(lastMonth: BigDecimal): OrderStats =
    statsClosingAt(
      pairs.head,
      List(BigDecimal(100), BigDecimal(100), BigDecimal(100), lastMonth).zipWithIndex.flatMap { case (profit, month) =>
        (1 to 5).map(day => (profit / 5) -> Instant.parse(f"2025-${month + 1}%02d-${day * 5}%02dT12:00:00Z"))
      },
      Some(DataWindow(start, Instant.parse("2025-04-30T23:00:00Z")))
    )

  "ScoringFunction.Robust" should {
    List(
      "full" -> ScoringFunction.Robust(),
      "half" -> ScoringFunction.Robust(ScoringFunction.Robust.Config(minTradesPerMonth = 10))
    ).foreach { case (confidence, scoring) =>
      s"approach zero downside continuously at $confidence sample confidence without rewarding a tiny loss" in {
        val zero       = fourMonthStats(BigDecimal(0))
        val gain       = fourMonthStats(BigDecimal("0.01"))
        val losses     = List("-0.01", "-0.0001", "-0.000001").map(value => fourMonthStats(BigDecimal(value)))
        val zeroScore  = scoring.score(List(zero))
        val gainScore  = scoring.score(List(gain))
        val lossScores = losses.map(stats => scoring.score(List(stats)))

        zero.sortinoRatio mustBe RiskRatio.ZeroDeviation
        losses.foreach(_.sortinoRatio mustBe a[RiskRatio.Defined])
        losses.head.totalProfit must be < gain.totalProfit
        (lossScores :+ zeroScore :+ gainScore).foreach { score =>
          score.isFinite mustBe true
          score must be > 0.0
          score must be <= 3.0
        }
        lossScores mustBe lossScores.sorted
        lossScores.foreach(_ must be < zeroScore)
        gainScore must be >= zeroScore
        (zeroScore - lossScores.last) must be < 0.000001
        // Changing the sign of this tiny month must not change acceptance or introduce another penalty.
        losses.foreach(stats => scoring.violations(List(stats)) mustBe scoring.violations(List(gain)))
      }
    }

    "return zero for no datasets" in {
      ScoringFunction.Robust().score(Nil) mustBe 0.0
    }

    "credit zero-downside metrics with the limit of their bounded score" in {
      val stats = pairs.map(pair => statsAtFloorRate(pair, BigDecimal(100), months = 5))

      // Never a drawdown, never a losing month and never a losing trade, so recovery factor, Sortino and
      // expectancy-to-loss are all undefined and each reaches its bounded maximum. That leaves net return (150
      // trades of 10 against a pooled balance of 30000, so half of the 0.1 target) as the only component below
      // full marks: 0.35 * 0.5 + 3 * (0.30 + 0.175 + 0.175).
      ScoringFunction.Robust().score(stats) mustBe 2.125 +- 0.0001
    }

    "withhold credit for a Sortino ratio that could never be measured" in {
      val scoring = ScoringFunction.Robust()
      val spread  = pairs.map(pair => statsAtFloorRate(pair, BigDecimal(100), months = 5))
      val burst   = pairs.map(pair => statsFor(pair, List.fill(50)(BigDecimal(10)), spacing = 1.hour))

      // Identical trades, profit and drawdown; the only difference is that the burst closed all 150 of them inside one
      // calendar month, leaving no monthly series to measure downside across. Paying that as generously as a year
      // without a losing month buys evidence that was never produced. Trading rarely is already covered by the
      // sample-size penalty, but trading in a burst is not, so the two Nones cannot share a fallback.
      scoring.score(burst) mustBe scoring.score(spread) - 0.525 +- 0.0001
    }

    "discount the credit for an undefined metric when the sample behind it is thin" in {
      // Spread thin rather than simply few: 90 closed trades across twelve months is half the 180 that rate asks of
      // three pairs over a run that long, so each ratio scores 1.5 instead of 3.0, and the sample-size penalty halves
      // the total again on top. The same confidence discount applies to measured ratios with a nonzero denominator.
      val stats = pairs.map(pair => statsFor(pair, List.fill(30)(BigDecimal(10)), spacing = 12.days))

      ScoringFunction.Robust().score(stats) mustBe 0.54 +- 0.0001
    }

    "penalise rather than reject candidates with too few closed trades" in {
      // Both ran for five months. One traded at the rate asked of it and the other at a third of it.
      val scoring = ScoringFunction.Robust()
      val few     = pairs.map(pair => statsFor(pair, List.fill(5)(BigDecimal(10)), spacing = 30.days))
      val enough  = pairs.map(pair => statsAtFloorRate(pair, BigDecimal(100), months = 5))

      scoring.score(few) must be > 0.0
      scoring.score(few) must be < scoring.score(enough)
    }

    "increase fitness steadily as a candidate approaches the minimum trade count" in {
      // A window fixes the run at twelve months however few trades land in it, so the floor stays at 120 across the
      // whole sweep and the only thing moving is how close each candidate gets to it. The rate is pinned rather than
      // defaulted because one dataset at the default of two would put a floor of 24 below every count in the sweep.
      val scoring = ScoringFunction.Robust(ScoringFunction.Robust.Config(minTradesPerMonth = 10))
      val scores  = List(30, 60, 90, 120).map { count =>
        scoring.score(List(statsFor(pairs.head, List.fill(count)(BigDecimal(10)), spacing = 3.days, dataWindow = fullYear)))
      }

      // The whole point of ramping instead of gating: every one of these used to score exactly 0.0, leaving
      // selection with nothing to rank.
      scores.foreach(_ must be > 0.0)
      scores mustBe scores.sorted
      scores.distinct must have size scores.size
    }

    "reject candidates with non-positive expectancy" in {
      val stats = List(statsFor(pairs.head, List(BigDecimal(10), BigDecimal(-20))))

      ScoringFunction.Robust(permissiveConfig).score(stats) mustBe 0.0
    }

    "reject candidates that generated invalid orders" in {
      val stats = List(statsFor(pairs.head, List(BigDecimal(100)), invalidOrderCount = 1))

      ScoringFunction.Robust(permissiveConfig).score(stats) mustBe 0.0
    }

    "penalise candidates below the minimum profit factor" in {
      val stats = List(statsFor(pairs.head, List(BigDecimal(8), BigDecimal(-7))))

      val met        = ScoringFunction.Robust(permissiveConfig.copy(minProfitFactor = 1.1)).score(stats)
      val fallsShort = ScoringFunction.Robust(permissiveConfig.copy(minProfitFactor = 2.0)).score(stats)

      fallsShort must be > 0.0
      fallsShort must be < met
    }

    "treat a candidate with wins and no losses as having an acceptable profit factor" in {
      val stats = List(statsFor(pairs.head, List(BigDecimal("0.001"))))

      ScoringFunction.Robust(permissiveConfig).score(stats) must be > 0.0
    }

    "penalise candidates above the maximum drawdown" in {
      val stats  = List(statsFor(pairs.head, List(BigDecimal(100), BigDecimal(-200), BigDecimal(200)), initialBalance = BigDecimal(1000)))
      val within = ScoringFunction.Robust(permissiveConfig).score(stats)
      val over   = ScoringFunction.Robust(permissiveConfig.copy(maxDrawdownPercent = 15.0)).score(stats)

      over must be > 0.0
      over must be < within
    }

    "penalise unrealized drawdown despite identical winning trades and monthly returns" in {
      val monthEnds = List(
        "2025-01-31T23:00:00Z" -> "1.01",
        "2025-02-28T23:00:00Z" -> "1.02",
        "2025-03-31T23:00:00Z" -> "1.03"
      )
      val steady  = statsMarkedAt(("2025-01-15T00:00:00Z" -> "1.00") :: monthEnds)
      val exposed = statsMarkedAt(("2025-01-15T00:00:00Z" -> "0.80") :: monthEnds)
      val scoring = ScoringFunction.Robust(permissiveConfig.copy(maxDrawdownPercent = 15.0))

      exposed.completedTrades mustBe steady.completedTrades
      exposed.profitByMonth mustBe steady.profitByMonth
      exposed.maxDrawdownPercent mustBe BigDecimal(20)
      steady.maxDrawdownPercent mustBe BigDecimal(0)
      scoring.score(List(exposed)) must be < scoring.score(List(steady))
      scoring.violations(List(exposed)).map(_.constraint) must contain("max drawdown")
      scoring.violations(List(steady)).map(_.constraint) must not contain "max drawdown"
    }

    "penalise candidates whose profit is concentrated in too few datasets" in {
      val stats = List(
        statsFor(pairs(0), List(BigDecimal(100))),
        statsFor(pairs(1), List(BigDecimal(-10))),
        statsFor(pairs(2), List(BigDecimal(-10)))
      )
      val met       = ScoringFunction.Robust(permissiveConfig.copy(minProfitableDatasetRatio = 1.0 / 3.0)).score(stats)
      val tooNarrow = ScoringFunction.Robust(permissiveConfig.copy(minProfitableDatasetRatio = 2.0 / 3.0)).score(stats)

      tooNarrow must be > 0.0
      tooNarrow must be < met
    }

    "penalise candidates whose costs consume too much pre-cost profit" in {
      val stats = List(statsFor(pairs.head, List(BigDecimal(50)), costPerTrade = BigDecimal(50)))

      val affordable = ScoringFunction.Robust(permissiveConfig.copy(maxCostToPreCostProfitRatio = 0.6)).score(stats)
      val expensive  = ScoringFunction.Robust(permissiveConfig.copy(maxCostToPreCostProfitRatio = 0.4)).score(stats)

      expensive must be > 0.0
      expensive must be < affordable
    }

    "favor stronger return and recovery when candidates are otherwise alike" in {
      val weaker   = List(statsFor(pairs.head, List(BigDecimal(20), BigDecimal(-10), BigDecimal(20))))
      val stronger = List(statsFor(pairs.head, List(BigDecimal(100), BigDecimal(-10), BigDecimal(100))))
      val scoring  = ScoringFunction.Robust(permissiveConfig)

      scoring.score(stronger) must be > scoring.score(weaker)
    }

    "allow exceptional candidates to exceed a fitness of one" in {
      val stats = pairs.map(pair => statsAtFloorRate(pair, BigDecimal(10000), months = 5))

      ScoringFunction.Robust().score(stats) must be > 1.0
    }

    "bound a runaway metric so a single axis cannot dominate fitness" in {
      val strong  = pairs.map(pair => statsAtFloorRate(pair, BigDecimal(10000), months = 5))
      val extreme = pairs.map(pair => statsAtFloorRate(pair, BigDecimal(10000000), months = 5))
      val scoring = ScoringFunction.Robust()

      // A 1000x jump on the net-return axis buys about 0.03 of fitness, because the component is already deep into
      // saturation. Without a bound the unbounded logarithm would let one lucky axis outweigh every other combined.
      scoring.score(extreme) - scoring.score(strong) must be < 0.03
      // The other three components have no downside and reach 3.0. The return asymptote keeps the total below 3.0.
      scoring.score(extreme) must be > 2.9
      scoring.score(extreme) must be < 3.0
    }

    "keep ranking candidates a hard ceiling would have scored identically" in {
      val good   = pairs.map(pair => statsAtFloorRate(pair, BigDecimal(2000), months = 5))
      val better = pairs.map(pair => statsAtFloorRate(pair, BigDecimal(4000), months = 5))
      val best   = pairs.map(pair => statsAtFloorRate(pair, BigDecimal(8000), months = 5))

      // Net returns of 1.0, 2.0 and 4.0 against a 0.1 target are all past the point where a ceiling of
      // maxComponentScore used to flatten the component, which handed all three the same fitness and left
      // selection unable to prefer any of them. Saturating asymptotically keeps the ordering intact.
      val scores = List(good, better, best).map(ScoringFunction.Robust().score)

      scores mustBe scores.sorted
      scores.distinct must have size scores.size
    }
  }

  "ScoringFunction.TStatistic" should {
    // The fixtures trade once a month in every pair, so at this rate the number of trades does not lower a score
    val scoring = ScoringFunction.TStatistic(minTradesPerMonth = 1)

    def monthly(profits: Int*): OrderStats = statsFor(pairs.head, profits.map(BigDecimal(_)).toList)

    "return zero for no datasets" in {
      scoring.score(Nil) mustBe 0.0
    }

    "divide the average month of all pairs together by its standard error" in {
      val first  = statsFor(pairs(0), List[BigDecimal](30, -15, 25, 0))
      val second = statsFor(pairs(1), List[BigDecimal](-20, 10, -5, 3))

      // Together the months made 10, -5, 20 and 3: 7 on average, with a standard error of 5.3072
      scoring.score(List(first, second)) mustBe 1.319
    }

    "score a loss below zero, and a steady loss below an uneven one" in {
      val uneven = scoring.score(List(monthly(20, -30, 10, -20)))
      val steady = scoring.score(List(monthly(-10, -5, -8, 3)))

      uneven must be < 0.0
      steady must be < uneven
    }

    "prefer the steadier of two candidates that earned the same total" in {
      scoring.score(List(monthly(20, 30, 10, 20, 15, 25))) must be > scoring.score(List(monthly(-20, -20, 160, -20, 40, -20)))
    }

    "limit what similar months are worth" in {
      scoring.score(List(monthly(100, 101, 100, 99))) mustBe 3.0
      scoring.score(List(monthly(-100, -101, -100, -99))) mustBe ScoringFunction.lowestScore
    }

    "reduce a profit made with too few trades in proportion, but not a loss" in {
      val profit = List(monthly(10, -5, 20, 3))
      val loss   = List(monthly(-10, 5, -20, -3))
      val dense  = ScoringFunction.TStatistic(minTradesPerMonth = 4)

      dense.score(profit) mustBe scoring.score(profit) / 4 +- 0.0001
      dense.score(loss) mustBe scoring.score(loss)
    }

    "count the months that the data covered but the candidate sat out" in {
      val profits    = List[BigDecimal](40, -10, 50, -20, 40, 30)
      val sixMonths  = statsFor(pairs.head, profits)
      val satOutEnds = statsFor(pairs.head, profits, dataWindow = fullYear)

      satOutEnds.profitByMonth must have size 12
      // It made half of the trades asked for as well, which halves its score. The idle months lower it further
      scoring.score(List(satOutEnds)) * 2 must be < scoring.score(List(sixMonths))
    }

    "rank calendar equity gains before a trade closes rather than attributing all profit to its closing month" in {
      def path(february: String) = statsMarkedAt(
        List("2025-01-31T23:00:00Z" -> "1.01", "2025-02-28T23:00:00Z" -> february, "2025-03-31T23:00:00Z" -> "1.03")
      )
      val steady  = path("1.021")
      val stalled = path("1.01")

      stalled.completedTrades mustBe steady.completedTrades
      steady.profitByMonth mustBe Map("2025-01" -> BigDecimal(100), "2025-02" -> BigDecimal(110), "2025-03" -> BigDecimal(90))
      stalled.profitByMonth mustBe Map("2025-01" -> BigDecimal(100), "2025-02" -> BigDecimal(0), "2025-03" -> BigDecimal(200))
      scoring.score(List(steady)) must be > scoring.score(List(stalled))
    }

    "rule out a candidate with invalid orders" in {
      val stats = statsFor(pairs.head, List[BigDecimal](10, -5, 20, 3), invalidOrderCount = 1)

      scoring.score(List(stats)) mustBe ScoringFunction.lowestScore
      scoring.violations(List(stats)).map(_.constraint) mustBe List("invalid order count")
    }

    "rule out a candidate that never traded, which at zero would beat every losing one" in {
      val idle = pairs.map(pair => statsFor(pair, Nil, dataWindow = fullYear))

      scoring.score(idle) mustBe ScoringFunction.lowestScore
      scoring.violations(idle).map(_.constraint) mustBe List("closed trades", "net profit")
    }

    "judge a candidate by the pair it traded when another pair stayed idle" in {
      val window = Some(DataWindow(start, Instant.parse("2025-04-30T23:00:00Z")))
      val traded = statsFor(pairs(0), List[BigDecimal](10, -5, 20, 3), dataWindow = window)
      val idle   = statsFor(pairs(1), Nil, dataWindow = window)

      // The idle pair doubles the number of trades asked for, which halves the score
      scoring.score(List(traded, idle)) mustBe scoring.score(List(traded)) / 2 +- 0.0001
    }

    // Every fixture trades once per pair-month, below the configured rate of two. Changing the run length and
    // dataset count independently protects both factors in the pooled floor against becoming a fixed total.
    List(
      ("require twelve trades over six months for one pair", 6, 1, ">= 12 (2 per pair-month over 6 months x 1 pairs)"),
      ("double the trade floor when the run grows to twelve months", 12, 1, ">= 24 (2 per pair-month over 12 months x 1 pairs)"),
      ("triple the trade floor when the corpus grows to three pairs", 6, 3, ">= 36 (2 per pair-month over 6 months x 3 pairs)")
    ).foreach { case (description, months, pairCount, expected) =>
      description in {
        val stats = pairs.take(pairCount).map(pair => statsFor(pair, List.fill(months)(BigDecimal(40))))

        ScoringFunction.TStatistic(minTradesPerMonth = 2).violations(stats).map(v => v.constraint -> v.required) mustBe
          List("closed trades" -> expected)
      }
    }

    "bill the trade floor for the months of data, not the month a final position spilled into" in {
      val window = Some(DataWindow(start, Instant.parse("2025-03-31T23:00:00Z")))
      val trades = List(
        BigDecimal(40)  -> Instant.parse("2025-01-15T00:00:00Z"),
        BigDecimal(40)  -> Instant.parse("2025-02-15T00:00:00Z"),
        BigDecimal(-30) -> Instant.parse("2025-04-01T00:01:40Z")
      )
      val stats = statsClosingAt(pairs.head, trades, window)

      stats.profitByMonth must have size 4
      scoring.violations(List(stats)) mustBe empty
    }

    "report a loss and an empty result set" in {
      scoring.violations(List(monthly(-10, 5, -20, -3))).map(_.constraint) mustBe List("net profit")
      scoring.violations(Nil).map(_.constraint) mustBe List("dataset count")
    }
  }

  "ScoringFunction.violations" should {
    "report nothing when every constraint is satisfied" in {
      val stats = pairs.map(pair => statsAtFloorRate(pair, BigDecimal(100), months = 5))

      ScoringFunction.Robust().violations(stats) mustBe empty
    }

    "report a drawdown breach that scoring merely discounted" in {
      val stats = List(
        statsFor(pairs.head, List(BigDecimal(100), BigDecimal(-300), BigDecimal(400)), initialBalance = BigDecimal(1000))
      )

      // A 27% drawdown against a 15% limit costs this candidate most of its fitness but does not disqualify it, so it
      // still wins a round that turns up nothing better. Ramping is what gives selection a gradient to climb; deciding
      // whether the winner is fit to use is a different question, and only the explicit check answers it.
      ScoringFunction.Robust().score(stats) must be > 0.0
      ScoringFunction.Robust().violations(stats).map(_.constraint) must contain("max drawdown")
    }

    "report a sample too small to trust" in {
      val stats = pairs.map(pair => statsFor(pair, List.fill(10)(BigDecimal(10))))

      ScoringFunction.Robust().violations(stats).map(_.constraint) must contain("closed trades")
    }

    "report an empty result set" in {
      ScoringFunction.Robust().violations(Nil).map(_.constraint) mustBe List("dataset count")
    }
  }
}
