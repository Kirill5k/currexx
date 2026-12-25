package currexx.backtest.optimizer

import currexx.algorithms.Parameters
import currexx.backtest.{DataWindow, MarketMark, OrderStats, OrderStatsCollector, RiskSettings, TestStrategy, TransactionCosts}
import currexx.backtest.longhistory.{LongHistoryResult, LongHistoryResultFixture, LongHistoryTest}
import currexx.backtest.MarketDataProvider.{Corpus, Dataset, DateRange}
import currexx.backtest.optimizer.ScoringFunction
import currexx.backtest.services.PeriodSimulation
import currexx.backtest.types.given
import currexx.clients.broker.{Broker, BrokerAccount}
import currexx.core.trade.{Rule, TradeAction, TradeOrderPlacement, TradeStrategy}
import currexx.domain.market.{CandleCount, CurrencyPair, TradeOrder}
import currexx.domain.signal.{Indicator, ValueRole, ValueSource, ValueTransformation as VT}
import currexx.domain.user.UserId
import cats.effect.{IO, Ref}
import cats.syntax.traverse.*
import fs2.io.file.{Files, Path}
import io.circe.syntax.*
import kirill5k.common.cats.test.IOWordSpec

import java.time.{Instant, YearMonth, ZoneOffset}
import java.util.UUID
import scala.concurrent.duration.*
import scala.util.Random

class OptimisationSpec extends IOWordSpec {
  private val frozen = Indicator.VolatilityRegimeDetection(10, VT.SMA(20))
  private val raw    = Indicator.ValueTracking(ValueRole.Price, ValueSource.Close, VT.SMA(1))
  private val unread = Indicator.ValueTracking(ValueRole.Momentum, ValueSource.Close, VT.RSI(12))

  private def indicator(length: Int): Indicator =
    Indicator.compositeAnyOf(Indicator.TrendChangeDetection(ValueSource.Close, VT.SMA(length)), frozen, raw, unread)

  private val strategy = TestStrategy(
    indicator(10),
    TradeStrategy(
      List(Rule(TradeAction.OpenLong, Rule.Condition.NoPosition)),
      List(Rule(TradeAction.ClosePosition, Rule.Condition.PositionOpenFor(4.hours)))
    )
  )

  private val seedAlias = Indicator.compositeAnyOf(
    Indicator.TrendChangeDetection(ValueSource.Close, VT.SMA(70)),
    Indicator.VolatilityRegimeDetection(25, VT.SMA(50)),
    Indicator.ValueTracking(ValueRole.Price, ValueSource.Close, VT.SMA(30)),
    Indicator.ValueTracking(ValueRole.Momentum, ValueSource.Close, VT.RSI(40))
  )

  private def dataset(month: Int): Dataset = Dataset(
    "oanda-historic-data/aud-usd-1h-2023-07-2024-06.csv",
    Some(DateRange(YearMonth.of(2023, month), YearMonth.of(2023, month + 1)))
  )

  private val corpus = Corpus(List(List(dataset(8)), List(dataset(9))), List(dataset(10)))

  // Calendar-based scores make corpus, scoring-function and final all-fold aggregation wiring observable without choosing market winners.
  private val scoring = new ScoringFunction {
    override def score(stats: List[OrderStats]): Double =
      stats.flatMap(_.dataWindow).map(_.from.atZone(ZoneOffset.UTC).getMonthValue.toDouble).sum
    override def violations(stats: List[OrderStats]): List[ScoringFunction.Violation] = Nil
  }

  private def round(name: String, params: Parameters.GA | Parameters.SCGA): OptimisationRound = OptimisationRound(
    name = name,
    strategy = strategy,
    parameters = params,
    scoringFunction = scoring,
    corpus = corpus,
    shortlistSize = 2,
    target = OptimisationTarget.Indicator,
    extraSeeds = List(NamedStrategy("alternative", strategy.copy(indicator = seedAlias))),
    fixedIndicators = Set(frozen)
  )

  private def readReports(outputDirectory: Path, label: String): IO[List[(Path, String)]] = {
    val files = Files.forAsync[IO]
    files
      .list(outputDirectory)
      .filter(_.fileName.toString.endsWith(s"-$label.md"))
      .compile
      .toList
      .flatMap(paths => paths.traverse(path => files.readUtf8(path).compile.string.map(path -> _)))
  }

  /** Stands in for 2005-01..2021-06. The base earns 100 there and every other strategy 500, and the test ends as told. */
  final private class StubTest(passes: Boolean, tested: Ref[IO, List[(TestStrategy, CandleCount)]]) extends LongHistoryTest[IO]:
    override def simulate(candidate: TestStrategy, candleCount: CandleCount): IO[List[(CurrencyPair, OrderStats)]] =
      val pair   = CurrencyPair.fromUnsafe("EURUSD")
      val opened = Instant.parse("2016-01-04T00:00:00Z")
      val closed = Instant.parse("2016-01-04T01:00:00Z")
      val order  = TradeOrder.Enter(TradeOrder.Position.Buy, pair, BigDecimal(1), BigDecimal("0.01"))
      val stats  = OrderStatsCollector.collect(
        List(TradeOrderPlacement(UserId("test"), order, BrokerAccount(Broker.Oanda, "account", true), opened)),
        List(MarketMark(1, opened), MarketMark(BigDecimal(if (candidate == strategy) "1.1" else "1.5"), closed)),
        RiskSettings(transactionCosts = TransactionCosts(spreadPips = BigDecimal(0), slippagePipsPerSide = BigDecimal(0))),
        Some(DataWindow(opened, closed))
      )
      IO.fromEither(stats).map(result => List(pair -> result))

    override def test(candidate: TestStrategy, candleCount: CandleCount): IO[LongHistoryResult] =
      val passed = LongHistoryResultFixture.passed
      tested.update(_ :+ (candidate, candleCount)).as(if (passes) passed else passed.copy(tStatistic = 0.4, luckierCopies = None))

  private val smallest = Parameters.GA(2, 0, 0.0, 0.0, 0.0, shuffle = false)

  // The population of two is then the base and one strategy the search found itself
  private def withoutSeeds(label: String): OptimisationRound = round(label, smallest).copy(extraSeeds = Nil)

  private def decideOnLongHistory(config: OptimisationRound, passes: Boolean) = {
    given Random = Random(17)
    Files.forAsync[IO].tempDirectory.use { outputDirectory =>
      for
        tested    <- Ref.of[IO, List[(TestStrategy, CandleCount)]](Nil)
        algorithm <- Optimisation
          .make[IO](config, 1, outputDirectory = outputDirectory, longHistoryTest = Some(new StubTest(passes, tested)))
        result  <- algorithm.optimise
        tests   <- tested.get
        reports <- readReports(outputDirectory, config.name)
      yield (result, tests, reports.map(_._2).mkString)
    }
  }

  "An optimisation with a long-history test" should {
    "approve what the search found once it has passed" in
      decideOnLongHistory(withoutSeeds("long-history-pass"), passes = true).asserting { case (result, tests, report) =>
        val found = result.finalists.map(_._1).filterNot(_ == strategy).head
        result.basis mustBe DecisionBasis.LongHistory
        result.base.netProfit mustBe BigDecimal(100)
        result.decision match
          case UpgradeDecision.Approved(candidate, comparison, rejections) =>
            candidate mustBe found
            comparison.netImprovement mustBe BigDecimal(400)
            comparison.longHistoryTest.map(_.tStatistic) mustBe Some(2.4)
            rejections mustBe Nil
          case other => fail(s"Expected an approval, got $other")
        tests mustBe List((found, CandleCount.fromUnsafe(250)))
        report must include("**UPGRADE APPROVED**")
        report must include("long-history-v2")
        report must include(s"Long-history test: ${LongHistoryResultFixture.passed.summary}")
        (report must not).include("trial-v1")
      }

    "keep the base when it fails, whatever it earned in the selection months" in
      decideOnLongHistory(withoutSeeds("long-history-fail"), passes = false).asserting { case (result, tests, report) =>
        result.decision.rejections.map(_.candidate) mustBe tests.map(_._1)
        result.decision.rejections.flatMap(_.failures.map(_.code)) mustBe List("t-statistic")
        tests must have size 1
        report must include("**BASE RETAINED**")
      }

    "not spend a test on a seed, however well it did" in
      decideOnLongHistory(round("long-history-seed", smallest), passes = true).asserting { case (result, tests, _) =>
        result.finalists.map(_._1.indicator).toSet mustBe Set(strategy.indicator, indicator(70))
        result.decision mustBe UpgradeDecision.RetainBase(Nil)
        tests mustBe Nil
      }

    "test nothing when what the search found scores zero in the selection months" in {
      // October is the selection month
      val nothingNew = new ScoringFunction {
        override def score(stats: List[OrderStats]): Double = if (scoring.score(stats) == 10.0) 0.0 else scoring.score(stats)
        override def violations(stats: List[OrderStats]): List[ScoringFunction.Violation] = Nil
      }
      val config = withoutSeeds("long-history-none").copy(scoringFunction = nothingNew)
      decideOnLongHistory(config, passes = true).asserting { case (result, tests, report) =>
        result.decision mustBe UpgradeDecision.RetainBase(Nil)
        tests mustBe Nil
        report must include("There was no challenger to assess.")
        report must include("long-history-v2")
      }
    }

    "fail when the test fails with an error, but keep the finalists in the report" in {
      given Random    = Random(17)
      val error       = new IllegalStateException("prices are missing")
      val failingTest = new LongHistoryTest[IO]:
        override def simulate(candidate: TestStrategy, candleCount: CandleCount) = IO.raiseError(error)
        override def test(candidate: TestStrategy, candleCount: CandleCount)     = IO.raiseError(error)

      Files
        .forAsync[IO]
        .tempDirectory
        .use { outputDirectory =>
          for
            outcome <- Optimisation
              .make[IO](withoutSeeds("no-test"), 1, outputDirectory = outputDirectory, longHistoryTest = Some(failingTest))
              .flatMap(_.optimise)
              .attempt
            reports <- readReports(outputDirectory, "no-test")
          yield (outcome, reports.map(_._2).mkString)
        }
        .asserting { case (outcome, report) =>
          outcome mustBe Left(error)
          report must include("## Final Results")
          (report must not).include("## Upgrade decision")
        }
    }
  }

  "The round-configured optimisation dispatcher" should {
    "refuse a round that reads fewer candles than the volatility regime of its base or of a seed needs" in {
      given Random = Random(91)
      val params   = Parameters.GA(2, 0, 0.0, 0.0, 0.0, shuffle = false)
      // The base regime, ATR(10) under SMA(20), needs 30 candles. The seed's, ATR(25) under SMA(50), needs 75 once it is no longer fixed.
      val shortForBase = round("short-for-base", params).copy(candleCount = CandleCount.fromUnsafe(29))
      val shortForSeed = round("short-for-seed", params).copy(candleCount = CandleCount.fromUnsafe(74), fixedIndicators = Set.empty)

      val result = Files.forAsync[IO].tempDirectory.use { outputDirectory =>
        List(shortForBase, shortForSeed).traverse(Optimisation.make[IO](_, 1, outputDirectory = outputDirectory).attempt)
      }

      result.asserting { outcomes =>
        outcomes.map(_.swap.toOption.map(_.getMessage)) mustBe List(
          Some("Round short-for-base reads 29 candles, but the volatility regime of its base strategy needs 30"),
          Some("Round short-for-seed reads 74 candles, but the volatility regime of one of its seeds needs 75")
        )
      }
    }

    "reject a population that cannot retain the base and accepted seeds" in {
      given Random = Random(91)
      val params   = Parameters.GA(1, 0, 0.0, 0.0, 0.0, shuffle = false)
      val label    = s"undersized-population-${UUID.randomUUID()}"
      val config   = round(label, params).copy(candleCount = CandleCount.fromUnsafe(250))

      val result = Files.forAsync[IO].tempDirectory.use { outputDirectory =>
        for
          algorithm <- Optimisation.make[IO](config, 1, outputDirectory = outputDirectory)
          outcome   <- algorithm.optimise.attempt
          reports   <- readReports(outputDirectory, label)
        yield (outcome, reports)
      }

      result.asserting { case (outcome, reports) =>
        outcome.isLeft mustBe true
        outcome.swap.toOption.get.getMessage must include("seed")
        reports must have size 1
        reports.head._2.linesIterator.toList must contain("Candle count: 250")
        // The report of a run that did not finish still says which simulation it was made with
        reports.head._2.linesIterator.toList must contain(s"Simulation version: ${PeriodSimulation.simulationVersion}")
        (reports.head._2 must not).include("## Final Results")
      }
    }

    "start a fresh archive for each invocation of the same configured optimiser" in {
      // Each zero-generation run has the target and one distinct jitter. The earlier jitter wins lexical ties,
      // so retaining the previous archive would incorrectly select it again on the second invocation.
      class ControlledJitterRandom extends Random(91) {
        var jitter: Double                  = 1.0
        override def nextGaussian(): Double = jitter
      }
      val random   = new ControlledJitterRandom
      given Random = random
      val params   = Parameters.GA(2, 0, 0.0, 0.0, 0.0, shuffle = false)
      val label    = s"fresh-run-archive-${UUID.randomUUID()}"

      val result = Files.forAsync[IO].tempDirectory.use { outputDirectory =>
        for
          algorithm <- Optimisation.make[IO](round(label, params).copy(extraSeeds = Nil), 1, outputDirectory = outputDirectory)
          first     <- algorithm.optimise.map(_.finalists)
          _         <- IO { random.jitter = 2.0 }
          second    <- algorithm.optimise.map(_.finalists)
        yield (first, second)
      }

      result.asserting { case (first, second) =>
        first.map(_._1.indicator).head mustBe strategy.indicator
        second.map(_._1.indicator).head mustBe strategy.indicator
        first must have size 2
        second must have size 2
        first.last._1.toString must be < second.last._1.toString
        second.map(_._1) must not contain first.last._1
      }
    }

    "wire GA seeds, fixed inputs, corpus, scorer, shortlist and final progress with reproducible validation" in {
      given Random = Random(91)
      val params   = Parameters.GA(2, 0, 0.0, 0.0, 0.0, shuffle = false)
      val label    = s"ga-factory-test-${UUID.randomUUID()}"
      val config   = round(label, params)

      val result = Files.forAsync[IO].tempDirectory.use { outputDirectory =>
        for
          algorithm   <- Optimisation.make[IO](config, evaluatorPoolSize = 1, outputDirectory = outputDirectory)
          finalists   <- algorithm.optimise.map(_.finalists)
          replayed    <- finalists.map(_._1).traverse(algorithm.validate)
          aliasReplay <- algorithm.validate(strategy.copy(indicator = seedAlias))
          _ <- algorithm.tracker.displayNote("Validation replay", List("Replayed both finalists through the configured validation corpus."))
          reports <- readReports(outputDirectory, label)
        yield (algorithm.searchSpace, finalists, replayed, aliasReplay, reports)
      }

      result.asserting { case (space, finalists, replayed, aliasReplay, reports) =>
        space.template mustBe strategy
        space.fixedIndicators mustBe Set(frozen, raw, unread)
        space.canonicalise(strategy.copy(indicator = seedAlias)) mustBe Right(strategy.copy(indicator = indicator(70)))
        finalists.map(_._1.indicator).toSet mustBe Set(strategy.indicator, indicator(70))
        finalists.foreach { case (_, training, validation) =>
          training.value mustBe FoldAggregation.combine(List(8.0, 9.0))
          validation.value mustBe 10.0
        }
        replayed.map(scoring.score) mustBe finalists.map(_._3.value)
        scoring.score(aliasReplay) mustBe 10.0
        replayed.flatten.foreach { stats =>
          stats.total must be > 0
          stats.dataWindow.map(window => YearMonth.from(window.from.atZone(ZoneOffset.UTC))) mustBe Some(YearMonth.of(2023, 10))
          stats.dataWindow.map(window => YearMonth.from(window.to.atZone(ZoneOffset.UTC))) mustBe Some(YearMonth.of(2023, 10))
        }
        reports must have size 1
        val (path, content) = reports.head
        path.fileName.toString must startWith("ga-optimisation-")
        content must include(s"# Genetic Algorithm Run: $label")
        content.linesIterator.takeWhile(_ != "## Final Results").toList must contain(s"Candle count: ${config.candleCount.value}")
        content must include(s"**Target:** ${strategy.indicator}")
        content must include(s"Base candidate: ${strategy.asJson.noSpaces}")
        content must include(s"**Parameters:** $params")
        content must include("## Final Results")
        content must include("**Top 2 members:**")
        content must include("2 finalist(s) validated")
        content must include(s"## Search ranking: $label")
        content must include("alternative")
        content must include("first successful search")
        finalists.foreach { case (individual, _, _) => content must include(individual.indicator.toString) }
        content must include("Replayed both finalists through the configured validation corpus.")
        content.indexOf("## Validation replay") must be > content.indexOf("## Final Results")
        (content must not).include("### Generation")
      }
    }

    "wire SCGA species settings and preserve canonical species representatives through one generation and shortlisting" in {
      given Random = Random(117)
      val params   = Parameters.SCGA(
        populationSize = 4,
        maxGen = 1,
        crossoverProbability = 0.0,
        mutationProbability = 0.0,
        shuffle = false,
        speciesRadius = 0.01,
        maxSpecies = 2,
        interspeciesMatingProbability = 0.0
      )
      val label  = s"scga-factory-test-${UUID.randomUUID()}"
      val config = round(label, params).copy(candleCount = CandleCount.fromUnsafe(500))

      val result = Files.forAsync[IO].tempDirectory.use { outputDirectory =>
        for
          algorithm <- Optimisation.make[IO](config, evaluatorPoolSize = 1, outputDirectory = outputDirectory)
          finalists <- algorithm.optimise.map(_.finalists)
          replayed  <- finalists.map(_._1).traverse(algorithm.validate)
          _         <- algorithm.tracker.displayNote("Validation replay", List("SCGA validation replay completed."))
          reports   <- readReports(outputDirectory, label)
        yield (algorithm.searchSpace, finalists, replayed, reports)
      }

      result.asserting { case (space, finalists, replayed, reports) =>
        space.fixedIndicators mustBe Set(frozen, raw, unread)
        finalists must have size 2
        CandidateFixtures.distance(space).between(finalists.head._1, finalists.last._1).exists(_ > params.speciesRadius) mustBe true
        finalists.foreach { case (individual, training, validation) =>
          space.canonicalise(individual) mustBe Right(individual)
          training.value mustBe FoldAggregation.combine(List(8.0, 9.0))
          validation.value mustBe 10.0
        }
        replayed.map(scoring.score) mustBe finalists.map(_._3.value)
        reports must have size 1
        val (path, content) = reports.head
        path.fileName.toString must startWith("scga-optimisation-")
        content must include(s"# Species-Conserving Genetic Algorithm Run: $label")
        val (progress, results) = content.linesIterator.toList.span(_ != "## Final Results")
        progress must contain("Candle count: 500")
        results must contain("Candle count: 500")
        content must include(s"**Parameters:** $params")
        content must include("## Final Results")
        content must include("**Top 2 members:**")
        content must include("2 finalist(s) validated")
        content must include(s"## Search ranking: $label")
        finalists.foreach { case (individual, _, _) => content must include(individual.indicator.toString) }
        content must include("SCGA validation replay completed.")
        content.indexOf("## Validation replay") must be > content.indexOf("## Final Results")
        (content must not).include("### Generation")
      }
    }

    "return completed finalists and continue queued rounds after a diagnostic replay failure" in {
      given Random           = Random(17)
      val params             = Parameters.GA(2, 0, 0.0, 0.0, 0.0, shuffle = false)
      val label              = s"diagnostics-failure-test-${UUID.randomUUID()}"
      val nextLabel          = s"diagnostics-next-round-test-${UUID.randomUUID()}"
      val failure            = new IllegalStateException("Deliberate diagnostics failure")
      val failingDiagnostics = new ScoringFunction {
        override def score(stats: List[OrderStats]): Double                               = scoring.score(stats)
        override def violations(stats: List[OrderStats]): List[ScoringFunction.Violation] =
          if (scoring.score(stats) == 10.0) Nil else throw failure
      }

      val result = Files.forAsync[IO].tempDirectory.use { outputDirectory =>
        for
          completed <- List(round(label, params).copy(scoringFunction = failingDiagnostics), round(nextLabel, params)).traverse { config =>
            Optimisation.make[IO](config, 1, outputDirectory = outputDirectory).flatMap(_.optimise)
          }
          reports     <- readReports(outputDirectory, label)
          nextReports <- readReports(outputDirectory, nextLabel)
        yield (completed, reports, nextReports)
      }

      result.asserting { case (completed, reports, nextReports) =>
        completed.head.decision mustBe completed.last.decision
        val finalists = completed.map(_.finalists)
        finalists must have size 2
        finalists.head mustBe finalists.last
        finalists.head.map(_._1.indicator).toSet mustBe Set(strategy.indicator, indicator(70))
        finalists.head.foreach { case (_, training, validation) =>
          training.value mustBe FoldAggregation.combine(List(8.0, 9.0))
          validation.value mustBe 10.0
        }
        reports must have size 1
        val content = reports.head._2
        content must include("## Final Results")
        content must include("2 finalist(s) validated")
        content must include(s"## Incomplete diagnostics: $label")
        content must include("Deliberate diagnostics failure")
        content must include("Remaining rounds can continue.")
        content.indexOf("## Incomplete diagnostics") must be > content.indexOf("## Final Results")
        nextReports must have size 1
        nextReports.head._2 must include(s"## Search ranking: $nextLabel")
      }
    }

    "propagate search failures without labelling them as incomplete diagnostics" in {
      given Random      = Random(17)
      val params        = Parameters.GA(2, 0, 0.0, 0.0, 0.0, shuffle = false)
      val label         = s"search-failure-test-${UUID.randomUUID()}"
      val failure       = new IllegalStateException("Deliberate search failure")
      val failingSearch = new ScoringFunction {
        override def score(stats: List[OrderStats]): Double                               = throw failure
        override def violations(stats: List[OrderStats]): List[ScoringFunction.Violation] = Nil
      }

      val result = Files.forAsync[IO].tempDirectory.use { outputDirectory =>
        for
          algorithm <- Optimisation
            .make[IO](round(label, params).copy(scoringFunction = failingSearch), 1, outputDirectory = outputDirectory)
          outcome <- algorithm.optimise.attempt
          reports <- readReports(outputDirectory, label)
        yield (outcome, reports)
      }

      result.asserting { case (outcome, reports) =>
        outcome mustBe Left(failure)
        reports must have size 1
        (reports.head._2 must not).include("## Final Results")
        (reports.head._2 must not).include("## Incomplete diagnostics")
      }
    }

    "propagate final validation failures instead of treating them as optional diagnostics" in {
      given Random          = Random(17)
      val params            = Parameters.GA(2, 0, 0.0, 0.0, 0.0, shuffle = false)
      val label             = s"validation-failure-test-${UUID.randomUUID()}"
      val failure           = new IllegalStateException("Deliberate validation failure")
      val failingValidation = new ScoringFunction {
        override def score(stats: List[OrderStats]): Double =
          if (scoring.score(stats) == 10.0) throw failure else scoring.score(stats)
        override def violations(stats: List[OrderStats]): List[ScoringFunction.Violation] = Nil
      }

      val result = Files.forAsync[IO].tempDirectory.use { outputDirectory =>
        for
          algorithm <- Optimisation
            .make[IO](round(label, params).copy(scoringFunction = failingValidation), 1, outputDirectory = outputDirectory)
          outcome <- algorithm.optimise.attempt
          reports <- readReports(outputDirectory, label)
        yield (outcome, reports)
      }

      result.asserting { case (outcome, reports) =>
        outcome mustBe Left(failure)
        reports must have size 1
        (reports.head._2 must not).include("## Final Results")
        (reports.head._2 must not).include("## Incomplete diagnostics")
      }
    }

  }
}
