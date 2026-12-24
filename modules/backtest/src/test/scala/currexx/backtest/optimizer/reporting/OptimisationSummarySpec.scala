package currexx.backtest.optimizer.reporting

import cats.effect.IO
import cats.syntax.traverse.*
import currexx.backtest.longhistory.LongHistoryResultFixture
import currexx.backtest.optimizer.*
import currexx.backtest.optimizer.UpgradeFixtures.{baseIndicator, evidence, firstIndicator}
import fs2.io.file.Files
import kirill5k.common.cats.test.IOWordSpec

class OptimisationSummarySpec extends IOWordSpec {
  private val round = OptimisationRounds.rounds.head
  private val base  = evidence(baseIndicator, List(-700, -300, -200))

  private def rows(results: OptimisationResult*): IO[List[String]] =
    Files.forAsync[IO].tempDirectory.use { directory =>
      OptimisationSummary.start[IO](directory).flatMap(summary => results.toList.traverse(result => summary.record(round, Right(result))))
    }

  private def result(decision: UpgradeDecision): OptimisationResult =
    OptimisationResult(Vector.empty, decision, base, DecisionBasis.LongHistory)

  "OptimisationSummary.record" should {
    "add a row to the file for every round, also for one that failed" in {
      val approved = UpgradePolicy.decideOnLongHistory(base, evidence(firstIndicator, List(300, 100, 100)), LongHistoryResultFixture.passed)
      val outcomes = List(Left(new IllegalStateException("no | score\ntoday")), Right(result(approved.toOption.get)))

      Files
        .forAsync[IO]
        .tempDirectory
        .use { directory =>
          for
            summary <- OptimisationSummary.start[IO](directory)
            _       <- outcomes.traverse(summary.record(round, _))
            text    <- Files.forAsync[IO].readUtf8(summary.path).compile.string
          yield text
        }
        .asserting { text =>
          val (title, table) = text.linesIterator.toList.span(!_.startsWith("|"))
          title.head must startWith("# Optimiser run ")
          table mustBe List(
            "| Round | Decision | t | Luckier copies | Net | Net, costs x1.5 | Base net | Reason |",
            "|---|---|---:|---:|---:|---:|---:|---|",
            s"| ${round.name} | FAILED |  |  |  |  |  | java.lang.IllegalStateException: no \\| score today |",
            s"| ${round.name} | UPGRADE APPROVED | 2.40 | 1/40 | 500.00 | 495.00 | -1200.00 |  |"
          )
        }
    }

    "name every rule a rejected challenger failed" in {
      val tested   = LongHistoryResultFixture.passed.copy(tStatistic = -0.31, stressedNetProfit = -1320, luckierCopies = None)
      val decision = UpgradePolicy.decideOnLongHistory(base, evidence(firstIndicator, List(-800, -300, -200), costs = 40), tested)
      rows(result(decision.toOption.get)).asserting(
        _ mustBe List(
          s"| ${round.name} | BASE RETAINED | -0.31 |  | -1300.00 | -1320.00 | -1200.00 | failed: t-statistic, higher-costs, net-improvement |"
        )
      )
    }

    "tell a round that found nothing new from one whose challenger failed" in
      rows(result(UpgradeDecision.RetainBase(Nil))).asserting(
        _ mustBe List(s"| ${round.name} | BASE RETAINED |  |  |  |  | -1200.00 | nothing new scored above zero |")
      )
  }
}
