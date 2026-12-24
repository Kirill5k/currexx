package currexx.backtest.optimizer.reporting

import cats.effect.Async
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import cats.syntax.traverse.*
import currexx.algorithms.progress.Tracker
import currexx.backtest.MarketDataProvider
import currexx.backtest.longhistory.LongHistoryTest
import currexx.backtest.optimizer.{OptimisationResult, OptimisationRound, UpgradeComparison, UpgradeDecision}
import currexx.backtest.services.PeriodSimulation
import fs2.io.file.{Files, Flags, Path}
import fs2.{Stream, text}

import java.time.ZoneId
import java.time.format.DateTimeFormatter

/** What each round of a run came to, one table row per round. Rows are written as the rounds finish, so a run that was stopped has a
  * summary too.
  */
final class OptimisationSummary[F[_]: Async] private (val path: Path) {

  /** Adds the row of a finished round and returns it. */
  def record(round: OptimisationRound, outcome: Either[Throwable, OptimisationResult]): F[String] = {
    val row = OptimisationSummary.row(round.name, outcome)
    OptimisationSummary.append(path, List(row)).as(row)
  }
}

object OptimisationSummary {
  private val startedAt = DateTimeFormatter.ofPattern("yyyy-MM-dd-HHmm").withZone(ZoneId.systemDefault())

  private val header = List(
    s"| Round | Decision | t | Luckier copies | Net | Net, costs x${LongHistoryTest.costMultiplier} | Base net | Reason |",
    "|---|---|---:|---:|---:|---:|---:|---|"
  )

  def start[F[_]](outputDirectory: Path = Tracker.defaultOutputDirectory)(using F: Async[F]): F[OptimisationSummary[F]] =
    for
      now <- F.realTimeInstant.map(startedAt.format)
      path = outputDirectory / s"summary-$now.md"
      _ <- append(
        path,
        List(
          s"# Optimiser run $now",
          "",
          s"Simulation version: ${PeriodSimulation.simulationVersion}. The figures are from ${MarketDataProvider.testYears}, which no search reads.",
          ""
        ) ++ header
      )
    yield new OptimisationSummary(path)

  private def append[F[_]](path: Path, lines: List[String])(using F: Async[F]): F[Unit] = {
    val files = Files.forAsync[F]
    path.parent.traverse(files.createDirectories) >>
      Stream.emits(lines).map(_ + "\n").through(text.utf8.encode).through(files.writeAll(path, Flags.Append)).compile.drain
  }

  private def row(round: String, outcome: Either[Throwable, OptimisationResult]): String = {
    val cells = outcome match
      case Left(error)   => List("FAILED", "", "", "", "", "", error.toString)
      case Right(result) =>
        val base = f"${result.base.netProfit}%.2f"
        result.decision match
          case UpgradeDecision.Approved(_, comparison, _) => "UPGRADE APPROVED" :: figures(comparison) ::: List(base, "")
          case UpgradeDecision.RetainBase(rejection :: _) =>
            "BASE RETAINED" :: figures(rejection.comparison) ::: List(base, rejection.failures.map(_.code).mkString("failed: ", ", ", ""))
          case UpgradeDecision.RetainBase(Nil) => List("BASE RETAINED", "", "", "", "", base, "nothing new scored above zero")
    (round :: cells).map(_.replaceAll("\\s+", " ").replace("|", "\\|")).mkString("| ", " | ", " |")
  }

  private def figures(comparison: UpgradeComparison): List[String] =
    comparison.longHistoryTest.fold(List("", ""))(tested =>
      List(f"${tested.tStatistic}%.2f", tested.luckierCopies.fold("")(copies => s"$copies/${LongHistoryTest.randomCopies}"))
    ) ::: List(comparison.candidate.netProfit, comparison.stressedCandidateNet).map(amount => f"$amount%.2f")
}
