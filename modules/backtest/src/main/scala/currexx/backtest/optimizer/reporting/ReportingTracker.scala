package currexx.backtest.optimizer.reporting

import cats.Monad
import cats.syntax.flatMap.*
import cats.syntax.foldable.*
import currexx.algorithms.{Parameters, ValidatedPopulation}
import currexx.algorithms.progress.{Progress, Tracker}
import currexx.backtest.TestStrategy
import currexx.backtest.optimizer.{OptimisationRound, SearchObjectiveConfig}

/** Renders progress and completed diagnostics through the existing output sinks. */
final class ReportingTracker[F[_]: Monad](
    delegate: Tracker[F, TestStrategy],
    diagnostics: RunDiagnostics[F],
    round: OptimisationRound,
    logInterval: Int = 10
) extends Tracker[F, TestStrategy]:

  override def displayInitial(target: TestStrategy, params: Parameters[?]): F[Unit] =
    delegate.displayInitial(target, params) >>
      delegate.displayNote("Run overview", OptimisationReportRenderer.runOverview(round.candleCount))

  override def displayProgress(progress: Progress[TestStrategy]): F[Unit] =
    delegate.displayProgress(progress) >> Monad[F].whenA(progress.currentGen % logInterval == 0) {
      diagnostics.snapshot.flatMap { snapshot =>
        delegate.displayNote(
          s"Stable progress: generation ${progress.currentGen}",
          OptimisationReportRenderer.progress(snapshot, progress.currentGen, round.corpus.foldCount)
        )
      }
    }

  override def displayFinal(population: ValidatedPopulation[TestStrategy]): F[Unit] =
    Monad[F].unit

  // Generic algorithms finish before the upgrade policy runs. The optimisation shows the rankings itself, right before it decides.
  def displayCompletedRankings(population: ValidatedPopulation[TestStrategy]): F[Unit] =
    if (round.searchObjective == SearchObjectiveConfig.Current) delegate.displayFinal(population)
    else
      val renderCandidate = CandidateDisplay.forTarget(round.target)
      delegate.displayNote(
        "Final rankings (separate objectives)",
        List("Search fitness uses the baseline-relative objective. Absolute validation fitness uses the quality scorer.") :::
          population.toList.zipWithIndex.map { case ((candidate, training, validation), index) =>
            f"#${index + 1}: search=${training.value}%.6f; absolute validation=${validation.value}%.6f; candidate=${renderCandidate(candidate)}"
          }
      )
  override def displayNote(title: String, lines: List[String]): F[Unit] = delegate.displayNote(title, lines)

  def displayReport(report: OptimisationReport): F[Unit] =
    OptimisationReportRenderer.sections(report).traverse_ { case (title, lines) =>
      delegate.displayNote(title, lines)
    }

  def displayReportFailure(error: Throwable): F[Unit] =
    val (title, lines) = OptimisationReportRenderer.incompleteDiagnostics(round.name, error)
    delegate.displayNote(title, lines)
