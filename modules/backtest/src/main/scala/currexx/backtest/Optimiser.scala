package currexx.backtest

import cats.effect.unsafe.IORuntimeConfig
import cats.effect.{IO, IOApp}
import cats.syntax.foldable.*
import currexx.backtest.longhistory.LongHistoryTest
import currexx.backtest.optimizer.reporting.OptimisationSummary
import currexx.backtest.optimizer.{Optimisation, OptimisationRound, OptimisationRounds}

import scala.concurrent.duration.Duration
import scala.util.Random

/** Runs the rounds below one after another and puts the best new strategy of each to the long-history test. Made to be left running
  * overnight: a round that fails does not stop the others, and `optimisation-results/summary-*.md` tells what each of them came to.
  */
object Optimiser extends IOApp.Simple {

  /** Edit this to search something else. */
  val rounds: List[OptimisationRound] = OptimisationRounds.rounds

  // Every core is busy on purpose; warnings about it would bury the output
  override protected def runtimeConfig: IORuntimeConfig = super.runtimeConfig.copy(cpuStarvationCheckInitialDelay = Duration.Inf)

  override def run: IO[Unit] = {
    given Random = Random()
    for
      test    <- LongHistoryTest.make[IO]
      summary <- OptimisationSummary.start[IO]()
      _       <- rounds.traverse_ { round =>
        Optimisation
          .make[IO](round, Runtime.getRuntime.availableProcessors(), longHistoryTest = Some(test))
          .flatMap(_.optimise)
          .attempt
          .flatMap(summary.record(round, _))
          .flatMap(IO.println)
      }
      _ <- IO.println(s"Summary: ${summary.path}")
    yield ()
  }
}
