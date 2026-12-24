package currexx.backtest

import cats.effect.unsafe.IORuntimeConfig
import cats.effect.{IO, IOApp}
import cats.syntax.foldable.*
import currexx.backtest.longhistory.LongHistoryTest

import scala.concurrent.duration.Duration

/** Tells which strategies pass the long-history test. The whole catalogue takes about half a minute, and every strategy that gets as far as
  * the random prices about as long again.
  *
  * Tune a strategy with BatchBacktester and come here once, at the end. One that is adjusted until it passes has only been fitted to the
  * test years as well.
  */
object LongHistoryTester extends IOApp.Simple {

  val strategies: List[StrategyCatalogue.Entry] = StrategyCatalogue.entries

  // Every core is busy on purpose; warnings about it would bury the output
  override protected def runtimeConfig: IORuntimeConfig = super.runtimeConfig.copy(cpuStarvationCheckInitialDelay = Duration.Inf)

  override def run: IO[Unit] =
    for
      test <- LongHistoryTest.make[IO]
      _    <- strategies.traverse_ { entry =>
        entry.batchCandleCounts.traverse_ { candleCount =>
          test.test(entry.strategy, candleCount).flatMap(result => IO.println(f"${entry.name}%-25s ${result.summary}"))
        }
      }
      _ <- IO.println(legend)
    yield ()

  private def legend: String =
    s"""
       |t - the average month divided by its standard error. At least ${LongHistoryTest.minTStatistic} to pass
       |stressed - net with costs x${LongHistoryTest.costMultiplier}. Above 0 to pass
       |luckier - on how many of ${LongHistoryTest.randomCopies} random copies of these years the strategy did as well. At most ${LongHistoryTest.maxLuckierCopies} to pass, and
       |          measured only when the other two are met
       |""".stripMargin
}
