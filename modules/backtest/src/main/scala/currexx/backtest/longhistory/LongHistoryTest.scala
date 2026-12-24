package currexx.backtest.longhistory

import cats.effect.Async
import cats.effect.syntax.concurrent.*
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import cats.syntax.traverse.*
import currexx.backtest.MarketDataProvider.Dataset
import currexx.backtest.services.PeriodSimulation
import currexx.backtest.syntax.*
import currexx.backtest.{MarketDataProvider, OrderStats, TestStrategy}
import currexx.domain.market.{CandleCount, CurrencyPair, PriceRange}

import scala.collection.immutable.SortedMap

/** Decides whether a strategy has an edge, on [[MarketDataProvider.testYears]]. */
trait LongHistoryTest[F[_]]:
  /** What the strategy did on the real prices of each pair. */
  def simulate(strategy: TestStrategy, candleCount: CandleCount): F[List[(CurrencyPair, OrderStats)]]

  def test(strategy: TestStrategy, candleCount: CandleCount): F[LongHistoryResult]

object LongHistoryTest:
  /** On random copies of the test years the 23 strategies that were in the catalogue on 2026-12-23 got to 1.81 at best, in 40 tries each.
    * About one in 500 would get to 2 by luck.
    */
  val minTStatistic: Double      = 2.0
  val randomCopies: Int          = 40
  val maxLuckierCopies: Int      = 1
  val costMultiplier: BigDecimal = BigDecimal("1.5")

  def make[F[_]: Async]: F[LongHistoryTest[F]] =
    MarketDataProvider
      .majors1h(MarketDataProvider.testYears)
      .traverse(dataset => MarketDataProvider.candles[F](dataset).map(dataset -> _))
      .map(onHistories)

  private[longhistory] def onHistories[F[_]: Async](histories: List[(Dataset, Vector[PriceRange])]): LongHistoryTest[F] =
    new Live(histories)

  final private class Live[F[_]](histories: List[(Dataset, Vector[PriceRange])])(using F: Async[F]) extends LongHistoryTest[F] {
    private val workers = Runtime.getRuntime.availableProcessors()

    override def simulate(strategy: TestStrategy, candleCount: CandleCount): F[List[(CurrencyPair, OrderStats)]] =
      histories.parTraverseN(workers) { (dataset, candles) =>
        run(strategy, candleCount, dataset, candles).map(dataset.currencyPair -> _)
      }

    override def test(strategy: TestStrategy, candleCount: CandleCount): F[LongHistoryResult] =
      simulate(strategy, candleCount).map(_.map(_._2)).flatMap { stats =>
        val months = profitByMonth(stats.map(_.profitByMonth))
        val net    = stats.map(_.totalProfit).sum
        val result = LongHistoryResult(
          candleCount = candleCount,
          trades = stats.map(_.total).sum,
          netProfit = net.roundTo(2),
          stressedNetProfit = (net - (costMultiplier - 1) * stats.map(_.totalCosts).sum).roundTo(2),
          profitByYear = SortedMap.from(months.groupMapReduce((month, _) => month.take(4).toInt)(_._2)(_ + _).view.mapValues(_.roundTo(2))),
          tStatistic = tStatistic(months.values),
          luckierCopies = None
        )
        // The random copies take a minute and cannot save a strategy that has failed already
        if (result.checks.forall(_.passed))
          scoresOnRandomPrices(strategy, candleCount).map(scores => result.copy(luckierCopies = Some(scores.count(_ >= result.tStatistic))))
        else F.pure(result)
      }

    private def scoresOnRandomPrices(strategy: TestStrategy, candleCount: CandleCount): F[List[Double]] =
      (1 to randomCopies).toList
        .flatMap(seed => histories.map(seed -> _))
        .parTraverseN(workers) { case (seed, (dataset, candles)) =>
          // Only the monthly profits are kept: the trades and equity curves of every copy would not fit in memory
          F.delay(RandomPrices.copy(candles, seed)).flatMap(run(strategy, candleCount, dataset, _)).map(seed -> _.profitByMonth)
        }
        .map(_.groupMap(_._1)(_._2).values.toList.map(pairs => tStatistic(profitByMonth(pairs).values)))

    private def run(strategy: TestStrategy, candleCount: CandleCount, dataset: Dataset, candles: Vector[PriceRange]): F[OrderStats] =
      PeriodSimulation
        .runStrategy(strategy, dataset.currencyPair, MarketDataProvider.windows[F](dataset, candles, candleCount))
        .flatTap { stats =>
          F.raiseWhen(stats.invalidOrderCount != 0)(new IllegalStateException(s"Simulation produced invalid orders on $dataset"))
        }
  }

  private[backtest] def profitByMonth(pairs: List[Map[String, BigDecimal]]): Map[String, BigDecimal] =
    pairs.flatten.groupMapReduce(_._1)(_._2)(_ + _)

  /** The average month divided by its standard error, or 0 when every month is the same. */
  private[backtest] def tStatistic(months: Iterable[BigDecimal]): Double = {
    val profits  = months.map(_.toDouble).toList
    val mean     = profits.sum / profits.size
    val variance = profits.map(profit => math.pow(profit - mean, 2)).sum / (profits.size - 1)
    if (variance > 0) BigDecimal(mean / math.sqrt(variance / profits.size)).roundTo(4).toDouble else 0.0
  }
