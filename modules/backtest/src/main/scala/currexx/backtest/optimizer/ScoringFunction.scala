package currexx.backtest.optimizer

import currexx.backtest.{OrderStats, RiskRatio}
import currexx.backtest.longhistory.LongHistoryTest.{profitByMonth, tStatistic}
import currexx.backtest.types.{GreaterThanOne, PositiveUnitInterval}
import currexx.backtest.types.given
import eu.timepit.refined.types.numeric.{PosDouble, PosInt}

import java.time.{Instant, YearMonth, ZoneOffset}

/** How a run ranks candidates, together with the acceptance test that shares its thresholds.
  *
  * `score` is what selection sorts by; `violations` is what decides whether to trust the winner. Both read the same thresholds off the same
  * object, so a champion cannot be re-checked against numbers it was never scored against.
  */
trait ScoringFunction:
  /** Stable report label. Custom scorers with configuration should override this to include their settings. */
  def description: String = getClass.getName

  /** Higher is better. A candidate that has to be ruled out scores [[ScoringFunction.lowestScore]], and none scores below it. */
  def score(stats: List[OrderStats]): Double

  /** Re-checks a result against the thresholds it was scored against, as pass or fail.
    *
    * A score is a poor acceptance test: a candidate that misses a threshold is only marked down for it, so it can still score above zero
    * and win a round that turned up nothing better.
    */
  def violations(stats: List[OrderStats]): List[ScoringFunction.Violation]

object ScoringFunction {
  val scoringVersion: Int = 3

  val lowestScore: Double = -3.0

  // Bound each component so one lucky metric cannot outweigh every balanced candidate.
  private val maxComponentScore = 3.0

  private def describe(name: String, config: Product): String =
    config.productElementNames
      .zip(config.productIterator)
      .map { case (key, value) => s"$key=$value" }
      .mkString(s"$name(scoringVersion=$scoringVersion, ", ", ", ")")

  final case class Violation(constraint: String, actual: String, required: String):
    override def toString: String = s"$constraint is $actual, required $required"

  /** A threshold evaluated once and read two ways: `satisfaction` is 1.0 once met and falls towards 0.0 below it, and anything short of 1.0
    * is reported as a violation. One encoding, so the ramp and the pass/fail check cannot drift apart.
    *
    * The descriptions are by-name because scoring reads only `satisfaction`, once per candidate for the whole run.
    */
  final private class Constraint(name: String, actual: => String, required: => String, val satisfaction: Double):
    def violation: Option[Violation] = Option.when(satisfaction < 1.0)(Violation(name, actual, required))

  object Robust {
    final case class Config(
        // Per pair per month, multiplied up by `tradeFloor` into the pooled total the run has to reach, so the threshold
        // keeps its meaning however long the window and however many datasets the corpus holds. Five, so a month holds
        // enough trades for the monthly return series to be something other than noise; far above it the only candidates
        // left are the ones trading often enough for costs to consume the edge, which is what
        // maxCostToPreCostProfitRatio pulls against.
        minTradesPerMonth: PosInt = 5,
        minProfitableDatasetRatio: PositiveUnitInterval = 2.0 / 3.0,
        minProfitFactor: GreaterThanOne = 1.2,
        maxDrawdownPercent: PosDouble = 15.0,
        maxCostToPreCostProfitRatio: PosDouble = 0.4,
        // Net return of the pooled portfolio, whose balance is the sum of the per-dataset balances. That makes this
        // target an average per-dataset return, so it keeps its meaning however many datasets a round is run against.
        targetNetReturn: PosDouble = 0.1,
        targetRecoveryFactor: PosDouble = 3.0,
        targetSortinoRatio: PosDouble = 2.0,
        targetExpectancyToLossRatio: PosDouble = 0.2
    )

    /** Scores candidates on cost-adjusted portfolio performance, discounted by how far each falls short of being trustworthy.
      *
      * Quality is a weighted sum against scaled targets — 35% net return, 30% recovery factor, 17.5% Sortino, 17.5% expectancy over average
      * loss — multiplied by the product of the constraint satisfactions. Each ramps rather than gates, because a cliff at the threshold
      * leaves most of the population sharing a score of 0.0 and selection nothing to rank. Only the genuinely disqualifying carry an exact
      * 0.0: no trades, no profit, non-positive expectancy, or invalid orders, which mean the simulated order book desynchronised and no
      * other number can be trusted.
      */
    def apply(config: Config = Config()): ScoringFunction =
      new ScoringFunction {
        override val description: String = describe("Robust", config)

        override def score(stats: List[OrderStats]): Double =
          if (stats.isEmpty) 0.0
          else {
            val portfolio  = OrderStats.combine(stats)
            val dataMonths = monthsOfData(portfolio)
            val discount   = constraints(portfolio, dataMonths, stats.size, profitableRatio(stats), config).map(_.satisfaction).product
            if (discount == 0.0) 0.0 else quality(portfolio, dataMonths, stats.size, config) * discount
          }

        override def violations(stats: List[OrderStats]): List[Violation] =
          if (stats.isEmpty) List(Violation("dataset count", "0", "at least 1"))
          else {
            val portfolio = OrderStats.combine(stats)
            constraints(portfolio, monthsOfData(portfolio), stats.size, profitableRatio(stats), config).flatMap(_.violation)
          }
      }

    private def quality(portfolio: OrderStats, dataMonths: Int, datasetCount: Int, config: Config): Double = {
      val confidence       = sampleConfidence(portfolio.total, config.minTradesPerMonth, dataMonths, datasetCount)
      val netReturn        = (portfolio.totalProfit / portfolio.initialBalance).toDouble
      val recovery         = ratioScore(portfolio.recoveryFactor.map(_.toDouble), config.targetRecoveryFactor.value, confidence)
      val sortino          = ratioScore(portfolio.sortinoRatio, config.targetSortinoRatio.value, confidence)
      val expectancyToLoss =
        ratioScore(portfolio.expectancyToLossRatio.map(_.toDouble), config.targetExpectancyToLossRatio.value, confidence)

      (0.350 * scaled(netReturn, config.targetNetReturn.value, maxScore = maxComponentScore)) +
        (0.300 * recovery) + (0.175 * sortino) + (0.175 * expectancyToLoss)
    }

    private def profitableRatio(stats: List[OrderStats]): Double =
      stats.count(_.totalProfit > 0).toDouble / stats.size

    private def constraints(
        portfolio: OrderStats,
        dataMonths: Int,
        datasetCount: Int,
        profitableRatio: Double,
        config: Config
    ): List[Constraint] = {
      // Nothing earned before costs means there is no share for them to be a fraction of, so the ratio is pinned at the
      // hard limit: a factor of 0.0 and a reported breach.
      val costRatio = if (portfolio.preCostProfit <= 0) BigDecimal(1) else portfolio.totalCosts / portfolio.preCostProfit
      List(
        Constraint(
          "invalid order count",
          portfolio.invalidOrderCount.toString,
          "0",
          if (portfolio.invalidOrderCount > 0) 0.0 else 1.0
        ),
        Constraint(
          "closed trades",
          portfolio.total.toString,
          tradeFloorDescription(config.minTradesPerMonth, dataMonths, datasetCount),
          sampleConfidence(portfolio.total, config.minTradesPerMonth, dataMonths, datasetCount)
        ),
        Constraint(
          "net profit",
          portfolio.totalProfit.toString,
          "> 0",
          if (portfolio.totalProfit <= 0) 0.0 else 1.0
        ),
        Constraint(
          "expectancy",
          portfolio.expectancy.toString,
          "> 0",
          if (portfolio.expectancy <= 0) 0.0 else 1.0
        ),
        Constraint(
          "profit factor",
          portfolio.profitFactor.fold("N/A")(_.toString),
          s">= ${config.minProfitFactor.value}",
          portfolio.profitFactor.fold(1.0)(pf => rampUp(pf.toDouble, 1.0, config.minProfitFactor.value))
        ),
        Constraint(
          "max drawdown",
          f"${portfolio.maxDrawdownPercent}%.2f%%",
          f"<= ${config.maxDrawdownPercent.value}%.2f%%",
          rampDown(portfolio.maxDrawdownPercent.toDouble, config.maxDrawdownPercent.value, config.maxDrawdownPercent.value * 2)
        ),
        Constraint(
          "costs as a share of gross profit",
          f"$costRatio%.3f",
          f"<= ${config.maxCostToPreCostProfitRatio.value}%.3f",
          rampDown(costRatio.toDouble, config.maxCostToPreCostProfitRatio.value, 1.0)
        ),
        Constraint(
          "profitable datasets",
          f"$profitableRatio%.3f",
          f">= ${config.minProfitableDatasetRatio.value}%.3f",
          rampUp(profitableRatio, 0.0, config.minProfitableDatasetRatio.value)
        )
      )
    }

  }

  /** Scores a candidate with the statistic that the long-history test decides on: the average month divided by its standard error, for all
    * pairs together and after costs. Uneven months lower it, and a loss scores below zero, so losing candidates can still be told apart.
    *
    * A candidate that made no trades gets the lowest score. At zero it would beat every losing one, and the search would settle on
    * strategies that do nothing.
    *
    * @param minTradesPerMonth
    *   per pair. A profit made with fewer trades scores proportionally less: a single winning trade already gives a t of 1
    */
  final case class TStatistic(minTradesPerMonth: PosInt = 5) extends ScoringFunction {
    override def description: String = describe("TStatistic", this)

    override def score(stats: List[OrderStats]): Double =
      if (stats.isEmpty) 0.0
      else if (stats.exists(_.invalidOrderCount > 0) || stats.forall(_.total == 0)) lowestScore
      else {
        // A few similar months can give any value, so what one fold is worth is limited
        val t = tStatistic(profitByMonth(stats.map(_.profitByMonth)).values).max(lowestScore).min(-lowestScore)
        if (t > 0) t * confidence(stats) else t
      }

    override def violations(stats: List[OrderStats]): List[Violation] =
      if (stats.isEmpty) List(Violation("dataset count", "0", "at least 1"))
      else {
        val invalidOrders = stats.map(_.invalidOrderCount).sum
        val netProfit     = stats.map(_.totalProfit).sum
        List(
          Constraint("invalid order count", invalidOrders.toString, "0", if (invalidOrders > 0) 0.0 else 1.0),
          Constraint(
            "closed trades",
            stats.map(_.total).sum.toString,
            tradeFloorDescription(minTradesPerMonth, dataMonths(stats), stats.size),
            confidence(stats)
          ),
          Constraint("net profit", netProfit.toString, "> 0", if (netProfit <= 0) 0.0 else 1.0)
        ).flatMap(_.violation)
      }

    private def confidence(stats: List[OrderStats]): Double =
      sampleConfidence(stats.map(_.total).sum, minTradesPerMonth, dataMonths(stats), stats.size)

    private def dataMonths(stats: List[OrderStats]): Int = stats.map(monthsOfData).max
  }

  /** Calendar months of market data the run was given, which is what the trade floor scales by: a run cannot be asked to trade through
    * months it was never offered. The equity series can span the month a final position was liquidated into, and billing the floor for that
    * month demands a fourth month of trades from three months of data. Falls back to the equity series with no window recorded.
    */
  private def monthsOfData(stats: OrderStats): Int =
    stats.dataWindow.fold(stats.profitByMonth.size)(w => monthsBetween(w.from, w.to).size)

  /** The calendar months two instants touch, inclusive. Not `ChronoUnit.MONTHS.between`, which counts whole elapsed months and would read
    * 2024-08-01 to 2024-10-31T23:00 as two.
    */
  private def monthsBetween(from: Instant, to: Instant): List[YearMonth] = {
    val first = YearMonth.from(from.atZone(ZoneOffset.UTC))
    val last  = YearMonth.from(to.atZone(ZoneOffset.UTC))
    Iterator.iterate(first)(_.plusMonths(1)).takeWhile(!_.isAfter(last)).toList
  }

  /** The pooled trade count a run of this shape was expected to produce, which the sample-size ramp measures against.
    *
    * Derived from the months of data and the dataset count rather than configured as a total, because the count it is compared against is
    * pooled over both: a fixed total silently doubles the frequency it demands when a year is split into halves, and silently halves it
    * when six pairs become twelve — weakening the only sample-size guard there is at the moment the corpus was widened to strengthen it.
    */
  private def tradeFloor(minTradesPerMonth: PosInt, dataMonths: Int, datasetCount: Int): Double =
    minTradesPerMonth.value.toDouble * dataMonths * datasetCount

  private def sampleConfidence(trades: Int, minTradesPerMonth: PosInt, dataMonths: Int, datasetCount: Int): Double =
    rampUp(trades.toDouble, 0.0, tradeFloor(minTradesPerMonth, dataMonths, datasetCount))

  /** Quality is evaluated only after positive-performance gates pass. `None` means zero downside, so it earns the limit of the same curve
    * used for measured ratios. Applying confidence to both cases prevents a tiny loss from bypassing the sparse-sample discount.
    */
  private def ratioScore(value: Option[Double], target: Double, confidence: Double): Double =
    confidence * value.fold(maxComponentScore)(scaled(_, target, maxComponentScore))

  private def ratioScore(value: RiskRatio, target: Double, confidence: Double): Double = value match
    case RiskRatio.Defined(ratio)   => ratioScore(Some(ratio), target, confidence)
    case RiskRatio.ZeroDeviation    => ratioScore(None, target, confidence)
    case RiskRatio.InsufficientData => 0.0

  private def tradeFloorDescription(minTradesPerMonth: PosInt, dataMonths: Int, datasetCount: Int): String =
    f">= ${tradeFloor(minTradesPerMonth, dataMonths, datasetCount)}%.0f " +
      f"(${minTradesPerMonth.value} per pair-month over $dataMonths months x $datasetCount pairs)"

  /** 0 at or below `floor`, 1 at or above `target`, linear in between. */
  private def rampUp(value: Double, floor: Double, target: Double): Double =
    if (value <= floor) 0.0
    else if (value >= target) 1.0
    else (value - floor) / (target - floor)

  /** 1 at or below `limit`, 0 at or above `hardLimit`, linear in between. */
  private def rampDown(value: Double, limit: Double, hardLimit: Double): Double =
    if (value <= limit) 1.0
    else if (value >= hardLimit) 0.0
    else 1.0 - ((value - limit) / (hardLimit - limit))

  /** Scales a metric against its target: proportional up to it (target -> 1.0), then saturating asymptotically towards `maxScore`, so an
    * outlier on one axis cannot dominate the weighted sum. Asymptotic rather than a hard ceiling, which would score every candidate past it
    * identically exactly where they are most worth telling apart; `tanh` shares the log curve's slope at the target and stays strictly
    * increasing.
    */
  private def scaled(value: Double, target: Double, maxScore: Double): Double =
    if (value <= 0.0) 0.0
    else {
      val ratio = value / target
      if (ratio <= 1.0) ratio
      else {
        val headroom = maxScore - 1.0
        1.0 + headroom * math.tanh(math.log(ratio) / headroom)
      }
    }
}
