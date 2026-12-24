package currexx.backtest.longhistory

import currexx.domain.market.CandleCount
import io.circe.Encoder

import scala.collection.immutable.SortedMap

/** One of the test's rules, with what was measured against it. */
final case class Check(rule: String, measured: String, required: String, passed: Boolean)

/** What a strategy earned on the long history.
  *
  * @param stressedNetProfit
  *   net profit had every trade cost half as much again
  * @param tStatistic
  *   how far the average month was above zero, measured in its own uncertainty
  * @param luckierCopies
  *   the random copies of these years on which the strategy scored at least as well as on the real ones. Not measured when another rule has
  *   failed
  */
final case class LongHistoryResult(
    candleCount: CandleCount,
    trades: Int,
    netProfit: BigDecimal,
    stressedNetProfit: BigDecimal,
    profitByYear: SortedMap[Int, BigDecimal],
    tStatistic: Double,
    luckierCopies: Option[Int]
) derives Encoder.AsObject {
  import LongHistoryTest.*

  def checks: List[Check] = List(
    Check("t-statistic", tStatistic.toString, s"at least $minTStatistic", tStatistic >= minTStatistic),
    Check("higher-costs", s"$stressedNetProfit net with costs x$costMultiplier", "above 0", stressedNetProfit > 0)
  ) ++ luckierCopies.map { copies =>
    Check(
      "random-prices",
      s"luck did as well on $copies of $randomCopies random copies",
      s"at most $maxLuckierCopies",
      copies <= maxLuckierCopies
    )
  }

  def passed: Boolean = luckierCopies.isDefined && checks.forall(_.passed)

  def summary: String = {
    val verdict = if (passed) "PASSED" else "failed"
    val luckier = luckierCopies.fold("-")(copies => s"$copies/$randomCopies")
    val years   = profitByYear.map((year, profit) => f"$year:$profit%.0f").mkString(" ")
    f"candles=${candleCount.value}%-3d $verdict  t=$tStatistic%6.2f  luckier=$luckier%5s  net=$netProfit%10.2f  " +
      f"stressed=$stressedNetProfit%10.2f  closed=$trades%5d  $years"
  }
}
