package currexx.backtest

import org.scalatest.matchers.must.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.time.{Instant, YearMonth, ZoneOffset}
import scala.util.Random

class EquityCurveSpec extends AnyWordSpec with Matchers {

  // Curves that share some of their times, as pairs with different closures do, with amounts that need rounding
  private def members(seed: Int): List[OrderStats] = {
    val random = new Random(seed)
    val start  = Instant.parse("2025-01-30T20:00:00Z")
    (1 to 4).toList.map { member =>
      val balance = BigDecimal(10000)
      val values  = (0 to 200).toList.filter(_ => random.nextInt(4) > 0).map { hour =>
        start.plusSeconds(hour * 3600L * member) -> (balance + BigDecimal(random.nextInt(2000) - 1000) / 7)
      }
      OrderStats(initialBalance = balance).copy(equityCurve = EquityCurve.fromValues(values, balance))
    }
  }

  "EquityCurve" should {
    "combine curves as if all their changes were sorted together" in
      (1 to 20).foreach { seed =>
        val stats   = members(seed)
        val balance = stats.map(_.initialBalance).sum
        val changes = stats.flatMap(m =>
          m.equityCurve.zip(m.initialBalance :: m.equityCurve.map(_.equity)).map((p, last) => p.time -> (p.equity - last))
        )
        val expected = changes.groupMapReduce(_._1)(_._2)(_ + _).toList.sortBy(_._1).scanLeft(Instant.MIN -> balance) {
          case ((_, equity), (time, change)) => time -> (equity + change)
        }

        EquityCurve.combine(stats, balance).map(point => point.time -> point.equity) mustBe expected.tail
      }

    "measure the largest drawdowns that any point has" in {
      (1 to 20).flatMap(members).foreach { stats =>
        val curve = stats.equityCurve

        EquityCurve.maxDrawdown(curve) mustBe (curve.map(_.drawdown).max, curve.map(_.drawdownPercent).max)
      }
      EquityCurve.maxDrawdown(Nil) mustBe (BigDecimal(0), BigDecimal(0))
    }

    "close a month with its last point" in
      (1 to 20).flatMap(members).foreach { stats =>
        val closing = stats.equityCurve.map(point => YearMonth.from(point.time.atZone(ZoneOffset.UTC)) -> point.equity).toMap
        val months  = EquityCurve.monthlyProfits(stats.equityCurve, stats.initialBalance, None)

        closing.foreach { (month, equity) =>
          months.filter((name, _) => name <= month.toString).values.sum mustBe equity - stats.initialBalance
        }
      }
  }
}
