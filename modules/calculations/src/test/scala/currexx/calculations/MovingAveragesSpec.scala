package currexx.calculations

import org.scalatest.matchers.must.Matchers
import org.scalatest.wordspec.AnyWordSpec

import scala.math.BigDecimal.RoundingMode

class MovingAveragesSpec extends AnyWordSpec with Matchers {

  "A MovingAverages" should {
    "calculate Simple Moving Average" in {
      val sma9 = MovingAverages.simple(values, 9)

      sma9.take(6).map(rounded(4)) mustBe List(1.1296, 1.1298, 1.1306, 1.1337, 1.1379, 1.1426)
    }

    "calculate partial Simple Moving Averages during warm-up before a full window exists" in {
      // Oldest-to-newest: 2, 4, 6, 8, 10 -> SMA(4) newest-first: [7.0, 5.0, 4.0, 3.0, 2.0] (strictly monotonic, no raw-price jump)
      val rising = Array(10.0, 8.0, 6.0, 4.0, 2.0)
      MovingAverages.simple(rising, 4).toList mustBe List(7.0, 5.0, 4.0, 3.0, 2.0)
      MovingAverages.simple(Array(6.0, 4.0, 2.0), 5).toList mustBe List(4.0, 3.0, 2.0)
      MovingAverages.simple(Array.emptyDoubleArray, 4).toList mustBe Nil
      for (count <- 0 to 5) {
        MovingAverages.simple(rising, 4, count).toList mustBe List(7.0, 5.0, 4.0, 3.0, 2.0).take(count)
        MovingAverages.simple(Array(6.0, 4.0, 2.0), 5, count).toList mustBe List(4.0, 3.0, 2.0).take(count)
      }
    }

    "calculate Exponential Moving Average" in {
      val ema12 = MovingAverages.exponential(values, 12)
      ema12.take(6).map(rounded(4)) mustBe List(1.1337, 1.1329, 1.133, 1.1357, 1.1389, 1.144)

      val ema26 = MovingAverages.exponential(values, 26)
      ema26.take(6).map(rounded(4)) mustBe List(1.145, 1.1455, 1.1466, 1.1489, 1.1514, 1.1546)
    }

    "calculate Moving Average Convergence/Divergence" in {
      val macd = MovingAverages.macd(values)
      macd.take(6).map(rounded(4)) mustBe List(-0.0113, -0.0127, -0.0136, -0.0132, -0.0124, -0.0106)
    }

    "calculate Weighted Moving Average" in {
      val wma = MovingAverages.weighted(values, 9)
      wma.take(6).map(rounded(4)) mustBe List(1.1273, 1.1256, 1.1252, 1.1284, 1.1324, 1.1387)
    }

    "calculate Hull Moving Average" in {
      val hma = MovingAverages.hull(values, 9)
      hma.take(6).map(rounded(4)) mustBe List(1.1224, 1.1154, 1.114, 1.1193, 1.1274, 1.1361)
    }

    "calculate Triple Exponential Moving Average (TEMA) with default EMA basis" in {
      val tema = MovingAverages.triple(values, 9)
      tema.take(6).map(rounded(4)) mustBe List(1.1282, 1.1209, 1.1143, 1.1159, 1.1191, 1.1302)
    }

    "calculate Triple Exponential Moving Average (TEMA) with WMA basis" in {
      val tema = MovingAverages.triple(values, 9, MovingAverages.weighted)
      tema.take(6).map(rounded(4)) mustBe List(1.1275, 1.1194, 1.1125, 1.1142, 1.1182, 1.1297)
    }

    "calculate Nyquist Moving Average with default WMA basis" in {
      val nma = MovingAverages.nyquist(values, 9, 3, 0.5)
      nma.take(6).map(rounded(4)) mustBe List(1.1277, 1.1255, 1.1242, 1.127, 1.1305, 1.1374)
    }

    "calculate Nyquist Moving Average with higher period and lambda" in {
      val nma = MovingAverages.nyquist(values, 14, 5, 0.8)
      nma.take(6).map(rounded(4)) mustBe List(1.1298, 1.1284, 1.1277, 1.1304, 1.1337, 1.1398)
    }

    "calculate Nyquist Moving Average with EMA basis" in {
      val nma = MovingAverages.nyquist(values, 9, 3, 0.5, (v, n) => MovingAverages.exponential(v, n))
      nma.take(6).map(rounded(4)) mustBe List(1.1313, 1.1289, 1.1272, 1.1297, 1.1328, 1.1394)
    }

    "combine Nyquist stages in newest-first order with their warm-up prices" in {
      MovingAverages.nyquist(Array.emptyDoubleArray, 3, 2, 1.0, MovingAverages.weighted).toList mustBe Nil
      MovingAverages.nyquist(Array(3.0), 3, 2, 1.0, MovingAverages.weighted).toList mustBe List(3.0)
      MovingAverages.nyquist(Array(7.0, 4.0, 1.0), 3, 2, 1.0, MovingAverages.weighted).toList mustBe
        List(10.0 - 14.0 / 3.0, 5.0, 1.0)
      MovingAverages.nyquist(Array(7.0, 4.0, 1.0), 3, 3, 1.0, MovingAverages.simple).toList mustBe List(5.5, 3.25, 1.0)
      MovingAverages.nyquist(Array(5.0, 3.0, 1.0), 3, 3, 1.0, MovingAverages.exponential).toList mustBe
        List(4.5, 2.5, 1.0)
    }

    "handle Nyquist periods below, at and above a full window" in {
      for (period <- List(1, 2, 100, 101))
        MovingAverages.nyquist(Array.fill(100)(1.0), period, period, 0.0, MovingAverages.weighted).toList mustBe
          List.fill(100)(1.0)
      MovingAverages.nyquist(Array(5.0, 3.0, 1.0), 4, 4, 0.0, MovingAverages.weighted).toList mustBe List(5.0, 3.0, 1.0)
    }

    "keep Nyquist measurements and outputs independent" in {
      val input  = Array(7.0, 4.0, 1.0)
      val first  = MovingAverages.nyquist(input, 3, 2, 1.0, MovingAverages.weighted)
      val second = MovingAverages.nyquist(input, 3, 2, 1.0, MovingAverages.weighted)
      first(0) = -1.0
      input.toList mustBe List(7.0, 4.0, 1.0)
      second.toList mustBe List(10.0 - 14.0 / 3.0, 5.0, 1.0)
    }

    "propagate nonfinite prices through Nyquist stages" in {
      for (price <- List(Double.NaN, Double.PositiveInfinity, Double.NegativeInfinity)) {
        val result = MovingAverages.nyquist(Array(price, 2.0, 1.0), 3, 2, 1.0, MovingAverages.weighted)
        result.head.isNaN mustBe true
        result.last mustBe 1.0
      }
      succeed
    }

    "calculate Jurik Moving Average (simplified)" in {
      val jma = MovingAverages.jurikSimplified(values, 9, 50, 2)

      jma.take(6).map(rounded(4)) mustBe List(1.1263, 1.1194, 1.1156, 1.1184, 1.1247, 1.1351)
    }

    "preserve array JMA initialization and constant series across periods" in {
      MovingAverages.jurikSimplified(Array.emptyDoubleArray, 14, 0, 2).toList mustBe Nil
      MovingAverages.jurikSimplified(Array(3.0), 14, 0, 2).toList mustBe List(3.0)
      for {
        period <- List(1, 14, 100, 101)
        phase  <- List(-150, 0, 150)
      }
        MovingAverages.jurikSimplified(Array.fill(100)(1.0), period, phase, 2).toList mustBe List.fill(100)(1.0)
      val signedZero = MovingAverages.jurikSimplified(Array(-0.0), 14, 0, 2).head
      java.lang.Double.doubleToRawLongBits(signedZero) mustBe java.lang.Double.doubleToRawLongBits(-0.0)
    }

    "keep JMA input arrays and outputs independent" in {
      val input  = Array(5.0, 4.0, 3.0, 2.0, 1.0)
      val first  = MovingAverages.jurikSimplified(input, 1, 0, 2)
      val second = MovingAverages.jurikSimplified(input, 1, 0, 2)
      first.toList mustBe List(5.0, 4.0, 3.0, 2.0, 1.0)
      first(0) = -1.0
      input.toList mustBe List(5.0, 4.0, 3.0, 2.0, 1.0)
      second.toList mustBe List(5.0, 4.0, 3.0, 2.0, 1.0)
    }

    "propagate nonfinite JMA prices after initialization" in {
      for (price <- List(Double.NaN, Double.PositiveInfinity, Double.NegativeInfinity)) {
        val result = MovingAverages.jurikSimplified(Array(price, 2.0, 1.0), 3, 0, 2)
        result.head.isNaN mustBe true
        result.last mustBe 1.0
      }
      succeed
    }
  }

  def rounded(scale: Int)(num: Double): Double =
    BigDecimal(num).setScale(scale, RoundingMode.HALF_UP).toDouble

  // GBP-EUR - 2022-09-30
  val values: List[Double] = List(
    "1.13800",
    "1.13250",
    "1.11780",
    "1.11800",
    "1.11100",
    "1.11890",
    "1.14380",
    "1.14520",
    "1.14090",
    "1.13970",
    "1.13970",
    "1.14650",
    "1.15580",
    "1.15290",
    "1.15370",
    "1.15370",
    "1.15001",
    "1.15245",
    "1.16269",
    "1.15984",
    "1.15670",
    "1.15990",
    "1.15540",
    "1.16300",
    "1.17040",
    "1.17810",
    "1.18616",
    "1.18260",
    "1.18640",
    "1.18260",
    "1.17820",
    "1.18227",
    "1.18378",
    "1.18880",
    "1.18630",
    "1.18200",
    "1.18130",
    "1.18570",
    "1.18170",
    "1.18450",
    "1.18510",
    "1.18606",
    "1.19431",
    "1.19624",
    "1.19380",
    "1.19050",
    "1.19407",
    "1.19138",
    "1.18842",
    "1.17857",
    "1.17500",
    "1.17230",
    "1.17669",
    "1.17303",
    "1.17770",
    "1.17580",
    "1.17980",
    "1.18214",
    "1.18416",
    "1.18410",
    "1.18060",
    "1.18250",
    "1.16980",
    "1.16390",
    "1.16060",
    "1.15930",
    "1.16110",
    "1.16055",
    "1.15740",
    "1.15860",
    "1.16180",
    "1.16470",
    "1.16051",
    "1.16510",
    "1.16460",
    "1.16380",
    "1.16970",
    "1.16460",
    "1.15140",
    "1.16531",
    "1.17060",
    "1.17639",
    "1.16920",
    "1.17530",
    "1.17120",
    "1.16440",
    "1.16950",
    "1.17180",
    "1.17350",
    "1.17360",
    "1.17640",
    "1.17410",
    "1.17720",
    "1.16720",
    "1.17690",
    "1.18220",
    "1.17800",
    "1.17900",
    "1.18360",
    "1.18030"
  ).map(_.toDouble)
}
