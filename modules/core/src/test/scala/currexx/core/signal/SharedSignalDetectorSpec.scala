package currexx.core.signal

import cats.data.NonEmptyList
import currexx.core.fixtures.{Markets, Users}
import currexx.domain.market.{MarketTimeSeriesData, PriceRange}
import currexx.domain.signal.{CombinationLogic, Indicator, IndicatorId, MovingAverage, ValueRole, ValueSource, ValueTransformation as VT}
import org.scalatest.matchers.must.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.time.Instant
import scala.util.Random

class SharedSignalDetectorSpec extends AnyWordSpec with Matchers {

  "A SharedSignalDetector" should {
    "detect what the pure detector detects, for every kind of indicator" in {
      val windows  = consecutive(randomWalk(seed = 1, candles = 160), size = 60)
      val series   = seriesOf(windows)
      val detector = SignalDetector.shared(maxBytes = 64L * 1024 * 1024)

      // The second run reads the lines that the first one has left behind
      (1 to 2).foreach { _ =>
        indicators.foreach { indicator =>
          val run = detector.forRun(series, List(indicator))
          windows.zipWithIndex.foreach { (data, window) =>
            withClue(s"$indicator on window $window: ") {
              run(window).detect(Users.uid, data)(indicator) mustBe SignalDetector.pure.detect(Users.uid, data)(indicator)
            }
          }
        }
      }
    }

    "find signals of every kind of indicator in the data that is compared" in {
      val windows = consecutive(randomWalk(seed = 1, candles = 160), size = 60)
      indicators.foreach { indicator =>
        withClue(s"$indicator: ")(windows.flatMap(SignalDetector.pure.detect(Users.uid, _)(indicator)) must not be empty)
      }
    }

    "keep detecting the same when lines do not fit in its memory" in {
      val windows  = consecutive(randomWalk(seed = 2, candles = 160), size = 60)
      val series   = seriesOf(windows)
      val detector = SignalDetector.shared(maxBytes = 4096)
      val run      = detector.forRun(series, indicators)

      windows.zipWithIndex.foreach { (data, window) =>
        indicators.foreach { indicator =>
          run(window).detect(Users.uid, data)(indicator) mustBe SignalDetector.pure.detect(Users.uid, data)(indicator)
        }
      }
    }

    "read the windows of a run in any order" in {
      val windows = consecutive(randomWalk(seed = 3, candles = 160), size = 60)
      val run     = SignalDetector.shared(maxBytes = 64L * 1024 * 1024).forRun(seriesOf(windows), indicators)

      new Random(3).shuffle(windows.zipWithIndex).foreach { (data, window) =>
        indicators.foreach { indicator =>
          run(window).detect(Users.uid, data)(indicator) mustBe SignalDetector.pure.detect(Users.uid, data)(indicator)
        }
      }
    }

    "not mix up lines of different data" in {
      val detector = SignalDetector.shared(maxBytes = 64L * 1024 * 1024)
      (1 to 3).foreach { seed =>
        val windows = consecutive(randomWalk(seed, candles = 100), size = 60)
        val run     = detector.forRun(seriesOf(windows), indicators)
        windows.zipWithIndex.foreach { (data, window) =>
          indicators.foreach { indicator =>
            run(window).detect(Users.uid, data)(indicator) mustBe SignalDetector.pure.detect(Users.uid, data)(indicator)
          }
        }
      }
    }

    "detect an indicator that the run was not prepared for" in {
      val windows   = consecutive(randomWalk(seed = 4, candles = 100), size = 60)
      val indicator = Indicator.ValueTracking(ValueRole.Momentum, ValueSource.Close, VT.RSI(9))
      val run       = SignalDetector.shared(maxBytes = 1024 * 1024).forRun(seriesOf(windows), Nil)

      windows.zipWithIndex.foreach { (data, window) =>
        run(window).detect(Users.uid, data)(indicator) mustBe SignalDetector.pure.detect(Users.uid, data)(indicator)
      }
    }
  }

  "A WindowSeries" should {
    "not be made of windows that are not consecutive or not of one size" in {
      val windows = consecutive(randomWalk(seed = 5, candles = 80), size = 60)

      WindowSeries.from(windows).map(_.size) mustBe Some(windows.size)
      WindowSeries.from(windows.patch(3, Nil, 1)) mustBe None
      WindowSeries.from(windows.reverse) mustBe None
      WindowSeries.from(
        windows.updated(2, windows(2).copy(prices = NonEmptyList.fromListUnsafe(windows(2).prices.toList.init)))
      ) mustBe None
      WindowSeries.from(Nil) mustBe None
    }
  }

  private lazy val transformations: List[VT] = List(
    VT.SMA(12),
    VT.SMA(1),
    VT.EMA(9),
    VT.WMA(7),
    VT.HMA(16),
    VT.NMA(9, 4, 4.2, MovingAverage.Weighted),
    VT.NMA(9, 4, 4.2, MovingAverage.Simple),
    VT.JMA(14, 30, 2),
    VT.Kalman(0.2, 0.5),
    VT.KalmanVelocity(0.2, 0.5),
    VT.StandardDeviation(8),
    VT.ATR(10),
    VT.RSI(7),
    VT.JRSX(7),
    VT.STOCH(9),
    VT.ADX(8),
    VT.WilliamsR(10),
    VT.CCI(11),
    VT.IchimokuKijunSen(20),
    VT.ParabolicSAR(0.02, 0.2, 0.02),
    VT.CMF(12),
    VT.sequenced(VT.RSI(7), VT.JMA(5, 100, 2)),
    VT.sequenced(VT.IchimokuKijunSen(9), VT.SMA(4)),
    VT.sequenced(VT.Kalman(0.2, 0.5), VT.StandardDeviation(8))
  )

  private lazy val indicators: List[Indicator] = {
    val perTransformation = transformations.flatMap { transformation =>
      ValueSource.values.toList.map(Indicator.ValueTracking(ValueRole.Momentum, _, transformation)) :::
        List(Indicator.TrendChangeDetection(ValueSource.HLC3, transformation))
    }
    val price = List(
      Indicator.LinesCrossing(ValueSource.Close, VT.SMA(20), VT.EMA(5)),
      Indicator.PriceLineCrossing(ValueSource.Close, ValueRole.ChannelMiddleBand, VT.SMA(20)),
      Indicator.PriceLineCrossing(ValueSource.HL2, ValueRole.ChannelMiddleBand, VT.IchimokuKijunSen(20)),
      Indicator.KeltnerChannel(ValueSource.Close, VT.EMA(20), 10, 1.0),
      Indicator.KeltnerChannel(ValueSource.HLC3, VT.IchimokuKijunSen(20), 10, 1.0),
      Indicator.BollingerBands(ValueSource.Close, VT.SMA(20), 20, 1.0),
      Indicator.BollingerBands(ValueSource.Open, VT.JMA(20, 0, 2), 14, 1.0)
    )
    val zones = List(
      Indicator.ThresholdCrossing(ValueSource.Close, VT.RSI(7), 60.0, 40.0),
      Indicator.ThresholdCrossing(ValueSource.Close, VT.STOCH(9), 80.0, 20.0)
    )
    val regimes = List(
      Indicator.VolatilityRegimeDetection(10, VT.SMA(20)),
      Indicator.VolatilityRegimeDetection(1, VT.SMA(20)),
      Indicator.VolatilityRegimeDetection(10, VT.EMA(20)),
      Indicator.VolatilityRegimeDetection(5, VT.sequenced(VT.SMA(5), VT.WMA(4)))
    )
    val gated = Indicator.Composite(
      NonEmptyList.of(zones.head, Indicator.TrendChangeDetection(ValueSource.Close, VT.JMA(5, 0, 1)), regimes.head),
      CombinationLogic.All
    )
    val open    = Indicator.Composite(NonEmptyList.fromListUnsafe(zones ::: regimes), CombinationLogic.Any)
    val named   = Indicator.Named(IndicatorId("fast-rsi"), zones.head)
    val renamed = Indicator.Named(IndicatorId("outer"), named)
    perTransformation ::: price ::: zones ::: regimes ::: List(
      gated,
      open,
      named,
      renamed,
      Indicator.Composite(NonEmptyList.of(named, gated, open), CombinationLogic.Any)
    )
  }

  private def randomWalk(seed: Int, candles: Int): List[PriceRange] = {
    val random = new Random(seed)
    (1 to candles).toList
      .scanLeft(PriceRange(1.2, 1.201, 1.199, 1.2, 100.0, Instant.parse("2026-01-01T00:00:00Z"))) { (previous, _) =>
        val open  = previous.close
        val close = open + (random.nextDouble() - 0.5) / 100
        PriceRange(
          open = open,
          high = math.max(open, close) + random.nextDouble() / 500,
          low = math.min(open, close) - random.nextDouble() / 500,
          close = close,
          volume = 50.0 + random.nextInt(200),
          time = previous.time.plusSeconds(3600)
        )
      }
  }

  // Oldest window first, as a simulation goes through them; the candles of a window are newest first
  private def consecutive(candles: List[PriceRange], size: Int): List[MarketTimeSeriesData] =
    candles.sliding(size).toList.map(window => Markets.timeSeriesData.copy(prices = NonEmptyList.fromListUnsafe(window.reverse)))

  private def seriesOf(windows: List[MarketTimeSeriesData]): WindowSeries =
    WindowSeries.from(windows).getOrElse(fail("The windows are consecutive"))
}
