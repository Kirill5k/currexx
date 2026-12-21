package currexx.core.signal

import cats.data.NonEmptyList
import currexx.calculations.{MomentumOscillators, Volatility}
import currexx.core.fixtures.{Markets, Users}
import currexx.core.market.{MarketProfile, MarketProfileUpdater, MomentumZone, Reading}
import currexx.domain.market.{MarketTimeSeriesData, PriceRange}
import currexx.domain.signal.IndicatorId
import currexx.domain.signal.{
  Boundary,
  Condition,
  Direction,
  Indicator,
  ValueRole,
  ValueSource,
  ValueTransformation as VT,
  VolatilityRegime
}
import org.scalatest.matchers.must.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.time.Instant

class SignalDetectorSpec extends AnyWordSpec with Matchers {

  "A SignalDetector" when {

    "detectTrendChange" should {
      val indicator = Indicator.TrendChangeDetection(ValueSource.Close, VT.HMA(16))

      "create signal when trend direction changes" in {
        val timeSeriesData = Markets.timeSeriesData.copy(prices = Markets.priceRanges)
        val signal         = SignalDetector.pure.detect(Users.uid, timeSeriesData)(indicator)

        signal mustBe List(
          Signal(
            userId = Users.uid,
            interval = Markets.timeSeriesData.interval,
            currencyPair = Markets.gbpeur,
            condition = Condition.TrendDirectionChange(Direction.Downward, Direction.Upward, Some(13)),
            triggeredBy = indicator,
            time = timeSeriesData.prices.head.time
          )
        )
      }

      "not generate a false reversal or trend level from Ichimoku Kijun-Sen warm-up fallback bars" in {
        val kijun = Indicator.TrendChangeDetection(ValueSource.Close, VT.IchimokuKijunSen(length = 4))
        // 6 bars newest-first: complete Kijun(4) exists only for indices 0, 1, 2.
        // Index 0 has lower range (midpoint 9.0), indices 1 and 2 have identical full-window midpoint 10.0 (flat plateau),
        // while index 3 (warm-up bar!) has single-bar midpoint 5.0 (< 10.0), which would falsely confirm a peak without warm-up exclusion.
        val t0     = Instant.parse("2026-01-01T00:00:00Z")
        val ranges = List(
          PriceRange(open = 9.0, high = 10.0, low = 8.0, close = 9.0, volume = 1.0, time = t0.plusSeconds(5 * 3600)),
          PriceRange(open = 10.0, high = 12.0, low = 8.0, close = 10.0, volume = 1.0, time = t0.plusSeconds(4 * 3600)),
          PriceRange(open = 10.0, high = 12.0, low = 8.0, close = 10.0, volume = 1.0, time = t0.plusSeconds(3 * 3600)),
          PriceRange(open = 5.0, high = 6.0, low = 4.0, close = 5.0, volume = 1.0, time = t0.plusSeconds(2 * 3600)),
          PriceRange(open = 10.0, high = 16.0, low = 8.0, close = 10.0, volume = 1.0, time = t0.plusSeconds(1 * 3600)),
          PriceRange(open = 10.0, high = 16.0, low = 4.0, close = 10.0, volume = 1.0, time = t0)
        )
        val data = Markets.timeSeriesData.copy(prices = NonEmptyList.fromListUnsafe(ranges))
        // Complete Kijun(4) values (newest-first): idx0 = (12+4)/2 = 8.0, idx1 = (16+4)/2 = 10.0, idx2 = (16+4)/2 = 10.0;
        // idx3 is warm-up with midpoint 5.0. Without excluding warm-up, [8, 10, 10, 5] fires a false Upward->Downward reversal!
        val detected = SignalDetector.pure.detect(Users.uid, data)(kijun)
        detected.map(_.condition) mustBe List(Condition.TrendLevel(Direction.Downward))

        // With fewer than `length` candles, no complete Kijun value exists at all.
        val tooShort = Markets.timeSeriesData.copy(prices = NonEmptyList.fromListUnsafe(ranges.take(3)))
        SignalDetector.pure.detect(Users.uid, tooShort)(kijun) mustBe empty
        SignalDetector.pure.detect(Users.uid, tooShort)(
          Indicator.ValueTracking(ValueRole.Price, ValueSource.Close, VT.IchimokuKijunSen(length = 4))
        ) mustBe empty
        SignalDetector.pure.detect(Users.uid, tooShort)(
          Indicator.KeltnerChannel(ValueSource.Close, VT.IchimokuKijunSen(length = 4), atrLength = 2, atrMultiplier = 1.0)
        ) mustBe empty
        SignalDetector.pure.detect(Users.uid, tooShort)(
          Indicator.BollingerBands(ValueSource.Close, VT.IchimokuKijunSen(length = 4), stdDevLength = 2, stdDevMultiplier = 1.0)
        ) mustBe empty
      }

      "not generate a false reversal during SMA warm-up on a monotonic rising series" in {
        val sma4   = Indicator.TrendChangeDetection(ValueSource.Close, VT.SMA(length = 4))
        val t0     = Instant.parse("2026-01-01T00:00:00Z")
        val rising = List(10.0, 8.0, 6.0, 4.0, 2.0).zipWithIndex.map { case (p, idx) =>
          PriceRange(open = p, high = p, low = p, close = p, volume = 1.0, time = t0.plusSeconds((4 - idx) * 3600L))
        }
        val data = Markets.timeSeriesData.copy(prices = NonEmptyList.fromListUnsafe(rising))
        // Partial warm-up SMA(4) newest-first is [7.0, 5.0, 4.0, 3.0, 2.0]; previously raw-price fallback gave [7.0, 5.0, 6.0, 4.0, 2.0],
        // falsely firing a Downward->Upward reversal on a strictly rising line.
        SignalDetector.pure.detect(Users.uid, data)(sma4).map(_.condition) mustBe List(Condition.TrendLevel(Direction.Upward))
      }

      "report the trend direction as a level when trend hasn't changed" in {
        val timeSeriesData = Markets.timeSeriesData.copy(prices = Markets.priceRanges.drop(2))
        val signal         = SignalDetector.pure.detect(Users.uid, timeSeriesData)(indicator)

        signal mustBe List(expectedSignal(timeSeriesData, indicator, Condition.TrendLevel(Direction.Downward)))
      }
    }

    "detectThresholdCrossing" should {
      val indicator = Indicator.ThresholdCrossing(ValueSource.Close, VT.STOCH(14), 80d, 20d)
      "create signal when current value is below threshold" in {
        val timeSeriesData = Markets.timeSeriesData.copy(prices = Markets.priceRanges)
        val signal         = SignalDetector.pure.detect(Users.uid, timeSeriesData)(indicator)

        signal mustBe List(
          Signal(
            userId = Users.uid,
            interval = Markets.timeSeriesData.interval,
            currencyPair = Markets.gbpeur,
            condition = Condition.ThresholdCrossing(20d, BigDecimal(16.294773928361835), Direction.Downward, Boundary.Lower),
            triggeredBy = indicator,
            time = timeSeriesData.prices.head.time
          )
        )
      }

      "report the zone as a level when the value has not crossed a boundary" in {
        val timeSeriesData = Markets.timeSeriesData.copy(prices = Markets.priceRanges.drop(10))
        val signal         = SignalDetector.pure.detect(Users.uid, timeSeriesData)(indicator)

        signal mustBe List(expectedSignal(timeSeriesData, indicator, Condition.ThresholdLevel(BigDecimal(31.170158405722876), None)))
      }

      "report on every candle a crossing or a level that puts the zone where the value is" in {
        def zoneOf(value: Double): MomentumZone =
          if value >= 80 then MomentumZone.Overbought else if value <= 20 then MomentumZone.Oversold else MomentumZone.Neutral

        val reported = (0 to Markets.priceRanges.size - 16).toList.map { dropped =>
          val timeSeriesData = Markets.timeSeriesData.copy(prices = Markets.priceRanges.drop(dropped))
          val prices         = timeSeriesData.prices.toList
          val line           = MomentumOscillators.stochastic(prices.map(_.close), prices.map(_.high), prices.map(_.low), 14).toArray
          val boundary       = zoneOf(line(0)) match
            case MomentumZone.Overbought => Some(Boundary.Upper)
            case MomentumZone.Oversold   => Some(Boundary.Lower)
            case MomentumZone.Neutral    => None
          val expected =
            Condition.thresholdCrossing(line, 20, 80).getOrElse(Condition.ThresholdLevel(BigDecimal.valueOf(line(0)), boundary))

          withClue(s"without the latest $dropped candles: ") {
            val signals = SignalDetector.pure.detect(Users.uid, timeSeriesData)(indicator)
            signals mustBe List(expectedSignal(timeSeriesData, indicator, expected))
            // Whatever zone was stored before, the candle leaves it where the value is.
            MomentumZone.values.foreach { before =>
              val stored =
                MarketProfile().updated(IndicatorId.MomentumZone, Reading.Zone(before, timeSeriesData.latestTime.minusSeconds(86400)))
              MarketProfileUpdater.update(stored, signals.head).momentum().map(_.zone) mustBe Some(zoneOf(line(0)))
            }
          }
          expected
        }

        reported.count(_.isLevel) must be > reported.count(!_.isLevel)
        reported.count(!_.isLevel) must be >= 10
        reported.collect { case Condition.ThresholdLevel(_, boundary) => boundary }.toSet mustBe
          Set(None, Some(Boundary.Upper), Some(Boundary.Lower))
      }
    }

    "detectComposite with All combinator" should {
      val indicator = Indicator.compositeAllOf(
        Indicator.ThresholdCrossing(ValueSource.Close, VT.STOCH(14), 80d, 20d),
        Indicator.TrendChangeDetection(ValueSource.Close, VT.HMA(16))
      )

      "return attributed leaf signals when all indicators generate signals" in {
        val timeSeriesData = Markets.timeSeriesData.copy(prices = Markets.priceRanges)
        val signal         = SignalDetector.pure.detect(Users.uid, timeSeriesData)(indicator)

        signal.map(_.condition) mustBe List(
          Condition.ThresholdCrossing(20d, BigDecimal(16.294773928361835), Direction.Downward, Boundary.Lower),
          Condition.TrendDirectionChange(Direction.Downward, Direction.Upward, Some(13))
        )
        signal.map(_.triggeredBy) mustBe indicator.leaves

      }

      "return only the levels when the indicators did not all fire" in {
        val timeSeriesData = Markets.timeSeriesData.copy(prices = Markets.priceRanges.drop(2))
        val signal         = SignalDetector.pure.detect(Users.uid, timeSeriesData)(indicator)

        signal.map(_.condition) mustBe List(
          Condition.ThresholdLevel(BigDecimal(11.473855323760734), Some(Boundary.Lower)),
          Condition.TrendLevel(Direction.Downward)
        )
        signal.map(_.triggeredBy) mustBe indicator.leaves
      }

      "hold a crossing back when another indicator did not fire" in {
        val timeSeriesData = Markets.timeSeriesData.copy(prices = Markets.priceRanges.drop(1))
        SignalDetector.pure.detect(Users.uid, timeSeriesData)(indicator.leaves.head).map(_.condition) mustBe List(
          Condition.ThresholdCrossing(20d, BigDecimal(32.868467410452254), Direction.Upward, Boundary.Lower)
        )
        SignalDetector.pure.detect(Users.uid, timeSeriesData)(indicator).map(_.condition) mustBe List(
          Condition.TrendLevel(Direction.Downward)
        )
      }
    }

    "detectComposite with Any combinator" should {
      val indicator = Indicator.compositeAnyOf(
        Indicator.ThresholdCrossing(ValueSource.Close, VT.STOCH(14), 80d, 20d),
        Indicator.TrendChangeDetection(ValueSource.Close, VT.HMA(16))
      )

      "return attributed leaf signals when any of indicators generate signals" in {
        val timeSeriesData = Markets.timeSeriesData.copy(prices = Markets.priceRanges.drop(1))
        val signal         = SignalDetector.pure.detect(Users.uid, timeSeriesData)(indicator)

        signal.map(_.condition) mustBe List(
          Condition.ThresholdCrossing(20d, BigDecimal(32.868467410452254), Direction.Upward, Boundary.Lower),
          Condition.TrendLevel(Direction.Downward)
        )
        signal.map(_.triggeredBy) mustBe indicator.leaves

      }
    }
  }

  "detectLinesCrossing" should {
    val indicator = Indicator.LinesCrossing(ValueSource.Close, VT.SMA(5), VT.SMA(2))

    "create signal when lines cross" in {
      val timeSeriesData = Markets.timeSeriesData.copy(prices = Markets.priceRanges.drop(1))
      val signal         = SignalDetector.pure.detect(Users.uid, timeSeriesData)(indicator)

      signal mustBe List(
        Signal(
          userId = Users.uid,
          interval = Markets.timeSeriesData.interval,
          currencyPair = Markets.gbpeur,
          condition = Condition.LinesCrossing(Direction.Downward),
          triggeredBy = indicator,
          time = timeSeriesData.prices.head.time
        )
      )
    }

    "not create signal when lines have not crossed" in {
      val timeSeriesData = Markets.timeSeriesData.copy(prices = Markets.priceRanges.drop(4))
      val signal         = SignalDetector.pure.detect(Users.uid, timeSeriesData)(indicator)

      signal mustBe Nil
    }
  }

  "detectKeltnerChannel" should {
    val indicator = Indicator.KeltnerChannel(ValueSource.Close, VT.EMA(20), 14, 1.0)

    "create signal when price crosses a channel band" in {
      val timeSeriesData = Markets.timeSeriesData.copy(prices = Markets.priceRanges.drop(9))
      val signal         = SignalDetector.pure.detect(Users.uid, timeSeriesData)(indicator)

      signal mustBe List(
        Signal(
          userId = Users.uid,
          interval = Markets.timeSeriesData.interval,
          currencyPair = Markets.gbpeur,
          condition = Condition.LowerBandCrossing(Direction.Downward),
          triggeredBy = indicator,
          time = timeSeriesData.prices.head.time
        )
      )
    }

    "not create signal when price is within the channel" in {
      val timeSeriesData = Markets.timeSeriesData.copy(prices = Markets.priceRanges.drop(10))
      val signal         = SignalDetector.pure.detect(Users.uid, timeSeriesData)(indicator)

      signal mustBe Nil
    }
  }

  "detectVolatilityRegimeDetection" should {
    val indicator = Indicator.VolatilityRegimeDetection(5, VT.SMA(5))

    "create signal when volatility regime changes" in {
      val timeSeriesData = Markets.timeSeriesData.copy(prices = Markets.priceRanges)
      val signal         = SignalDetector.pure.detect(Users.uid, timeSeriesData)(indicator)

      signal mustBe List(
        Signal(
          userId = Users.uid,
          interval = Markets.timeSeriesData.interval,
          currencyPair = Markets.gbpeur,
          condition = Condition.VolatilityRegimeChange(Some(VolatilityRegime.High), VolatilityRegime.Low),
          triggeredBy = indicator,
          time = timeSeriesData.prices.head.time
        )
      )
    }

    "report the regime as a level when it has not changed" in {
      val timeSeriesData = Markets.timeSeriesData.copy(prices = Markets.priceRanges.drop(3))
      val signal         = SignalDetector.pure.detect(Users.uid, timeSeriesData)(indicator)

      signal mustBe List(expectedSignal(timeSeriesData, indicator, Condition.VolatilityLevel(regimeAt(timeSeriesData, 0))))
    }

    "report the regime on every candle the window covers" in {
      val reported = (0 to Markets.priceRanges.size - indicator.requiredCandles).toList.map { dropped =>
        val timeSeriesData = Markets.timeSeriesData.copy(prices = Markets.priceRanges.drop(dropped))
        val current        = regimeAt(timeSeriesData, 0)
        val previous       = regimeAt(timeSeriesData, 1)
        val expected       =
          if previous == current then Condition.VolatilityLevel(current) else Condition.VolatilityRegimeChange(Some(previous), current)
        withClue(s"without the latest $dropped candles: ") {
          SignalDetector.pure.detect(Users.uid, timeSeriesData)(indicator) mustBe List(expectedSignal(timeSeriesData, indicator, expected))
        }
        expected
      }

      reported.count(_.isLevel) must be > reported.count(!_.isLevel)
      reported.collect { case Condition.VolatilityLevel(regime) => regime }.toSet mustBe VolatilityRegime.values.toSet
      reported.collect { case Condition.VolatilityRegimeChange(_, regime) => regime }.toSet mustBe VolatilityRegime.values.toSet
    }

    "report nothing from a window that cannot tell whether the regime has changed" in {
      indicator.requiredCandles mustBe 10

      // Ten candles show the regime changing on the latest one. Nine can average the latest candle but not the one before it:
      // they would restate the regime as if it had stood, so they report nothing.
      val candles = Markets.priceRanges.toList.tail
      val ten     = Markets.timeSeriesData.copy(prices = NonEmptyList.fromListUnsafe(candles.take(10)))
      val nine    = Markets.timeSeriesData.copy(prices = NonEmptyList.fromListUnsafe(candles.take(9)))
      SignalDetector.pure.detect(Users.uid, ten)(indicator) mustBe
        List(expectedSignal(ten, indicator, Condition.VolatilityRegimeChange(Some(VolatilityRegime.Low), VolatilityRegime.High)))
      SignalDetector.pure.detect(Users.uid, nine)(indicator) mustBe Nil
    }

    "not average the candles the true range has no value for" in {
      // On 14 candles ATR(5) has 10 values: SMA(9) needs the newest 9 for the latest candle and the oldest 9 for the one before it.
      val long = Indicator.VolatilityRegimeDetection(5, VT.SMA(9))
      val data = Markets.timeSeriesData.copy(prices = latest(14))
      val atr  = trueRanges(data, 5)
      atr must have size 10
      def regime(back: Int) = if atr(back) > atr.slice(back, back + 9).sum / 9 then VolatilityRegime.High else VolatilityRegime.Low
      val expected          =
        if regime(1) == regime(0) then Condition.VolatilityLevel(regime(0))
        else Condition.VolatilityRegimeChange(Some(regime(1)), regime(0))

      long.requiredCandles mustBe 14
      SignalDetector.pure.detect(Users.uid, data)(long) mustBe List(expectedSignal(data, long, expected))
      SignalDetector.pure.detect(Users.uid, Markets.timeSeriesData.copy(prices = latest(13)))(long) mustBe Nil
    }

    "pass a level through an All composite without it counting as an event" in {
      val data    = Markets.timeSeriesData.copy(prices = Markets.priceRanges.drop(3))
      val level   = expectedSignal(data, indicator, Condition.VolatilityLevel(regimeAt(data, 0)))
      val tracker = Indicator.ValueTracking(ValueRole.Price, ValueSource.Close, VT.SMA(1))

      // The regime did not change here, so it cannot complete the composite: its level is reported and the tracker is held back.
      SignalDetector.pure.detect(Users.uid, data)(Indicator.compositeAllOf(indicator, tracker)) mustBe List(level)
      SignalDetector.pure.detect(Users.uid, data)(Indicator.compositeAllOf(indicator, silent)) mustBe List(level)
      SignalDetector.pure.detect(Users.uid, data)(Indicator.compositeAnyOf(indicator, silent)) mustBe List(level)

      val changed = Markets.timeSeriesData.copy(prices = Markets.priceRanges)
      SignalDetector.pure.detect(Users.uid, changed)(Indicator.compositeAllOf(indicator, tracker)).map(_.condition) mustBe List(
        Condition.VolatilityRegimeChange(Some(VolatilityRegime.High), VolatilityRegime.Low),
        Condition.ValueUpdated(ValueRole.Price, BigDecimal(changed.prices.head.close))
      )
    }
  }

  "detectPriceLineCrossing" should {
    val indicator = Indicator.PriceLineCrossing(ValueSource.Close, ValueRole.Momentum, VT.SMA(5))

    "create signal when price crosses the line" in {
      val timeSeriesData = Markets.timeSeriesData.copy(prices = Markets.priceRanges)
      val signal         = SignalDetector.pure.detect(Users.uid, timeSeriesData)(indicator)

      signal mustBe List(
        Signal(
          userId = Users.uid,
          interval = Markets.timeSeriesData.interval,
          currencyPair = Markets.gbpeur,
          condition = Condition.PriceCrossedLine(ValueRole.Momentum, Direction.Downward),
          triggeredBy = indicator,
          time = timeSeriesData.prices.head.time
        )
      )
    }

    "not create signal when price has not crossed the line" in {
      val timeSeriesData = Markets.timeSeriesData.copy(prices = Markets.priceRanges.drop(2))
      val signal         = SignalDetector.pure.detect(Users.uid, timeSeriesData)(indicator)

      signal mustBe Nil
    }
  }

  "detectBollingerBands" should {
    val indicator = Indicator.BollingerBands(ValueSource.Close, VT.SMA(20), 20, 1.0)

    "create signal when price crosses a Bollinger band" in {
      val timeSeriesData = Markets.timeSeriesData.copy(prices = Markets.priceRanges)
      val signal         = SignalDetector.pure.detect(Users.uid, timeSeriesData)(indicator)

      signal mustBe List(
        Signal(
          userId = Users.uid,
          interval = Markets.timeSeriesData.interval,
          currencyPair = Markets.gbpeur,
          condition = Condition.LowerBandCrossing(Direction.Downward),
          triggeredBy = indicator,
          time = timeSeriesData.prices.head.time
        )
      )
    }

    "not create signal when price is within the Bollinger bands" in {
      val timeSeriesData = Markets.timeSeriesData.copy(prices = Markets.priceRanges.drop(2))
      val signal         = SignalDetector.pure.detect(Users.uid, timeSeriesData)(indicator)

      signal mustBe Nil
    }
  }

  "band boundaries" should {
    "include equality at the current band and prefer the upper band when both bands cross" in {
      val cases = List(
        (List(1.5, 1.0, 2.0), 0.0, Direction.Upward),
        (List(1.5, 2.0, 1.0), 0.0, Direction.Downward),
        (List(3.0, 1.0, 2.0), 0.1, Direction.Upward),
        (List(0.0, 2.0, 1.0), 0.1, Direction.Downward)
      )
      cases.foreach { (closes, multiplier, direction) =>
        val data = dataFor(closes)
        // EMA(3) of the first two cases is [1.5, 1.5, oldest]: the current price is exactly on both zero-width bands.
        bandIndicators(multiplier).foreach { indicator =>
          withClue(s"$indicator on $closes: ") {
            SignalDetector.pure.detect(Users.uid, data)(indicator) mustBe
              List(expectedSignal(data, indicator, Condition.UpperBandCrossing(direction)))
          }
        }
      }
    }

    "use older prices to calculate the current middle band" in {
      val data = dataFor(List(4.0, 2.0, 10.0, 0.0))
      // The full EMA(3) is [3.75, 3.5, 5, 0], so price crosses upward from 2 < 3.5 to 4 > 3.75.
      bandIndicators(0.0).foreach { indicator =>
        SignalDetector.pure.detect(Users.uid, data)(indicator) mustBe
          List(expectedSignal(data, indicator, Condition.UpperBandCrossing(Direction.Upward)))
        SignalDetector.pure.detect(Users.uid, dataFor(List(4.0, 2.0)))(indicator) mustBe Nil
      }
    }

    "produce no crossing from a single price or from equality at the preceding band" in {
      for {
        closes    <- List(List(2.0), List(2.0, 1.0))
        indicator <- bandIndicators(0.0)
      } SignalDetector.pure.detect(Users.uid, dataFor(closes))(indicator) mustBe Nil
    }
  }

  "crossing boundaries" should {
    "include equality at the latest line and keep the price-line role" in
      List((List(1.5, 1.0, 2.0), Direction.Upward), (List(1.5, 2.0, 1.0), Direction.Downward)).foreach { (closes, direction) =>
        val data  = dataFor(closes)
        val lines = Indicator.LinesCrossing(ValueSource.Close, VT.SMA(1), VT.EMA(3))
        val price = Indicator.PriceLineCrossing(ValueSource.Close, ValueRole.ChannelMiddleBand, VT.EMA(3))
        SignalDetector.pure.detect(Users.uid, data)(lines) mustBe
          List(expectedSignal(data, lines, Condition.LinesCrossing(direction)))
        SignalDetector.pure.detect(Users.uid, data)(price) mustBe
          List(expectedSignal(data, price, Condition.PriceCrossedLine(ValueRole.ChannelMiddleBand, direction)))
      }
  }

  "trend duration" should {
    "count the preceding trend through the oldest observation and stop at a plateau" in {
      val indicator = Indicator.TrendChangeDetection(ValueSource.Close, VT.SMA(1))
      val cases     = List(
        (List(4.0, 5.0, 3.0, 2.0, 1.0), Direction.Upward, Direction.Downward, 4),
        (List(4.0, 5.0, 3.0, 3.0, 1.0), Direction.Upward, Direction.Downward, 2),
        (List(2.0, 1.0, 3.0, 4.0, 5.0), Direction.Downward, Direction.Upward, 4)
      )
      cases.foreach { (closes, from, to, duration) =>
        val data = dataFor(closes)
        SignalDetector.pure.detect(Users.uid, data)(indicator) mustBe
          List(expectedSignal(data, indicator, Condition.TrendDirectionChange(from, to, Some(duration))))
      }
      List(List(4.0, 3.0), List(4.0, 4.0, 3.0)).foreach { closes =>
        val data = dataFor(closes)
        SignalDetector.pure.detect(Users.uid, data)(indicator) mustBe
          List(expectedSignal(data, indicator, Condition.TrendLevel(Direction.Upward)))
      }
      // Step-like lines (e.g. Kijun-Sen) reverse across an equal-value plateau.
      val plateauReversal = dataFor(List(4.0, 5.0, 5.0, 3.0))
      SignalDetector.pure.detect(Users.uid, plateauReversal)(indicator) mustBe
        List(expectedSignal(plateauReversal, indicator, Condition.TrendDirectionChange(Direction.Upward, Direction.Downward, Some(2))))
      SignalDetector.pure.detect(Users.uid, dataFor(List(3.0, 3.0, 3.0)))(indicator) mustBe Nil
    }
  }

  "nested composites" should {
    "retain leaf order while omitting children without a signal" in {
      val data      = dataFor(List(4.0, 2.0, 10.0, 0.0))
      val indicator = Indicator.compositeAnyOf(
        silent,
        Indicator.ValueTracking(ValueRole.Price, ValueSource.Close, VT.SMA(1)),
        Indicator.compositeAllOf(
          Indicator.ValueTracking(ValueRole.Momentum, ValueSource.Close, VT.SMA(2)),
          Indicator.ThresholdCrossing(ValueSource.Close, VT.SMA(1), 3.0, 1.0)
        ),
        Indicator.ValueTracking(ValueRole.Velocity, ValueSource.Close, VT.EMA(3))
      )
      val signals = SignalDetector.pure.detect(Users.uid, data)(indicator)
      signals.map(_.condition) mustBe List(
        Condition.ValueUpdated(ValueRole.Price, BigDecimal(4)),
        Condition.ValueUpdated(ValueRole.Momentum, BigDecimal(3)),
        Condition.ThresholdCrossing(BigDecimal(3), BigDecimal(4), Direction.Upward, Boundary.Upper),
        Condition.ValueUpdated(ValueRole.Velocity, BigDecimal(3.75))
      )
      signals.map(_.triggeredBy) mustBe indicator.leaves.drop(1)

    }
  }

  "composite attribution" should {
    "gate All by successful immediate children before flattening" in {
      val data  = dataFor(List(4.0, 2.0, 10.0, 0.0))
      val price = Indicator.ValueTracking(ValueRole.Price, ValueSource.Close, VT.SMA(1))
      val flow  = Indicator.Named(
        IndicatorId("flow"),
        Indicator.ValueTracking(ValueRole.Momentum, ValueSource.Close, VT.SMA(2))
      )
      val nested = Indicator.compositeAllOf(Indicator.compositeAnyOf(price, flow), silent)
      SignalDetector.pure.detect(Users.uid, data)(nested) mustBe Nil
      val successful = Indicator.compositeAllOf(Indicator.compositeAnyOf(price, silent), flow)
      val signals    = SignalDetector.pure.detect(Users.uid, data)(successful)
      signals.map(_.triggeredBy) mustBe List(price, flow)
      signals.map(_.condition) mustBe List(Condition.ValueUpdated(ValueRole.Price, 4), Condition.ValueUpdated(ValueRole.Momentum, 3))
    }
  }

  "cached detection" should {
    "calculate each history length independently at the same timestamp" in {
      val indicator   = Indicator.ValueTracking(ValueRole.Momentum, ValueSource.Close, VT.EMA(3))
      val shortData   = dataFor(List(4.0, 2.0))
      val longData    = dataFor(List(4.0, 2.0, 10.0, 0.0))
      val pure        = SignalDetector.pure
      val shortSignal = pure.detect(Users.uid, shortData)(indicator)
      val longSignal  = pure.detect(Users.uid, longData)(indicator)

      shortSignal must not be longSignal
      List(List(shortData, longData), List(longData, shortData)).foreach { windows =>
        val cached = SignalDetector.cached(maxSizeMB = 1)
        (windows ++ windows).foreach { data =>
          cached.detect(Users.uid, data)(indicator) mustBe pure.detect(Users.uid, data)(indicator)
        }
      }
    }
  }

  private def bandIndicators(multiplier: Double): List[Indicator] = List(
    Indicator.KeltnerChannel(ValueSource.Close, VT.EMA(3), 2, multiplier),
    Indicator.BollingerBands(ValueSource.Close, VT.EMA(3), 3, multiplier)
  )

  private def dataFor(closes: List[Double]): MarketTimeSeriesData = {
    val prices = closes.zipWithIndex.map { (close, index) =>
      PriceRange(close - 0.002, close + 0.004, close - 0.003, close, 1000.0, Instant.EPOCH.minusSeconds(index.toLong * 3600))
    }
    Markets.timeSeriesData.copy(prices = NonEmptyList.fromListUnsafe(prices))
  }

  // A line never crosses itself, so this indicator reports nothing on any candle.
  private val silent: Indicator = Indicator.LinesCrossing(ValueSource.Close, VT.SMA(1), VT.SMA(1))

  private def latest(candles: Int): NonEmptyList[PriceRange] = NonEmptyList.fromListUnsafe(Markets.priceRanges.toList.take(candles))

  // The ATR(5) values that exist for the data, newest first: the kernel pads the oldest candles, which have none, with zeros.
  private def trueRanges(data: MarketTimeSeriesData, length: Int): List[Double] =
    val prices = data.prices.toList
    Volatility.averageTrueRange(prices.map(_.close), prices.map(_.high), prices.map(_.low), length).dropRight(length - 1)

  // The regime of ATR(5) against its SMA(5), read straight from the kernel for the candle `back` candles before the latest.
  private def regimeAt(data: MarketTimeSeriesData, back: Int): VolatilityRegime =
    val atr = trueRanges(data, 5)
    if atr(back) > atr.slice(back, back + 5).sum / 5 then VolatilityRegime.High else VolatilityRegime.Low

  private def expectedSignal(data: MarketTimeSeriesData, indicator: Indicator, condition: Condition): Signal =
    Signal(Users.uid, data.currencyPair, data.interval, condition, indicator, data.latestTime)

  extension [A](nel: NonEmptyList[A])
    def drop(n: Int): NonEmptyList[A] =
      NonEmptyList.fromListUnsafe(nel.toList.drop(n))
}
