package currexx.domain.signal

import io.circe.parser.decode
import io.circe.syntax.*
import org.scalatest.matchers.must.Matchers
import org.scalatest.wordspec.AnyWordSpec

class IndicatorSpec extends AnyWordSpec with Matchers {

  "MovingAverage codecs" should {
    "encode and decode MA from json" in {
      val ma = MovingAverage.Weighted

      val json = """"weighted""""

      ma.asJson.noSpaces mustBe json
      decode[MovingAverage](json) mustBe Right(ma)
    }
  }

  "ValueTransformation codecs" should {
    "encode and decode all transformation types from json" in {
      val transformations: List[(ValueTransformation, String)] = List(
        ValueTransformation.Sequenced(List(ValueTransformation.SMA(10), ValueTransformation.EMA(20))) ->
          """{"sequence":[{"length":10,"kind":"sma"},{"length":20,"kind":"ema"}],"kind":"sequenced"}""",
        ValueTransformation.StandardDeviation(14) ->
          """{"length":14,"kind":"stdev"}""",
        ValueTransformation.Kalman(0.2, 0.05) ->
          """{"gain":0.2,"measurementNoise":0.05,"kind":"kalman"}""",
        ValueTransformation.KalmanVelocity(0.3, 0.04) ->
          """{"gain":0.3,"measurementNoise":0.04,"kind":"kalman-velocity"}""",
        ValueTransformation.ATR(14) ->
          """{"length":14,"kind":"atr"}""",
        ValueTransformation.RSI(14) ->
          """{"length":14,"kind":"rsi"}""",
        ValueTransformation.JRSX(14) ->
          """{"length":14,"kind":"jrsx"}""",
        ValueTransformation.WMA(10) ->
          """{"length":10,"kind":"wma"}""",
        ValueTransformation.SMA(10) ->
          """{"length":10,"kind":"sma"}""",
        ValueTransformation.EMA(10) ->
          """{"length":10,"kind":"ema"}""",
        ValueTransformation.HMA(10) ->
          """{"length":10,"kind":"hma"}""",
        ValueTransformation.NMA(14, 5, 1.5, MovingAverage.Exponential) ->
          """{"length":14,"signalLength":5,"lambda":1.5,"maCalc":"exponential","kind":"nma"}""",
        ValueTransformation.JMA(14, 50, 2) ->
          """{"length":14,"phase":50,"power":2,"kind":"jma"}""",
        ValueTransformation.STOCH(14) ->
          """{"length":14,"kind":"stoch"}""",
        ValueTransformation.ADX(14) ->
          """{"length":14,"kind":"adx"}""",
        ValueTransformation.WilliamsR(14) ->
          """{"length":14,"kind":"williams-r"}""",
        ValueTransformation.CCI(20) ->
          """{"length":20,"kind":"cci"}""",
        ValueTransformation.IchimokuKijunSen(26) ->
          """{"length":26,"kind":"ichimoku-kijun"}""",
        ValueTransformation.ParabolicSAR(0.02, 0.2, 0.02) ->
          """{"afStart":0.02,"afMax":0.2,"afStep":0.02,"kind":"parabolic-sar"}""",
        ValueTransformation.CMF(20) ->
          """{"length":20,"kind":"cmf"}"""
      )

      transformations.foreach { case (vt, json) =>
        vt.asJson.noSpaces mustBe json
        decode[ValueTransformation](json) mustBe Right(vt)
      }
    }

    "fail to decode unknown value transformation kind" in {
      decode[ValueTransformation]("""{"kind":"unknown"}""").isLeft mustBe true
    }

    "decode legacy rsx inside a sequence and encode it as rsi" in {
      val legacy    = """{"sequence":[{"length":14,"kind":"rsx"},{"length":14,"kind":"jrsx"}],"kind":"sequenced"}"""
      val canonical = """{"sequence":[{"length":14,"kind":"rsi"},{"length":14,"kind":"jrsx"}],"kind":"sequenced"}"""

      decode[ValueTransformation](legacy).map(_.asJson.noSpaces) mustBe Right(canonical)
    }
  }

  "Indicator codecs" should {
    "encode and decode indicator with single transformation from json" in {
      val indicator = Indicator.TrendChangeDetection(
        ValueSource.Close,
        ValueTransformation.NMA(9, 3, 4.2d, MovingAverage.Weighted)
      )

      val json =
        """{
          |"source":"close",
          |"transformation":{"length":9,"signalLength":3,"lambda":4.2,"maCalc":"weighted","kind":"nma"},
          |"kind":"trend-change-detection"
          |}""".stripMargin.replaceAll("\n", "")

      indicator.asJson.noSpaces mustBe json
      decode[Indicator](json) mustBe Right(indicator)
    }

    "encode and decode indicator with sequenced transformation from json" in {
      val indicator = Indicator.TrendChangeDetection(
        source = ValueSource.Close,
        transformation = ValueTransformation.sequenced(
          ValueTransformation.Kalman(0.25, 0.05),
          ValueTransformation.HMA(6)
        )
      )

      val json =
        """{
          |"source":"close",
          |"transformation":{"sequence":[{"gain":0.25,"measurementNoise":0.05,"kind":"kalman"},{"length":6,"kind":"hma"}],"kind":"sequenced"},
          |"kind":"trend-change-detection"
          |}""".stripMargin.replaceAll("\n", "")

      indicator.asJson.noSpaces mustBe json
      decode[Indicator](json) mustBe Right(indicator)
    }

    "encode and decode composite indicator from json" in {
      val inner     = Indicator.TrendChangeDetection(ValueSource.Close, ValueTransformation.SMA(10))
      val indicator = Indicator.Composite(cats.data.NonEmptyList.of(inner), CombinationLogic.All)
      val json      =
        """{"indicators":[{"source":"close","transformation":{"length":10,"kind":"sma"},"kind":"trend-change-detection"}],"combinator":"all","kind":"composite"}"""

      indicator.asJson.noSpaces mustBe json
      decode[Indicator](json) mustBe Right(indicator)
    }

    "encode and decode volatility regime detection from json" in {
      val indicator = Indicator.VolatilityRegimeDetection(14, ValueTransformation.EMA(20))
      val json      = """{"atrLength":14,"smoothingType":{"length":20,"kind":"ema"},"kind":"volatility-regime-detection"}"""

      indicator.asJson.noSpaces mustBe json
      decode[Indicator](json) mustBe Right(indicator)
    }

    "encode and decode threshold crossing from json" in {
      val indicator = Indicator.ThresholdCrossing(ValueSource.Close, ValueTransformation.RSI(14), 70.0, 30.0)
      val json      =
        """{"source":"close","transformation":{"length":14,"kind":"rsi"},"upperBoundary":70.0,"lowerBoundary":30.0,"kind":"threshold-crossing"}"""

      indicator.asJson.noSpaces mustBe json
      decode[Indicator](json) mustBe Right(indicator)
    }

    "encode and decode lines crossing from json" in {
      val indicator = Indicator.LinesCrossing(ValueSource.Close, ValueTransformation.SMA(50), ValueTransformation.SMA(20))
      val json      =
        """{"source":"close","line1Transformation":{"length":50,"kind":"sma"},"line2Transformation":{"length":20,"kind":"sma"},"kind":"lines-crossing"}"""

      indicator.asJson.noSpaces mustBe json
      decode[Indicator](json) mustBe Right(indicator)
    }

    "encode and decode keltner channel from json" in {
      val indicator = Indicator.KeltnerChannel(ValueSource.Close, ValueTransformation.EMA(20), 10, 2.0)
      val json      =
        """{"source":"close","middleBand":{"length":20,"kind":"ema"},"atrLength":10,"atrMultiplier":2.0,"kind":"keltner-channel"}"""

      indicator.asJson.noSpaces mustBe json
      decode[Indicator](json) mustBe Right(indicator)
    }

    "encode and decode bollinger bands from json" in {
      val indicator = Indicator.BollingerBands(ValueSource.Close, ValueTransformation.SMA(20), 20, 2.0)
      val json      =
        """{"source":"close","middleBand":{"length":20,"kind":"sma"},"stdDevLength":20,"stdDevMultiplier":2.0,"kind":"bollinger-bands"}"""

      indicator.asJson.noSpaces mustBe json
      decode[Indicator](json) mustBe Right(indicator)
    }

    "encode and decode value tracking from json" in {
      val indicator = Indicator.ValueTracking(ValueRole.Momentum, ValueSource.Close, ValueTransformation.RSI(14))
      val json      = """{"role":"momentum","source":"close","transformation":{"length":14,"kind":"rsi"},"kind":"value-tracking"}"""

      indicator.asJson.noSpaces mustBe json
      decode[Indicator](json) mustBe Right(indicator)
    }

    "encode and decode price line crossing from json" in {
      val indicator = Indicator.PriceLineCrossing(ValueSource.Close, ValueRole.ChannelMiddleBand, ValueTransformation.EMA(20))
      val json      =
        """{"source":"close","role":"channel-middle-band","transformation":{"length":20,"kind":"ema"},"kind":"price-line-crossing"}"""

      indicator.asJson.noSpaces mustBe json
      decode[Indicator](json) mustBe Right(indicator)
    }

    "fail to decode unknown indicator kind" in {
      decode[Indicator]("""{"kind":"unknown"}""").isLeft mustBe true
    }
  }

  "Indicator.requiredCandles" should {
    "be the ATR length, the values its moving average reads before the newest, and a candle to compare the regime with" in {
      // 21 candles before the first ATR value, 81 values for the newest average and 1 more for the previous candle's
      Indicator.VolatilityRegimeDetection(22, ValueTransformation.SMA(81)).requiredCandles mustBe 103
      Indicator.VolatilityRegimeDetection(22, ValueTransformation.WMA(81)).requiredCandles mustBe 103
      // HMA(81) is a 9-value weighted average over weighted averages of up to 81 values.
      Indicator.VolatilityRegimeDetection(22, ValueTransformation.HMA(81)).requiredCandles mustBe 111
      Indicator.VolatilityRegimeDetection(22, ValueTransformation.NMA(40, 10, 4.2, MovingAverage.Simple)).requiredCandles mustBe 71
      Indicator
        .VolatilityRegimeDetection(22, ValueTransformation.sequenced(ValueTransformation.SMA(10), ValueTransformation.SMA(5)))
        .requiredCandles mustBe 36
    }

    "count only the ATR and the candle to compare with for a recursive smoother" in {
      Indicator.VolatilityRegimeDetection(22, ValueTransformation.EMA(81)).requiredCandles mustBe 23
      Indicator.VolatilityRegimeDetection(22, ValueTransformation.JMA(81, 0, 2)).requiredCandles mustBe 23
      Indicator.VolatilityRegimeDetection(22, ValueTransformation.NMA(40, 10, 4.2, MovingAverage.Exponential)).requiredCandles mustBe 23
    }

    "need a candle before the first ATR value even for a 1-candle ATR" in {
      ValueTransformation.atrWarmUp(1) mustBe 1
      ValueTransformation.atrWarmUp(2) mustBe 1
      ValueTransformation.atrWarmUp(22) mustBe 21
      Indicator.VolatilityRegimeDetection(1, ValueTransformation.SMA(1)).requiredCandles mustBe 3
    }

    "take the largest requirement under a composite, through explicit names, and ignore indicators without one" in {
      val regime = Indicator.VolatilityRegimeDetection(22, ValueTransformation.SMA(81))
      Indicator
        .compositeAnyOf(
          Indicator.TrendChangeDetection(ValueSource.Close, ValueTransformation.SMA(200)),
          Indicator.VolatilityRegimeDetection(10, ValueTransformation.SMA(20)),
          Indicator.Named(IndicatorId("slow-regime"), regime)
        )
        .requiredCandles mustBe 103
      Indicator.TrendChangeDetection(ValueSource.Close, ValueTransformation.SMA(200)).requiredCandles mustBe 0
    }

    "cover IchimokuKijunSen warm-up directly and through downstream smoothers unless reset by an OHLC or volume stage" in {
      val kijun4 = ValueTransformation.IchimokuKijunSen(4)
      val kijun1 = ValueTransformation.IchimokuKijunSen(1)

      // Single-point indicators need length candles (warm-up + 1 complete value)
      Indicator.ValueTracking(ValueRole.Price, ValueSource.Close, kijun4).requiredCandles mustBe 4
      Indicator.ValueTracking(ValueRole.Price, ValueSource.Close, kijun1).requiredCandles mustBe 1
      Indicator.ValueTracking(ValueRole.Price, ValueSource.Close, ValueTransformation.SMA(10)).requiredCandles mustBe 0
      Indicator
        .ValueTracking(ValueRole.Price, ValueSource.Close, ValueTransformation.sequenced(kijun4, ValueTransformation.EMA(3)))
        .requiredCandles mustBe 4
      Indicator
        .ValueTracking(ValueRole.Price, ValueSource.Close, ValueTransformation.sequenced(kijun1, ValueTransformation.EMA(3)))
        .requiredCandles mustBe 1
      Indicator
        .ValueTracking(ValueRole.Price, ValueSource.Close, ValueTransformation.sequenced(kijun4, ValueTransformation.SMA(5)))
        .requiredCandles mustBe 4
      Indicator
        .ValueTracking(ValueRole.Price, ValueSource.Close, ValueTransformation.sequenced(kijun4, ValueTransformation.ADX(14)))
        .requiredCandles mustBe 0
      Indicator
        .ValueTracking(ValueRole.Price, ValueSource.Close, ValueTransformation.sequenced(kijun4, ValueTransformation.CMF(10)))
        .requiredCandles mustBe 0
      Indicator
        .ValueTracking(ValueRole.Price, ValueSource.Close, ValueTransformation.sequenced(ValueTransformation.ADX(14), kijun4))
        .requiredCandles mustBe 4
      Indicator
        .ValueTracking(ValueRole.Price, ValueSource.Close, ValueTransformation.sequenced(ValueTransformation.ADX(14), kijun1))
        .requiredCandles mustBe 1
      Indicator.ThresholdCrossing(ValueSource.Close, kijun4, 2.0, 1.0).requiredCandles mustBe 4
      Indicator.ThresholdCrossing(ValueSource.Close, kijun1, 2.0, 1.0).requiredCandles mustBe 1

      // Two-point indicators need length + 1 candles (warm-up + 2 complete values), including IchimokuKijunSen(1) -> 2
      Indicator.TrendChangeDetection(ValueSource.Close, kijun4).requiredCandles mustBe 5
      Indicator.TrendChangeDetection(ValueSource.Close, kijun1).requiredCandles mustBe 2
      Indicator
        .TrendChangeDetection(ValueSource.Close, ValueTransformation.sequenced(kijun1, ValueTransformation.EMA(3)))
        .requiredCandles mustBe 2
      Indicator
        .TrendChangeDetection(ValueSource.Close, ValueTransformation.sequenced(kijun1, ValueTransformation.ADX(14)))
        .requiredCandles mustBe 0
      Indicator.LinesCrossing(ValueSource.Close, kijun4, ValueTransformation.EMA(3)).requiredCandles mustBe 5
      Indicator.LinesCrossing(ValueSource.Close, kijun1, ValueTransformation.EMA(3)).requiredCandles mustBe 2
      Indicator.PriceLineCrossing(ValueSource.Close, ValueRole.ChannelMiddleBand, kijun4).requiredCandles mustBe 5
      Indicator.KeltnerChannel(ValueSource.Close, kijun4, atrLength = 2, atrMultiplier = 1.0).requiredCandles mustBe 5
      Indicator.BollingerBands(ValueSource.Close, kijun4, stdDevLength = 2, stdDevMultiplier = 1.0).requiredCandles mustBe 5
    }
  }

  "Indicator.requiresVolume" should {
    "identify CMF directly, inside sequences, named wrappers and composites" in {
      val cmf = Indicator.ValueTracking(ValueRole.Momentum, ValueSource.Close, ValueTransformation.CMF(20))
      val seq = Indicator.ValueTracking(
        ValueRole.Momentum,
        ValueSource.Close,
        ValueTransformation.sequenced(ValueTransformation.CMF(20), ValueTransformation.SMA(3))
      )
      val rsi = Indicator.ValueTracking(ValueRole.Momentum, ValueSource.Close, ValueTransformation.RSI(14))

      cmf.requiresVolume mustBe true
      seq.requiresVolume mustBe true
      Indicator.Named(IndicatorId("flow"), cmf).requiresVolume mustBe true
      Indicator.compositeAnyOf(rsi, cmf).requiresVolume mustBe true
      rsi.requiresVolume mustBe false
      Indicator.TrendChangeDetection(ValueSource.Close, ValueTransformation.EMA(20)).requiresVolume mustBe false
    }
  }
}
