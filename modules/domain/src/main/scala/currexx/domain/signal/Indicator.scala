package currexx.domain.signal

import cats.data.NonEmptyList
import currexx.domain.types.EnumType
import io.circe.{Codec, Decoder, Encoder, Json}
import io.circe.derivation.{Configuration, ConfiguredCodec, renaming}

object MovingAverage extends EnumType[MovingAverage](() => MovingAverage.values)
enum MovingAverage:
  case Weighted, Exponential, Simple, Hull

object ValueSource extends EnumType[ValueSource](() => ValueSource.values, EnumType.printLowerCase(_))
enum ValueSource:
  case Close, Open, HL2, HLC3

object ValueRole extends EnumType[ValueRole](() => ValueRole.values)
enum ValueRole:
  case Momentum, Volatility, Velocity, ChannelMiddleBand, TrendStrength, Price

enum ValueTransformation:
  case Sequenced(sequence: List[ValueTransformation])
  case StandardDeviation(length: Int)
  case Kalman(gain: Double, measurementNoise: Double)
  case KalmanVelocity(gain: Double, measurementNoise: Double)
  case ATR(length: Int)
  case RSI(length: Int)
  case JRSX(length: Int)
  case WMA(length: Int)
  case SMA(length: Int)
  case EMA(length: Int)
  case HMA(length: Int)
  case NMA(length: Int, signalLength: Int, lambda: Double, maCalc: MovingAverage)
  case JMA(length: Int, phase: Int, power: Int)
  case STOCH(length: Int)
  case ADX(length: Int)
  case WilliamsR(length: Int)
  case CCI(length: Int)
  case IchimokuKijunSen(length: Int)
  case ParabolicSAR(afStart: Double, afMax: Double, afStep: Double)
  case CMF(length: Int)

  def requiresVolume: Boolean = this match
    case CMF(_)              => true
    case Sequenced(sequence) => sequence.exists(_.requiresVolume)
    case _                   => false

object ValueTransformation {
  def sequenced(vt: ValueTransformation, vtSequence: ValueTransformation*): ValueTransformation =
    ValueTransformation.Sequenced(vt :: vtSequence.toList)

  /** How many values older than the newest a moving average reads before its newest output is a full average.
    *
    * Only the windowed moving averages are counted. A recursive smoother has no fixed window, and the remaining transformations are not
    * moving averages, so both count as zero.
    */
  def lookback(transformation: ValueTransformation): Int = transformation match
    case Sequenced(sequence)                   => sequence.map(lookback).sum
    case SMA(length)                           => windowLookback(length)
    case WMA(length)                           => windowLookback(length)
    case HMA(length)                           => hullLookback(length)
    case NMA(length, signalLength, _, average) => averageLookback(average, length) + averageLookback(average, signalLength)
    case _                                     => 0

  /** How many of the oldest candles of a window ATR has no value for.
    *
    * It averages `length` true ranges, so it starts at the candle that completes the first average. The oldest candle has no previous close
    * to measure a true range against, so even a 1-candle ATR starts at the second.
    */
  def atrWarmUp(length: Int): Int = math.max(length, 2) - 1

  private def windowLookback(length: Int): Int = math.max(0, length - 1)

  // A Hull average is a weighted average of length sqrt(n) over two weighted averages of the values, the longer of length n.
  private def hullLookback(length: Int): Int =
    windowLookback(length) + windowLookback(math.round(math.sqrt(length.toDouble)).toInt)

  private def averageLookback(average: MovingAverage, length: Int): Int = average match
    case MovingAverage.Simple | MovingAverage.Weighted => windowLookback(length)
    case MovingAverage.Hull                            => hullLookback(length)
    case MovingAverage.Exponential                     => 0

  private val customMappings: Map[String, String] = Map(
    "StandardDeviation" -> "stdev",
    "IchimokuKijunSen"  -> "ichimoku-kijun"
  )

  given Configuration = Configuration.default
    .withDiscriminator("kind")
    .withTransformConstructorNames(name => customMappings.getOrElse(name, renaming.kebabCase(name)))

  private lazy val derivedCodec: Codec.AsObject[ValueTransformation] = ConfiguredCodec.derived[ValueTransformation]

  given Codec.AsObject[ValueTransformation] = Codec.AsObject.from(
    Decoder.instance { cursor =>
      // Existing settings used "rsx" for Wilder's RSI.
      if (cursor.get[String]("kind").contains("rsx")) {
        derivedCodec.tryDecode(cursor.withFocus(_.mapObject(_.add("kind", Json.fromString("rsi")))))
      } else derivedCodec(cursor)
    },
    Encoder.AsObject.instance(transformation => derivedCodec.encodeObject(transformation))
  )
}

object CombinationLogic extends EnumType[CombinationLogic](() => CombinationLogic.values)
enum CombinationLogic:
  case All, Any

enum Indicator derives ConfiguredCodec:
  case Named(id: IndicatorId, indicator: Indicator)
  case Composite(
      indicators: NonEmptyList[Indicator],
      combinator: CombinationLogic
  )
  case TrendChangeDetection(
      source: ValueSource,
      transformation: ValueTransformation
  )
  case ThresholdCrossing(
      source: ValueSource,
      transformation: ValueTransformation,
      upperBoundary: Double,
      lowerBoundary: Double
  )
  case LinesCrossing(
      source: ValueSource,
      line1Transformation: ValueTransformation, // SLOW
      line2Transformation: ValueTransformation  // FAST
  )
  case KeltnerChannel(
      source: ValueSource,
      middleBand: ValueTransformation,
      atrLength: Int,
      atrMultiplier: Double
  )
  case VolatilityRegimeDetection(
      atrLength: Int,
      smoothingType: ValueTransformation
  )
  case ValueTracking(
      role: ValueRole,
      source: ValueSource,
      transformation: ValueTransformation
  )
  case PriceLineCrossing(
      source: ValueSource,
      role: ValueRole,
      transformation: ValueTransformation
  )
  case BollingerBands(
      source: ValueSource,
      middleBand: ValueTransformation,
      stdDevLength: Int,
      stdDevMultiplier: Double
  )

  def explicitId: Option[IndicatorId] = this match
    case Named(id, _) => Some(id)
    case _            => None

  def definition: Indicator = this match
    case Named(_, indicator) => indicator
    case other               => other

  def resolvedId: Option[IndicatorId] = explicitId.orElse(IndicatorId.defaultFor(this))
  def leaves: List[Indicator]         = this match
    case Composite(children, _) => children.toList.flatMap(_.leaves)
    case leaf                   => List(leaf)

  /** The fewest candles from which every volatility regime under this indicator can be read, or zero when it has none.
    *
    * A regime compares ATR with an average of ATR values, on the newest candle and on the one before it: the second comparison tells
    * whether the regime has changed. ATR has no value for the oldest candles of a window, so a shorter window averages candles that have no
    * ATR yet.
    *
    * A recursive average (see [[ValueTransformation.lookback]]) is counted as reading no earlier values, so for a regime smoothed by one
    * this is only where the two comparisons become possible. The average starts from the oldest ATR value, and that close to its start it
    * says little: an EMA equals the first value it is compared with.
    *
    * Only volatility regimes are counted. Every other indicator reports from whatever window it is given, so this is not the window a whole
    * strategy needs to be read correctly.
    */
  def requiredCandles: Int = this match
    case Named(_, indicator)                             => indicator.requiredCandles
    case Composite(children, _)                          => children.toList.map(_.requiredCandles).max
    case VolatilityRegimeDetection(atrLength, smoothing) =>
      // The newest candle's average, and one more ATR value for the average of the candle before it
      val averagedAtrValues = ValueTransformation.lookback(smoothing) + 2
      ValueTransformation.atrWarmUp(atrLength) + averagedAtrValues
    case _ => 0

  def requiresVolume: Boolean = this match
    case Named(_, indicator)                  => indicator.requiresVolume
    case Composite(children, _)               => children.toList.exists(_.requiresVolume)
    case TrendChangeDetection(_, t)           => t.requiresVolume
    case ThresholdCrossing(_, t, _, _)        => t.requiresVolume
    case LinesCrossing(_, t1, t2)             => t1.requiresVolume || t2.requiresVolume
    case KeltnerChannel(_, mid, _, _)         => mid.requiresVolume
    case VolatilityRegimeDetection(_, smooth) => smooth.requiresVolume
    case ValueTracking(_, _, t)               => t.requiresVolume
    case PriceLineCrossing(_, _, t)           => t.requiresVolume
    case BollingerBands(_, mid, _, _)         => mid.requiresVolume

object Indicator:
  given Configuration = Configuration.default
    .withDiscriminator("kind")
    .withKebabCaseConstructorNames

  def compositeAllOf(indicator: Indicator, indicators: Indicator*): Indicator =
    Indicator.Composite(NonEmptyList.of(indicator, indicators*), CombinationLogic.All)

  def compositeAnyOf(indicator: Indicator, indicators: Indicator*): Indicator =
    Indicator.Composite(NonEmptyList.of(indicator, indicators*), CombinationLogic.Any)
