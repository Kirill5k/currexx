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

  /** True when this transformation reads OHLC or volume directly from the candle window and discards any upstream input values. */
  def ignoresInput: Boolean = this match
    case _: ADX | _: WilliamsR | _: CCI | _: IchimokuKijunSen | _: ParabolicSAR | _: CMF => true
    case _                                                                               => false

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

  /** The fewest candles from which every volatility regime or Kijun-Sen reading under this indicator can be produced, or zero when it has
    * neither.
    *
    * A volatility regime compares ATR with an average of ATR values, on the newest candle and on the one before it: the second comparison
    * tells whether the regime has changed. ATR has no value for the oldest candles of a window, so a shorter window averages candles that
    * have no ATR yet. A recursive average (see [[ValueTransformation.lookback]]) is counted as reading no earlier values, so for a regime
    * smoothed by one this is only where the two comparisons become possible.
    *
    * An [[ValueTransformation.IchimokuKijunSen]] stage produces `Double.NaN` for its oldest `length - 1` warm-up bars (and downstream
    * smoothers preserve those trailing warm-up slots). Indicators that read a single value (`ValueTracking`, `ThresholdCrossing`) need at
    * least `warmUp + 1` candles; indicators that compare two points (`TrendChangeDetection`, crossings, channels) need `warmUp + 2`.
    */
  private def transformations: List[ValueTransformation] = this match
    case Named(_, indicator)             => indicator.transformations
    case Composite(children, _)          => children.toList.flatMap(_.transformations)
    case TrendChangeDetection(_, t)      => List(t)
    case ThresholdCrossing(_, t, _, _)   => List(t)
    case LinesCrossing(_, t1, t2)        => List(t1, t2)
    case KeltnerChannel(_, mid, _, _)    => List(mid)
    case VolatilityRegimeDetection(_, s) => List(s)
    case ValueTracking(_, _, t)          => List(t)
    case PriceLineCrossing(_, _, t)      => List(t)
    case BollingerBands(_, mid, _, _)    => List(mid)

  def requiredCandles: Int =
    def kijunRequired(vt: ValueTransformation, neededValues: Int): Int =
      def warmUp(t: ValueTransformation, acc: Option[Int]): Option[Int] = t match
        case ValueTransformation.Sequenced(steps)         => steps.foldLeft(acc)((w, s) => warmUp(s, w))
        case ValueTransformation.IchimokuKijunSen(length) => Some(math.max(0, length - 1))
        case other if other.ignoresInput                  => None
        case _                                            => acc
      warmUp(vt, None).fold(0)(_ + neededValues)

    this match
      case Named(_, indicator)                             => indicator.requiredCandles
      case Composite(children, _)                          => children.toList.map(_.requiredCandles).max
      case VolatilityRegimeDetection(atrLength, smoothing) =>
        // The newest candle's average, and one more ATR value for the average of the candle before it
        val averagedAtrValues = ValueTransformation.lookback(smoothing) + 2
        math.max(ValueTransformation.atrWarmUp(atrLength) + averagedAtrValues, kijunRequired(smoothing, 2))
      case ValueTracking(_, _, vt)        => kijunRequired(vt, 1)
      case ThresholdCrossing(_, vt, _, _) => kijunRequired(vt, 1)
      case other                          => other.transformations.map(kijunRequired(_, 2)).maxOption.getOrElse(0)

  def requiresVolume: Boolean = transformations.exists(_.requiresVolume)

object Indicator:
  given Configuration = Configuration.default
    .withDiscriminator("kind")
    .withKebabCaseConstructorNames

  def compositeAllOf(indicator: Indicator, indicators: Indicator*): Indicator =
    Indicator.Composite(NonEmptyList.of(indicator, indicators*), CombinationLogic.All)

  def compositeAnyOf(indicator: Indicator, indicators: Indicator*): Indicator =
    Indicator.Composite(NonEmptyList.of(indicator, indicators*), CombinationLogic.Any)
