package currexx.core.market

import currexx.domain.signal.{Boundary, Direction, IndicatorId, VolatilityRegime}
import io.circe.Codec
import io.circe.derivation.{Configuration, ConfiguredCodec}
import kirill5k.common.syntax.time.*

import java.time.Instant
import scala.concurrent.duration.FiniteDuration

enum Reading derives ConfiguredCodec:
  case Trend(direction: Direction, confirmedAt: Instant)
  case Zone(zone: MomentumZone, confirmedAt: Instant)
  case Regime(regime: VolatilityRegime, confirmedAt: Instant)
  case Crossing(direction: Direction, confirmedAt: Instant)
  case BandCrossing(boundary: Boundary, direction: Direction, confirmedAt: Instant)
  case Value(value: BigDecimal)

  def adjustForMarketClosure(gap: FiniteDuration, reopenedAt: Instant): Option[Reading] =
    def shift(at: Instant): Instant = if at.isBefore(reopenedAt) then at.plus(gap) else at
    this match
      case Trend(d, at)           => Some(Trend(d, shift(at)))
      case Zone(z, at)            => Some(Zone(z, shift(at)))
      case Regime(r, at)          => Some(Regime(r, shift(at)))
      case Crossing(_, at)        => Option.when(!at.isBefore(reopenedAt))(this)
      case BandCrossing(_, _, at) => Option.when(!at.isBefore(reopenedAt))(this)
      case _: Value               => Some(this)

object Reading:
  given Configuration = Configuration.default.withDiscriminator("kind").withKebabCaseConstructorNames

final case class MarketProfile(readings: Map[IndicatorId, Reading] = Map.empty) derives Codec.AsObject {
  def trend(id: IndicatorId = IndicatorId.Trend): Option[Reading.Trend] =
    readings.get(id).collect { case r: Reading.Trend => r }
  def crossover(id: IndicatorId = IndicatorId.Crossover): Option[Reading.Crossing] =
    readings.get(id).collect { case r: Reading.Crossing => r }
  def momentum(id: IndicatorId = IndicatorId.MomentumZone): Option[Reading.Zone] =
    readings.get(id).collect { case r: Reading.Zone => r }
  def volatility(id: IndicatorId = IndicatorId.VolatilityRegime): Option[Reading.Regime] =
    readings.get(id).collect { case r: Reading.Regime => r }
  def band(id: IndicatorId = IndicatorId.Band): Option[Reading.BandCrossing] =
    readings.get(id).collect { case r: Reading.BandCrossing => r }
  def number(id: IndicatorId): Option[BigDecimal] =
    readings.get(id).collect { case Reading.Value(v) => v }

  def updated(id: IndicatorId, reading: Reading): MarketProfile =
    copy(readings = readings.updated(id, reading))
  def adjustForMarketClosure(gap: FiniteDuration, reopenedAt: Instant): MarketProfile =
    copy(readings = readings.flatMap((id, value) => value.adjustForMarketClosure(gap, reopenedAt).map(id -> _)))
}
