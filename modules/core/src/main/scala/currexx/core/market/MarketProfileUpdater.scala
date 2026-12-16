package currexx.core.market

import currexx.core.signal.Signal
import currexx.domain.signal.{Boundary, Condition, Direction, VolatilityRegime}

object MarketProfileUpdater:
  def update(profile: MarketProfile, signal: Signal): MarketProfile =
    signal.triggeredBy.resolvedId.fold(profile) { id =>
      def put(reading: Reading): MarketProfile = profile.updated(id, reading)
      // A trend, regime or zone restated by a level keeps the time it was first read at.
      def trend(current: Direction): MarketProfile =
        if profile.trend(id).exists(_.direction == current) then profile
        else put(Reading.Trend(current, signal.time))
      def regime(current: VolatilityRegime): MarketProfile =
        if profile.volatility(id).exists(_.regime == current) then profile
        else put(Reading.Regime(current, signal.time))
      def zone(current: MomentumZone): MarketProfile =
        if profile.momentum(id).exists(_.zone == current) then profile
        else put(Reading.Zone(current, signal.time))
      signal.condition match
        case Condition.ValueUpdated(_, value)         => put(Reading.Value(value))
        case Condition.TrendDirectionChange(_, to, _) => trend(to)
        case Condition.TrendLevel(current)            => trend(current)
        case Condition.LinesCrossing(direction)       =>
          if profile.crossover(id).exists(_.direction == direction) then profile
          else put(Reading.Crossing(direction, signal.time))
        case Condition.ThresholdCrossing(_, _, direction, boundary) =>
          zone(zoneAfterCrossing(direction, boundary, profile.momentum(id).map(_.zone)))
        case Condition.ThresholdLevel(_, boundary)   => zone(zoneAt(boundary))
        case Condition.VolatilityRegimeChange(_, to) => regime(to)
        case Condition.VolatilityLevel(current)      => regime(current)
        case Condition.UpperBandCrossing(direction)  =>
          put(Reading.BandCrossing(Boundary.Upper, direction, signal.time))
        case Condition.LowerBandCrossing(direction) =>
          put(Reading.BandCrossing(Boundary.Lower, direction, signal.time))
        case Condition.PriceCrossedLine(_, direction) =>
          put(Reading.Crossing(direction, signal.time))
        // Historical composites remain readable, but processing accepts attributed leaves only.
        case _: Condition.Composite => profile
    }

  // The zone a value is in once it has crossed a boundary. A crossing without a direction leaves it in the zone it was in.
  private def zoneAfterCrossing(direction: Direction, boundary: Boundary, held: Option[MomentumZone]): MomentumZone =
    (direction, boundary) match
      case (Direction.Upward, Boundary.Upper)                                        => MomentumZone.Overbought
      case (Direction.Downward, Boundary.Lower)                                      => MomentumZone.Oversold
      case (Direction.Downward, Boundary.Upper) | (Direction.Upward, Boundary.Lower) => MomentumZone.Neutral
      case _                                                                         => held.getOrElse(MomentumZone.Neutral)

  // The zone of a value that stands at or beyond a boundary, or between the two.
  private def zoneAt(boundary: Option[Boundary]): MomentumZone = boundary match
    case Some(Boundary.Upper) => MomentumZone.Overbought
    case Some(Boundary.Lower) => MomentumZone.Oversold
    case None                 => MomentumZone.Neutral
