package currexx.core.market

import cats.data.NonEmptyList
import currexx.core.fixtures.{Markets, Trades, Users}
import currexx.core.signal.{Signal, SignalBatch}
import currexx.core.trade.{EntrySignal, ExitGuard, OrderTrigger, PendingOrder, Rule, TradeAction}
import currexx.domain.market.{Interval, TradeOrder}
import currexx.domain.signal.{
  Boundary,
  Condition,
  Direction,
  Indicator,
  IndicatorId,
  ValueRole,
  ValueSource,
  ValueTransformation as VT,
  VolatilityRegime
}
import io.circe.parser.decode
import io.circe.syntax.*
import org.scalatest.OptionValues
import org.scalatest.matchers.must.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.time.Instant
import scala.concurrent.duration.*

class ProfileTransitionSpec extends AnyWordSpec with Matchers with OptionValues:
  private val time                         = Instant.parse("2026-01-01T12:00:00Z")
  private val cmf: Indicator.ValueTracking = Indicator.ValueTracking(ValueRole.Momentum, ValueSource.Close, VT.CMF(20))
  private val trend                        = Indicator.TrendChangeDetection(ValueSource.Close, VT.EMA(20))
  private val zone                         = Indicator.ThresholdCrossing(ValueSource.Close, VT.RSI(14), 70, 30)
  private val sources                      = List(cmf, trend, zone).map(i => i.resolvedId.value -> i).toMap
  private val momentum                     = IndicatorId.forValue(ValueRole.Momentum)
  private val state                        = MarketState
    .initial(Users.uid, Markets.gbpeur, time)
    .copy(
      configRevision = Some(2L),
      sources = sources,
      interval = Some(Interval.H1),
      lastCandleTime = Some(time),
      lastTimeStateCandle = Some(time),
      profile = MarketProfile()
        .updated(IndicatorId.Trend, Reading.Trend(Direction.Upward, time))
        .updated(momentum, Reading.Value(BigDecimal("0.1"))),
      previousProfile = Some(MarketProfile().updated(momentum, Reading.Value(BigDecimal("0.05"))))
    )
  private def signal(indicator: Indicator, condition: Condition, at: Instant = time.plusSeconds(3600)): Signal =
    Signal(Users.uid, Markets.gbpeur, Interval.H1, condition, indicator, at)
  private def batch(signals: List[Signal] = Nil): SignalBatch =
    SignalBatch(
      interval = Interval.H1,
      revision = 2L,
      candleTime = time.plusSeconds(3600),
      closureGap = None,
      sources = sources,
      signals = signals
    )
  private def fires(condition: Rule.Condition, current: MarketState): Boolean =
    Rule
      .findTriggeredAction(List(Rule(TradeAction.ClosePosition, condition)), current, current.previousProfile.getOrElse(MarketProfile()))
      .nonEmpty

  "A source-keyed profile" should {
    "keep RSI zones and CMF numbers independent in every signal order" in {
      val updates = List(
        signal(zone, Condition.ThresholdCrossing(70, 80, Direction.Upward, Boundary.Upper)),
        signal(cmf, Condition.ValueUpdated(ValueRole.Momentum, BigDecimal("0.25")))
      )
      val profiles = updates.permutations.map(_.foldLeft(MarketProfile())(MarketProfileUpdater.update)).toList
      profiles.distinct.size mustBe 1
      profiles.head.number(momentum) mustBe Some(BigDecimal("0.25"))
      profiles.head.momentum().map(_.zone) mustBe Some(MomentumZone.Overbought)
    }

    "keep two explicitly named trackers independent and readable by rules" in {
      val fast = Indicator.Named(IndicatorId("fast"), cmf)
      val slow = Indicator.Named(IndicatorId("slow"), cmf.copy(transformation = VT.CMF(40)))
      val p    = List(
        signal(fast, Condition.ValueUpdated(ValueRole.Momentum, BigDecimal("0.1"))),
        signal(slow, Condition.ValueUpdated(ValueRole.Momentum, BigDecimal("-0.2")))
      ).foldLeft(MarketProfile())(MarketProfileUpdater.update)
      p.readings.size mustBe 2
      fires(Rule.Condition.ValueIs(ValueRole.Momentum, Rule.Operator.GreaterThan, 0, fast.resolvedId), state.copy(profile = p)) mustBe true
      fires(Rule.Condition.ValueIs(ValueRole.Momentum, Rule.Operator.GreaterThan, 0, slow.resolvedId), state.copy(profile = p)) mustBe false
    }

    "omit optional indicator references from unnamed indicator and rule definitions" in {
      (cmf: Indicator).asJson.hcursor.downField("id").succeeded mustBe false
      (Rule.Condition.MomentumIs(Direction.Upward): Rule.Condition).asJson.hcursor.downField("of").succeeded mustBe false
      decode[Indicator]((cmf: Indicator).asJson.noSpaces) mustBe Right(cmf)
      val named = Indicator.Named(IndicatorId("flow"), cmf)
      decode[Indicator](named.asJson.noSpaces) mustBe Right(named)
    }
  }

  "The profile transition" should {
    "reconcile an empty newer batch even for an already applied candle" in {
      val changed = cmf.copy(transformation = VT.CMF(25))
      val result  =
        ProfileTransition(state, batch().copy(revision = 3L, candleTime = time, sources = sources.updated(momentum, changed)))
      result.state.profile.trend() mustBe state.profile.trend()
      result.state.profile.number(momentum) mustBe None
      result.state.previousProfile.value.number(momentum) mustBe None
      result.state.invalidated must contain(momentum)
      result.state.configRevision mustBe Some(3L)
      result.state.lastCandleTime mustBe Some(time)
      result.outcome mustBe ProfileTransition.Outcome.Skipped
    }

    "forget invalidations for removed sources, including stale ids in an unchanged configuration" in {
      val removed = batch().copy(sources = sources - momentum)
      val result  = ProfileTransition(state.copy(invalidated = Set(momentum)), removed)
      result.state.profile.number(momentum) mustBe None
      result.state.previousProfile.value.number(momentum) mustBe None
      result.state.invalidated mustBe empty
      result.outcome mustBe ProfileTransition.Outcome.Unchanged

      val retired   = state.copy(invalidated = Set(IndicatorId("retired")))
      val unchanged = ProfileTransition(retired, batch()).state
      unchanged.invalidated mustBe empty
      (unchanged.profile eq state.profile) mustBe true
    }

    "apply closure shifts without replacing history or evaluating rules on an empty batch" in {
      val result = ProfileTransition(state, batch().copy(closureGap = Some(71.hours)))
      result.state.profile.trend().value.confirmedAt mustBe time.plusSeconds(71 * 3600)
      result.state.previousProfile mustBe state.previousProfile
      result.outcome mustBe ProfileTransition.Outcome.Unchanged
    }

    "apply signals without repeating an already persisted closure adjustment" in {
      val at      = time.plusSeconds(3600)
      val shifted = state.copy(lastTimeStateCandle = Some(at))
      val update  = signal(cmf, Condition.ValueUpdated(ValueRole.Momentum, BigDecimal("0.3")))
      val result  = ProfileTransition(shifted, batch(List(update)).copy(closureGap = Some(71.hours)))
      result.state.profile.trend() mustBe shifted.profile.trend()
      result.state.profile.number(momentum) mustBe Some(BigDecimal("0.3"))
      result.state.lastCandleTime mustBe Some(at)
      result.outcome mustBe ProfileTransition.Outcome.Changed
    }

    "keep position state across an interval reset and invalidate discarded readings" in {
      val position = PositionState(TradeOrder.Position.Buy, time, Some(BigDecimal("1.2")))
      val result   = ProfileTransition(
        state.copy(currentPosition = Some(position)),
        batch().copy(interval = Interval.M5)
      ).state
      result.currentPosition mustBe Some(position)
      result.profile.readings mustBe empty
      result.previousProfile mustBe None
      result.invalidated must contain(momentum)
    }

    "discard readings without a matching source definition" in {
      val result = ProfileTransition(state.copy(configRevision = None, sources = Map.empty), batch()).state
      result.profile.trend() mustBe None
      result.profile.number(momentum) mustBe None
      result.previousProfile.value.number(momentum) mustBe None
      result.invalidated must contain(IndicatorId.Trend)
      result.invalidated must contain(momentum)
    }

    "accept a signal after an empty poll of the same candle without repeating its closure gap" in {
      val empty = ProfileTransition(state, batch().copy(closureGap = Some(71.hours))).state
      empty.lastCandleTime mustBe Some(time)
      val update  = signal(cmf, Condition.ValueUpdated(ValueRole.Momentum, BigDecimal("0.3")))
      val emitted = ProfileTransition(empty, batch(List(update)).copy(closureGap = Some(71.hours)))
      emitted.outcome mustBe ProfileTransition.Outcome.Changed
      emitted.state.profile.trend() mustBe empty.profile.trend()
      emitted.state.profile.number(momentum) mustBe Some(BigDecimal("0.3"))
      val replay = ProfileTransition(emitted.state, batch(List(update)))
      replay.state mustBe emitted.state
      replay.outcome mustBe ProfileTransition.Outcome.Skipped
    }

    "reject emissions older than the latest empty poll" in {
      val empty  = ProfileTransition(state, batch().copy(candleTime = time.plusSeconds(7200))).state
      val update = signal(cmf, Condition.ValueUpdated(ValueRole.Momentum, BigDecimal("0.3")))
      val result = ProfileTransition(empty, batch(List(update)))
      result.state mustBe empty
      result.outcome mustBe ProfileTransition.Outcome.Skipped
    }

    "reuse both profiles when their source definitions have not changed" in {
      val result = ProfileTransition(state, batch()).state
      (result.profile eq state.profile) mustBe true
      (result.previousProfile.value eq state.previousProfile.value) mustBe true
    }

    "retain invalidation when equal samples do not establish a previous profile" in {
      val empty  = state.copy(profile = MarketProfile(), previousProfile = None, invalidated = Set(momentum))
      val update = signal(cmf, Condition.ValueUpdated(ValueRole.Momentum, BigDecimal("0.1")))
      val first  = ProfileTransition(empty, batch(List(update))).state
      val second = ProfileTransition(
        first,
        batch(List(update.copy(time = time.plusSeconds(7200)))).copy(candleTime = time.plusSeconds(7200))
      ).state
      second.previousProfile.flatMap(_.number(momentum)) mustBe None
      second.invalidated must contain(momentum)
    }
  }

  "A volatility regime in the profile transition" should {
    val regime                                              = Indicator.VolatilityRegimeDetection(22, VT.SMA(81))
    val regimeId                                            = IndicatorId.VolatilityRegime
    val regimeSources                                       = sources.updated(regimeId, regime)
    def hours(n: Int): Instant                              = time.plusSeconds(n * 3600L)
    def level(current: VolatilityRegime, hour: Int): Signal = signal(regime, Condition.VolatilityLevel(current), hours(hour))
    def candle(hour: Int, signals: List[Signal] = Nil, unavailable: Set[IndicatorId] = Set.empty): SignalBatch =
      batch(signals).copy(candleTime = hours(hour), sources = regimeSources, unavailable = unavailable)
    val known = state.copy(
      sources = regimeSources,
      profile = state.profile.updated(regimeId, Reading.Regime(VolatilityRegime.High, time)),
      previousProfile = state.previousProfile.map(_.updated(regimeId, Reading.Regime(VolatilityRegime.Low, time.minusSeconds(3600))))
    )

    "leave a regime that a level confirms as it was, including the time it was read at" in {
      val result = ProfileTransition(known, candle(1, List(level(VolatilityRegime.High, 1))))
      result.outcome mustBe ProfileTransition.Outcome.Unchanged
      result.state.profile mustBe known.profile
      result.state.previousProfile mustBe known.previousProfile
      result.state.lastCandleTime mustBe Some(hours(1))
    }

    "correct a regime that a level contradicts and have the rules evaluated" in {
      val result = ProfileTransition(known, candle(1, List(level(VolatilityRegime.Low, 1))))
      result.outcome mustBe ProfileTransition.Outcome.Changed
      result.state.profile.volatility() mustBe Some(Reading.Regime(VolatilityRegime.Low, hours(1)))
      result.state.previousProfile mustBe Some(known.profile)
    }

    "withdraw a regime the candle window cannot produce and restore it from a later level" in {
      val withdrawn = ProfileTransition(known, candle(1, unavailable = Set(regimeId)))
      withdrawn.outcome mustBe ProfileTransition.Outcome.Unchanged
      withdrawn.withdrawn mustBe Set(regimeId)
      withdrawn.state.profile mustBe state.profile
      withdrawn.state.previousProfile mustBe state.previousProfile
      withdrawn.state.invalidated mustBe Set(regimeId)
      withdrawn.state.unreadable mustBe Set(regimeId)
      fires(Rule.Condition.VolatilityIs(VolatilityRegime.High), withdrawn.state) mustBe false
      fires(Rule.Condition.Not(Rule.Condition.VolatilityIs(VolatilityRegime.High)), withdrawn.state) mustBe false

      val stillShort = ProfileTransition(withdrawn.state, candle(2, unavailable = Set(regimeId)))
      stillShort.outcome mustBe ProfileTransition.Outcome.Unchanged
      stillShort.withdrawn mustBe empty
      stillShort.state.profile mustBe state.profile
      stillShort.state.invalidated mustBe Set(regimeId)
      stillShort.state.unreadable mustBe Set(regimeId)

      val restored = ProfileTransition(stillShort.state, candle(3, List(level(VolatilityRegime.Low, 3))))
      restored.outcome mustBe ProfileTransition.Outcome.Changed
      restored.withdrawn mustBe empty
      restored.state.profile.volatility() mustBe Some(Reading.Regime(VolatilityRegime.Low, hours(3)))
      restored.state.previousProfile.value.volatility() mustBe None
      // The regime before the gap is not known, so a rule about the previous regime waits for a second reading.
      restored.state.invalidated mustBe Set(regimeId)
      restored.state.unreadable mustBe empty
      fires(Rule.Condition.VolatilityIs(VolatilityRegime.Low), restored.state) mustBe true
      VolatilityRegime.values.foreach(previous => fires(Rule.Condition.PreviousVolatilityIs(previous), restored.state) mustBe false)

      val update = signal(cmf, Condition.ValueUpdated(ValueRole.Momentum, BigDecimal("0.3")), hours(4))
      val next   = ProfileTransition(restored.state, candle(4, List(level(VolatilityRegime.Low, 4), update)))
      next.state.profile.volatility() mustBe Some(Reading.Regime(VolatilityRegime.Low, hours(3)))
      next.state.invalidated mustBe empty
      fires(Rule.Condition.PreviousVolatilityIs(VolatilityRegime.Low), next.state) mustBe true
    }

    "take the readings a candle does bring while withdrawing the one it cannot" in {
      val update = signal(cmf, Condition.ValueUpdated(ValueRole.Momentum, BigDecimal("0.3")))
      val result = ProfileTransition(known, candle(1, List(update), Set(regimeId)))
      result.outcome mustBe ProfileTransition.Outcome.Changed
      result.state.profile mustBe state.profile.updated(momentum, Reading.Value(BigDecimal("0.3")))
      result.state.previousProfile mustBe Some(state.profile)
      result.state.invalidated mustBe Set(regimeId)
    }

    "keep the regime when the candle was already applied, or when the unavailable id is not one of the sources" in {
      val applied = ProfileTransition(known, candle(0, unavailable = Set(regimeId)))
      applied.outcome mustBe ProfileTransition.Outcome.Skipped
      applied.withdrawn mustBe empty
      applied.state.profile mustBe known.profile

      val unrelated = ProfileTransition(known, candle(1, unavailable = Set(IndicatorId("retired"))))
      unrelated.withdrawn mustBe empty
      unrelated.state.profile mustBe known.profile
      unrelated.state.invalidated mustBe empty
    }

    "report a regime as withdrawn when its definition changes to one the window cannot cover" in {
      val longer = regimeSources.updated(regimeId, Indicator.VolatilityRegimeDetection(22, VT.SMA(120)))
      val result = ProfileTransition(known, candle(1, unavailable = Set(regimeId)).copy(revision = 3L, sources = longer))
      result.withdrawn mustBe Set(regimeId)
      result.state.profile.volatility() mustBe None
      result.state.invalidated must contain(regimeId)
    }

    "report a window found too short for a regime that was already being waited for" in {
      val longer = regimeSources.updated(regimeId, Indicator.VolatilityRegimeDetection(22, VT.SMA(120)))
      def reconfigured(hour: Int, unavailable: IndicatorId*) =
        candle(hour, unavailable = unavailable.toSet).copy(revision = 3L, sources = longer)

      // The new definition arrives with a candle that was already applied: the regime read from the old one is dropped and waited for
      val changed = ProfileTransition(known, reconfigured(0))
      changed.outcome mustBe ProfileTransition.Outcome.Skipped
      changed.withdrawn mustBe empty
      changed.state.profile.volatility() mustBe None
      changed.state.invalidated mustBe Set(regimeId)
      changed.state.unreadable mustBe empty

      // The next candle is the first whose window is found too short, although the regime was missing before it
      val short = ProfileTransition(changed.state, reconfigured(1, regimeId))
      short.withdrawn mustBe Set(regimeId)
      short.state.unreadable mustBe Set(regimeId)
      ProfileTransition(short.state, reconfigured(2, regimeId)).withdrawn mustBe empty
    }

    "report a short window again for another definition, another interval, and after the regime has been read" in {
      val short = ProfileTransition(known, candle(1, unavailable = Set(regimeId))).state
      short.unreadable mustBe Set(regimeId)

      val longer    = regimeSources.updated(regimeId, Indicator.VolatilityRegimeDetection(22, VT.SMA(120)))
      val redefined = ProfileTransition(short, candle(2, unavailable = Set(regimeId)).copy(revision = 3L, sources = longer))
      redefined.withdrawn mustBe Set(regimeId)

      val resampled = ProfileTransition(short, candle(2, unavailable = Set(regimeId)).copy(interval = Interval.M5))
      resampled.withdrawn mustBe Set(regimeId)

      // Another indicator changing leaves the regime the same reading, so the window is not reported for it again
      val other     = regimeSources.updated(momentum, cmf.copy(transformation = VT.CMF(25)))
      val unrelated = ProfileTransition(short, candle(2, unavailable = Set(regimeId)).copy(revision = 3L, sources = other))
      unrelated.withdrawn mustBe empty
      unrelated.state.unreadable mustBe Set(regimeId)

      val read       = ProfileTransition(short, candle(2, List(level(VolatilityRegime.Low, 2)))).state
      val shortAgain = ProfileTransition(read, candle(3, unavailable = Set(regimeId)))
      read.unreadable mustBe empty
      shortAgain.withdrawn mustBe Set(regimeId)
    }

    "forget a short window for a regime that is no longer configured" in {
      val short   = ProfileTransition(known, candle(1, unavailable = Set(regimeId))).state
      val removed = ProfileTransition(short, candle(2).copy(revision = 3L, sources = sources))
      removed.state.unreadable mustBe empty
      removed.state.invalidated mustBe empty
    }

    "clear an unreadable event source on a fresh candle with no emitted signals while preserving it on a stale candle" in {
      val cross        = Indicator.LinesCrossing(ValueSource.Close, VT.EMA(20), VT.EMA(10))
      val crossId      = IndicatorId.Crossover
      val crossSources = sources.updated(crossId, cross)
      val notCrossed   = Rule.Condition.Not(Rule.Condition.CrossoverOccurred(Direction.Upward))

      val zeroVolume = ProfileTransition(
        state.copy(sources = crossSources),
        batch().copy(sources = crossSources, missingVolume = Set(momentum, crossId))
      )
      zeroVolume.state.unreadable mustBe Set(momentum, crossId)
      fires(notCrossed, zeroVolume.state) mustBe false

      // A skipped stale candle carries no signals and must not clear unreadable.
      val stale = ProfileTransition(
        zeroVolume.state,
        batch().copy(candleTime = hours(2), sources = crossSources, detected = false)
      )
      stale.state.unreadable mustBe Set(momentum, crossId)
      fires(notCrossed, stale.state) mustBe false

      // A fresh readable candle with zero emitted signals clears unreadable for event sources.
      val recovered = ProfileTransition(
        stale.state,
        batch().copy(candleTime = hours(3), sources = crossSources, detected = true)
      )
      recovered.state.unreadable mustBe empty
      fires(notCrossed, recovered.state) mustBe true
    }
  }

  "A momentum zone in the profile transition" should {
    def hours(n: Int): Instant                                   = time.plusSeconds(n * 3600L)
    def level(value: Int, boundary: Option[Boundary], hour: Int) = signal(zone, Condition.ThresholdLevel(value, boundary), hours(hour))
    def candle(hour: Int, signals: Signal*): SignalBatch         = batch(signals.toList).copy(candleTime = hours(hour))
    def entered(in: MomentumZone, current: MarketState): Boolean = fires(Rule.Condition.MomentumEntered(in), current)

    "read the zone from the first level without taking it as entered" in {
      val first = ProfileTransition(state, candle(1, level(75, Some(Boundary.Upper), 1)))
      first.outcome mustBe ProfileTransition.Outcome.Changed
      first.state.profile.momentum() mustBe Some(Reading.Zone(MomentumZone.Overbought, hours(1)))
      first.state.previousProfile.value.momentum() mustBe None
      fires(Rule.Condition.MomentumIsIn(MomentumZone.Overbought), first.state) mustBe true
      entered(MomentumZone.Overbought, first.state) mustBe false
    }

    "leave a zone that a level confirms as it was, and move it when a level or a crossing says otherwise" in {
      val known = ProfileTransition(state, candle(1, level(75, Some(Boundary.Upper), 1))).state

      val confirmed = ProfileTransition(known, candle(2, level(78, Some(Boundary.Upper), 2)))
      confirmed.outcome mustBe ProfileTransition.Outcome.Unchanged
      confirmed.state.profile mustBe known.profile
      confirmed.state.lastCandleTime mustBe Some(hours(2))

      // No crossing was reported for the move out of the zone, as when its candle was never polled.
      val corrected = ProfileTransition(confirmed.state, candle(3, level(50, None, 3)))
      corrected.outcome mustBe ProfileTransition.Outcome.Changed
      corrected.state.profile.momentum() mustBe Some(Reading.Zone(MomentumZone.Neutral, hours(3)))
      entered(MomentumZone.Neutral, corrected.state) mustBe true
      entered(MomentumZone.Overbought, corrected.state) mustBe false

      val crossing = signal(zone, Condition.ThresholdCrossing(30, 25, Direction.Downward, Boundary.Lower), hours(4))
      val crossed  = ProfileTransition(corrected.state, candle(4, crossing))
      crossed.state.profile.momentum() mustBe Some(Reading.Zone(MomentumZone.Oversold, hours(4)))
      entered(MomentumZone.Oversold, crossed.state) mustBe true

      val held = ProfileTransition(crossed.state, candle(5, level(20, Some(Boundary.Lower), 5)))
      held.outcome mustBe ProfileTransition.Outcome.Unchanged
      held.state.profile.momentum() mustBe Some(Reading.Zone(MomentumZone.Oversold, hours(4)))
    }

    "not tell whether a zone was entered, either way, until the zone before it is known again" in {
      val zoneId     = zone.resolvedId.value
      val notEntered = Rule.Condition.Not(Rule.Condition.MomentumEntered(MomentumZone.Overbought))
      val neutral    = ProfileTransition(state, candle(1, level(50, None, 1))).state
      val known      = ProfileTransition(neutral, candle(2, level(75, Some(Boundary.Upper), 2))).state
      entered(MomentumZone.Overbought, known) mustBe true
      fires(notEntered, known) mustBe false

      // RSI is redefined: the zone that was read from the old definition says nothing about the new one
      val faster                                    = Indicator.ThresholdCrossing(ValueSource.Close, VT.RSI(9), 70, 30)
      def reconfigured(hour: Int, signals: Signal*) = candle(hour, signals*).copy(revision = 3L, sources = sources.updated(zoneId, faster))
      def overbought(value: Int, hour: Int): Signal = signal(faster, Condition.ThresholdLevel(value, Some(Boundary.Upper)), hours(hour))
      def unknown(current: MarketState): org.scalatest.Assertion =
        current.invalidated must contain(zoneId)
        entered(MomentumZone.Overbought, current) mustBe false
        fires(notEntered, current) mustBe false

      val dropped = ProfileTransition(known, reconfigured(3)).state
      dropped.profile.momentum() mustBe None
      unknown(dropped)

      // The zone is read again, but not the one before it: it may or may not have been entered on this candle
      val first = ProfileTransition(dropped, reconfigured(4, overbought(75, 4))).state
      fires(Rule.Condition.MomentumIsIn(MomentumZone.Overbought), first) mustBe true
      unknown(first)

      val update = signal(cmf, Condition.ValueUpdated(ValueRole.Momentum, BigDecimal("0.3")), hours(5))
      val second = ProfileTransition(first, reconfigured(5, overbought(78, 5), update)).state
      second.invalidated mustBe empty
      entered(MomentumZone.Overbought, second) mustBe false
      fires(notEntered, second) mustBe true
    }
  }

  "A trend in the profile transition" should {
    def hours(n: Int): Instant                                 = time.plusSeconds(n * 3600L)
    def level(dir: Direction, hour: Int): Signal               = signal(trend, Condition.TrendLevel(dir), hours(hour))
    def candle(hour: Int, signals: Signal*): SignalBatch       = batch(signals.toList).copy(candleTime = hours(hour))
    def changed(dir: Direction, current: MarketState): Boolean = fires(Rule.Condition.TrendChangedTo(dir), current)
    val withoutTrend                                           = state.copy(
      profile = MarketProfile(),
      previousProfile = None
    )

    "read the trend from the first level without taking it as changed" in {
      val first = ProfileTransition(withoutTrend, candle(1, level(Direction.Upward, 1)))
      first.outcome mustBe ProfileTransition.Outcome.Changed
      first.state.profile.trend() mustBe Some(Reading.Trend(Direction.Upward, hours(1)))
      first.state.previousProfile.value.trend() mustBe None
      fires(Rule.Condition.TrendIs(Direction.Upward), first.state) mustBe true
      changed(Direction.Upward, first.state) mustBe false
    }

    "preserve confirmedAt when a level confirms the trend and update when it contradicts" in {
      val known = ProfileTransition(withoutTrend, candle(1, level(Direction.Upward, 1))).state

      val confirmed = ProfileTransition(known, candle(2, level(Direction.Upward, 2)))
      confirmed.outcome mustBe ProfileTransition.Outcome.Unchanged
      confirmed.state.profile.trend() mustBe Some(Reading.Trend(Direction.Upward, hours(1)))

      val corrected = ProfileTransition(confirmed.state, candle(3, level(Direction.Downward, 3)))
      corrected.outcome mustBe ProfileTransition.Outcome.Changed
      corrected.state.profile.trend() mustBe Some(Reading.Trend(Direction.Downward, hours(3)))
      changed(Direction.Downward, corrected.state) mustBe true
    }

    "withhold TrendChangedTo and its negation until the trend before it is known again after reconfiguration" in {
      val trendId                                   = IndicatorId.Trend
      val notChanged                                = Rule.Condition.Not(Rule.Condition.TrendChangedTo(Direction.Upward))
      val faster                                    = Indicator.TrendChangeDetection(ValueSource.Close, VT.EMA(10))
      def reconfigured(hour: Int, signals: Signal*) =
        candle(hour, signals*).copy(revision = 3L, sources = sources.updated(trendId, faster))
      def up(hour: Int): Signal = signal(faster, Condition.TrendLevel(Direction.Upward), hours(hour))

      val dropped = ProfileTransition(state, reconfigured(1)).state
      dropped.invalidated must contain(trendId)
      changed(Direction.Upward, dropped) mustBe false
      fires(notChanged, dropped) mustBe false

      val first = ProfileTransition(dropped, reconfigured(2, up(2))).state
      fires(Rule.Condition.TrendIs(Direction.Upward), first) mustBe true
      changed(Direction.Upward, first) mustBe false
      fires(notChanged, first) mustBe false

      val update = signal(cmf, Condition.ValueUpdated(ValueRole.Momentum, BigDecimal("0.3")), hours(3))
      val second = ProfileTransition(first, reconfigured(3, up(3), update)).state
      second.invalidated mustBe empty
      changed(Direction.Upward, second) mustBe false
      fires(notChanged, second) mustBe true
    }
  }

  "A pending order in the profile transition" should {
    val exitGuard                                  = ExitGuard(NonEmptyList.one("43"), Some(BigDecimal("1.23")))
    def pending(action: TradeAction): PendingOrder = action match
      case TradeAction.ClosePosition => PendingOrder.Close(time.plusSeconds(60), Trades.account, exitGuard)
      case TradeAction.OpenLong      => PendingOrder.Open(time.plusSeconds(60), Trades.account, EntrySignal(TradeOrder.Position.Buy))
      case TradeAction.OpenShort     => PendingOrder.Open(time.plusSeconds(60), Trades.account, EntrySignal(TradeOrder.Position.Sell))
      case TradeAction.FlipToLong    =>
        PendingOrder.Flip(time.plusSeconds(60), Trades.account, exitGuard, EntrySignal(TradeOrder.Position.Buy))
      case TradeAction.FlipToShort =>
        PendingOrder.Flip(time.plusSeconds(60), Trades.account, exitGuard, EntrySignal(TradeOrder.Position.Sell))
    val entries = List(TradeAction.OpenLong, TradeAction.OpenShort)
    val flips   = List(TradeAction.FlipToLong, TradeAction.FlipToShort)
    // The close that is left of a flip: it is still recorded as the flip when it is sent
    def closeOf(flip: TradeAction): PendingOrder =
      PendingOrder.Close(time.plusSeconds(60), Trades.account, exitGuard, Some(OrderTrigger(flip, None, None)))
    // The candle the state has already applied, so nothing about the candle itself is new
    val sameCandle = batch().copy(candleTime = time)

    def after(action: TradeAction, next: SignalBatch): Option[PendingOrder] =
      ProfileTransition(state.copy(pendingOrder = Some(pending(action))), next).state.pendingOrder

    "be kept while the candle and the configuration that signalled it are the current ones" in
      TradeAction.values.foreach(action => after(action, sameCandle) mustBe Some(pending(action)))

    "lose its entry once a newer candle is applied, whether or not that candle carries signals" in {
      val update = signal(cmf, Condition.ValueUpdated(ValueRole.Momentum, BigDecimal("0.3")))
      List(batch(), batch(List(update))).foreach { newer =>
        entries.foreach(action => after(action, newer) mustBe None)
        flips.foreach(action => after(action, newer) mustBe Some(closeOf(action)))
      }
    }

    "lose its entry when the configuration changes for a candle that was already applied" in {
      val reconfigured = List(
        sameCandle.copy(revision = 3L),
        sameCandle.copy(sources = sources.updated(momentum, cmf.copy(transformation = VT.CMF(25)))),
        sameCandle.copy(interval = Interval.M5)
      )
      reconfigured.foreach { next =>
        entries.foreach(action => after(action, next) mustBe None)
        flips.foreach(action => after(action, next) mustBe Some(closeOf(action)))
      }
    }

    "keep its exit through newer candles and configuration changes" in
      List(batch(), sameCandle.copy(revision = 3L), sameCandle.copy(interval = Interval.M5), batch().copy(closureGap = Some(71.hours)))
        .foreach(next => after(TradeAction.ClosePosition, next) mustBe Some(pending(TradeAction.ClosePosition)))

    "keep the time it was requested at when it is reduced to its exit, so its retries carry on" in {
      after(TradeAction.FlipToShort, batch()).map(_.requestedAt) mustBe Some(pending(TradeAction.FlipToShort).requestedAt)
    }

    "preserve a reconcile-only order across newer candles, configuration changes and interval resets" in {
      val reconcileOpen = pending(TradeAction.OpenLong).toReconcile
      val reconcileFlip = pending(TradeAction.FlipToShort).toReconcile
      val changes       = List(
        batch(),
        sameCandle.copy(revision = 3L),
        sameCandle.copy(interval = Interval.M5),
        batch().copy(closureGap = Some(71.hours))
      )
      List(reconcileOpen, reconcileFlip).foreach { order =>
        changes.foreach { next =>
          ProfileTransition(state.copy(pendingOrder = Some(order)), next).state.pendingOrder mustBe Some(order)
        }
      }
    }
  }
