package currexx.core.market

import cats.data.NonEmptyList
import currexx.core.fixtures.{Markets, Trades, Users}
import currexx.core.signal.{Signal, SignalBatch}
import currexx.core.trade.{EntrySignal, ExitGuard, PendingOrder, Rule, TradeAction}
import currexx.domain.market.{Interval, TradeOrder}
import currexx.domain.signal.{Boundary, Condition, Direction, Indicator, IndicatorId, ValueRole, ValueSource, ValueTransformation as VT}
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

  "A pending order in the profile transition" should {
    val exitGuard                                  = ExitGuard(NonEmptyList.one("43"), BigDecimal("1.23"))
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
        flips.foreach(action => after(action, newer) mustBe Some(pending(TradeAction.ClosePosition)))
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
        flips.foreach(action => after(action, next) mustBe Some(pending(TradeAction.ClosePosition)))
      }
    }

    "keep its exit through newer candles and configuration changes" in
      List(batch(), sameCandle.copy(revision = 3L), sameCandle.copy(interval = Interval.M5), batch().copy(closureGap = Some(71.hours)))
        .foreach(next => after(TradeAction.ClosePosition, next) mustBe Some(pending(TradeAction.ClosePosition)))

    "keep the time it was requested at when it is reduced to its exit, so its retries carry on" in {
      after(TradeAction.FlipToShort, batch()).map(_.requestedAt) mustBe Some(pending(TradeAction.FlipToShort).requestedAt)
    }
  }
