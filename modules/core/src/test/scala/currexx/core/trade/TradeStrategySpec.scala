package currexx.core.trade

import currexx.core.fixtures.Markets.*
import currexx.core.market.{MarketProfile, MarketState, MomentumZone, PositionState, Reading, UnconfirmedFill}
import currexx.core.trade.Rule.Condition
import currexx.domain.market.TradeOrder
import currexx.domain.signal.{Boundary, Direction, IndicatorId, ValueRole, VolatilityRegime}
import org.scalatest.matchers.must.Matchers
import org.scalatest.wordspec.AnyWordSpec

import scala.concurrent.duration.*

class TradeStrategySpec extends AnyWordSpec with Matchers {

  val tradeAction: TradeAction         = TradeAction.OpenLong
  val anotherTradeAction: TradeAction  = TradeAction.OpenShort
  val closePositionAction: TradeAction = TradeAction.ClosePosition

  private val momentum               = IndicatorId.forValue(ValueRole.Momentum)
  private val middleBandLine         = IndicatorId.forLine(ValueRole.ChannelMiddleBand)
  val previousProfile: MarketProfile = profile.updated(momentum, Reading.Value(BigDecimal(10)))
  val trendChangedState: MarketState = state.copy(
    profile = profile
      .updated(IndicatorId.Trend, Reading.Trend(Direction.Downward, ts))
      .updated(IndicatorId.Crossover, Reading.Crossing(Direction.Downward, ts))
      .updated(IndicatorId.MomentumZone, Reading.Zone(MomentumZone.Oversold, ts))
      .updated(IndicatorId.VolatilityRegime, Reading.Regime(VolatilityRegime.High, ts))
      .updated(momentum, Reading.Value(BigDecimal(20)))
  )
  val trendActiveForState: MarketState = trendChangedState.copy(
    profile = trendChangedState.profile.updated(IndicatorId.Trend, Reading.Trend(Direction.Downward, ts.minusSeconds(100)))
  )
  val positionOpenForState: MarketState = trendChangedState.copy(
    currentPosition = Some(positionState.copy(openedAt = ts.minusSeconds(70)))
  )
  val noPositionState: MarketState    = trendChangedState.copy(currentPosition = None)
  val momentumStillState: MarketState = trendChangedState.copy(
    profile = trendChangedState.profile.updated(momentum, Reading.Value(BigDecimal(10)))
  )
  val momentumEnteredState: MarketState = trendChangedState.copy(
    profile = trendChangedState.profile.updated(IndicatorId.MomentumZone, Reading.Zone(MomentumZone.Overbought, ts))
  )
  val upperBandCrossedState: MarketState = trendChangedState.copy(
    profile = trendChangedState.profile.updated(IndicatorId.Band, Reading.BandCrossing(Boundary.Upper, Direction.Upward, ts))
  )
  val lowerBandCrossedState: MarketState = trendChangedState.copy(
    profile = trendChangedState.profile.updated(IndicatorId.Band, Reading.BandCrossing(Boundary.Lower, Direction.Downward, ts))
  )
  val priceCrossedLineState: MarketState = trendChangedState.copy(
    profile = trendChangedState.profile.updated(middleBandLine, Reading.Crossing(Direction.Upward, ts))
  )

  "Rule readiness" should {
    def firesReady(condition: Condition, current: MarketState): Boolean =
      Rule
        .findTriggeredAction(List(Rule(TradeAction.ClosePosition, condition)), current, current.previousProfile.getOrElse(MarketProfile()))
        .nonEmpty

    "defer only time conditions that depend on whether the position reopened" in {
      val current = positionOpenForState.copy(
        currentPosition =
          positionOpenForState.currentPosition.map(_.copy(unconfirmedFill = Some(UnconfirmedFill(ts.minusSeconds(5), List("12"))))),
        lastUpdatedAt = ts
      )
      val age = Condition.PositionOpenFor(60.seconds)
      firesReady(age, current) mustBe false
      firesReady(Condition.Not(age), current) mustBe false
      firesReady(Condition.anyOf(age, Condition.positionIsBuy), current) mustBe true
      firesReady(Condition.PositionOpenFor(5.seconds), current) mustBe true
    }

    "keep a negated zone unknown without disabling an independent price stop" in {
      val price   = IndicatorId.forValue(ValueRole.Price)
      val atr     = IndicatorId.forValue(ValueRole.Volatility)
      val current = state.copy(
        invalidated = Set(IndicatorId.MomentumZone),
        currentPosition = Some(PositionState(TradeOrder.Position.Buy, ts, Some(BigDecimal("1.2")))),
        profile = MarketProfile().updated(price, Reading.Value(BigDecimal("1.1"))).updated(atr, Reading.Value(BigDecimal("0.01")))
      )
      val negated = Rule.Condition.Not(Rule.Condition.MomentumIsIn(MomentumZone.Overbought))
      firesReady(negated, current) mustBe false
      firesReady(Rule.Condition.anyOf(negated, Rule.Condition.PriceMovedAgainstEntry(2)), current) mustBe true
      firesReady(
        Rule.Condition.Not(Rule.Condition.PriceMovedAgainstEntry(2)),
        current.copy(profile = MarketProfile(), invalidated = Set(price, atr))
      ) mustBe false
      firesReady(
        Rule.Condition.Not(Rule.Condition.PriceMovedAgainstEntry(2)),
        current.copy(currentPosition = None, profile = MarketProfile(), invalidated = Set(price, atr))
      ) mustBe true
    }

    "keep rules on an unavailable volatility regime from firing while a price stop still does" in {
      val price   = IndicatorId.forValue(ValueRole.Price)
      val atr     = IndicatorId.forValue(ValueRole.Volatility)
      val current = state.copy(
        invalidated = Set(IndicatorId.VolatilityRegime),
        currentPosition = Some(PositionState(TradeOrder.Position.Buy, ts, Some(BigDecimal("1.2")))),
        profile = MarketProfile().updated(price, Reading.Value(BigDecimal("1.1"))).updated(atr, Reading.Value(BigDecimal("0.01"))),
        previousProfile = Some(MarketProfile())
      )
      val stop = Condition.PriceMovedAgainstEntry(2)
      VolatilityRegime.values.foreach { regime =>
        val is = Condition.VolatilityIs(regime)
        firesReady(is, current) mustBe false
        firesReady(Condition.Not(is), current) mustBe false
        firesReady(Condition.PreviousVolatilityIs(regime), current) mustBe false
        firesReady(Condition.allOf(Condition.NoPosition, is), current.copy(currentPosition = None)) mustBe false
        firesReady(Condition.allOf(Condition.Not(is), stop), current) mustBe false
        firesReady(Condition.anyOf(Condition.Not(is), stop), current) mustBe true
      }
      firesReady(stop, current) mustBe true

      // Once the regime is read again its rules answer, while its previous value stays unknown until it has been read twice.
      val restored = current.copy(profile = current.profile.updated(IndicatorId.VolatilityRegime, Reading.Regime(VolatilityRegime.Low, ts)))
      firesReady(Condition.VolatilityIs(VolatilityRegime.Low), restored) mustBe true
      firesReady(Condition.Not(Condition.VolatilityIs(VolatilityRegime.High)), restored) mustBe true
      firesReady(Condition.PreviousVolatilityIs(VolatilityRegime.Low), restored) mustBe false
    }

    "withhold history conditions until comparable history exists" in {
      val current = state.copy(
        profile = MarketProfile().updated(momentum, Reading.Value(BigDecimal("0.1"))),
        previousProfile = Some(MarketProfile()),
        invalidated = Set(momentum)
      )
      firesReady(Condition.MomentumIs(Direction.Still), current) mustBe false
      firesReady(
        Condition.MomentumIs(Direction.Still),
        current.copy(previousProfile = Some(current.profile), invalidated = Set.empty)
      ) mustBe true
    }

    "withhold event conditions and their negation while the event source is unreadable" in {
      val current = state.copy(
        invalidated = Set(IndicatorId.Crossover),
        unreadable = Set(IndicatorId.Crossover)
      )
      val cross = Condition.CrossoverOccurred(Direction.Upward)
      firesReady(cross, current) mustBe false
      firesReady(Condition.Not(cross), current) mustBe false
      firesReady(Condition.allOf(Condition.NoPosition, Condition.Not(cross)), current.copy(currentPosition = None)) mustBe false

      val readableAgain = current.copy(unreadable = Set.empty)
      firesReady(Condition.Not(cross), readableAgain) mustBe true
    }
  }

  "A Rule.findTriggeredAction" should {
    "return None when no rules are provided" in {
      Rule.findTriggeredAction(Nil, trendChangedState, previousProfile) mustBe None
    }

    "return None when no rules are triggered" in {
      val rules = List(Rule(tradeAction, Condition.TrendIs(Direction.Upward)))
      Rule.findTriggeredAction(rules, trendChangedState, previousProfile) mustBe None
    }

    "return the action of the first triggered rule" in {
      val rules = List(
        Rule(anotherTradeAction, Condition.TrendIs(Direction.Upward)),
        Rule(tradeAction, Condition.PositionIs(TradeOrder.Position.Buy))
      )
      Rule.findTriggeredAction(rules, trendChangedState, previousProfile) mustBe Some(tradeAction)
    }

    "evaluate TrendChangedTo condition" in {
      val rule = Rule(tradeAction, Condition.TrendChangedTo(Direction.Downward))
      Rule.findTriggeredAction(List(rule), trendChangedState, previousProfile) mustBe Some(tradeAction)
    }

    "not take a trend read for the first time as changed" in {
      val rule         = Rule(tradeAction, Condition.TrendChangedTo(Direction.Downward))
      val emptyHistory = MarketProfile()
      Rule.findTriggeredAction(List(rule), trendChangedState, emptyHistory) mustBe None
      Rule.findTriggeredAction(List(Rule(tradeAction, Condition.TrendIs(Direction.Downward))), trendChangedState, emptyHistory) mustBe
        Some(tradeAction)
    }

    "evaluate TrendIs condition" in {
      val rule = Rule(tradeAction, Condition.TrendIs(Direction.Downward))
      Rule.findTriggeredAction(List(rule), trendChangedState, previousProfile) mustBe Some(tradeAction)
    }

    "evaluate TrendActiveFor condition" in {
      val rule = Rule(closePositionAction, Condition.TrendActiveFor(90.seconds))
      Rule.findTriggeredAction(List(rule), trendActiveForState, previousProfile) mustBe Some(closePositionAction)
    }

    "measure TrendActiveFor against lastTimeStateCandle instead of wall-clock lastUpdatedAt and reject future confirmedAt" in {
      val rule        = Rule(closePositionAction, Condition.TrendActiveFor(1.hour))
      val candleTime  = ts.minusSeconds(3600)
      val justStarted = trendChangedState.copy(
        profile = trendChangedState.profile.updated(IndicatorId.Trend, Reading.Trend(Direction.Downward, candleTime)),
        lastTimeStateCandle = Some(candleTime),
        lastUpdatedAt = ts.plusSeconds(100)
      )
      Rule.findTriggeredAction(List(rule), justStarted, previousProfile) mustBe None

      val oneBarLater = justStarted.copy(lastTimeStateCandle = Some(ts))
      Rule.findTriggeredAction(List(rule), oneBarLater, previousProfile) mustBe Some(closePositionAction)

      val futureConfirmed = justStarted.copy(
        profile = trendChangedState.profile.updated(IndicatorId.Trend, Reading.Trend(Direction.Downward, ts.plusSeconds(7200))),
        lastTimeStateCandle = Some(ts)
      )
      Rule.findTriggeredAction(List(rule), futureConfirmed, previousProfile) mustBe None
    }

    "evaluate CrossoverOccurred condition" in {
      val rule = Rule(tradeAction, Condition.CrossoverOccurred(Direction.Downward))
      Rule.findTriggeredAction(List(rule), trendChangedState, previousProfile) mustBe Some(tradeAction)
    }

    "evaluate MomentumEntered condition" in {
      val rule                           = Rule(tradeAction, Condition.MomentumEntered(MomentumZone.Overbought))
      def previously(zone: MomentumZone) = previousProfile.updated(IndicatorId.MomentumZone, Reading.Zone(zone, ts.minusSeconds(3600)))

      Rule.findTriggeredAction(List(rule), momentumEnteredState, previously(MomentumZone.Neutral)) mustBe Some(tradeAction)
      Rule.findTriggeredAction(List(rule), momentumEnteredState, previously(MomentumZone.Oversold)) mustBe Some(tradeAction)
      Rule.findTriggeredAction(List(rule), momentumEnteredState, previously(MomentumZone.Overbought)) mustBe None
      Rule.findTriggeredAction(List(rule), trendChangedState, previously(MomentumZone.Neutral)) mustBe None
    }

    "not take a zone read for the first time as entered" in {
      val rule = Rule(tradeAction, Condition.MomentumEntered(MomentumZone.Overbought))
      previousProfile.momentum() mustBe None
      Rule.findTriggeredAction(List(rule), momentumEnteredState, previousProfile) mustBe None
      Rule.findTriggeredAction(
        List(Rule(tradeAction, Condition.MomentumIsIn(MomentumZone.Overbought))),
        momentumEnteredState,
        previousProfile
      ) mustBe
        Some(tradeAction)
    }

    "evaluate MomentumIsIn condition" in {
      val rule = Rule(tradeAction, Condition.MomentumIsIn(MomentumZone.Oversold))
      Rule.findTriggeredAction(List(rule), trendChangedState, previousProfile) mustBe Some(tradeAction)
    }

    "evaluate MomentumIs condition" in {
      val upwardRule = Rule(tradeAction, Condition.MomentumIs(Direction.Upward))
      Rule.findTriggeredAction(List(upwardRule), trendChangedState, previousProfile) mustBe Some(tradeAction)

      val stillRule = Rule(anotherTradeAction, Condition.MomentumIs(Direction.Still))
      Rule.findTriggeredAction(List(stillRule), momentumStillState, previousProfile) mustBe Some(anotherTradeAction)
    }

    "evaluate VolatilityIs condition" in {
      val rule = Rule(tradeAction, Condition.VolatilityIs(VolatilityRegime.High))
      Rule.findTriggeredAction(List(rule), trendChangedState, previousProfile) mustBe Some(tradeAction)
    }

    "evaluate PositionIsOpen condition" in {
      val rule = Rule(tradeAction, Condition.PositionIs(TradeOrder.Position.Buy))
      Rule.findTriggeredAction(List(rule), trendChangedState, previousProfile) mustBe Some(tradeAction)
    }

    "evaluate NoPosition condition" in {
      val rule = Rule(tradeAction, Condition.NoPosition)
      Rule.findTriggeredAction(List(rule), noPositionState, previousProfile) mustBe Some(tradeAction)
    }

    "evaluate PositionOpenFor condition" in {
      val rule = Rule(closePositionAction, Condition.PositionOpenFor(60.seconds))
      Rule.findTriggeredAction(List(rule), positionOpenForState, previousProfile) mustBe Some(closePositionAction)

      val futureOpen = trendChangedState.copy(currentPosition = Some(positionState.copy(openedAt = ts.plusSeconds(120))))
      Rule.findTriggeredAction(List(rule), futureOpen, previousProfile) mustBe None
    }

    "evaluate AllOf condition" in {
      val rule = Rule(
        closePositionAction,
        Condition.AllOf(List(Condition.PositionIs(TradeOrder.Position.Buy), Condition.TrendIs(Direction.Downward)))
      )
      Rule.findTriggeredAction(List(rule), trendChangedState, previousProfile) mustBe Some(closePositionAction)
    }

    "evaluate AnyOf condition" in {
      val rule = Rule(closePositionAction, Condition.AnyOf(List(Condition.NoPosition, Condition.TrendIs(Direction.Downward))))
      Rule.findTriggeredAction(List(rule), trendChangedState, previousProfile) mustBe Some(closePositionAction)
    }

    "evaluate Not condition" in {
      val rule = Rule(tradeAction, Condition.Not(Condition.NoPosition))
      Rule.findTriggeredAction(List(rule), trendChangedState, previousProfile) mustBe Some(tradeAction)
    }

    "evaluate UpperBandCrossed condition" in {
      val rule = Rule(tradeAction, Condition.UpperBandCrossed(Direction.Upward))
      Rule.findTriggeredAction(List(rule), upperBandCrossedState, previousProfile) mustBe Some(tradeAction)
    }

    "not trigger UpperBandCrossed when direction doesn't match" in {
      val rule = Rule(tradeAction, Condition.UpperBandCrossed(Direction.Downward))
      Rule.findTriggeredAction(List(rule), upperBandCrossedState, previousProfile) mustBe None
    }

    "not trigger UpperBandCrossed when it's not a fresh event" in {
      val prevProfile = previousProfile.updated(IndicatorId.Band, Reading.BandCrossing(Boundary.Upper, Direction.Upward, ts))
      val rule        = Rule(tradeAction, Condition.UpperBandCrossed(Direction.Upward))
      Rule.findTriggeredAction(List(rule), upperBandCrossedState, prevProfile) mustBe None
    }

    "evaluate LowerBandCrossed condition" in {
      val rule = Rule(tradeAction, Condition.LowerBandCrossed(Direction.Downward))
      Rule.findTriggeredAction(List(rule), lowerBandCrossedState, previousProfile) mustBe Some(tradeAction)
    }

    "not trigger LowerBandCrossed when direction doesn't match" in {
      val rule = Rule(tradeAction, Condition.LowerBandCrossed(Direction.Upward))
      Rule.findTriggeredAction(List(rule), lowerBandCrossedState, previousProfile) mustBe None
    }

    "not trigger LowerBandCrossed when it's not a fresh event" in {
      val prevProfile = previousProfile.updated(IndicatorId.Band, Reading.BandCrossing(Boundary.Lower, Direction.Downward, ts))
      val rule        = Rule(tradeAction, Condition.LowerBandCrossed(Direction.Downward))
      Rule.findTriggeredAction(List(rule), lowerBandCrossedState, prevProfile) mustBe None
    }

    "evaluate PriceCrossedLine condition" in {
      val rule = Rule(tradeAction, Condition.PriceCrossedLine(ValueRole.ChannelMiddleBand, Direction.Upward))
      Rule.findTriggeredAction(List(rule), priceCrossedLineState, previousProfile) mustBe Some(tradeAction)
    }

    "not trigger PriceCrossedLine when line role doesn't match" in {
      val rule = Rule(tradeAction, Condition.PriceCrossedLine(ValueRole.Momentum, Direction.Upward))
      Rule.findTriggeredAction(List(rule), priceCrossedLineState, previousProfile) mustBe None
    }

    "not trigger PriceCrossedLine when direction doesn't match" in {
      val rule = Rule(tradeAction, Condition.PriceCrossedLine(ValueRole.ChannelMiddleBand, Direction.Downward))
      Rule.findTriggeredAction(List(rule), priceCrossedLineState, previousProfile) mustBe None
    }

    "not trigger PriceCrossedLine when it's not a fresh event" in {
      val prevProfile = previousProfile.updated(middleBandLine, Reading.Crossing(Direction.Upward, ts))
      val rule        = Rule(tradeAction, Condition.PriceCrossedLine(ValueRole.ChannelMiddleBand, Direction.Upward))
      Rule.findTriggeredAction(List(rule), priceCrossedLineState, prevProfile) mustBe None
    }
  }
}
