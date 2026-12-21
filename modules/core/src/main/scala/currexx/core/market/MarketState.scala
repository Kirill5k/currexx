package currexx.core.market

import currexx.core.trade.{PendingOrder, TradeOrderPlacement}
import currexx.domain.market.{CurrencyPair, Interval, TradeOrder}
import currexx.domain.signal.{Indicator, IndicatorId}
import currexx.domain.user.UserId
import currexx.domain.types.EnumType
import io.circe.Codec
import kirill5k.common.syntax.time.*

import java.time.Instant
import java.time.temporal.ChronoUnit
import scala.concurrent.duration.FiniteDuration

object MomentumZone extends EnumType[MomentumZone](() => MomentumZone.values)
enum MomentumZone:
  case Overbought, Oversold, Neutral

final case class PositionState(
    position: TradeOrder.Position,
    openedAt: Instant,
    // Entry price of the open position as reported by the broker; used by price-distance stops. Optional for codec
    // backward-compatibility with states persisted before this field existed.
    openPrice: Option[BigDecimal] = None,
    // Broker trade IDs currently belonging to this position; distinguishes a genuine position increase from a reopening
    // on the same side after a delayed exit. Optional for backward-compatibility with older documents.
    tradeIds: Option[List[String]] = None,
    // A same-side fill without a broker snapshot can be an increase or a reopening.
    unconfirmedFill: Option[UnconfirmedFill] = None
) derives Codec.AsObject:
  def needsConfirmation: Boolean = openPrice.isEmpty || unconfirmedFill.nonEmpty

final case class UnconfirmedFill(time: Instant, tradeIds: List[String]) derives Codec.AsObject

/** Ordering mark of the latest applied trade placement. Prefers numeric broker transaction IDs when available, falling back to time. */
final case class PlacementMark(
    time: Instant,
    transactionId: Option[Long] = None
) derives Codec.AsObject:
  def isBefore(other: PlacementMark): Boolean = (transactionId, other.transactionId) match
    case (Some(a), Some(b)) => a < b
    case _                  => time.isBefore(other.time)

object PlacementMark:
  def from(top: TradeOrderPlacement): PlacementMark =
    val time = top.executions.map(_.time).maxOption.getOrElse(top.time).truncatedTo(ChronoUnit.MILLIS)
    val txId = top.executions.flatMap(_.transactionId.toLongOption).maxOption
    PlacementMark(time, txId)

final case class MarketState(
    userId: UserId,
    currencyPair: CurrencyPair,
    currentPosition: Option[PositionState],
    profile: MarketProfile,
    lastUpdatedAt: Instant,
    createdAt: Instant,
    previousProfile: Option[MarketProfile] = None,
    // Processing cursors are independent of the state timestamps adjusted for market closures.
    lastCandleTime: Option[Instant] = None,
    lastTimeStateCandle: Option[Instant] = None,
    // Optimistic-locking version, None until the state is first stored: every write must match it and increments it.
    version: Option[Long] = None,
    configRevision: Option[Long] = None,
    interval: Option[Interval] = None,
    invalidated: Set[IndicatorId] = Set.empty,
    // Readings that the candle window was too short for when it was last read. A short window is reported when a reading joins them,
    // not on every candle that it stays short for.
    unreadable: Set[IndicatorId] = Set.empty,
    sources: Map[IndicatorId, Indicator] = Map.empty,
    // An order the broker has not confirmed yet. It is sent again until it is, and it is cleared by the write that applies
    // the placement made for it, or discarded when it can no longer be sent.
    pendingOrder: Option[PendingOrder] = None,
    // Ordering mark of the latest applied placement (entry or exit) so delayed earlier placements cannot overwrite newer state.
    lastPlacement: Option[PlacementMark] = None
) derives Codec.AsObject:
  def adjustForMarketClosure(gap: FiniteDuration, reopenedAt: Instant): MarketState =
    copy(
      profile = profile.adjustForMarketClosure(gap, reopenedAt),
      currentPosition = currentPosition.map { p =>
        def shift(time: Instant): Instant = if time.isBefore(reopenedAt) then time.plus(gap) else time
        p.copy(openedAt = shift(p.openedAt), unconfirmedFill = p.unconfirmedFill.map(f => f.copy(time = shift(f.time))))
      }
    )

object MarketState:
  def initial(uid: UserId, cp: CurrencyPair, now: Instant): MarketState =
    MarketState(uid, cp, None, MarketProfile(), now, now)
