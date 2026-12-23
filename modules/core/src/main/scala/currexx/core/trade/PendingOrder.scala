package currexx.core.trade

import cats.data.NonEmptyList
import currexx.clients.broker.BrokerAccount
import currexx.domain.market.{OrderRef, TradeOrder}
import io.circe.Codec
import io.circe.derivation.{Configuration, ConfiguredCodec}

import java.time.Instant
import scala.concurrent.duration.*

final case class ExitGuard(
    tradeIds: NonEmptyList[String],
    referencePrice: Option[BigDecimal] = None
) derives Codec.AsObject:
  def sameTrades(other: ExitGuard): Boolean = tradeIds.toList.toSet == other.tradeIds.toList.toSet

object ExitGuard:
  def from(tradeIds: List[String], referencePrice: Option[BigDecimal]): Option[ExitGuard] =
    NonEmptyList.fromList(tradeIds).filterNot(_.exists(_.isBlank)).map(ExitGuard(_, referencePrice))

final case class EntrySignal(
    side: TradeOrder.Position,
    candleTime: Option[Instant] = None,
    configRevision: Option[Long] = None
) derives Codec.AsObject:
  def isValidFor(candleTime: Option[Instant], configRevision: Option[Long]): Boolean =
    this.candleTime == candleTime && this.configRevision == configRevision

/** A market-closed order or an unconfirmed close.
  *
  * The order is only ever sent again to the same account and for the same trades. Opening a position also requires the candle and
  * configuration that signalled it.
  *
  * A close keeps the trigger of the order it was held for, so the order sent again is recorded as made by the same rule. It has none when
  * no rule made it (a manual or a profit-limit close).
  */
enum PendingOrder derives ConfiguredCodec:
  case Close(requestedAt: Instant, account: BrokerAccount, exit: ExitGuard, trigger: Option[OrderTrigger] = None)
  case Open(requestedAt: Instant, account: BrokerAccount, entry: EntrySignal)
  case Flip(requestedAt: Instant, account: BrokerAccount, exit: ExitGuard, entry: EntrySignal)
  // Keep unknown outcomes through restarts and signal expiry. Native flips may resume only against their original trades
  // and current signal; a retained order reference must be resolved before another trade or expiry close.
  case Reconcile(
      requestedAt: Instant,
      account: BrokerAccount,
      side: TradeOrder.Position,
      exit: Option[ExitGuard] = None,
      trigger: Option[OrderTrigger] = None,
      orderRef: Option[OrderRef] = None
  )

  def requestedAt: Instant
  def account: BrokerAccount

  def action: TradeAction = this match
    case _: PendingOrder.Close          => TradeAction.ClosePosition
    case PendingOrder.Open(_, _, entry) =>
      if entry.side.target == TradeOrder.Position.Buy then TradeAction.OpenLong else TradeAction.OpenShort
    case PendingOrder.Flip(_, _, _, entry) =>
      if entry.side.target == TradeOrder.Position.Buy then TradeAction.FlipToLong else TradeAction.FlipToShort
    case r: PendingOrder.Reconcile =>
      if r.exit.nonEmpty then if r.side.target == TradeOrder.Position.Buy then TradeAction.FlipToLong else TradeAction.FlipToShort
      else if r.side.target == TradeOrder.Position.Buy then TradeAction.OpenLong
      else TradeAction.OpenShort

  // The broker's position is not known to match the state until the exit is confirmed.
  def hasExit: Boolean = this match
    case _: PendingOrder.Close | _: PendingOrder.Flip => true
    case r: PendingOrder.Reconcile                    => r.exit.isDefined
    case _: PendingOrder.Open                         => false

  def needsReconciliation: Boolean = this match
    case _: PendingOrder.Reconcile => true
    case _                         => false

  // Rule evaluation must wait whenever an exit or a possible fill has not yet been confirmed with the broker.
  def blocksRuleEvaluation: Boolean = hasExit || needsReconciliation

  def entrySide: Option[TradeOrder.Position] = this match
    case PendingOrder.Open(_, _, entry)    => Some(entry.side)
    case PendingOrder.Flip(_, _, _, entry) => Some(entry.side)
    case r: PendingOrder.Reconcile         => Some(r.side)
    case _: PendingOrder.Close             => None

  def at(time: Instant): PendingOrder = this match
    case c: PendingOrder.Close     => c.copy(requestedAt = time)
    case o: PendingOrder.Open      => o.copy(requestedAt = time)
    case f: PendingOrder.Flip      => f.copy(requestedAt = time)
    case r: PendingOrder.Reconcile => r.copy(requestedAt = time)

  // Drop submission eligibility while keeping the obligation to check the broker for a possible fill.
  def toReconcile: PendingOrder = this match
    case c: PendingOrder.Close     => c
    case o: PendingOrder.Open      => PendingOrder.Reconcile(o.requestedAt, o.account, o.entry.side, None, OrderTrigger.from(o))
    case f: PendingOrder.Flip      => PendingOrder.Reconcile(f.requestedAt, f.account, f.entry.side, Some(f.exit), OrderTrigger.from(f))
    case r: PendingOrder.Reconcile => r

  // Called when a newer candle or configuration expires submission eligibility. A pending reconciliation survives until resolved.
  def onSignalExpired: Option[PendingOrder] = this match
    case r: PendingOrder.Reconcile => Some(r)
    case other                     => other.withoutEntry

  // An entry belongs to the candle and the configuration that signalled it: a flip is reduced to its close, an entry is discarded.
  // The close is still the flip that the rules asked for, and is recorded as such when it is sent.
  def withoutEntry: Option[PendingOrder.Close] = this match
    case c: PendingOrder.Close     => Some(c)
    case f: PendingOrder.Flip      => Some(PendingOrder.Close(f.requestedAt, f.account, f.exit, OrderTrigger.from(f)))
    case r: PendingOrder.Reconcile => r.exit.map(PendingOrder.Close(r.requestedAt, r.account, _, r.trigger))
    case _: PendingOrder.Open      => None

  // A native reversal can be tried again only against its original trades and still-current signal.
  def resumeAfterReconciliation(candleTime: Option[Instant], configRevision: Option[Long]): Option[PendingOrder.Submittable] = this match
    case PendingOrder.Reconcile(time, account, side, Some(exit), Some(trigger), _)
        if trigger.action == TradeAction.FlipToLong || trigger.action == TradeAction.FlipToShort =>
      val entry = EntrySignal(side, trigger.signalCandle, trigger.configRevision)
      if entry.candleTime.nonEmpty && entry.configRevision.nonEmpty && entry.isValidFor(candleTime, configRevision) then
        Some(PendingOrder.Flip(time, account, exit, entry))
      else withoutEntry
    case _ => withoutEntry

  // The order as it may be sent for a market state that has this latest candle and this configuration revision.
  def validFor(candleTime: Option[Instant], configRevision: Option[Long]): Option[PendingOrder.Submittable] = this match
    case c: PendingOrder.Close                                                  => Some(c)
    case o: PendingOrder.Open if o.entry.isValidFor(candleTime, configRevision) => Some(o)
    case _: PendingOrder.Open                                                   => None
    case f: PendingOrder.Flip if f.entry.isValidFor(candleTime, configRevision) => Some(f)
    case f: PendingOrder.Flip                                                   => f.withoutEntry
    case _: PendingOrder.Reconcile                                              => None

  // Whether sending this order again already does what `other` was requested for.
  def covers(other: PendingOrder): Boolean = (this, other) match
    case (PendingOrder.Close(_, a1, e1, _), PendingOrder.Close(_, a2, e2, _)) =>
      a1 == a2 && e1.sameTrades(e2)
    case (PendingOrder.Open(_, a1, n1), PendingOrder.Open(_, a2, n2)) =>
      a1 == a2 && n1.side == n2.side
    case (PendingOrder.Flip(_, a1, e1, n1), PendingOrder.Flip(_, a2, e2, n2)) =>
      a1 == a2 && e1.sameTrades(e2) && n1.side == n2.side
    case _ => false

object PendingOrder:
  type Submittable = Close | Open | Flip

  given Configuration = Configuration.default.withDiscriminator("kind").withTransformConstructorNames(_.toLowerCase)

  private val InitialRetryDelay = 30.seconds
  val MaxRetryDelay             = 5.minutes
  // With the delay at its maximum this is one warning an hour
  private val AttemptsPerWarning = 12

  // Doubles from 30 seconds up to 5 minutes, so an order held over a closure is sent within 5 minutes of the reopen
  def retryDelay(attempt: Int): FiniteDuration =
    val doublings = math.max(attempt - 1, 0)
    if doublings >= 4 then MaxRetryDelay else InitialRetryDelay * (1L << doublings)

  def isWarningDue(attempt: Int): Boolean = attempt > 0 && attempt % AttemptsPerWarning == 0

/** How an executed placement settles any pending order stored on the pair's market state. */
enum PendingSettlement:
  case Direct
  case Settled(requestedAt: Instant)

  def keepsPendingOrder: Boolean = this match
    case _: Settled => true
    case Direct     => false
