package currexx.core.trade

import cats.data.NonEmptyList
import currexx.clients.broker.BrokerAccount
import currexx.domain.market.TradeOrder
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

/** A market-closed order, an unconfirmed close, or the remaining entry of a partially completed flip.
  *
  * The order is only ever sent again for what it was requested for: to the same account, for the same trades, and with its entry leg only
  * under the candle and the configuration that signalled it.
  *
  * A close keeps the trigger of the order it was held for, so the order sent again is recorded as made by the same rule. It has none when
  * no rule made it (a manual or a profit-limit close), and none when it was stored before triggers were recorded.
  */
enum PendingOrder derives ConfiguredCodec:
  case Close(requestedAt: Instant, account: BrokerAccount, exit: ExitGuard, trigger: Option[OrderTrigger] = None)
  case Open(requestedAt: Instant, account: BrokerAccount, entry: EntrySignal)
  case Flip(requestedAt: Instant, account: BrokerAccount, exit: ExitGuard, entry: EntrySignal)

  def requestedAt: Instant
  def account: BrokerAccount

  def action: TradeAction = this match
    case _: PendingOrder.Close                                                   => TradeAction.ClosePosition
    case PendingOrder.Open(_, _, EntrySignal(TradeOrder.Position.Buy, _, _))     => TradeAction.OpenLong
    case PendingOrder.Open(_, _, EntrySignal(TradeOrder.Position.Sell, _, _))    => TradeAction.OpenShort
    case PendingOrder.Flip(_, _, _, EntrySignal(TradeOrder.Position.Buy, _, _))  => TradeAction.FlipToLong
    case PendingOrder.Flip(_, _, _, EntrySignal(TradeOrder.Position.Sell, _, _)) => TradeAction.FlipToShort

  // The broker's position is not known to match the state until the exit is confirmed.
  def hasExit: Boolean = this match
    case _: PendingOrder.Close | _: PendingOrder.Flip => true
    case _: PendingOrder.Open                         => false

  def entrySide: Option[TradeOrder.Position] = this match
    case PendingOrder.Open(_, _, entry)    => Some(entry.side)
    case PendingOrder.Flip(_, _, _, entry) => Some(entry.side)
    case _: PendingOrder.Close             => None

  def exitGuard: Option[ExitGuard] = this match
    case PendingOrder.Close(_, _, exit, _) => Some(exit)
    case PendingOrder.Flip(_, _, exit, _)  => Some(exit)
    case _: PendingOrder.Open              => None

  def at(time: Instant): PendingOrder = this match
    case c: PendingOrder.Close => c.copy(requestedAt = time)
    case o: PendingOrder.Open  => o.copy(requestedAt = time)
    case f: PendingOrder.Flip  => f.copy(requestedAt = time)

  // An entry belongs to the candle and the configuration that signalled it: a flip is reduced to its close, an entry is discarded.
  // The close is still the flip that the rules asked for, and is recorded as such when it is sent.
  def withoutEntry: Option[PendingOrder.Close] = this match
    case c: PendingOrder.Close => Some(c)
    case f: PendingOrder.Flip  => Some(PendingOrder.Close(f.requestedAt, f.account, f.exit, OrderTrigger.from(f)))
    case _: PendingOrder.Open  => None

  // The order as it may be sent for a market state that has this latest candle and this configuration revision.
  def validFor(candleTime: Option[Instant], configRevision: Option[Long]): Option[PendingOrder] = this match
    case c: PendingOrder.Close                                                  => Some(c)
    case o: PendingOrder.Open if o.entry.isValidFor(candleTime, configRevision) => Some(o)
    case _: PendingOrder.Open                                                   => None
    case f: PendingOrder.Flip if f.entry.isValidFor(candleTime, configRevision) => Some(f)
    case f: PendingOrder.Flip                                                   => f.withoutEntry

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
  case PartialFlip(requestedAt: Option[Instant], remainingEntry: PendingOrder.Open)

  def keepsPendingOrder: Boolean = this != Direct
