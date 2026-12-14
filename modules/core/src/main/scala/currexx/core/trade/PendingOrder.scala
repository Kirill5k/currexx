package currexx.core.trade

import cats.data.NonEmptyList
import currexx.clients.broker.BrokerAccount
import currexx.domain.market.TradeOrder
import io.circe.derivation.{Configuration, ConfiguredCodec}

import java.time.Instant
import scala.concurrent.duration.*

/** A market-closed order, an unconfirmed close, or the remaining entry of a partially completed flip.
  *
  * The order is only ever sent again for what it was requested for: to the same account, for the same trades, and with its entry leg only
  * under the candle and the configuration that signalled it.
  *
  * @param requestedAt
  *   Identifies the order: its retries, and the placement or the discard that settles it, name it by this time.
  * @param account
  *   The broker account the order was sent to.
  * @param tradeIds
  *   The trades targeted by the exit leg. An exit without known trades must never be repeated.
  * @param candleTime
  *   The latest candle of the market state whose rules signalled the order. None for an exit requested outside the rules.
  * @param configRevision
  *   The configuration revision of that market state.
  * @param reason
  *   Why the order is pending. Older readers require this field on every stored order.
  * @param referencePrice
  *   The original quote for an exit if a fresh quote is unavailable on retry. Never used to enter a position.
  */
final case class PendingOrder(
    action: TradeAction,
    requestedAt: Instant,
    account: BrokerAccount,
    tradeIds: List[String] = Nil,
    candleTime: Option[Instant] = None,
    configRevision: Option[Long] = None,
    reason: String = "market is closed",
    referencePrice: Option[BigDecimal] = None
) derives ConfiguredCodec:
  // The broker's position is not known to match the state until the exit is confirmed
  def hasExit: Boolean = action match
    case TradeAction.ClosePosition | TradeAction.FlipToLong | TradeAction.FlipToShort => true
    case TradeAction.OpenLong | TradeAction.OpenShort                                 => false

  // Older documents can have no IDs. The same validated list is passed to the guarded close.
  lazy val exitTradeIds: Option[NonEmptyList[String]] = NonEmptyList.fromList(tradeIds).filterNot(_.exists(_.isBlank))
  def hasUnidentifiedExit: Boolean                    = hasExit && exitTradeIds.isEmpty

  def hasEntry: Boolean = entrySide.isDefined

  def entrySide: Option[TradeOrder.Position] = action match
    case TradeAction.OpenLong | TradeAction.FlipToLong   => Some(TradeOrder.Position.Buy)
    case TradeAction.OpenShort | TradeAction.FlipToShort => Some(TradeOrder.Position.Sell)
    case TradeAction.ClosePosition                       => None

  // An entry belongs to the candle and the configuration that signalled it: a flip is reduced to its close, an entry is discarded
  def withoutEntry: Option[PendingOrder] =
    Option.when(hasExit)(copy(action = TradeAction.ClosePosition))

  // The order as it may be sent for a market state that has this latest candle and this configuration revision
  def validFor(candleTime: Option[Instant], configRevision: Option[Long]): Option[PendingOrder] =
    if !hasEntry || (this.candleTime == candleTime && this.configRevision == configRevision) then Some(this) else withoutEntry

  // Whether sending this order again already does what `other` was requested for
  def covers(other: PendingOrder): Boolean =
    action == other.action && account == other.account && tradeIds.toSet == other.tradeIds.toSet

object PendingOrder:
  given Configuration = Configuration.default.withDefaults

  private val InitialRetryDelay = 30.seconds
  val MaxRetryDelay             = 5.minutes
  // With the delay at its maximum this is one warning an hour
  private val AttemptsPerWarning = 12

  // Doubles from 30 seconds up to 5 minutes, so an order held over a closure is sent within 5 minutes of the reopen
  def retryDelay(attempt: Int): FiniteDuration =
    val doublings = math.max(attempt - 1, 0)
    if doublings >= 4 then MaxRetryDelay else InitialRetryDelay * (1L << doublings)

  def isWarningDue(attempt: Int): Boolean = attempt > 0 && attempt % AttemptsPerWarning == 0
