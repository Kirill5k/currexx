package currexx.core.trade

import currexx.clients.broker.{Broker, BrokerAccount}
import currexx.domain.market.{OpenedTradeOrder, OrderExecution, TradeOrder}
import currexx.domain.user.UserId
import io.circe.Codec

import java.time.Instant

// Broker identity without credentials, used for both persisted trade orders and HTTP responses.
// Keeps the `accountId` field name expected by legacy MongoDB documents and HTTP callers.
// Legacy MongoDB documents containing `apiKey` still decode.
final case class BrokerView(
    broker: Broker,
    accountId: String,
    demo: Boolean
) derives Codec.AsObject:
  def toDomain: BrokerAccount = BrokerAccount(broker, accountId, demo)

object BrokerView:
  def from(account: BrokerAccount): BrokerView = BrokerView(account.broker, account.id, account.demo)

final case class TradeOrderPlacement(
    userId: UserId,
    // The order as decided: its price is the quote the decision was based on, not the fill
    order: TradeOrder,
    broker: BrokerAccount,
    time: Instant,
    executions: List[OrderExecution] = Nil,
    // The broker's position once the order filled; None while it has not
    brokerPosition: Option[BrokerPosition] = None,
    // What made the order when a trading rule did; None for manual orders, profit-limit closes and positions found at the broker
    trigger: Option[OrderTrigger] = None
)

/** The action the rules chose, with the candle and the configuration revision they were evaluated under. */
final case class OrderTrigger(
    action: TradeAction,
    signalCandle: Option[Instant],
    configRevision: Option[Long]
) derives Codec.AsObject

object OrderTrigger:
  /** What an order that is sent again was made by. Only a rule leaves an entry pending; a pending close says for itself what made it.
    *
    * The entry that is left when only the close of a flip went through is stored as an open, and is recorded as one: the pair is flat by
    * then. It has the candle and the revision of the flip, which is what ties it to the close.
    */
  def from(order: PendingOrder): Option[OrderTrigger] = order match
    case close: PendingOrder.Close         => close.trigger
    case PendingOrder.Open(_, _, entry)    => Some(OrderTrigger(order.action, entry.candleTime, entry.configRevision))
    case PendingOrder.Flip(_, _, _, entry) => Some(OrderTrigger(order.action, entry.candleTime, entry.configRevision))

enum BrokerPosition:
  case Flat
  // openPrice is the broker's volume-weighted average over the position's remaining trades
  case Open(position: TradeOrder.Position, openPrice: BigDecimal)
  // The order filled, but the broker's position could not be read
  case Unknown

object BrokerPosition:
  // A missing average price is reported as zero, which must not become a stop anchor
  def from(opened: OpenedTradeOrder): BrokerPosition =
    if opened.openPrice > 0 then Open(opened.position, opened.openPrice) else Unknown
