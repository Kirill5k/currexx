package currexx.clients.broker.oanda

import cats.data.NonEmptyList
import currexx.clients.broker.oanda.OandaBrokerClient.LotSize
import currexx.domain.market.{CurrencyPair, OpenedTradeOrder, OrderExecution, OrderPlacementResult, OrderRef, TradeOrder}
import io.circe.{Codec, Json}

import java.time.Instant

final private[oanda] case class ClosePositionRequest(
    longUnits: String,
    shortUnits: String
) derives Codec.AsObject

final private[oanda] case class OpenPositionRequest(order: OpenPositionOrder) derives Codec.AsObject

// Check for definitive cancellations before decoding fills, including when only one side was cancelled.
final private[oanda] case class ClosePositionResponse(
    longOrderFillTransaction: Option[Json],
    longOrderCancelTransaction: Option[OrderCancelTransaction],
    shortOrderFillTransaction: Option[Json],
    shortOrderCancelTransaction: Option[OrderCancelTransaction]
) derives Codec.AsObject:
  def toResult(request: ClosePositionRequest, tradeIds: List[String]): Either[String, OrderPlacementResult] =
    val fills         = List(longOrderFillTransaction, shortOrderFillTransaction).flatten
    val cancellations = List(longOrderCancelTransaction, shortOrderCancelTransaction).flatten.map(_.reason)
    val missing       = List(
      Option.when(request.longUnits == "ALL" && longOrderFillTransaction.isEmpty)("long"),
      Option.when(request.shortUnits == "ALL" && shortOrderFillTransaction.isEmpty)("short")
    ).flatten
    if fills.isEmpty && cancellations.nonEmpty && cancellations.forall(_ == "MARKET_HALTED") then
      Right(OrderPlacementResult.MarketClosed(tradeIds))
    else if cancellations.nonEmpty then Right(OrderPlacementResult.Cancelled(cancellations.mkString("; ")))
    else if missing.nonEmpty then Left(s"missing fill confirmation for ${missing.mkString(", ")}")
    else
      NonEmptyList.fromList(fills).toRight("returned no fills").flatMap { transactions =>
        transactions.traverse(_.as[OrderFillTransaction]) match
          case Right(decoded) => Right(OrderPlacementResult.Filled(decoded.map(_.toExecution)))
          case Left(error)    =>
            // Identified fill transactions confirm the close even when execution details are missing.
            transactions
              .traverse(_.hcursor.get[String]("orderID").toOption.filterNot(_.isBlank))
              .map(ids => OrderPlacementResult.FilledWithoutExecution(Some(ids.head)))
              .toRight(s"invalid fill: ${error.getMessage}")
      }

// Only the fields that are read are decoded: a created order whose response does not decode is looked up instead.
final private[oanda] case class OpenPositionResponse(
    orderCreateTransaction: OrderTransaction,
    orderFillTransaction: Option[OrderFillTransaction],
    orderCancelTransaction: Option[OrderCancelTransaction]
) derives Codec.AsObject:
  def isMarketHalted: Boolean =
    orderFillTransaction.isEmpty && orderCancelTransaction.exists(_.reason == "MARKET_HALTED")

  def toResult(clientOrderId: String): OrderPlacementResult =
    (orderCancelTransaction, orderFillTransaction) match
      case _ if isMarketHalted => OrderPlacementResult.MarketClosed()
      case (Some(cancel), _)   => OrderPlacementResult.Cancelled(cancel.reason)
      case (None, Some(fill))  => OrderPlacementResult.filled(fill.toExecution)
      case (None, None)        => OrderPlacementResult.Pending(OrderRef(clientOrderId, Some(orderCreateTransaction.id)))

final private[oanda] case class OrderTransaction(id: String) derives Codec.AsObject

final private[oanda] case class OrderCancelTransaction(reason: String) derives Codec.AsObject

// Only the fields that make up an execution are decoded, so unrelated metadata cannot break fill detection.
final private[oanda] case class OrderFillTransaction(
    id: String,
    orderID: String,
    time: Instant,
    units: BigDecimal,
    price: BigDecimal,
    fullVWAP: Option[BigDecimal],
    tradeOpened: Option[TradeRef],
    tradesClosed: Option[List[TradeRef]],
    tradeReduced: Option[TradeRef]
) derives Codec.AsObject:
  def toExecution: OrderExecution =
    OrderExecution(
      price = fullVWAP.getOrElse(price),
      time = time,
      volume = tradeOpened.flatMap(_.units).getOrElse(units).abs / LotSize,
      orderId = orderID,
      transactionId = id,
      tradeIds = tradeOpened.toList.map(_.tradeID) ++ tradeReduced.map(_.tradeID) ++ tradesClosed.toList.flatten.map(_.tradeID)
    )

final private[oanda] case class TradeRef(tradeID: String, units: Option[BigDecimal] = None) derives Codec.AsObject

final private[oanda] case class FillTransactionResponse(transaction: OrderFillTransaction) derives Codec.AsObject

private[oanda] object OpenPositionRequest:
  def from(
      order: TradeOrder.Enter,
      clientOrderId: String,
      closingUnits: BigDecimal = BigDecimal(0),
      tradeClientId: Option[String] = None
  ): OpenPositionRequest =
    val totalUnits = (order.volume * LotSize + closingUnits).toInt
    val units      = order.position.target match
      case TradeOrder.Position.Buy | TradeOrder.Position.FlipToBuy   => totalUnits
      case TradeOrder.Position.Sell | TradeOrder.Position.FlipToSell => -totalUnits
    OpenPositionRequest(
      OpenPositionOrder(
        instrument = s"${order.currencyPair.base}_${order.currencyPair.quote}",
        units = units,
        `type` = "MARKET",
        positionFill = if closingUnits > 0 then "REDUCE_FIRST" else "DEFAULT",
        clientExtensions = ClientExtensions(clientOrderId),
        tradeClientExtensions = tradeClientId.map(ClientExtensions(_))
      )
    )

final private[oanda] case class OpenPositionOrder(
    instrument: String,
    units: Int,
    `type`: String,
    positionFill: String,
    clientExtensions: ClientExtensions,
    tradeClientExtensions: Option[ClientExtensions] = None,
    timeInForce: String = "FOK"
) derives Codec.AsObject

final private[oanda] case class ClientExtensions(id: String) derives Codec.AsObject

final private[oanda] case class OrderResponse(order: Order) derives Codec.AsObject

final private[oanda] case class Order(id: String, state: String, fillingTransactionID: Option[String]) derives Codec.AsObject

final private[oanda] case class AccountsResponse(accounts: List[Account]) derives Codec.AsObject

final private[oanda] case class Account(id: String) derives Codec.AsObject

final private[oanda] case class PositionsResponse(positions: List[Position]) derives Codec.AsObject

final private[oanda] case class PositionResponse(position: Position) derives Codec.AsObject

final private[oanda] case class Position(
    instrument: String,
    long: PositionSide,
    short: PositionSide
) derives Codec.AsObject {
  def isOpen: Boolean                                   = long.units != 0 || short.units != 0
  def isHedged: Boolean                                 = long.units != 0 && short.units != 0
  def side(position: TradeOrder.Position): PositionSide = position match
    case TradeOrder.Position.Buy | TradeOrder.Position.FlipToBuy   => long
    case TradeOrder.Position.Sell | TradeOrder.Position.FlipToSell => short

  // A guarded ALL close can target only one fully identified side, never a hedged position.
  lazy val retryableTradeIds: Option[NonEmptyList[String]] =
    List(long, short).filter(_.units != 0) match
      case List(open) => open.tradeIDs.flatMap(NonEmptyList.fromList).filterNot(_.exists(_.isBlank))
      case _          => None

  def toClosePositionRequest: ClosePositionRequest =
    ClosePositionRequest(
      longUnits = if (long.units == 0) "NONE" else "ALL",
      shortUnits = if (short.units == 0) "NONE" else "ALL"
    )
  // Caller must ensure `isOpen` (and not hedged) before converting to a single-sided OpenedTradeOrder.
  def toOpenedTradeOrder: OpenedTradeOrder =
    val isBuy     = long.units > 0
    val side      = if isBuy then long else short
    val pair      = CurrencyPair.fromUnsafe(instrument.replace("_", ""))
    val openPrice = side.averagePrice.getOrElse(BigDecimal(0))
    OpenedTradeOrder(
      currencyPair = pair,
      position = if isBuy then TradeOrder.Position.Buy else TradeOrder.Position.Sell,
      openPrice = openPrice,
      volume = side.units.abs / LotSize,
      profit = side.unrealizedPL,
      tradeIds = side.tradeIDs.getOrElse(Nil)
    )
}

final private[oanda] case class PositionSide(
    units: BigDecimal,
    tradeIDs: Option[List[String]],
    averagePrice: Option[BigDecimal],
    unrealizedPL: BigDecimal
) derives Codec.AsObject
