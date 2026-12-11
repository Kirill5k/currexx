package currexx.core.trade.db

import currexx.clients.broker.Broker
import currexx.core.trade.TradeOrderPlacement
import currexx.domain.market.{CurrencyPair, OrderExecution, OrderPlacementStatus, TradeOrder}
import io.circe.Codec
import io.circe.generic.semiauto.deriveCodec
import mongo4cats.bson.ObjectId
import mongo4cats.circe.MongoJsonCodecs
import mongo4cats.codecs.MongoCodecProvider

import java.time.Instant

final case class OrderStatusEntity(
    userId: ObjectId,
    currencyPair: CurrencyPair,
    orderKind: String,
    position: Option[TradeOrder.Position],
    volume: Option[BigDecimal],
    price: BigDecimal,
    broker: Broker,
    status: OrderPlacementStatus,
    time: Instant,
    // Optional so that statuses stored before executions were recorded still decode
    executions: Option[List[OrderExecution]]
) {
  val isEnter: Boolean = orderKind == "enter"
  val isExit: Boolean  = orderKind == "exit"
  // An order refused at a closed market was not placed either, so the statistics count it with the cancellations
  val isCancelled: Boolean  = status.isInstanceOf[OrderPlacementStatus.Cancelled] || status == OrderPlacementStatus.MarketClosed
  val isSuccess: Boolean    = status == OrderPlacementStatus.Success
  val isPending: Boolean    = status == OrderPlacementStatus.Pending
  val isNoPosition: Boolean = status == OrderPlacementStatus.NoPosition
  val isBuy: Boolean        = position.contains(TradeOrder.Position.Buy)
  val isSell: Boolean       = position.contains(TradeOrder.Position.Sell)
}

object OrderStatusEntity extends MongoJsonCodecs:
  given Codec[OrderStatusEntity]              = deriveCodec[OrderStatusEntity]
  given MongoCodecProvider[OrderStatusEntity] = deriveCirceCodecProvider[OrderStatusEntity]

  def from(top: TradeOrderPlacement, status: OrderPlacementStatus): OrderStatusEntity =
    val (position, volume) = top.order match
      case enter: TradeOrder.Enter => (Some(enter.position), Some(enter.volume))
      case _: TradeOrder.Exit      => (None, None)

    OrderStatusEntity(
      userId = top.userId.toObjectId,
      currencyPair = top.order.currencyPair,
      orderKind = top.order.kind,
      position = position,
      volume = volume,
      price = top.order.price,
      broker = top.broker.broker,
      status = status,
      time = top.time,
      executions = Some(top.executions)
    )
