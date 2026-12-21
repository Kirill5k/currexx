package currexx.core.trade.db

import currexx.clients.broker.Broker
import currexx.core.trade.{OrderTrigger, TradeOrderPlacement}
import currexx.domain.market.{CurrencyPair, OrderExecution, OrderPlacementStatus, TradeOrder}
import io.circe.Codec
import io.circe.generic.semiauto.deriveCodec
import io.circe.syntax.*
import mongo4cats.bson.ObjectId
import mongo4cats.circe.MongoJsonCodecs
import mongo4cats.codecs.MongoCodecProvider

import java.time.Instant
import java.time.temporal.ChronoUnit

final case class OrderStatusEntity(
    _id: ObjectId,
    userId: ObjectId,
    currencyPair: CurrencyPair,
    orderKind: String,
    position: Option[TradeOrder.Position],
    volume: Option[BigDecimal],
    price: Option[BigDecimal],
    broker: Broker,
    status: OrderPlacementStatus,
    time: Instant,
    // Optional so that statuses stored before executions were recorded still decode
    executions: Option[List[OrderExecution]],
    // What made an order placed by a trading rule. Absent on other orders and on statuses stored before it was recorded
    trigger: Option[OrderTrigger],
    // The application version that placed the order, when the deployment names one
    build: Option[String]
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

  def from(top: TradeOrderPlacement, status: OrderPlacementStatus, build: Option[String]): OrderStatusEntity =
    val (position, volume) = top.order match
      case enter: TradeOrder.Enter => (Some(enter.position), Some(enter.volume))
      case _: TradeOrder.Exit      => (None, None)

    OrderStatusEntity(
      _id = deterministicId(top, status),
      userId = top.userId.toObjectId,
      currencyPair = top.order.currencyPair,
      orderKind = top.order.kind,
      position = position,
      volume = volume,
      price = top.order.referencePrice,
      broker = top.broker.broker,
      status = status,
      time = top.time,
      executions = Some(top.executions),
      trigger = top.trigger,
      build = build
    )

  private def deterministicId(top: TradeOrderPlacement, status: OrderPlacementStatus): ObjectId =
    val key =
      if top.executions.nonEmpty then
        s"status|${top.userId.value}|${top.broker.broker}|${top.broker.id}|${top.broker.demo}|" +
          s"${top.order.currencyPair}|${top.order.kind}|${status.asJson.noSpaces}|${top.executions.map(_.transactionId).sorted.mkString(",")}"
      else
        s"status|${top.userId.value}|${top.broker.broker}|${top.broker.id}|${top.broker.demo}|" +
          s"${top.order.asJson.noSpaces}|${status.asJson.noSpaces}|${top.time.truncatedTo(ChronoUnit.MILLIS)}"
    TradeOrderEntity.objectIdFromKey(key)
