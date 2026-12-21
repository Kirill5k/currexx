package currexx.core.trade.db

import currexx.core.trade.{BrokerView, TradeOrderPlacement}
import currexx.domain.market.{OrderExecution, TradeOrder}
import currexx.domain.user.UserId
import io.circe.Codec
import io.circe.syntax.*
import mongo4cats.bson.ObjectId
import mongo4cats.circe.given

import java.nio.charset.StandardCharsets
import java.security.MessageDigest
import java.time.Instant
import java.time.temporal.ChronoUnit

final case class TradeOrderEntity(
    _id: ObjectId,
    userId: ObjectId,
    order: TradeOrder,
    broker: BrokerView,
    time: Instant,
    // Optional so that orders stored before executions were recorded still decode
    executions: Option[List[OrderExecution]]
) derives Codec.AsObject:
  def toDomain: TradeOrderPlacement =
    TradeOrderPlacement(
      UserId(userId),
      order,
      broker.toDomain,
      time,
      executions.getOrElse(Nil)
    )

object TradeOrderEntity:
  def from(top: TradeOrderPlacement): TradeOrderEntity =
    TradeOrderEntity(
      deterministicId(top),
      top.userId.toObjectId,
      top.order,
      BrokerView.from(top.broker),
      top.time,
      Some(top.executions)
    )

  // Deterministic _id makes retried writes idempotent on the collection's unique _id index.
  private def deterministicId(top: TradeOrderPlacement): ObjectId =
    val key =
      if top.executions.nonEmpty then
        s"order|${top.userId.value}|${top.broker.broker}|${top.broker.id}|${top.broker.demo}|" +
          s"${top.order.currencyPair}|${top.order.kind}|${top.executions.map(_.transactionId).sorted.mkString(",")}"
      else
        s"order|${top.userId.value}|${top.broker.broker}|${top.broker.id}|${top.broker.demo}|" +
          s"${top.order.asJson.noSpaces}|${top.time.truncatedTo(ChronoUnit.MILLIS)}"
    objectIdFromKey(key)

  private[db] def objectIdFromKey(key: String): ObjectId =
    val bytes = MessageDigest.getInstance("SHA-256").digest(key.getBytes(StandardCharsets.UTF_8)).take(12)
    ObjectId(bytes.map("%02x".format(_)).mkString)
