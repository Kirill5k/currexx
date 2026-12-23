package currexx.domain.market

import cats.data.NonEmptyList
import currexx.domain.JsonSyntax
import currexx.domain.types.EnumType
import io.circe.{Codec, CursorOp, Decoder, DecodingFailure, Encoder}
import io.circe.derivation.{Configuration, ConfiguredCodec}

import java.time.Instant

sealed trait TradeOrder(val kind: String):
  def isEnter: Boolean
  def isFlip: Boolean
  def currencyPair: CurrencyPair
  def referencePrice: Option[BigDecimal]
  def expectedTradeIds: Option[NonEmptyList[String]]

object TradeOrder extends JsonSyntax {
  object Position extends EnumType[Position](() => Position.values)
  enum Position:
    case Buy, Sell, FlipToBuy, FlipToSell

    def isFlip: Boolean  = this == FlipToBuy || this == FlipToSell
    def target: Position = if this == Buy || this == FlipToBuy then Buy else Sell
    def asFlip: Position = if target == Buy then FlipToBuy else FlipToSell

  final case class Enter(
      position: TradeOrder.Position,
      currencyPair: CurrencyPair,
      price: BigDecimal,
      volume: BigDecimal,
      expectedTradeIds: Option[NonEmptyList[String]] = None
  ) extends TradeOrder("enter") derives Codec.AsObject:
    def isEnter: Boolean                   = true
    def isFlip: Boolean                    = position.isFlip
    def referencePrice: Option[BigDecimal] = Some(price)

  final case class Exit(
      currencyPair: CurrencyPair,
      price: Option[BigDecimal] = None,
      expectedTradeIds: Option[NonEmptyList[String]] = None
  ) extends TradeOrder("exit") derives Codec.AsObject:
    def isEnter: Boolean                   = false
    def isFlip: Boolean                    = false
    def referencePrice: Option[BigDecimal] = price

  inline given Decoder[TradeOrder] = Decoder.instance { c =>
    c.downField("kind").as[String].flatMap {
      case "exit"  => c.as[Exit]
      case "enter" => c.as[Enter]
      case kind    => Left(DecodingFailure(s"Unexpected trade-order kind $kind", List(CursorOp.Field("kind"))))
    }
  }

  inline given Encoder[TradeOrder] = Encoder.instance { order =>
    val json = order match
      case enter: Enter => enter.asJsonWithKind(enter.kind)
      case exit: Exit   => exit.asJsonWithKind(exit.kind)
    if order.expectedTradeIds.isEmpty then json.mapObject(_.remove("expectedTradeIds")) else json
  }

}

final case class OpenedTradeOrder(
    currencyPair: CurrencyPair,
    position: TradeOrder.Position,
    openPrice: BigDecimal,
    volume: BigDecimal,
    profit: BigDecimal,
    // The broker's trades that make up the position, which tell it apart from a later one on the same pair.
    // Empty when the broker does not report them.
    tradeIds: List[String] = Nil
)

final case class OrderExecution(
    price: BigDecimal,
    time: Instant,
    volume: BigDecimal,
    orderId: String,
    transactionId: String,
    tradeIds: List[String]
) derives Codec.AsObject

final case class OrderRef(clientOrderId: String, brokerOrderId: Option[String]) derives Codec.AsObject

enum OrderPlacementResult:
  // An entry has a single execution; closing a hedged position fills each side separately
  case Filled(fills: NonEmptyList[OrderExecution])
  // The broker confirmed the fill, but its execution details could not be retrieved
  case FilledWithoutExecution(brokerOrderId: Option[String])
  case Pending(ref: OrderRef)
  case Cancelled(reason: String)
  // The broker filled nothing. For exits, only a complete set of trade IDs can identify the position on a retry.
  case MarketClosed(tradeIds: List[String] = Nil)
  case NoPosition

  def status: OrderPlacementStatus = this match
    case Filled(_) | FilledWithoutExecution(_) => OrderPlacementStatus.Success
    case Pending(_)                            => OrderPlacementStatus.Pending
    case Cancelled(reason)                     => OrderPlacementStatus.Cancelled(reason)
    case MarketClosed(_)                       => OrderPlacementStatus.MarketClosed
    case NoPosition                            => OrderPlacementStatus.NoPosition

  def executions: List[OrderExecution] = this match
    case Filled(fills) => fills.toList
    case _             => Nil

object OrderPlacementResult:
  def filled(execution: OrderExecution): OrderPlacementResult = Filled(NonEmptyList.one(execution))

enum OrderPlacementStatus derives ConfiguredCodec:
  case Success
  case Pending
  case NoPosition
  case MarketClosed
  case Cancelled(reason: String)

object OrderPlacementStatus:
  given Configuration = Configuration.default
    .withDiscriminator("kind")
    .withTransformConstructorNames {
      case "NoPosition"   => "noPosition"
      case "MarketClosed" => "marketClosed"
      case other          => other.toLowerCase
    }
