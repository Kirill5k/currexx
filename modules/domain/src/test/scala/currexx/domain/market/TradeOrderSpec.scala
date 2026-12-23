package currexx.domain.market

import cats.data.NonEmptyList
import io.circe.parser.*
import io.circe.syntax.*
import org.scalatest.matchers.must.Matchers
import org.scalatest.wordspec.AnyWordSpec

class TradeOrderSpec extends AnyWordSpec with Matchers {

  val cp = CurrencyPair(Currency.GBP, Currency.EUR)

  "TradeOrder codecs" should {
    "encode and decode exit orders with and without a reference price" in {
      val withPrice: TradeOrder = TradeOrder.Exit(cp, Some(BigDecimal(1.341)))
      val withPriceJson         = """{"currencyPair":"GBPEUR","price":1.341,"kind":"exit"}"""

      withPrice.asJson.noSpaces mustBe withPriceJson
      decode[TradeOrder](withPriceJson) mustBe Right(withPrice)

      val withoutPrice: TradeOrder = TradeOrder.Exit(cp, None)
      withoutPrice.asJson.noSpaces mustBe """{"currencyPair":"GBPEUR","price":null,"kind":"exit"}"""
      decode[TradeOrder]("""{"currencyPair":"GBPEUR","kind":"exit"}""") mustBe Right(withoutPrice)
      decode[TradeOrder]("""{"currencyPair":"GBPEUR","price":null,"kind":"exit"}""") mustBe Right(withoutPrice)
    }

    List("flip-to-buy" -> TradeOrder.Position.FlipToBuy, "flip-to-sell" -> TradeOrder.Position.FlipToSell).foreach { (name, position) =>
      s"decode and encode $name through the same enter-order model" in {
        val json              = s"""{"kind":"enter","position":"$name","volume":0.1,"currencyPair":"GBPEUR","price":1.341}"""
        val order: TradeOrder = TradeOrder.Enter(position, cp, BigDecimal("1.341"), BigDecimal("0.1"))
        decode[TradeOrder](json) mustBe Right(order)
        decode[TradeOrder](order.asJson.noSpaces) mustBe Right(order)
        order.asJson.hcursor.get[String]("position") mustBe Right(name)
      }
    }

    "round-trip original-trade guards on both flip and close commands" in {
      val ids                        = NonEmptyList.of("7", "9")
      val commands: List[TradeOrder] = List(
        TradeOrder.Enter(TradeOrder.Position.FlipToBuy, cp, BigDecimal("1.341"), BigDecimal("0.1"), Some(ids)),
        TradeOrder.Exit(cp, expectedTradeIds = Some(ids))
      )
      commands.foreach(order => decode[TradeOrder](order.asJson.noSpaces) mustBe Right(order))
      succeed
    }

    "decode enter order from json" in {
      val json = """{"kind":"enter","position":"buy","volume":0.1,"currencyPair":"GBPEUR","price":"1.341"}"""

      decode[TradeOrder](json) mustBe Right(TradeOrder.Enter(TradeOrder.Position.Buy, cp, BigDecimal(1.341), BigDecimal(0.1)))
    }
  }
}
