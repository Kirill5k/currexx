package currexx.clients.broker.oanda

import cats.data.NonEmptyList
import cats.effect.IO
import currexx.clients.broker.BrokerParameters
import currexx.domain.errors.AppError
import currexx.domain.market.{CurrencyPair, OrderPlacementResult, OrderRef, TradeOrder}
import currexx.domain.market.Currency.{GBP, USD}
import io.circe.parser.parse
import kirill5k.common.cats.Clock
import kirill5k.common.sttp.test.Sttp4WordSpec
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger
import sttp.client4.testing.ResponseStub
import sttp.model.StatusCode

import java.time.Instant
import java.util.concurrent.atomic.AtomicReference

class OandaReversalSpec extends Sttp4WordSpec {
  given Logger[IO] = Slf4jLogger.getLogger[IO]
  given Clock[IO] = Clock.mock[IO](Instant.parse("2026-12-22T23:01:00Z"))
  private val config = OandaBrokerConfig("https://api-fxpractice.oanda.com", "https://api-fxtrade.oanda.com")
  private val params: BrokerParameters.Oanda = BrokerParameters.Oanda("key", true, "account")
  private val pair = CurrencyPair(GBP, USD)
  private val original = NonEmptyList.one("495")
  private val fill = """{"orderCreateTransaction":{"id":"500"},"orderFillTransaction":{
    "id":"501","orderID":"500","time":"2026-12-22T23:01:00Z","units":"20000","price":"1.27952",
    "tradeOpened":{"tradeID":"501","units":"10000"},"tradesClosed":[{"tradeID":"495","units":"10000"}]}}"""

  "An OANDA reversal" should {
    List((TradeOrder.Position.Buy, -10000, 20000), (TradeOrder.Position.Sell, 20000, -30000)).foreach { (side, existing, expected) =>
      s"reverse $existing units to $side 10000 with one reduce-first FOK order" in {
        run(side, existing).asserting { (result, requests) =>
          result.toOption.get.status mustBe currexx.domain.market.OrderPlacementStatus.Success
          result.toOption.get.executions.head.volume mustBe BigDecimal("0.1")
          requests must have size 1
          val body = parse(requests.head).toOption.get.hcursor.downField("order")
          body.get[Int]("units") mustBe Right(expected)
          body.get[String]("positionFill") mustBe Right("REDUCE_FIRST")
          body.get[String]("timeInForce") mustBe Right("FOK")
          body.downField("tradeClientExtensions").get[String]("id").toOption.get must not be empty
        }
      }
    }

    "reject an original-trade guard on an ordinary entry instead of ignoring it" in {
      val backend = fs2BackendStub.whenRequestMatchesPartial {
        case _ => throw new RuntimeException("An invalid command must not contact the broker")
      }
      val order = TradeOrder.Enter(TradeOrder.Position.Buy, pair, BigDecimal("1.27"), BigDecimal("0.1"), Some(original))
      OandaBrokerClient.make[IO](config, backend).flatMap(_.submit(params, order)).attempt.asserting { result =>
        result.left.toOption.get mustBe a[AppError.OrderPlacementBlocked]
      }
    }

    "accept a flip command without caller-supplied trade IDs through submit" in {
      run(TradeOrder.Position.Buy, -10000, guarded = false).asserting { (result, requests) =>
        result.isRight mustBe true
        requests must have size 1
        parse(requests.head).toOption.get.hcursor.downField("order").get[Int]("units") mustBe Right(20000)
      }
    }

    "give retries of the same original trades the same broker trade client ID" in {
      (for
        first <- run(TradeOrder.Position.Buy, -10000)
        second <- run(TradeOrder.Position.Buy, -10000)
      yield (first._2, second._2)).asserting { (first, second) =>
        def tradeId(body: String) = parse(body).toOption.get.hcursor.downField("order").downField("tradeClientExtensions").get[String]("id")
        tradeId(first.head) mustBe tradeId(second.head)
      }
    }

    "reject changed original trades before submitting anything" in {
      run(TradeOrder.Position.Buy, -10000, tradeId = "new-trade").asserting { (result, requests) =>
        result.left.toOption.get mustBe a[AppError.OrderPlacementBlocked]
        requests mustBe empty
      }
    }

    "reconcile a position that is already on the target side without another POST" in {
      run(TradeOrder.Position.Buy, 10000).asserting { (result, requests) =>
        result.left.toOption.get mustBe a[AppError.OrderOutcomeUnknown]
        requests mustBe empty
      }
    }

    "leave a 520 unresolved after order lookups without repeating the reversal POST" in {
      run(TradeOrder.Position.Buy, -10000, status = StatusCode(520)).asserting { (result, requests) =>
        result.left.toOption.get mustBe a[AppError.OrderOutcomeUnknown]
        result.left.toOption.collect { case unknown: AppError.OrderOutcomeUnknown => unknown.orderRef }.flatten.nonEmpty mustBe true
        requests must have size 1
      }
    }

    "read a broker-pending reversal by its retained order reference without sending another order" in {
      val ref = OrderRef("native-order", Some("500"))
      val backend = fs2BackendStub.whenRequestMatchesPartial {
        case r if r.isGet && r.uri.path == List("v3", "accounts") => ResponseStub.adjust("""{"accounts":[{"id":"account"}]}""")
        case r if r.isGet && r.uri.path.lastOption.contains("500") =>
          ResponseStub.adjust("""{"order":{"id":"500","state":"PENDING"}}""")
        case _ => throw new RuntimeException("Recovery must only GET the original order")
      }
      OandaBrokerClient.make[IO](config, backend).flatMap(_.findOrder(params, ref)).asserting { result =>
        result mustBe Some(OrderPlacementResult.Pending(ref))
      }
    }

    "retain a reversal cancelled after a lost response for reconciliation instead of discarding it" in {
      run(TradeOrder.Position.Buy, -10000, status = StatusCode(520), cancelled = true).asserting { (result, requests) =>
        result.left.toOption.get mustBe a[AppError.OrderOutcomeUnknown]
        result.left.toOption.collect { case unknown: AppError.OrderOutcomeUnknown => unknown.orderRef }.flatten.nonEmpty mustBe true
        requests must have size 1
      }
    }
  }

  private def run(
      side: TradeOrder.Position,
      existing: Int,
      tradeId: String = "495",
      status: StatusCode = StatusCode.Created,
      cancelled: Boolean = false,
      guarded: Boolean = true
  ): IO[(Either[Throwable, OrderPlacementResult], List[String])] = {
    val submissions = AtomicReference(List.empty[String])
    val long = if existing > 0 then existing else 0
    val short = if existing < 0 then existing else 0
    val position = s"""{"position":{"instrument":"GBP_USD",
      "long":{"units":"$long","tradeIDs":["$tradeId"],"unrealizedPL":"0"},
      "short":{"units":"$short","tradeIDs":["$tradeId"],"unrealizedPL":"0"}}}"""
    val backend = fs2BackendStub.whenRequestMatchesPartial {
      case r if r.isGet && r.uri.path == List("v3", "accounts") => ResponseStub.adjust("""{"accounts":[{"id":"account"}]}""")
      case r if r.isGet && r.uri.path.contains("positions") => ResponseStub.adjust(position)
      case r if r.isGet && r.uri.path.contains("orders") =>
        if cancelled then ResponseStub.adjust("""{"order":{"id":"500","state":"CANCELLED"}}""")
        else ResponseStub.adjust("""{"errorCode":"NO_SUCH_ORDER"}""", StatusCode.NotFound)
      case r if r.isPost =>
        val body = r.body match
          case value: sttp.client4.StringBody => value.s
          case _ => throw new RuntimeException("Expected JSON request body")
        submissions.updateAndGet(_ :+ body)
        ResponseStub.adjust(if status == StatusCode.Created then fill else "upstream error", status)
      case _ => throw new RuntimeException("Unexpected request, a reversal must never PUT a close")
    }
    OandaBrokerClient.make[IO](config, backend)
      .flatMap(_.submit(params, TradeOrder.Enter(side, pair, BigDecimal("1.27952"), BigDecimal("0.1")).copy(position = side.asFlip, expectedTradeIds = if guarded then Some(original) else None)))
      .attempt.map(_ -> submissions.get)
  }
}
