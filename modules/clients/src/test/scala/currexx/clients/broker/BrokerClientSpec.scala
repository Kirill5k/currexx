package currexx.clients.broker

import cats.data.NonEmptyList
import cats.effect.IO
import currexx.clients.broker.oanda.{OandaBrokerClient, OandaBrokerConfig}
import currexx.domain.errors.AppError
import currexx.domain.market.{CurrencyPair, EntryResult, OrderExecution, OrderPlacementResult, TradeOrder}
import currexx.domain.market.Currency.{GBP, USD}
import io.circe.parser.parse
import kirill5k.common.cats.Clock
import kirill5k.common.sttp.test.Sttp4WordSpec
import org.scalatest.EitherValues
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger
import sttp.client4.StringBody
import sttp.client4.testing.ResponseStub
import sttp.model.StatusCode

import java.time.Instant
import java.util.concurrent.atomic.AtomicReference

class BrokerClientSpec extends Sttp4WordSpec with EitherValues {
  import TradeOrder.Position.{Buy, Sell}

  given Logger[IO]                     = Slf4jLogger.getLogger[IO]
  given Clock[IO]                      = Clock.mock[IO](Instant.parse("2026-12-22T23:01:00Z"))
  private val config                   = OandaBrokerConfig("https://api-fxpractice.oanda.com", "https://api-fxtrade.oanda.com")
  private val params: BrokerParameters = BrokerParameters.Oanda("key", true, "account")
  private val pair                     = CurrencyPair(GBP, USD)
  private val fillTime                 = Instant.parse("2026-12-22T23:01:00Z")
  private val original                 = NonEmptyList.one("495")
  private val upstreamError            = "upstream error" -> StatusCode(520)

  private val closeFill = OrderPlacementResult.filled(OrderExecution(BigDecimal("1.2795"), fillTime, BigDecimal("0.1"), "500", "501", List("495")))
  private val entryFill = OrderPlacementResult.filled(OrderExecution(BigDecimal("1.2796"), fillTime, BigDecimal("0.1"), "502", "503", List("503")))

  "A BrokerClient" should {
    List(Buy -> 10000, Sell -> -10000).foreach { (side, units) =>
      s"open $side with a single order when the pair is flat" in
        enter(side, held = 0).asserting { trace =>
          trace.result.value mustBe EntryResult.Opened(entryFill)
          trace.requests mustBe List(s"open $units")
        }

      s"close the opposite position before opening $side with the requested size" in
        enter(side, held = -units * 2).asserting { trace =>
          trace.result.value mustBe EntryResult.Reversed(closeFill, Right(entryFill))
          trace.requests mustBe List("close", s"open $units")
        }

      s"send nothing when $side is already open" in
        enter(side, held = units).asserting { trace =>
          trace.result.value mustBe a[EntryResult.AlreadyOpen]
          trace.requests mustBe empty
        }
    }

    "open when the opposite position is gone by the time it would be closed" in
      enter(Buy, held = -10000, goneBeforeClose = true).asserting { trace =>
        trace.result.value mustBe EntryResult.Opened(entryFill)
        trace.requests mustBe List("open 10000")
      }

    List(
      "MARKET_HALTED"     -> OrderPlacementResult.MarketClosed(original.toList),
      "CLIENT_CONFIGURED" -> OrderPlacementResult.Cancelled("CLIENT_CONFIGURED")
    ).foreach { (reason, refusal) =>
      s"not send the entry when the close is cancelled with $reason" in
        enter(Buy, held = -10000, closing = s"""{"shortOrderCancelTransaction":{"reason":"$reason"}}""" -> StatusCode.Ok).asserting {
          trace =>
            trace.result.value mustBe EntryResult.NotClosed(refusal)
            trace.requests mustBe List("close")
        }
    }

    "raise an unconfirmed close with the trades to check, without sending the entry" in
      enter(Buy, held = -10000, closing = upstreamError).asserting { trace =>
        trace.result.left.value must matchPattern { case AppError.CloseOutcomeUnknown(`original`, _) => }
        trace.requests mustBe List("close")
      }

    "return the confirmed close together with an entry that the broker cancels" in {
      val cancelled = """{"orderCreateTransaction":{"id":"502"},"orderCancelTransaction":{"reason":"INSUFFICIENT_MARGIN"}}"""
      enter(Buy, held = -10000, opening = cancelled -> StatusCode.Created).asserting { trace =>
        trace.result.value mustBe EntryResult.Reversed(closeFill, Right(OrderPlacementResult.Cancelled("INSUFFICIENT_MARGIN")))
        trace.requests mustBe List("close", "open 10000")
      }
    }

    List[(String, (String, StatusCode), PartialFunction[Any, Unit])](
      ("is rejected", "Rejected" -> StatusCode.BadRequest, { case _: AppError.ClientFailure => }),
      ("is rate limited", "Retry later" -> StatusCode.TooManyRequests, { case _: AppError.BrokerUnavailable => }),
      ("has an unknown outcome", upstreamError, { case _: AppError.OrderOutcomeUnknown => })
    ).foreach { (description, opening, isExpected) =>
      s"return the confirmed close together with the error when the entry $description" in
        enter(Buy, held = -10000, opening = opening).asserting { trace =>
          val EntryResult.Reversed(closed, Left(error)) = trace.result.value: @unchecked
          closed mustBe closeFill
          error must matchPattern(isExpected)
          trace.requests mustBe List("close", "open 10000")
        }
    }

    "reverse a position that has only the allowed trades" in
      enter(Buy, held = -10000, allowed = Some(NonEmptyList.of("495", "496"))).asserting { trace =>
        trace.result.value mustBe EntryResult.Reversed(closeFill, Right(entryFill))
        trace.requests mustBe List("close", "open 10000")
      }

    "send nothing when the opposite position has a trade that is not allowed" in
      enter(Buy, held = -10000, allowed = Some(NonEmptyList.one("494"))).asserting { trace =>
        trace.result.left.value mustBe a[AppError.OrderPlacementBlocked]
        trace.requests mustBe empty
      }

    "send nothing when both sides are open" in
      enter(Buy, held = 10000, heldShort = -10000).asserting { trace =>
        trace.result.left.value mustBe a[AppError.OrderPlacementBlocked]
        trace.requests mustBe empty
      }
  }

  final private case class Trace(result: Either[Throwable, EntryResult], requests: List[String])

  private def enter(
      side: TradeOrder.Position,
      held: Int,
      heldShort: Int = 0,
      allowed: Option[NonEmptyList[String]] = None,
      closing: (String, StatusCode) = closeResponse,
      opening: (String, StatusCode) = openResponse,
      goneBeforeClose: Boolean = false
  ): IO[Trace] = {
    val requests                              = AtomicReference(List.empty[String])
    def positionSide(units: Int)              = s"""{"units":"$units","tradeIDs":["495"],"averagePrice":"1.27","unrealizedPL":"0"}"""
    def position(long: Int, short: Int)       = s"""{"instrument":"GBP_USD","long":${positionSide(long)},"short":${positionSide(short)}}"""
    val current                               = position(math.max(held, 0), math.min(held, 0) + heldShort)
    def bodyOf(body: sttp.client4.GenericRequestBody[?]): String = body match
      case value: StringBody => value.s
      case _                 => throw new RuntimeException("Expected a JSON request body")

    val account = List("v3", "accounts", "account")
    val backend = fs2BackendStub.whenRequestMatchesPartial {
      case r if r.isGet && r.uri.path == List("v3", "accounts")               => ResponseStub.adjust("""{"accounts":[{"id":"account"}]}""")
      case r if r.isGet && r.uri.path == account :+ "positions"               => ResponseStub.adjust(s"""{"positions":[$current]}""")
      case r if r.isGet && r.uri.path == account ++ List("positions", "GBP_USD") =>
        ResponseStub.adjust(s"""{"position":${if goneBeforeClose then position(0, 0) else current}}""")
      case r if r.isGet && r.uri.path.contains("orders") => ResponseStub.adjust("""{"errorMessage":"Not found"}""", StatusCode.NotFound)
      case r if r.isPut                                  =>
        requests.updateAndGet(_ :+ "close")
        ResponseStub.adjust(closing._1.replace("CLOSED_SIDE", if held > 0 then "long" else "short"), closing._2)
      case r if r.isPost =>
        val order = parse(bodyOf(r.body)).toOption.get.hcursor.downField("order")
        requests.updateAndGet(_ :+ s"open ${order.get[BigDecimal]("units").toOption.get.toInt}")
        ResponseStub.adjust(opening._1, opening._2)
      case _ => throw new RuntimeException("Unexpected request")
    }

    for
      oanda  <- OandaBrokerClient.make[IO](config, backend, maxRetries = 0)
      client <- BrokerClient.make[IO](oanda)
      result <- client.enter(params, TradeOrder.Enter(side, pair, BigDecimal("1.28"), BigDecimal("0.1")), allowed).attempt
    yield Trace(result, requests.get)
  }

  private def closeResponse = """{"CLOSED_SIDEOrderFillTransaction":{"id":"501","orderID":"500","time":"2026-12-22T23:01:00Z",
    "units":"10000","price":"1.2795","tradesClosed":[{"tradeID":"495"}]}}""" -> StatusCode.Ok

  private def openResponse = """{"orderCreateTransaction":{"id":"502"},"orderFillTransaction":{"id":"503","orderID":"502",
    "time":"2026-12-22T23:01:00Z","units":"10000","price":"1.2796","tradeOpened":{"tradeID":"503"}}}""" -> StatusCode.Created
}
