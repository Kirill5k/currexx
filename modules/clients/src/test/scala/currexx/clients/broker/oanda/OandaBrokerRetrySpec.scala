package currexx.clients.broker.oanda

import cats.data.NonEmptyList
import cats.effect.IO
import currexx.clients.broker.{BrokerClient, BrokerParameters}
import currexx.domain.errors.AppError
import currexx.domain.market.Currency.{EUR, USD}
import currexx.domain.market.{CurrencyPair, OrderPlacementResult, TradeOrder}
import io.circe.Json
import io.circe.parser.parse
import kirill5k.common.cats.Clock
import kirill5k.common.sttp.test.Sttp4WordSpec
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger
import sttp.client4.testing.ResponseStub
import sttp.model.StatusCode

import java.net.SocketTimeoutException
import java.time.Instant
import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.duration.*

class OandaBrokerRetrySpec extends Sttp4WordSpec {

  given Logger[IO] = Slf4jLogger.getLogger[IO]

  private val config                         = OandaBrokerConfig("https://api-fxpractice.oanda.com", "https://api-fxtrade.oanda.com")
  private val params: BrokerParameters.Oanda = BrokerParameters.Oanda("test-api-key", demo = true, "123-456-789")
  private val pair                           = CurrencyPair(EUR, USD)
  private val fillTime                       = Instant.parse("2026-09-28T09:00:00Z")
  private val halted                         = OrderPlacementResult.Cancelled("MARKET_HALTED")
  private val entry                          = TradeOrder.Enter(TradeOrder.Position.Buy, pair, BigDecimal(1), BigDecimal(1))
  private val exit                           = TradeOrder.Exit(pair)
  private val original                       = NonEmptyList.of("123", "124")
  private val haltedClose                    = closeResponse("longOrderCancelTransaction" -> cancellation())

  "An OandaBrokerClient handling market closures" should {
    "report a halted entry immediately without sleeping or submitting again" in
      submitEntry(List(entryResponse(Some("MARKET_HALTED")), entryResponse(filled = true))).asserting { trace =>
        trace.result mustBe Right(OrderPlacementResult.MarketClosed())
        trace.events mustBe List("submit")
        trace.sleeps mustBe empty
        trace.submissions must have size 1
      }

    "report a halted entry without looking the order up when its transactions carry no other metadata" in {
      val response = """{"orderCreateTransaction":{"id":"201"},"orderCancelTransaction":{"reason":"MARKET_HALTED"}}"""
      submitEntry(List(response)).asserting { trace =>
        trace.result mustBe Right(OrderPlacementResult.MarketClosed())
        trace.events mustBe List("submit")
        trace.sleeps mustBe empty
      }
    }

    "return other entry cancellations without retrying" in
      submitEntry(List(entryResponse(Some("INSUFFICIENT_MARGIN")))).asserting { trace =>
        trace.result mustBe Right(OrderPlacementResult.Cancelled("INSUFFICIENT_MARGIN"))
        trace.sleeps mustBe empty
        trace.submissions must have size 1
      }

    "avoid resubmitting an entry response that contains both a fill and a market halt" in
      submitEntry(List(entryResponse(Some("MARKET_HALTED"), filled = true))).asserting { trace =>
        trace.result mustBe Right(halted)
        trace.sleeps mustBe empty
        trace.submissions must have size 1
      }

    "report a halted exit immediately without sleeping or reading the position again" in
      submitExit(List(haltedClose)).asserting { trace =>
        trace.result mustBe Right(OrderPlacementResult.MarketClosed(List("123")))
        trace.events mustBe List("position", "submit")
        trace.sleeps mustBe empty
        trace.submissions must have size 1
      }

    "allow a plain hedged close but withhold retry IDs when both sides were halted" in {
      val cancelled = closeResponse("longOrderCancelTransaction" -> cancellation(), "shortOrderCancelTransaction" -> cancellation())
      val position  = positionResponse(shortUnits = -100000, shortIds = Some(List("124")))
      submitExit(List(cancelled), List(position)).asserting { trace =>
        trace.result mustBe Right(OrderPlacementResult.MarketClosed())
        trace.sleeps mustBe empty
        trace.submissions must have size 1
      }
    }

    List(
      "missing IDs"               -> positionResponse(longIds = None),
      "empty IDs"                 -> positionResponse(longIds = Some(Nil)),
      "a blank ID"                -> positionResponse(longIds = Some(List("123", "  "))),
      "an unidentified open side" -> positionResponse(shortUnits = -100000)
    ).foreach { case (description, position) =>
      s"allow a plain close with $description but never return partial trade IDs" in
        submitExit(List(haltedClose), List(position)).asserting { trace =>
          trace.result mustBe Right(OrderPlacementResult.MarketClosed())
          trace.events mustBe List("position", "submit")
        }
    }

    "return a close cancellation when any reason is not a market halt" in {
      val cancelled = closeResponse(
        "longOrderCancelTransaction"  -> cancellation(),
        "shortOrderCancelTransaction" -> cancellation("FOK_ORDER_IMMEDIATE_PARTIAL_FILL")
      )
      val position = positionResponse(shortUnits = -100000, shortIds = Some(List("124")))
      submitExit(List(cancelled), List(position)).asserting { trace =>
        trace.result mustBe Right(OrderPlacementResult.Cancelled("MARKET_HALTED; FOK_ORDER_IMMEDIATE_PARTIAL_FILL"))
        trace.sleeps mustBe empty
        trace.submissions must have size 1
      }
    }

    "avoid repeating a close when one side filled and another was halted" in {
      val response = closeResponse("longOrderFillTransaction" -> fill("long"), "shortOrderCancelTransaction" -> cancellation())
      val position = positionResponse(shortUnits = -100000, shortIds = Some(List("124")))
      submitExit(List(response), List(position)).asserting { trace =>
        trace.result mustBe Right(halted)
        trace.sleeps mustBe empty
        trace.submissions must have size 1
      }
    }

    "preserve a definitive cancellation even with missing metadata and an invalid fill" in {
      val response = """{"longOrderCancelTransaction":{"reason":"FOK_ORDER_IMMEDIATE_PARTIAL_FILL"},"longOrderFillTransaction":false}"""
      submitExit(List(response)).asserting { trace =>
        trace.result mustBe Right(OrderPlacementResult.Cancelled("FOK_ORDER_IMMEDIATE_PARTIAL_FILL"))
        trace.events mustBe List("position", "submit")
      }
    }
  }

  "A guarded close" should {
    List(
      "missing long IDs"                        -> positionResponse(longIds = None),
      "missing short IDs"                       -> positionResponse(longUnits = 0, shortUnits = -100000),
      "an empty list of IDs"                    -> positionResponse(longIds = Some(Nil)),
      "a blank ID among original trades"        -> positionResponse(longIds = Some(List("123", "\t"))),
      "a replacement position"                  -> positionResponse(longIds = Some(List("999"))),
      "a new trade alongside an original trade" -> positionResponse(longIds = Some(List("123", "999"))),
      "both sides open"                         -> positionResponse(shortUnits = -100000, shortIds = Some(List("124"))),
      "a different instrument"                  -> positionResponse().replace("EUR_USD", "GBP_USD")
    ).foreach { case (description, position) =>
      s"block $description before the PUT" in
        submit(exit, List(haltedClose), List(position), Some(original)).asserting { trace =>
          trace.result match
            case Left(AppError.OrderPlacementBlocked(`pair`, reason)) => reason must not be empty
            case other                                                => fail(s"Expected a blocked close, received $other")
          trace.events mustBe List("position")
        }
    }

    "block an invalid set of original IDs" in
      submit(exit, List(haltedClose), List(positionResponse()), Some(NonEmptyList.of("123", ""))).asserting { trace =>
        trace.result.left.value mustBe a[AppError.OrderPlacementBlocked]
        trace.events mustBe List("position")
      }

    List(
      ("closed", StatusCode.Ok, positionResponse(longUnits = 0)),
      ("missing", StatusCode.NotFound, "No position")
    ).foreach { case (description, status, position) =>
      s"return NoPosition without submitting when the position is $description" in
        submit(exit, List(haltedClose), List(position), Some(original), positionStatus = status).asserting { trace =>
          trace.result mustBe Right(OrderPlacementResult.NoPosition)
          trace.events mustBe List("position")
        }
    }

    "close the remaining original trade after a single read and return only its ID on a halt" in {
      val position = positionResponse(longUnits = 0, shortUnits = -100000, shortIds = Some(List("124")))
      val halted   = closeResponse("shortOrderCancelTransaction" -> cancellation())
      submit(exit, List(halted), List(position), Some(original)).asserting { trace =>
        trace.result mustBe Right(OrderPlacementResult.MarketClosed(List("124")))
        trace.events mustBe List("position", "submit")
        trace.submissions.head must include(""""shortUnits":"ALL"""")
        trace.submissions.head must include(""""longUnits":"NONE"""")
      }
    }

    "allow the same trades in any order" in {
      val position = positionResponse(longIds = Some(List("124", "123")))
      val response = closeResponse("longOrderFillTransaction" -> fill("long"))
      submit(exit, List(response), List(position), Some(original)).asserting { trace =>
        trace.result.value mustBe a[OrderPlacementResult.Filled]
        trace.events mustBe List("position", "submit")
      }
    }
  }

  "Order placement failures" should {
    "block a plain close before submitting if the position belongs to another instrument" in
      submitExit(List(haltedClose), List(positionResponse().replace("EUR_USD", "GBP_USD"))).asserting { trace =>
        trace.result mustBe Left(AppError.OrderPlacementBlocked(pair, "Broker returned a different instrument"))
        trace.events mustBe List("position")
      }

    List(StatusCode.BadRequest, StatusCode.Forbidden, StatusCode.Conflict).foreach { status =>
      s"report a permanent entry rejection on HTTP $status without sleeping or resubmitting" in
        submit(entry, List("Rejected", entryResponse(filled = true)), Nil, status = Some(status)).asserting { trace =>
          trace.result mustBe Left(AppError.ClientFailure("oanda", s"Open position returned ${status.code}"))
          trace.events mustBe List("submit")
        }

      s"report a permanent guarded close rejection on HTTP $status" in
        submit(exit, List("Rejected"), List(positionResponse()), Some(original), Some(status)).asserting { trace =>
          trace.result mustBe Left(AppError.ClientFailure("oanda", s"close-position returned $status: Rejected"))
          trace.events mustBe List("position", "submit")
        }
    }

    List(StatusCode.TooManyRequests, StatusCode.Unauthorized).foreach { status =>
      s"report a transient entry rejection on HTTP $status without sleeping, looking up the order or resubmitting" in
        submit(entry, List("Retry later", entryResponse(filled = true)), Nil, status = Some(status)).asserting { trace =>
          trace.result mustBe Left(AppError.BrokerUnavailable(s"oanda open-position: HTTP ${status.code}"))
          trace.events mustBe List("submit")
        }
    }

    List(StatusCode.ServiceUnavailable, StatusCode.TooManyRequests, StatusCode.Unauthorized, StatusCode.Forbidden, StatusCode.BadRequest)
      .foreach { status =>
        s"make an HTTP $status during account lookup retryable before the POST" in
          submit(entry, Nil, Nil, accountStatus = status).asserting { trace =>
            trace.result.left.value mustBe a[AppError.BrokerUnavailable]
            trace.events mustBe empty
          }

        s"make an HTTP $status during position lookup retryable before the PUT" in
          submit(exit, Nil, List("Retry later"), Some(original), positionStatus = status).asserting { trace =>
            trace.result.left.value mustBe a[AppError.BrokerUnavailable]
            trace.events mustBe List("position")
          }
      }

    "make a timed-out position read retryable before the PUT" in
      submit(exit, Nil, Nil, Some(original)).asserting { trace =>
        trace.result.left.value mustBe a[AppError.BrokerUnavailable]
        trace.events mustBe List("position")
      }

    for
      status  <- List(StatusCode.TooManyRequests, StatusCode.Unauthorized)
      allowed <- List(None, Some(original))
    do
      s"report a transient close rejection on HTTP $status with guarded=${allowed.isDefined} without resubmitting" in
        submit(exit, List("Retry later"), List(positionResponse()), allowed, Some(status)).asserting { trace =>
          trace.result mustBe Left(AppError.BrokerUnavailable(s"oanda close-position: HTTP ${status.code}"))
          trace.events mustBe List("position", "submit")
        }

    List(
      ("a server error", StatusCode.ServiceUnavailable, List("Server error")),
      ("an HTTP timeout", StatusCode.RequestTimeout, List("Request timed out")),
      ("a timeout", StatusCode.Ok, Nil),
      ("an invalid response", StatusCode.Ok, List("invalid json")),
      ("a malformed fill", StatusCode.Ok, List(closeResponse("longOrderFillTransaction" -> Json.obj()))),
      ("a null fill", StatusCode.Ok, List(closeResponse("longOrderFillTransaction" -> Json.Null))),
      ("a missing fill", StatusCode.Ok, List(closeResponse()))
    ).foreach { case (description, status, responses) =>
      s"allow a guarded retry after $description without repeating the PUT" in
        submit(exit, responses, List(positionResponse()), Some(original), Some(status)).asserting { trace =>
          trace.result.left.value mustBe a[AppError.BrokerUnavailable]
          trace.events mustBe List("position", "submit")
        }

      s"identify only the original position after $description on the first PUT" in {
        val position = positionResponse(longIds = Some(original.toList), shortIds = Some(List("999")))
        submit(exit, responses, List(position), status = Some(status)).asserting { trace =>
          trace.result match
            case Left(AppError.CloseOutcomeUnknown(`original`, message)) => message must include("EUR_USD")
            case other => fail(s"Expected the trade IDs for a guarded retry, received $other")
          trace.events mustBe List("position", "submit")
        }
      }
    }

    List(
      "missing IDs"     -> positionResponse(longIds = None),
      "a blank ID"      -> positionResponse(longIds = Some(List("123", " "))),
      "both sides open" -> positionResponse(shortUnits = -100000, shortIds = Some(List("124")))
    ).foreach { case (description, position) =>
      s"never allow a guarded retry after an ambiguous PUT with $description" in
        submitExit(Nil, List(position)).asserting { trace =>
          trace.result.left.value mustBe a[AppError.ClientFailure]
          trace.events mustBe List("position", "submit")
        }
    }
  }

  "An ambiguous entry" should {
    val missing = StatusCode.NotFound -> "Not found"
    val filled  = StatusCode.Ok       -> """{"order":{"id":"42","state":"FILLED"}}"""

    List(
      ("a missing order", List(missing, filled), List(5.seconds, 15.seconds)),
      (
        "an HTTP error and an invalid response",
        List(StatusCode.ServiceUnavailable -> "Unavailable", StatusCode.Ok -> "invalid", filled),
        List(5.seconds, 15.seconds, 15.seconds)
      )
    ).foreach { case (description, lookups, sleeps) =>
      s"recover a delayed fill by the submitted client ID after $description" in
        submit(entry, Nil, Nil, lookups = lookups).asserting { trace =>
          trace.result mustBe Right(OrderPlacementResult.FilledWithoutExecution(Some("42")))
          trace.submissions must have size 1
          trace.events mustBe "submit" :: List.fill(lookups.size)(List("sleep", "lookup")).flatten
          trace.sleeps mustBe sleeps
        }
    }

    "stop after three inconclusive checks of the same order without a second POST" in {
      val unknown = StatusCode.Ok -> """{"order":{"id":"42","state":"UNKNOWN"}}"""
      submit(entry, List("Request timed out"), Nil, status = Some(StatusCode.RequestTimeout), lookups = List(missing, unknown, missing))
        .asserting { trace =>
          trace.result.left.value mustBe a[AppError.OrderOutcomeUnknown]
          trace.submissions must have size 1
          trace.events mustBe List("submit", "sleep", "lookup", "sleep", "lookup", "sleep", "lookup")
          trace.sleeps mustBe List(5.seconds, 15.seconds, 15.seconds)
        }
    }
  }

  private case class Trace(
      result: Either[Throwable, OrderPlacementResult],
      sleeps: List[FiniteDuration],
      submissions: List[String],
      events: List[String]
  )

  private def entryResponse(reason: Option[String] = None, filled: Boolean = false): String = {
    val transaction = parse("""{
      "id":"201", "time":"2026-09-28T09:00:00Z", "userID":123, "accountID":"123-456-789", "batchID":"201"
    }""").toOption.get
    val cancellation = reason.map(value =>
      "orderCancelTransaction" -> transaction.deepMerge(
        Json.obj("id" -> Json.fromString("203"), "type" -> Json.fromString("ORDER_CANCEL"), "reason" -> Json.fromString(value))
      )
    )
    val fill = Option.when(filled)(
      "orderFillTransaction" -> parse("""{
        "id":"202", "orderID":"201", "time":"2026-09-28T09:00:00Z",
        "units":"100000", "price":"1.1050", "tradeOpened":{"tradeID":"202"}
      }""").toOption.get
    )
    Json
      .obj(
        (List(
          "orderCreateTransaction" -> transaction,
          "relatedTransactionIDs"  -> Json.arr(Json.fromString("201"), Json.fromString("202")),
          "lastTransactionID"      -> Json.fromString("202")
        ) ++ cancellation.toList ++ fill.toList)*
      )
      .noSpaces
  }

  private def cancellation(reason: String = "MARKET_HALTED"): Json =
    Json.obj("reason" -> Json.fromString(reason))

  private def fill(side: String): Json =
    parse(readJson("oanda/close-position-success-response.json")).toOption.get.hcursor.downField(s"${side}OrderFillTransaction").focus.get

  private def closeResponse(transactions: (String, Json)*): String =
    Json.obj((transactions :+ ("lastTransactionID" -> Json.fromString("204")))*).noSpaces

  private def positionResponse(
      longUnits: Int = 100000,
      longIds: Option[List[String]] = Some(List("123")),
      shortUnits: Int = 0,
      shortIds: Option[List[String]] = None
  ): String =
    List(("long", longUnits, longIds), ("short", shortUnits, shortIds))
      .foldLeft(parse(readJson("oanda/position-success-response.json")).toOption.get) { case (position, (side, units, ids)) =>
        position.hcursor
          .downField("position")
          .downField(side)
          .withFocus(
            _.mapObject { obj =>
              val withUnits = obj.add("units", Json.fromString(units.toString))
              ids.fold(withUnits.remove("tradeIDs"))(values => withUnits.add("tradeIDs", Json.arr(values.map(Json.fromString)*)))
            }
          )
          .top
          .get
      }
      .noSpaces

  private def submitEntry(responses: List[String]): IO[Trace] =
    submit(entry, responses, Nil)

  private def submitExit(responses: List[String], positions: List[String] = List(positionResponse())): IO[Trace] =
    submit(exit, responses, positions)

  private def submit(
      order: TradeOrder,
      responses: List[String],
      positions: List[String],
      allowed: Option[NonEmptyList[String]] = None,
      status: Option[StatusCode] = None,
      positionStatus: StatusCode = StatusCode.Ok,
      accountStatus: StatusCode = StatusCode.Ok,
      lookups: List[(StatusCode, String)] = Nil
  ): IO[Trace] = {
    val sleeps      = AtomicReference(List.empty[FiniteDuration])
    val submissions = AtomicReference(List.empty[String])
    val events      = AtomicReference(List.empty[String])
    val reads       = AtomicReference(0)
    given Clock[IO] = new Clock[IO] {
      override def now: IO[Instant]                                          = IO.pure(fillTime)
      override def durationBetweenNowAnd(other: Instant): IO[FiniteDuration] =
        IO.pure(java.time.Duration.between(fillTime, other).toNanos.nanos)
      override def sleep(duration: FiniteDuration): IO[Unit] = IO {
        sleeps.updateAndGet(_ :+ duration)
        events.updateAndGet(_ :+ "sleep")
        ()
      }
    }
    val backend = fs2BackendStub.whenRequestMatchesPartial {
      case r if r.isGet && r.hasPath("/v3/accounts") =>
        ResponseStub.adjust(readJson("oanda/accounts-success-response.json"), accountStatus)
      case r if r.isGet && r.hasPath("/v3/accounts/123-456-789/positions/EUR_USD") =>
        events.updateAndGet(_ :+ "position")
        if positions.isEmpty then throw new SocketTimeoutException("Position read timed out")
        val index = reads.getAndUpdate(_ + 1)
        ResponseStub.adjust(positions(math.min(index, positions.size - 1)), positionStatus)
      case r if r.isGet && r.uri.path.init == List("v3", "accounts", "123-456-789", "orders") =>
        val specifier = r.uri.path.last
        if !specifier.startsWith("@") || !submissions.get.head.contains(s""""clientExtensions":{"id":"${specifier.tail}"}""") then
          throw new RuntimeException("Unexpected order ID")
        val index        = events.getAndUpdate(_ :+ "lookup").count(_ == "lookup")
        val (code, body) = lookups(index)
        ResponseStub.adjust(body, code)
      case r
          if (r.isPost && r.hasPath("/v3/accounts/123-456-789/orders")) ||
            (r.isPut && r.hasPath("/v3/accounts/123-456-789/positions/EUR_USD/close")) =>
        events.updateAndGet(_ :+ "submit")
        val index = submissions.getAndUpdate(_ :+ r.body.toString).size
        if responses.isEmpty then throw new SocketTimeoutException("Read timed out")
        val code = status.filter(_ => index == 0).getOrElse(if r.isPost then StatusCode.Created else StatusCode.Ok)
        ResponseStub.adjust(responses(math.min(index, responses.size - 1)), code)
      case _ => throw new RuntimeException("Unexpected request")
    }

    for
      oanda  <- OandaBrokerClient.make[IO](config, backend, maxRetries = 0)
      client <- BrokerClient.make[IO](oanda)
      result <- ((order, allowed) match
        case (close: TradeOrder.Exit, Some(ids)) => client.closeIfUnchanged(params, close, ids)
        case _                                   => client.submit(params, order)
      ).attempt
    yield Trace(result, sleeps.get, submissions.get, events.get)
  }
}
