package currexx.core.trade

import cats.effect.IO
import currexx.core.MockActionDispatcher
import currexx.core.auth.Authenticator
import currexx.core.common.action.{Action, ActionDispatcher}
import currexx.core.common.http.SearchParams
import kirill5k.common.http4s.test.HttpRoutesWordSpec
import currexx.core.fixtures.{Markets, Sessions, Trades, Users}
import currexx.domain.errors.AppError
import currexx.domain.market.TradeOrder
import currexx.domain.user.UserId
import org.http4s.implicits.*
import org.http4s.{Method, Request, Response, Status, Uri}

import java.time.Instant

class TradeControllerSpec extends HttpRoutesWordSpec {

  "A TradeController" when {
    given Authenticator[IO] = _ => IO.pure(Sessions.sess)

    def send(svc: TradeService[IO], req: Request[IO], dispatcher: ActionDispatcher[IO] = MockActionDispatcher[IO]): IO[Response[IO]] =
      TradeController.make[IO](svc, dispatcher).flatMap(_.routes.orNotFound.run(req))

    "POST /trade/orders" should {
      val requestBody = """
           |{
           |  "kind" : "enter",
           |  "currencyPair" : "GBP/EUR",
           |  "position" : "buy",
           |  "volume" : 0.1,
           |  "price" : 3.0
           |}
           |""".stripMargin

      "submit order placement request" in {
        val svc = mock[TradeService[IO]]
        when(svc.placeOrder(any[UserId], any[TradeOrder])).thenReturn(IO.unit)

        val req = Request[IO](Method.POST, uri"/trade/orders")
          .withAuthHeader()
          .withBody(requestBody)
        val res = send(svc, req)

        res mustHaveStatus (Status.Created, None)
        verify(svc).placeOrder(Users.uid, Trades.order.order)
      }

      List(
        "flip-to-buy"  -> TradeOrder.Position.FlipToBuy,
        "flip-to-sell" -> TradeOrder.Position.FlipToSell
      ).foreach { case (encodedPosition, position) =>
        s"submit a $encodedPosition command" in {
          val svc   = mock[TradeService[IO]]
          val order = TradeOrder.Enter(position, Markets.gbpeur, 3, 0.1)
          when(svc.placeOrder(Users.uid, order)).thenReturn(IO.unit)
          val req = Request[IO](Method.POST, uri"/trade/orders")
            .withAuthHeader()
            .withBody(requestBody.replace("\"buy\"", s"\"$encodedPosition\""))

          send(svc, req) mustHaveStatus (Status.Created, None)
          verify(svc).placeOrder(Users.uid, order)
          verifyNoMoreInteractions(svc)
          succeed
        }
      }

      List(
        (
          "a changed position",
          AppError.OrderPlacementBlocked(Markets.gbpeur, "The position contains new trades"),
          "Order for GBPEUR was not submitted: The position contains new trades"
        ),
        (
          "a cancelled order",
          AppError.OrderPlacementCancelled(Markets.gbpeur, "INSUFFICIENT_MARGIN"),
          "Order for GBPEUR was cancelled by broker: INSUFFICIENT_MARGIN"
        )
      ).foreach { case (description, error, message) =>
        s"return conflict with a clear reason for $description" in {
          val svc = mock[TradeService[IO]]
          when(svc.placeOrder(any[UserId], any[TradeOrder])).thenRaiseError(error)
          val req = Request[IO](Method.POST, uri"/trade/orders")
            .withAuthHeader()
            .withBody(requestBody)
          val res = send(svc, req)

          res mustHaveStatus (Status.Conflict, Some(s"""{"message":"$message"}"""))
          verify(svc).placeOrder(Users.uid, Trades.order.order)
        }
      }
    }

    "DELETE /trade/orders" should {
      List(
        (uri"/trade/orders", Action.CloseAllOpenOrders(Users.uid)),
        (uri"/trade/orders?currencyPair=GBPEUR", Action.CloseOpenOrders(Users.uid, Markets.gbpeur))
      ).foreach { (uri, action) =>
        s"queue ${action.productPrefix} for the authenticated user" in {
          val svc        = mock[TradeService[IO]]
          val dispatcher = MockActionDispatcher[IO]
          val req        = Request[IO](Method.DELETE, uri).withAuthHeader()

          send(svc, req, dispatcher) mustHaveStatus (Status.NoContent, None)
          verifyNoInteractions(svc)
          dispatcher.submittedActions mustBe List(action)
        }
      }

      "report a failure to queue the close" in {
        val svc        = mock[TradeService[IO]]
        val dispatcher = mock[ActionDispatcher[IO]]
        when(dispatcher.dispatch(Action.CloseAllOpenOrders(Users.uid))).thenRaiseError(new RuntimeException("Queue unavailable"))
        val req = Request[IO](Method.DELETE, uri"/trade/orders").withAuthHeader()

        send(svc, req, dispatcher) mustHaveStatus (Status.InternalServerError, Some("""{"message":"Queue unavailable"}"""))
        verifyNoInteractions(svc)
      }
    }

    "GET /trade/orders" should {
      "return placed orders with their executions" in {
        val svc = mock[TradeService[IO]]
        // The trigger of an order is kept for audit and is not part of the response
        val trigger = OrderTrigger(TradeAction.OpenLong, Some(Trades.ts.minusSeconds(3600)), Some(7L))
        val placed  = Trades.order.copy(executions = List(Trades.execution), trigger = Some(trigger))
        when(svc.getAllOrders(any[UserId], any[SearchParams])).thenReturnIO(List(placed))

        val req = Request[IO](Method.GET, uri"/trade/orders?from=2020-01-01&currencyPair=GBP/EUR").withAuthHeader()
        val res = send(svc, req)

        val responseBody =
          s"""[
             |{
             |  "order" : {
             |    "kind" : "enter",
             |    "position" : "buy",
             |    "price" : 3.0,
             |    "volume" : 0.1,
             |    "currencyPair" : "GBPEUR"
             |  },
             |  "broker" : {
             |    "broker" : "oanda",
             |    "accountId" : "account",
             |    "demo" : true
             |  },
             |  "time" : "${Trades.ts}",
             |  "executions" : [
             |    {
             |      "price" : 3.0002,
             |      "time" : "${Trades.execution.time}",
             |      "volume" : 0.1,
             |      "orderId" : "42",
             |      "transactionId" : "43",
             |      "tradeIds" : [
             |        "43"
             |      ]
             |    }
             |  ]
             |}
             |]""".stripMargin
        res mustHaveStatus (Status.Ok, Some(responseBody))
        verify(svc).getAllOrders(Users.uid, SearchParams(Some(Instant.parse("2020-01-01T00:00:00Z")), None, Some(Markets.gbpeur)))
      }
    }

    "GET /trade/orders date validation" should {
      "reject reversed dates before calling the service" in {
        val svc = mock[TradeService[IO]]
        val req = Request[IO](Method.GET, uri"/trade/orders?from=2020-12-31&to=2020-01-01").withAuthHeader()
        val res = send(svc, req)

        res mustHaveStatus (Status.UnprocessableContent, Some("""{"message":"Date 'from' must be before date 'to'"}"""))
        verifyNoInteractions(svc)
      }

      List(
        (
          "equal dates",
          uri"/trade/orders?from=2020-01-01&to=2020-01-01",
          SearchParams(
            Some(Instant.parse("2020-01-01T00:00:00Z")),
            Some(Instant.parse("2020-01-01T00:00:00Z"))
          )
        ),
        ("only an upper bound", uri"/trade/orders?to=2020-01-01", SearchParams(None, Some(Instant.parse("2020-01-01T00:00:00Z"))))
      ).foreach { case (description, uri, expected) =>
        s"accept $description" in {
          val svc = mock[TradeService[IO]]
          when(svc.getAllOrders(any[UserId], any[SearchParams])).thenReturnIO(Nil)
          val req = Request[IO](Method.GET, uri).withAuthHeader()
          val res = send(svc, req)

          res mustHaveStatus (Status.Ok, Some("[]"))
          verify(svc).getAllOrders(Users.uid, expected)
        }
      }
    }

    "GET /trade/orders/stats" should {
      "return order statistics" in {
        val svc   = mock[TradeService[IO]]
        val stats = OrderStatistics(
          totalOrders = 10,
          successfulOrders = 7,
          pendingOrders = 2,
          cancelledOrders = 1,
          noPositionOrders = 0,
          enterOrders = EnterOrderStats(
            total = 6,
            successCount = 6,
            buyCount = 4,
            sellCount = 2,
            totalVolume = BigDecimal(0.6),
            averageVolume = Some(BigDecimal(0.1))
          ),
          exitOrders = 4,
          currencyBreakdown = List(
            CurrencyStatistics(
              currencyPair = Markets.gbpeur,
              totalOrders = 10,
              successfulOrders = 7,
              pendingOrders = 2,
              cancelledOrders = 1,
              noPositionOrders = 0,
              enterOrders = 6,
              exitOrders = 4,
              buyOrders = 4,
              sellOrders = 2,
              totalVolume = BigDecimal(0.6)
            )
          )
        )
        when(svc.getOrderStatistics(any[UserId], any[SearchParams])).thenReturnIO(stats)

        val req = Request[IO](Method.GET, uri"/trade/orders/stats?from=2020-01-01&to=2020-12-31&currencyPair=GBPEUR").withAuthHeader()
        val res = send(svc, req)

        val responseBody =
          """{
            |  "totalOrders" : 10,
            |  "successfulOrders" : 7,
            |  "pendingOrders" : 2,
            |  "cancelledOrders" : 1,
            |  "noPositionOrders" : 0,
            |  "enterOrders" : {
            |    "total" : 6,
            |    "successCount" : 6,
            |    "buyCount" : 4,
            |    "sellCount" : 2,
            |    "totalVolume" : 0.6,
            |    "averageVolume" : 0.1
            |  },
            |  "exitOrders" : 4,
            |  "currencyBreakdown" : [
            |    {
            |      "currencyPair" : "GBPEUR",
            |      "totalOrders" : 10,
            |      "successfulOrders" : 7,
            |      "pendingOrders" : 2,
            |      "cancelledOrders" : 1,
            |      "noPositionOrders" : 0,
            |      "enterOrders" : 6,
            |      "exitOrders" : 4,
            |      "buyOrders" : 4,
            |      "sellOrders" : 2,
            |      "totalVolume" : 0.6
            |    }
            |  ]
            |}""".stripMargin
        res mustHaveStatus (Status.Ok, Some(responseBody))

        verify(svc).getOrderStatistics(
          Users.uid,
          SearchParams(
            Some(Instant.parse("2020-01-01T00:00:00Z")),
            Some(Instant.parse("2020-12-31T00:00:00Z")),
            Some(Markets.gbpeur)
          )
        )
      }

      "return statistics without date filters" in {
        val svc   = mock[TradeService[IO]]
        val stats = OrderStatistics(
          totalOrders = 5,
          successfulOrders = 4,
          pendingOrders = 1,
          cancelledOrders = 0,
          noPositionOrders = 0,
          enterOrders = EnterOrderStats(
            total = 3,
            successCount = 3,
            buyCount = 2,
            sellCount = 1,
            totalVolume = BigDecimal(0.3),
            averageVolume = Some(BigDecimal(0.1))
          ),
          exitOrders = 2,
          currencyBreakdown = List.empty
        )
        when(svc.getOrderStatistics(any[UserId], any[SearchParams])).thenReturnIO(stats)

        val req = Request[IO](Method.GET, uri"/trade/orders/stats").withAuthHeader()
        val res = send(svc, req)

        val responseBody =
          """{
            |  "totalOrders" : 5,
            |  "successfulOrders" : 4,
            |  "pendingOrders" : 1,
            |  "cancelledOrders" : 0,
            |  "noPositionOrders" : 0,
            |  "enterOrders" : {
            |    "total" : 3,
            |    "successCount" : 3,
            |    "buyCount" : 2,
            |    "sellCount" : 1,
            |    "totalVolume" : 0.3,
            |    "averageVolume" : 0.1
            |  },
            |  "exitOrders" : 2,
            |  "currencyBreakdown" : [
            |  ]
            |}""".stripMargin
        res mustHaveStatus (Status.Ok, Some(responseBody))
        verify(svc).getOrderStatistics(Users.uid, SearchParams(None, None, None))
      }

      "return bad request when from date is after to date" in {
        val svc = mock[TradeService[IO]]

        val req = Request[IO](Method.GET, uri"/trade/orders/stats?from=2020-12-31&to=2020-01-01").withAuthHeader()
        val res = send(svc, req)

        val responseBody = """{"message":"Date 'from' must be before date 'to'"}"""
        res mustHaveStatus (Status.UnprocessableContent, Some(responseBody))
        verifyNoInteractions(svc)
      }
    }
  }
}
