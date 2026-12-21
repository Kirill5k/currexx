package currexx.core.market

import cats.data.NonEmptyList
import cats.effect.IO
import kirill5k.common.http4s.test.HttpRoutesWordSpec
import currexx.core.auth.Authenticator
import currexx.core.fixtures.{Markets, Sessions, Trades, Users}
import currexx.core.trade.{ExitGuard, PendingOrder}
import currexx.domain.market.CurrencyPair
import currexx.domain.user.UserId
import org.http4s.implicits.*
import org.http4s.{Method, Request, Status, Uri}

class MarketControllerSpec extends HttpRoutesWordSpec {

  "A MarketController" when {
    given auth: Authenticator[IO] = _ => IO.pure(Sessions.sess)

    "DELETE /market/state" should {
      "clear state of traded currencies and close pending orders by default" in {
        val svc = mock[MarketService[IO]]
        when(svc.clearState(any[UserId], any[Boolean])).thenReturn(IO.unit)

        val req = Request[IO](Method.DELETE, uri"/market/state?dryRun=false").withAuthHeader()
        val res = MarketController.make[IO](svc).flatMap(_.routes.orNotFound.run(req))

        res mustHaveStatus (Status.NoContent, None)
        verify(svc).clearState(Users.uid, true)
      }

      "clear state of traded currencies without closing pending orders" in {
        val svc = mock[MarketService[IO]]
        when(svc.clearState(any[UserId], any[Boolean])).thenReturn(IO.unit)

        val req = Request[IO](Method.DELETE, uri"/market/state?closePendingOrders=false&dryRun=false").withAuthHeader()
        val res = MarketController.make[IO](svc).flatMap(_.routes.orNotFound.run(req))

        res mustHaveStatus (Status.NoContent, None)
        verify(svc).clearState(Users.uid, false)
      }

      "clear state of a single currency" in {
        val svc = mock[MarketService[IO]]
        when(svc.clearState(any[UserId], any[CurrencyPair], any[Boolean])).thenReturn(IO.unit)

        val req = Request[IO](Method.DELETE, uri"/market/state?closePendingOrders=false&dryRun=false&currencyPair=GBPEUR").withAuthHeader()
        val res = MarketController.make[IO](svc).flatMap(_.routes.orNotFound.run(req))

        res mustHaveStatus (Status.NoContent, None)
        verify(svc).clearState(Users.uid, Markets.gbpeur, false)
      }

      "not do anything when dryRun is not provided" in {
        val svc = mock[MarketService[IO]]

        val req = Request[IO](Method.DELETE, uri"/market/state").withAuthHeader()
        val res = MarketController.make[IO](svc).flatMap(_.routes.orNotFound.run(req))

        res mustHaveStatus (Status.NoContent, None)
        verifyNoInteractions(svc)
      }
    }

    "GET /market/state" should {
      "return only the pending action and request time for each pair, or null when absent" in {
        val svc         = mock[MarketService[IO]]
        val requestedAt = Markets.ts.plusSeconds(30)
        val pending     = PendingOrder.Close(requestedAt, Trades.account, ExitGuard(NonEmptyList.one("43"), Some(BigDecimal("1.23"))))
        val gbpeur      = Markets.state.copy(
          currentPosition = Markets.state.currentPosition.map(_.copy(tradeIds = Some(List("43")))),
          pendingOrder = Some(pending)
        )
        val gbpusd = MarketState.initial(Users.uid, Markets.gbpusd, Markets.ts)
        when(svc.getState(any[UserId])).thenReturn(IO.pure(List(gbpeur, gbpusd)))

        val req = Request[IO](Method.GET, uri"/market/state").withAuthHeader()
        val res = MarketController.make[IO](svc).flatMap(_.routes.orNotFound.run(req))

        val responseBody =
          s"""
             |{
             |  "GBPEUR": {
             |    "currentPosition": {
             |      "position": "buy",
             |      "openedAt": "${Markets.ts}",
             |      "openPrice" : null
             |    },
             |    "pendingOrder": {
             |      "action": "close-position",
             |      "requestedAt": "$requestedAt"
             |    },
             |    "profile" : {
             |      "readings": {
             |        "trend": {
             |          "kind": "trend", "direction": "upward", "confirmedAt": "${Markets.ts}"
             |        }
             |      }
             |    },
             |    "lastUpdatedAt": "${Markets.ts}",
             |    "createdAt": "${Markets.ts}"
             |  },
             |  "GBPUSD": {
             |    "currentPosition": null,
             |    "pendingOrder": null,
             |    "profile": { "readings": {} },
             |    "lastUpdatedAt": "${Markets.ts}",
             |    "createdAt": "${Markets.ts}"
             |  }
             |}
             |""".stripMargin

        res mustHaveStatus (Status.Ok, Some(responseBody))
        verify(svc).getState(Users.uid)
      }
    }
  }
}
