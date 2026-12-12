package currexx.core.trade

import currexx.clients.broker.{Broker, BrokerAccount}
import io.circe.parser.decode
import io.circe.syntax.*
import org.scalatest.matchers.must.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.time.Instant
import scala.concurrent.duration.*

class PendingOrderSpec extends AnyWordSpec with Matchers {
  private val requestedAt = Instant.parse("2026-01-02T22:01:40Z")
  private val candleTime  = Instant.parse("2026-01-02T21:00:00Z")
  private val account     = BrokerAccount(Broker.Oanda, "account", demo = true)

  private def pending(action: TradeAction): PendingOrder =
    PendingOrder(action, requestedAt, "market is closed", account, List("7", "9"), Some(candleTime), Some(3L))

  "A PendingOrder" should {
    "have an exit to confirm when it closes or flips a position" in {
      TradeAction.values.filter(pending(_).hasExit).toList mustBe
        List(TradeAction.FlipToLong, TradeAction.FlipToShort, TradeAction.ClosePosition)
    }

    "have an entry unless it only closes a position" in {
      TradeAction.values.filterNot(pending(_).hasEntry).toList mustBe List(TradeAction.ClosePosition)
    }

    "be reduced to its exit, or to nothing, when its entry is removed" in {
      val close = Some(pending(TradeAction.ClosePosition))
      pending(TradeAction.ClosePosition).withoutEntry mustBe close
      pending(TradeAction.FlipToLong).withoutEntry mustBe close
      pending(TradeAction.FlipToShort).withoutEntry mustBe close
      pending(TradeAction.OpenLong).withoutEntry mustBe None
      pending(TradeAction.OpenShort).withoutEntry mustBe None
    }

    "keep its entry only under the candle and the configuration that signalled it" in {
      val newerCandle = Some(candleTime.plusSeconds(3600))
      val close       = Some(pending(TradeAction.ClosePosition))

      List(TradeAction.OpenLong, TradeAction.OpenShort).foreach { action =>
        pending(action).validFor(Some(candleTime), Some(3L)) mustBe Some(pending(action))
        pending(action).validFor(newerCandle, Some(3L)) mustBe None
        pending(action).validFor(Some(candleTime), Some(4L)) mustBe None
        pending(action).validFor(None, None) mustBe None
      }
      List(TradeAction.FlipToLong, TradeAction.FlipToShort).foreach { action =>
        pending(action).validFor(Some(candleTime), Some(3L)) mustBe Some(pending(action))
        pending(action).validFor(newerCandle, Some(3L)) mustBe close
        pending(action).validFor(Some(candleTime), Some(4L)) mustBe close
      }
    }

    "keep its exit under any candle and configuration" in {
      pending(TradeAction.ClosePosition).validFor(Some(candleTime.plusSeconds(3600)), Some(4L)) mustBe Some(
        pending(TradeAction.ClosePosition)
      )
      pending(TradeAction.ClosePosition).validFor(None, None) mustBe Some(pending(TradeAction.ClosePosition))
    }

    "cover a later request for the same action on the same account and trades" in {
      val held = pending(TradeAction.ClosePosition)

      held.covers(held.copy(requestedAt = requestedAt.plusSeconds(60), reason = "cancelled by broker", candleTime = None)) mustBe true
      held.covers(held.copy(tradeIds = List("9", "7"))) mustBe true
      held.covers(held.copy(action = TradeAction.FlipToLong)) mustBe false
      held.covers(held.copy(account = account.copy(id = "another"))) mustBe false
      held.covers(held.copy(account = account.copy(demo = false))) mustBe false
      held.covers(held.copy(tradeIds = List("7", "9", "11"))) mustBe false
      held.covers(held.copy(tradeIds = Nil)) mustBe false
    }

    "survive a JSON round trip" in {
      TradeAction.values.foreach(action => decode[PendingOrder](pending(action).asJson.noSpaces) mustBe Right(pending(action)))
      val unbound = PendingOrder(TradeAction.ClosePosition, requestedAt, "market is closed", account)
      decode[PendingOrder](unbound.asJson.noSpaces) mustBe Right(unbound)
    }

    "be sent again after 30 seconds at first, then after twice as long each time, up to 5 minutes" in {
      (1 to 7).map(PendingOrder.retryDelay).toList mustBe
        List(30.seconds, 1.minute, 2.minutes, 4.minutes, 5.minutes, 5.minutes, 5.minutes)
      PendingOrder.retryDelay(0) mustBe 30.seconds
      PendingOrder.retryDelay(Int.MaxValue) mustBe 5.minutes
    }

    "warn again about once an hour of attempts" in {
      (0 to 40).filter(PendingOrder.isWarningDue).toList mustBe List(12, 24, 36)
    }
  }
}
