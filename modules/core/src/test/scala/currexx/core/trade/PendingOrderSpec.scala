package currexx.core.trade

import cats.data.NonEmptyList
import currexx.clients.broker.{Broker, BrokerAccount}
import currexx.domain.market.TradeOrder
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
  private val exitGuard   = ExitGuard(NonEmptyList.of("7", "9"), Some(BigDecimal("1.23456")))

  private def entrySignal(side: TradeOrder.Position): EntrySignal =
    EntrySignal(side, Some(candleTime), Some(3L))

  private def pending(action: TradeAction): PendingOrder = action match
    case TradeAction.ClosePosition => PendingOrder.Close(requestedAt, account, exitGuard)
    case TradeAction.OpenLong      => PendingOrder.Open(requestedAt, account, entrySignal(TradeOrder.Position.Buy))
    case TradeAction.OpenShort     => PendingOrder.Open(requestedAt, account, entrySignal(TradeOrder.Position.Sell))
    case TradeAction.FlipToLong    => PendingOrder.Flip(requestedAt, account, exitGuard, entrySignal(TradeOrder.Position.Buy))
    case TradeAction.FlipToShort   => PendingOrder.Flip(requestedAt, account, exitGuard, entrySignal(TradeOrder.Position.Sell))

  // What an order is recorded as made by when a rule read from `candleTime` under revision 3 asked for the action
  private def triggeredBy(action: TradeAction): Option[OrderTrigger] =
    Some(OrderTrigger(action, Some(candleTime), Some(3L)))

  // The close that is left of a flip when its entry is removed
  private def closeOf(flip: TradeAction): PendingOrder.Close =
    PendingOrder.Close(requestedAt, account, exitGuard, triggeredBy(flip))

  "An ExitGuard" should {
    "require a non-empty list of non-blank trade IDs" in {
      ExitGuard.from(Nil, Some(BigDecimal("1.2"))) mustBe None
      ExitGuard.from(List("7", " "), Some(BigDecimal("1.2"))) mustBe None
      ExitGuard.from(List("7", "9"), Some(BigDecimal("1.2"))) mustBe Some(ExitGuard(NonEmptyList.of("7", "9"), Some(BigDecimal("1.2"))))
      ExitGuard.from(List("7", "9"), None) mustBe Some(ExitGuard(NonEmptyList.of("7", "9"), None))
    }

    "decode with or without a reference price" in {
      decode[ExitGuard]("""{"tradeIds":["7","9"],"referencePrice":1.23456}""") mustBe Right(exitGuard)
      decode[ExitGuard]("""{"tradeIds":["7","9"]}""") mustBe Right(ExitGuard(NonEmptyList.of("7", "9"), None))
      decode[ExitGuard]("""{"tradeIds":["7","9"],"referencePrice":null}""") mustBe Right(ExitGuard(NonEmptyList.of("7", "9"), None))
    }
  }

  "An OrderTrigger" should {
    "name the action of a pending entry, with the candle and revision that signalled it" in
      List(TradeAction.OpenLong, TradeAction.OpenShort, TradeAction.FlipToLong, TradeAction.FlipToShort).foreach { action =>
        OrderTrigger.from(pending(action)) mustBe triggeredBy(action)
      }

    "be the one a pending close was stored with, and absent when no rule made the close" in {
      val ruleClose = PendingOrder.Close(requestedAt, account, exitGuard, triggeredBy(TradeAction.ClosePosition))
      OrderTrigger.from(ruleClose) mustBe triggeredBy(TradeAction.ClosePosition)
      OrderTrigger.from(closeOf(TradeAction.FlipToShort)) mustBe triggeredBy(TradeAction.FlipToShort)
      OrderTrigger.from(pending(TradeAction.ClosePosition)) mustBe None
    }

    "be stored with the action as the rules name it" in {
      val trigger = OrderTrigger(TradeAction.FlipToShort, Some(candleTime), Some(3L))
      val json    = """{"action":"flip-to-short","signalCandle":"2026-01-02T21:00:00Z","configRevision":3}"""
      trigger.asJson.noSpaces mustBe json
      decode[OrderTrigger](json) mustBe Right(trigger)
      decode[OrderTrigger]("""{"action":"close-position"}""") mustBe Right(OrderTrigger(TradeAction.ClosePosition, None, None))
    }
  }

  "A PendingOrder" should {
    "have an exit to confirm when it closes or flips a position" in {
      TradeAction.values.filter(pending(_).hasExit).toList mustBe
        List(TradeAction.FlipToLong, TradeAction.FlipToShort, TradeAction.ClosePosition)
    }

    "have an entry unless it only closes a position" in {
      TradeAction.values.filterNot(pending(_).entrySide.isDefined).toList mustBe List(TradeAction.ClosePosition)
    }

    "derive its TradeAction from its case and side" in
      TradeAction.values.foreach(action => pending(action).action mustBe action)

    "be reduced to its exit, or to nothing, when its entry is removed" in {
      pending(TradeAction.ClosePosition).withoutEntry mustBe Some(pending(TradeAction.ClosePosition))
      pending(TradeAction.FlipToLong).withoutEntry mustBe Some(closeOf(TradeAction.FlipToLong))
      pending(TradeAction.FlipToShort).withoutEntry mustBe Some(closeOf(TradeAction.FlipToShort))
      pending(TradeAction.OpenLong).withoutEntry mustBe None
      pending(TradeAction.OpenShort).withoutEntry mustBe None
    }

    "remain the flip that the rules asked for when it is reduced to its exit" in {
      val reduced = pending(TradeAction.FlipToShort).withoutEntry
      reduced.map(_.action) mustBe Some(TradeAction.ClosePosition)
      reduced.flatMap(_.trigger) mustBe triggeredBy(TradeAction.FlipToShort)
      reduced.flatMap(_.withoutEntry) mustBe reduced
    }

    "keep its entry only under the candle and the configuration that signalled it" in {
      val newerCandle = Some(candleTime.plusSeconds(3600))

      List(TradeAction.OpenLong, TradeAction.OpenShort).foreach { action =>
        pending(action).validFor(Some(candleTime), Some(3L)) mustBe Some(pending(action))
        pending(action).validFor(newerCandle, Some(3L)) mustBe None
        pending(action).validFor(Some(candleTime), Some(4L)) mustBe None
        pending(action).validFor(None, None) mustBe None
      }
      List(TradeAction.FlipToLong, TradeAction.FlipToShort).foreach { action =>
        pending(action).validFor(Some(candleTime), Some(3L)) mustBe Some(pending(action))
        pending(action).validFor(newerCandle, Some(3L)) mustBe Some(closeOf(action))
        pending(action).validFor(Some(candleTime), Some(4L)) mustBe Some(closeOf(action))
      }
    }

    "keep its exit under any candle and configuration" in {
      val close = PendingOrder.Close(requestedAt, account, exitGuard)
      close.validFor(Some(candleTime.plusSeconds(3600)), Some(4L)) mustBe Some(close)
      close.validFor(None, None) mustBe Some(close)
    }

    "cover a later request for the same action on the same account and trades" in {
      val held: PendingOrder.Close = PendingOrder.Close(requestedAt, account, exitGuard)

      held.covers(held.copy(requestedAt = requestedAt.plusSeconds(60))) mustBe true
      held.covers(held.copy(exit = exitGuard.copy(referencePrice = Some(BigDecimal("1.5"))))) mustBe true
      held.covers(held.copy(exit = exitGuard.copy(referencePrice = None))) mustBe true
      held.covers(held.copy(exit = exitGuard.copy(tradeIds = NonEmptyList.of("9", "7")))) mustBe true
      held.covers(closeOf(TradeAction.FlipToShort)) mustBe true
      held.covers(pending(TradeAction.FlipToLong)) mustBe false
      held.covers(held.copy(account = account.copy(id = "another"))) mustBe false
      held.covers(held.copy(account = account.copy(demo = false))) mustBe false
      held.covers(held.copy(exit = exitGuard.copy(tradeIds = NonEmptyList.of("7", "9", "11")))) mustBe false

      val openLong: PendingOrder.Open = PendingOrder.Open(requestedAt, account, entrySignal(TradeOrder.Position.Buy))
      openLong.covers(openLong.copy(requestedAt = requestedAt.plusSeconds(60), entry = EntrySignal(TradeOrder.Position.Buy))) mustBe true
      openLong.covers(PendingOrder.Open(requestedAt, account, entrySignal(TradeOrder.Position.Sell))) mustBe false
      openLong.covers(openLong.copy(account = account.copy(id = "another"))) mustBe false
      openLong.toReconcile.covers(openLong.toReconcile) mustBe false
    }

    "resume a reconciled flip only while its original signal remains current" in {
      val flip = pending(TradeAction.FlipToLong)
      flip.toReconcile.resumeAfterReconciliation(Some(candleTime), Some(3L)) mustBe Some(flip)
      flip.toReconcile.resumeAfterReconciliation(Some(candleTime.plusSeconds(3600)), Some(3L)) mustBe flip.withoutEntry
      flip.toReconcile.resumeAfterReconciliation(Some(candleTime), Some(4L)) mustBe flip.withoutEntry
      pending(TradeAction.OpenLong).toReconcile.resumeAfterReconciliation(Some(candleTime), Some(3L)) mustBe None
    }

    "survive a JSON round trip with a kind discriminator" in
      (TradeAction.values.toList.map(pending) ++ List(
        closeOf(TradeAction.FlipToShort),
        pending(TradeAction.OpenLong).toReconcile,
        pending(TradeAction.FlipToShort).toReconcile
      )).foreach { order =>
        val encoded      = order.asJson
        val expectedKind = order match
          case _: PendingOrder.Close     => "close"
          case _: PendingOrder.Open      => "open"
          case _: PendingOrder.Flip      => "flip"
          case _: PendingOrder.Reconcile => "reconcile"
        encoded.hcursor.get[String]("kind") mustBe Right(expectedKind)
        decode[PendingOrder](encoded.noSpaces) mustBe Right(order)
      }

    "preserve reconciliation obligations across signal expiry while preventing resubmission" in {
      val reconcileOpen = pending(TradeAction.OpenLong).toReconcile
      val reconcileFlip = pending(TradeAction.FlipToShort).toReconcile
      reconcileOpen.needsReconciliation mustBe true
      reconcileOpen.blocksRuleEvaluation mustBe true
      reconcileOpen.onSignalExpired mustBe Some(reconcileOpen)
      reconcileOpen.validFor(Some(candleTime), Some(3L)) mustBe None
      reconcileOpen.withoutEntry mustBe None

      reconcileFlip.needsReconciliation mustBe true
      reconcileFlip.hasExit mustBe true
      reconcileFlip.blocksRuleEvaluation mustBe true
      reconcileFlip.onSignalExpired mustBe Some(reconcileFlip)
      reconcileFlip.validFor(Some(candleTime), Some(3L)) mustBe None
      reconcileFlip.withoutEntry mustBe Some(closeOf(TradeAction.FlipToShort))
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
