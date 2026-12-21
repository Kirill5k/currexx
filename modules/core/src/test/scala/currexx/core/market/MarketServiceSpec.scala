package currexx.core.market

import cats.MonadThrow
import cats.data.NonEmptyList
import cats.effect.{IO, Ref}
import cats.syntax.foldable.*
import currexx.core.MockActionDispatcher
import currexx.core.common.action.Action
import currexx.core.fixtures.Processing
import currexx.core.fixtures.{Markets, Settings, Signals, Trades, Users}
import currexx.core.market.db.MarketStateRepository
import currexx.core.signal.SignalBatch
import currexx.core.settings.{StrategyConfiguration, StrategyRuntime}
import currexx.core.settings.db.SettingsRepository
import currexx.core.trade.{
  BrokerPosition,
  EntrySignal,
  ExitGuard,
  OrderTrigger,
  PendingOrder,
  PendingSettlement,
  TradeAction,
  TradeOrderPlacement
}
import currexx.domain.market.{CurrencyPair, Interval, OrderExecution, TradeOrder}
import currexx.domain.signal.{Condition, Direction, Indicator, ValueRole, ValueSource, ValueTransformation}
import currexx.domain.user.UserId
import kirill5k.common.cats.Clock
import kirill5k.common.cats.test.IOWordSpec
import kirill5k.common.syntax.time.*
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

import scala.concurrent.duration.*

class MarketServiceSpec extends IOWordSpec {
  given Logger[IO] = Slf4jLogger.getLogger[IO]
  given Clock[IO]  = Clock.mock[IO](Markets.ts)

  private val requestedAt = Markets.ts.minusSeconds(120)
  private val candleTime  = Markets.ts.minusSeconds(3600)
  // The state as the rules saw it when they signalled the pending order
  private val signalling = Markets.state.copy(lastTimeStateCandle = Some(candleTime), configRevision = Some(3L))
  private val exitGuard  = ExitGuard(NonEmptyList.one("43"), Some(BigDecimal("1.29")))

  private def entrySignal(side: TradeOrder.Position): EntrySignal =
    EntrySignal(side, Some(candleTime), Some(3L))

  private def pending(action: TradeAction): PendingOrder = action match
    case TradeAction.ClosePosition => PendingOrder.Close(requestedAt, Trades.account, exitGuard)
    case TradeAction.OpenLong      => PendingOrder.Open(requestedAt, Trades.account, entrySignal(TradeOrder.Position.Buy))
    case TradeAction.OpenShort     => PendingOrder.Open(requestedAt, Trades.account, entrySignal(TradeOrder.Position.Sell))
    case TradeAction.FlipToLong    => PendingOrder.Flip(requestedAt, Trades.account, exitGuard, entrySignal(TradeOrder.Position.Buy))
    case TradeAction.FlipToShort   => PendingOrder.Flip(requestedAt, Trades.account, exitGuard, entrySignal(TradeOrder.Position.Sell))

  // The close that is left of a flip: it is still recorded as the flip when it is sent
  private def closeOf(flip: TradeAction): PendingOrder =
    PendingOrder.Close(requestedAt, Trades.account, exitGuard, Some(OrderTrigger(flip, Some(candleTime), Some(3L))))

  "A MarketService" when {
    "clearState" should {
      "delete all existing market states and close orders" in {
        val (stateRepo, disp) = mocks
        when(stateRepo.deleteAll(any[UserId])).thenReturnUnit

        val result = for
          svc   <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          state <- svc.clearState(Users.uid, true)
        yield state

        result.asserting { res =>
          verify(stateRepo).deleteAll(Users.uid)
          disp.submittedActions mustBe List(Action.CloseAllOpenOrders(Users.uid))
          res mustBe ()
        }
      }

      "delete all existing market states without closing orders" in {
        val (stateRepo, disp) = mocks
        when(stateRepo.deleteAll(any[UserId])).thenReturnUnit

        val result = for
          svc   <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          state <- svc.clearState(Users.uid, false)
        yield state

        result.asserting { res =>
          verify(stateRepo).deleteAll(Users.uid)
          disp.submittedActions mustBe empty
          res mustBe ()
        }
      }

      "delete existing market for a single currency" in {
        val (stateRepo, disp) = mocks
        when(stateRepo.delete(any[UserId], any[CurrencyPair])).thenReturnUnit

        val result = for
          svc   <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          state <- svc.clearState(Users.uid, Markets.gbpeur, true)
        yield state

        result.asserting { res =>
          verify(stateRepo).delete(Users.uid, Markets.gbpeur)
          disp.submittedActions mustBe List(Action.CloseOpenOrders(Users.uid, Markets.gbpeur))
          res mustBe ()
        }
      }
    }

    "getState" should {
      "return state of all traded currencies" in {
        val (stateRepo, disp) = mocks
        when(stateRepo.getAll(any[UserId])).thenReturnIO(List(Markets.state))

        val result = for
          svc   <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          state <- svc.getState(Users.uid)
        yield state

        result.asserting { res =>
          verify(stateRepo).getAll(Users.uid)
          disp.submittedActions mustBe empty
          res mustBe List(Markets.state)
        }
      }
    }

    "processTradeOrderPlacement" should {
      val openedAt = Markets.ts.minusSeconds(600)
      val filledAt = Trades.execution.time
      val longAt   = (price: String, tradeIds: Option[List[String]]) =>
        Some(PositionState(TradeOrder.Position.Buy, openedAt, Some(BigDecimal(price)), tradeIds))
      val shortAt = (price: String, tradeIds: Option[List[String]]) =>
        Some(PositionState(TradeOrder.Position.Sell, openedAt, Some(BigDecimal(price)), tradeIds))
      val long  = (price: String, tradeIds: List[String]) => Some(BrokerPosition.Open(TradeOrder.Position.Buy, BigDecimal(price), tradeIds))
      val short =
        (price: String, tradeIds: List[String]) => Some(BrokerPosition.Open(TradeOrder.Position.Sell, BigDecimal(price), tradeIds))
      val execution = List(Trades.execution)

      def placeEntry(
          current: Option[PositionState],
          executions: List[OrderExecution],
          brokerPosition: Option[BrokerPosition],
          lastPlacement: Option[PlacementMark] = None
      ) = {
        val (stateRepo, disp) = mocks
        val placement         = Trades.order.copy(executions = executions, brokerPosition = brokerPosition)
        val state             = Markets.state.copy(currentPosition = current, lastPlacement = lastPlacement)
        when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnSome(state)
        when(stateRepo.save(any[MarketState])).thenReturnIO(true)

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.processTradeOrderPlacement(placement, PendingSettlement.Direct)
        yield ()
        result.map { _ =>
          verify(stateRepo).find(Users.uid, Markets.gbpeur)
          disp.submittedActions mustBe empty
          (stateRepo, state, PlacementMark.from(placement))
        }
      }

      List[(String, Option[PositionState], List[OrderExecution], Option[BrokerPosition], Option[PositionState])](
        (
          "open the position at the broker's entry price and the time it filled",
          None,
          execution,
          long("1.15", List("43")),
          Some(PositionState(TradeOrder.Position.Buy, filledAt, Some(BigDecimal("1.15")), Some(List("43"))))
        ),
        (
          "open a position without an entry price when the broker's position is unknown after the fill",
          None,
          execution,
          Some(BrokerPosition.Unknown),
          Some(PositionState(TradeOrder.Position.Buy, filledAt, None, Some(List("43"))))
        ),
        (
          "open a position without an entry price while its entry is pending",
          None,
          Nil,
          None,
          Some(PositionState(TradeOrder.Position.Buy, Trades.ts))
        ),
        (
          "take the broker's entry price after adding to a position, keeping when it opened",
          longAt("1.10", Some(List("40"))),
          execution,
          long("1.15", List("40", "43")),
          longAt("1.15", Some(List("40", "43")))
        ),
        (
          "take the broker's entry price after adding to a legacy position without stored trade IDs, keeping when it opened",
          longAt("1.10", None),
          execution,
          long("1.15", List("40", "43")),
          longAt("1.15", Some(List("40", "43")))
        ),
        (
          "reset openedAt when a same-side entry replaces a legacy position whose broker trade list contains only the new fill",
          longAt("1.10", None),
          execution,
          long("1.15", List("43")),
          Some(PositionState(TradeOrder.Position.Buy, filledAt, Some(BigDecimal("1.15")), Some(List("43"))))
        ),
        (
          "drop the entry price after adding to a position when the broker's position is unknown",
          longAt("1.10", Some(List("40"))),
          Nil,
          Some(BrokerPosition.Unknown),
          Some(PositionState(TradeOrder.Position.Buy, openedAt, None, Some(List("40")), Some(UnconfirmedFill(Trades.ts, Nil))))
        ),
        (
          "keep previous and new trade IDs separate until the broker confirms a same-side fill",
          longAt("1.10", Some(List("2"))),
          List(Trades.execution.copy(time = Trades.ts.plusSeconds(20), transactionId = "20", tradeIds = List("20"))),
          Some(BrokerPosition.Unknown),
          Some(
            PositionState(
              TradeOrder.Position.Buy,
              openedAt,
              None,
              Some(List("2")),
              Some(UnconfirmedFill(Trades.ts.plusSeconds(20), List("20")))
            )
          )
        ),
        (
          "replace a position on the opposite side",
          shortAt("1.10", Some(List("40"))),
          execution,
          long("1.15", List("43")),
          Some(PositionState(TradeOrder.Position.Buy, filledAt, Some(BigDecimal("1.15")), Some(List("43"))))
        ),
        (
          "clear a position that the entry closed at the broker",
          shortAt("1.10", Some(List("40"))),
          execution,
          Some(BrokerPosition.Flat),
          None
        )
      ).foreach { case (description, current, executions, brokerPosition, expected) =>
        description in placeEntry(current, executions, brokerPosition).asserting { (stateRepo, state, mark) =>
          verify(stateRepo).save(state.copy(currentPosition = expected, lastPlacement = Some(mark)))
          succeed
        }
      }

      List[(String, Option[PositionState], List[OrderExecution], Option[BrokerPosition])](
        ("a replayed fill", longAt("1.15", Some(List("43"))), execution, long("1.15", List("43"))),
        (
          "an entry that only reduces the opposite side at the broker",
          shortAt("1.10", Some(List("40"))),
          execution,
          short("1.10", List("40"))
        ),
        ("an entry on the same side that is pending", longAt("1.10", Some(List("40"))), Nil, None)
      ).foreach { case (description, current, executions, brokerPosition) =>
        val mark = PlacementMark.from(Trades.order.copy(executions = executions, brokerPosition = brokerPosition))
        s"leave the position unchanged by $description" in placeEntry(current, executions, brokerPosition, Some(mark)).asserting {
          (stateRepo, _, _) =>
            verifyNoMoreInteractions(stateRepo)
            succeed
        }
      }

      val exit     = Trades.order.copy(order = TradeOrder.Exit(Markets.gbpeur, Some(BigDecimal(1.3))))
      val exitMark = PlacementMark.from(exit)

      "clear the position and record the placement mark on exit" in {
        val (stateRepo, disp) = mocks
        when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnSome(Markets.state)
        when(stateRepo.save(any[MarketState])).thenReturnIO(true)

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.processTradeOrderPlacement(exit, PendingSettlement.Direct)
        yield ()

        result.asserting { _ =>
          verify(stateRepo).save(Markets.state.copy(currentPosition = None, lastPlacement = Some(exitMark)))
          disp.submittedActions mustBe empty
        }
      }

      "record the placement mark on a flat state and ignore a delayed earlier entry" in {
        val (stateRepo, disp) = mocks
        val flat              = Markets.state.copy(currentPosition = None)
        val closed            = flat.copy(lastPlacement = Some(exitMark))
        val delayedEntry      = Trades.order.copy(
          time = exit.time.minusSeconds(5),
          executions = List(Trades.execution.copy(time = exit.time.minusSeconds(4), transactionId = "41", tradeIds = List("41"))),
          brokerPosition = long("1.15", List("41"))
        )
        val laterEntry = Trades.order.copy(
          time = exit.time.plusSeconds(5),
          executions = List(Trades.execution.copy(time = exit.time.plusSeconds(6), transactionId = "45", tradeIds = List("45"))),
          brokerPosition = long("1.16", List("45"))
        )
        when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturn(IO.pure(Some(flat)), IO.pure(Some(closed)), IO.pure(Some(closed)))
        when(stateRepo.save(any[MarketState])).thenReturnIO(true)

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.processTradeOrderPlacement(exit, PendingSettlement.Direct)
          _   <- svc.processTradeOrderPlacement(delayedEntry, PendingSettlement.Direct)
          _   <- svc.processTradeOrderPlacement(laterEntry, PendingSettlement.Direct)
        yield ()

        result.asserting { _ =>
          verify(stateRepo).save(closed)
          verify(stateRepo).save(
            closed.copy(
              currentPosition =
                Some(PositionState(TradeOrder.Position.Buy, exit.time.plusSeconds(6), Some(BigDecimal("1.16")), Some(List("45")))),
              lastPlacement = Some(PlacementMark.from(laterEntry))
            )
          )
          verify(stateRepo, times(2)).save(any[MarketState])
          disp.submittedActions mustBe empty
        }
      }

      "record a normal exit on an absent state so a delayed earlier entry cannot restore a closed position" in {
        val (stateRepo, disp) = mocks
        val t                 = Trades.ts
        val normalExit        = exit.copy(
          time = t.plusSeconds(10),
          executions = List(Trades.execution.copy(time = t.plusSeconds(10), transactionId = "11", tradeIds = List("10")))
        )
        val delayedEntry = Trades.order.copy(
          time = t.plusSeconds(5),
          executions = List(Trades.execution.copy(time = t.plusSeconds(5), transactionId = "10", tradeIds = List("10"))),
          brokerPosition = long("1.10", List("10"))
        )
        val stored = scala.collection.mutable.Map.empty[CurrencyPair, MarketState]
        when(stateRepo.find(Users.uid, Markets.gbpeur)).thenAnswer(_ => IO.pure(stored.get(Markets.gbpeur)))
        when(stateRepo.save(any[MarketState])).thenAnswer { inv =>
          val saved = inv.getArgument[MarketState](0)
          stored.update(saved.currencyPair, saved)
          IO.pure(true)
        }

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.processTradeOrderPlacement(normalExit, PendingSettlement.Direct)
          _   <- svc.processTradeOrderPlacement(delayedEntry, PendingSettlement.Direct)
        yield stored.get(Markets.gbpeur)

        result.asserting { finalState =>
          finalState.flatMap(_.currentPosition) mustBe None
          finalState.flatMap(_.lastPlacement) mustBe Some(PlacementMark.from(normalExit))
        }
      }

      List(
        ("a confirmed reopening", long("1.12", List("12")), List("12"), 20L),
        ("a reopening confirmed later", Some(BrokerPosition.Unknown), List("12"), 20L),
        ("an increase confirmed later", Some(BrokerPosition.Unknown), List("10", "12"), 0L)
      ).foreach { (description, firstRead, confirmedIds, openingSecond) =>
        s"track the correct position age for $description" in {
          val (stateRepo, disp) = mocks
          val t                 = Trades.ts
          val firstBuy          = Trades.order.copy(
            time = t,
            executions = List(Trades.execution.copy(time = t, transactionId = "10", tradeIds = List("10"))),
            brokerPosition = long("1.10", List("10"))
          )
          val delayedExit = exit.copy(
            time = t.plusSeconds(11),
            executions = List(Trades.execution.copy(time = t.plusSeconds(11), transactionId = "11", tradeIds = List("10")))
          )
          val secondBuy = Trades.order.copy(
            time = t.plusSeconds(20),
            executions = List(Trades.execution.copy(time = t.plusSeconds(20), transactionId = "12", tradeIds = List("12"))),
            brokerPosition = firstRead
          )
          val stored = scala.collection.mutable.Map[CurrencyPair, MarketState](Markets.gbpeur -> Markets.state.copy(currentPosition = None))
          when(stateRepo.find(Users.uid, Markets.gbpeur)).thenAnswer(_ => IO.pure(stored.get(Markets.gbpeur)))
          when(stateRepo.save(any[MarketState])).thenAnswer { inv =>
            val saved = inv.getArgument[MarketState](0)
            stored.update(saved.currencyPair, saved)
            IO.pure(true)
          }

          val result = for
            svc       <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
            _         <- svc.processTradeOrderPlacement(firstBuy, PendingSettlement.Direct)
            _         <- svc.processTradeOrderPlacement(secondBuy, PendingSettlement.Direct)
            _         <- IO.whenA(openingSecond > 0)(svc.processTradeOrderPlacement(delayedExit, PendingSettlement.Direct))
            confirmed <- svc.reconcileEntryPrice(
              stored(Markets.gbpeur),
              BrokerPosition.Open(TradeOrder.Position.Buy, BigDecimal("1.12"), confirmedIds)
            )
          yield confirmed

          result.asserting { finalState =>
            finalState.currentPosition mustBe Some(
              PositionState(TradeOrder.Position.Buy, t.plusSeconds(openingSecond), Some(BigDecimal("1.12")), Some(confirmedIds))
            )
            finalState.lastPlacement mustBe Some(PlacementMark(t.plusSeconds(20), Some(12L)))
            val ageCheck = currexx.core.trade.Rule.findTriggeredAction(
              List(currexx.core.trade.Rule(TradeAction.ClosePosition, currexx.core.trade.Rule.Condition.PositionOpenFor(15.seconds))),
              finalState.copy(lastUpdatedAt = t.plusSeconds(21)),
              MarketProfile()
            )
            ageCheck mustBe Option.when(openingSecond == 0)(TradeAction.ClosePosition)
          }
        }
      }

      "keep a reversal position when a delayed earlier entry placement arrives" in {
        val (stateRepo, disp) = mocks
        val t                 = Trades.ts
        val reversalSell      = Trades.order.copy(
          order = TradeOrder.Enter(TradeOrder.Position.Sell, Markets.gbpeur, BigDecimal("1.20"), BigDecimal("0.1")),
          time = t.plusSeconds(20),
          executions = List(Trades.execution.copy(time = t.plusSeconds(20), transactionId = "20", tradeIds = List("20"))),
          brokerPosition = short("1.20", List("20"))
        )
        val delayedBuy = Trades.order.copy(
          time = t.plusSeconds(2),
          executions = List(Trades.execution.copy(time = t.plusSeconds(2), transactionId = "2", tradeIds = List("2"))),
          brokerPosition = long("1.10", List("2"))
        )
        val stored = scala.collection.mutable.Map[CurrencyPair, MarketState](Markets.gbpeur -> Markets.state.copy(currentPosition = None))
        when(stateRepo.find(Users.uid, Markets.gbpeur)).thenAnswer(_ => IO.pure(stored.get(Markets.gbpeur)))
        when(stateRepo.save(any[MarketState])).thenAnswer { inv =>
          val saved = inv.getArgument[MarketState](0)
          stored.update(saved.currencyPair, saved)
          IO.pure(true)
        }

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.processTradeOrderPlacement(reversalSell, PendingSettlement.Direct)
          _   <- svc.processTradeOrderPlacement(delayedBuy, PendingSettlement.Direct)
        yield stored(Markets.gbpeur)

        result.asserting { finalState =>
          finalState.currentPosition mustBe Some(
            PositionState(TradeOrder.Position.Sell, t.plusSeconds(20), Some(BigDecimal("1.20")), Some(List("20")))
          )
          finalState.lastPlacement mustBe Some(PlacementMark(t.plusSeconds(20), Some(20L)))
        }
      }

      "close a position whose openedAt was shifted forward across a weekend closure" in {
        val (stateRepo, disp) = mocks
        val fridayEntry       = Trades.ts
        val mondayExit        = exit.copy(
          time = fridayEntry.plusSeconds(4 * 3600),
          executions = List(Trades.execution.copy(time = fridayEntry.plusSeconds(4 * 3600), transactionId = "44"))
        )
        val shiftedState = Markets.state.copy(
          currentPosition = Some(PositionState(TradeOrder.Position.Buy, fridayEntry.plusSeconds(71 * 3600), Some(BigDecimal("1.15")))),
          lastPlacement = Some(PlacementMark(fridayEntry, Some(43L)))
        )
        when(stateRepo.find(Users.uid, Markets.gbpeur)).thenReturnSome(shiftedState)
        when(stateRepo.save(any[MarketState])).thenReturnIO(true)

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.processTradeOrderPlacement(mondayExit, PendingSettlement.Direct)
        yield ()

        result.asserting { _ =>
          verify(stateRepo).save(shiftedState.copy(currentPosition = None, lastPlacement = Some(PlacementMark.from(mondayExit))))
          succeed
        }
      }

      "create a flat market state when a close placement arrives for a missing state" in {
        val (stateRepo, disp) = mocks
        when(stateRepo.find(Users.uid, Markets.gbpeur)).thenReturnNone
        when(stateRepo.save(any[MarketState])).thenReturnIO(true)

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.processTradeOrderPlacement(exit, PendingSettlement.Direct)
        yield ()

        result.asserting { _ =>
          verify(stateRepo).find(Users.uid, Markets.gbpeur)
          verify(stateRepo).save(MarketState.initial(Users.uid, Markets.gbpeur, Markets.ts).copy(lastPlacement = Some(exitMark)))
          disp.submittedActions mustBe empty
        }
      }

      "leave a flat state unchanged by an exit that is not newer than the last recorded placement" in {
        val (stateRepo, disp) = mocks
        when(stateRepo.find(any[UserId], any[CurrencyPair]))
          .thenReturnSome(Markets.state.copy(currentPosition = None, lastPlacement = Some(exitMark)))

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.processTradeOrderPlacement(exit, PendingSettlement.Direct)
        yield ()

        result.asserting { _ =>
          verify(stateRepo).find(Users.uid, Markets.gbpeur)
          verifyNoMoreInteractions(stateRepo)
          disp.submittedActions mustBe empty
        }
      }

      val filled     = Trades.order.copy(executions = execution, brokerPosition = long("1.15", List("43")))
      val filledMark = PlacementMark.from(filled)
      val bought     = Some(PositionState(TradeOrder.Position.Buy, filledAt, Some(BigDecimal("1.15")), Some(List("43"))))

      List[(String, TradeOrderPlacement, Option[PositionState], TradeAction, Option[PositionState], PlacementMark)](
        ("an entry that changes the position", filled, shortAt("1.10", Some(List("40"))), TradeAction.FlipToLong, bought, filledMark),
        (
          "an entry that leaves the position as it was",
          filled,
          longAt("1.15", Some(List("43"))),
          TradeAction.FlipToLong,
          longAt("1.15", Some(List("43"))),
          filledMark
        ),
        ("an exit that clears the position", exit, longAt("1.15", Some(List("43"))), TradeAction.ClosePosition, None, exitMark),
        ("an exit that finds the position already cleared", exit, None, TradeAction.ClosePosition, None, exitMark)
      ).foreach { case (description, placement, current, action, expected, mark) =>
        s"settle the pending order in the write that applies $description made for it" in {
          val (stateRepo, disp) = mocks
          val state             = Markets.state.copy(currentPosition = current, pendingOrder = Some(pending(action)))
          when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnSome(state)
          when(stateRepo.save(any[MarketState])).thenReturnIO(true)

          val result = for
            svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
            _   <- svc.processTradeOrderPlacement(placement, PendingSettlement.Settled(requestedAt))
          yield ()

          result.asserting { _ =>
            verify(stateRepo).save(state.copy(currentPosition = expected, pendingOrder = None, lastPlacement = Some(mark)))
            verify(stateRepo, times(1)).save(any[MarketState])
            disp.submittedActions mustBe empty
          }
        }
      }

      // A placement that is delivered late must not remove an exit that was requested after it was made
      List[(String, TradeOrderPlacement, PendingSettlement, Option[PositionState], PlacementMark)](
        ("an entry that was not made for it", filled, PendingSettlement.Direct, bought, filledMark),
        (
          "an entry that was made for another pending order",
          filled,
          PendingSettlement.Settled(requestedAt.minusSeconds(60)),
          bought,
          filledMark
        ),
        ("an exit that was not made for it", exit, PendingSettlement.Direct, None, exitMark),
        (
          "an exit that was made for another pending order",
          exit,
          PendingSettlement.Settled(requestedAt.minusSeconds(60)),
          None,
          exitMark
        )
      ).foreach { case (description, placement, settlement, expected, mark) =>
        s"keep the pending order when applying $description" in {
          val (stateRepo, disp) = mocks
          val state             =
            Markets.state.copy(currentPosition = shortAt("1.10", Some(List("40"))), pendingOrder = Some(pending(TradeAction.ClosePosition)))
          when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnSome(state)
          when(stateRepo.save(any[MarketState])).thenReturnIO(true)

          val result = for
            svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
            _   <- svc.processTradeOrderPlacement(placement, settlement)
          yield ()

          result.asserting { _ =>
            verify(stateRepo).save(state.copy(currentPosition = expected, lastPlacement = Some(mark)))
            verify(stateRepo, times(1)).save(any[MarketState])
            disp.submittedActions mustBe empty
          }
        }
      }

      "apply the placement to the latest state when the state changes while it is being applied" in {
        val (stateRepo, disp) = mocks
        val read              = Markets.state.copy(version = Some(1))
        val latest            = Markets.state.copy(version = Some(2), pendingOrder = Some(pending(TradeAction.ClosePosition)))
        when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturn(IO.pure(Some(read)), IO.pure(Some(latest)))
        when(stateRepo.save(any[MarketState])).thenReturn(IO.pure(false), IO.pure(true))

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.processTradeOrderPlacement(exit, PendingSettlement.Direct)
        yield ()

        result.asserting { _ =>
          verify(stateRepo).save(read.copy(currentPosition = None, lastPlacement = Some(exitMark)))
          verify(stateRepo).save(latest.copy(currentPosition = None, lastPlacement = Some(exitMark)))
          disp.submittedActions mustBe empty
        }
      }
    }

    "storePendingOrder" should {
      "store the order on the state and start its retries" in {
        val (stateRepo, disp) = mocks
        when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnSome(Markets.state)
        when(stateRepo.save(any[MarketState])).thenReturnIO(true)

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.storePendingOrder(Users.uid, Markets.gbpeur, pending(TradeAction.ClosePosition))
        yield ()

        result.asserting { _ =>
          verify(stateRepo).save(Markets.state.copy(pendingOrder = Some(pending(TradeAction.ClosePosition))))
          disp.submittedActions mustBe List(Action.RetryPendingOrder(Users.uid, Markets.gbpeur, requestedAt, 1))
        }
      }

      "create the state for a pair that has none yet" in {
        val (stateRepo, disp) = mocks
        when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnNone
        when(stateRepo.save(any[MarketState])).thenReturnIO(true)

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.storePendingOrder(Users.uid, Markets.gbpeur, pending(TradeAction.ClosePosition))
        yield ()

        result.asserting { _ =>
          val created = MarketState.initial(Users.uid, Markets.gbpeur, Markets.ts)
          verify(stateRepo).save(created.copy(pendingOrder = Some(pending(TradeAction.ClosePosition))))
          disp.submittedActions mustBe List(Action.RetryPendingOrder(Users.uid, Markets.gbpeur, requestedAt, 1))
        }
      }

      "name the order in its retries by the time the database keeps, which has no more than milliseconds" in {
        val (stateRepo, disp) = mocks
        val precise           = pending(TradeAction.ClosePosition).at(requestedAt.plusNanos(123456789))
        val stored            = precise.at(requestedAt.plusMillis(123))
        when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnSome(Markets.state)
        when(stateRepo.save(any[MarketState])).thenReturnIO(true)

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.storePendingOrder(Users.uid, Markets.gbpeur, precise)
        yield ()

        result.asserting { _ =>
          verify(stateRepo).save(Markets.state.copy(pendingOrder = Some(stored)))
          disp.submittedActions mustBe List(Action.RetryPendingOrder(Users.uid, Markets.gbpeur, stored.requestedAt, 1))
        }
      }

      "leave an order that already covers the request, and its retries, as they are" in {
        val (stateRepo, disp) = mocks
        val held              = Markets.state.copy(pendingOrder = Some(pending(TradeAction.ClosePosition)))
        val repeated          = pending(TradeAction.ClosePosition).at(requestedAt.plusSeconds(300))
        when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnSome(held)

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.storePendingOrder(Users.uid, Markets.gbpeur, repeated)
        yield ()

        result.asserting { _ =>
          verify(stateRepo).find(Users.uid, Markets.gbpeur)
          verifyNoMoreInteractions(stateRepo)
          disp.submittedActions mustBe empty
        }
      }

      val close: PendingOrder.Close = PendingOrder.Close(requestedAt, Trades.account, exitGuard)
      val flip                      = pending(TradeAction.FlipToShort)
      val entry                     = pending(TradeAction.OpenShort)

      List(
        "a delayed flip requested before the close" -> flip.at(requestedAt.minusMillis(1)),
        "a flip requested in the same millisecond"  -> flip.at(requestedAt.plusNanos(1)),
        "a close for other trades at the same time" -> close.copy(exit = exitGuard.copy(tradeIds = NonEmptyList.one("51")))
      ).foreach { (description, request) =>
        s"not replace a pending close with $description" in {
          val (stateRepo, disp) = mocks
          when(stateRepo.find(Users.uid, Markets.gbpeur)).thenReturnSome(signalling.copy(pendingOrder = Some(close)))

          (for
            svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
            _   <- svc.storePendingOrder(Users.uid, Markets.gbpeur, request)
          yield ()).asserting { _ =>
            verify(stateRepo).find(Users.uid, Markets.gbpeur)
            verifyNoMoreInteractions(stateRepo)
            disp.submittedActions mustBe empty
          }
        }
      }

      // The write went through, but the attempt failed before the retries were dispatched.
      List(close, entry).foreach { order =>
        s"start retries without rewriting a previously stored ${order.action.print}" in {
          val (stateRepo, disp) = mocks
          val held              = signalling.copy(currentPosition = None, pendingOrder = Some(order))
          when(stateRepo.find(Users.uid, Markets.gbpeur)).thenReturnSome(held)

          (for
            svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
            _   <- svc.storePendingOrder(Users.uid, Markets.gbpeur, order)
          yield ()).asserting { _ =>
            verify(stateRepo).find(Users.uid, Markets.gbpeur)
            verifyNoMoreInteractions(stateRepo)
            disp.submittedActions mustBe List(Action.RetryPendingOrder(Users.uid, Markets.gbpeur, requestedAt, 1))
          }
        }
      }

      List[(String, PendingOrder, PendingOrder)](
        ("for another action", pending(TradeAction.OpenLong), close),
        ("for other trades", close, close.copy(exit = exitGuard.copy(tradeIds = NonEmptyList.one("51")))),
        ("on another account", close, close.copy(account = Trades.account.copy(id = "another")))
      ).foreach { case (description, heldOrder, requested) =>
        s"replace an order $description and start the retries of the new one" in {
          val (stateRepo, disp) = mocks
          val held              = signalling.copy(pendingOrder = Some(heldOrder))
          val replacement       = requested.at(requestedAt.plusSeconds(300))
          when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnSome(held)
          when(stateRepo.save(any[MarketState])).thenReturnIO(true)

          val result = for
            svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
            _   <- svc.storePendingOrder(Users.uid, Markets.gbpeur, replacement)
          yield ()

          result.asserting { _ =>
            verify(stateRepo).save(held.copy(pendingOrder = Some(replacement)))
            disp.submittedActions mustBe List(Action.RetryPendingOrder(Users.uid, Markets.gbpeur, replacement.requestedAt, 1))
          }
        }
      }

      List(TradeAction.OpenLong, TradeAction.FlipToShort).foreach { action =>
        s"store ${action.print} while the state has the candle and the configuration that signalled it" in {
          val (stateRepo, disp) = mocks
          when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnSome(signalling)
          when(stateRepo.save(any[MarketState])).thenReturnIO(true)

          val result = for
            svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
            _   <- svc.storePendingOrder(Users.uid, Markets.gbpeur, pending(action))
          yield ()

          result.asserting { _ =>
            verify(stateRepo).save(signalling.copy(pendingOrder = Some(pending(action))))
            disp.submittedActions mustBe List(Action.RetryPendingOrder(Users.uid, Markets.gbpeur, requestedAt, 1))
          }
        }
      }

      // The request is delivered after the evaluation that made it, by which time the state may have moved on
      List[(String, MarketState)](
        ("has a newer candle", signalling.copy(lastTimeStateCandle = Some(candleTime.plusSeconds(3600)))),
        ("has another configuration", signalling.copy(configRevision = Some(4L))),
        ("was cleared", MarketState.initial(Users.uid, Markets.gbpeur, Markets.ts))
      ).foreach { case (description, current) =>
        s"not store an entry when the state $description" in {
          val (stateRepo, disp) = mocks
          when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnSome(current)

          val result = for
            svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
            _   <- svc.storePendingOrder(Users.uid, Markets.gbpeur, pending(TradeAction.OpenLong))
          yield ()

          result.asserting { _ =>
            verify(stateRepo).find(Users.uid, Markets.gbpeur)
            verifyNoMoreInteractions(stateRepo)
            disp.submittedActions mustBe empty
          }
        }

        s"store only the exit of a flip when the state $description" in {
          val (stateRepo, disp) = mocks
          when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnSome(current)
          when(stateRepo.save(any[MarketState])).thenReturnIO(true)

          val result = for
            svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
            _   <- svc.storePendingOrder(Users.uid, Markets.gbpeur, pending(TradeAction.FlipToLong))
          yield ()

          result.asserting { _ =>
            verify(stateRepo).save(current.copy(pendingOrder = Some(closeOf(TradeAction.FlipToLong))))
            disp.submittedActions mustBe List(Action.RetryPendingOrder(Users.uid, Markets.gbpeur, requestedAt, 1))
          }
        }
      }
    }

    "discardPendingOrder" should {
      "remove the order that it names" in {
        val (stateRepo, disp) = mocks
        val held              = Markets.state.copy(pendingOrder = Some(pending(TradeAction.OpenLong)))
        when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnSome(held)
        when(stateRepo.save(any[MarketState])).thenReturnIO(true)

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.discardPendingOrder(Users.uid, Markets.gbpeur, requestedAt)
        yield ()

        result.asserting { _ =>
          verify(stateRepo).save(held.copy(pendingOrder = None))
          disp.submittedActions mustBe empty
        }
      }

      List[(String, Option[PendingOrder])](
        ("holds another order", Some(pending(TradeAction.ClosePosition).at(requestedAt.plusSeconds(300)))),
        ("holds no order", None)
      ).foreach { case (description, held) =>
        s"change nothing when the state $description" in {
          val (stateRepo, disp) = mocks
          when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnSome(Markets.state.copy(pendingOrder = held))

          val result = for
            svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
            _   <- svc.discardPendingOrder(Users.uid, Markets.gbpeur, requestedAt)
          yield ()

          result.asserting { _ =>
            verify(stateRepo).find(Users.uid, Markets.gbpeur)
            verifyNoMoreInteractions(stateRepo)
            disp.submittedActions mustBe empty
          }
        }
      }
    }

    "markForReconciliation" should {
      "convert a stored entry or flip into reconcile-only so newer candles cannot drop it" in {
        val (stateRepo, disp) = mocks
        val entry             = pending(TradeAction.OpenLong)
        val held              = Markets.state.copy(pendingOrder = Some(entry))
        when(stateRepo.find(Users.uid, Markets.gbpeur)).thenReturnSome(held)
        when(stateRepo.save(any[MarketState])).thenReturnIO(true)

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.markForReconciliation(Users.uid, Markets.gbpeur, requestedAt)
        yield ()

        result.asserting { _ =>
          verify(stateRepo).save(held.copy(pendingOrder = Some(entry.toReconcile)))
          disp.submittedActions mustBe empty
        }
      }
    }

    "resumePendingOrder" should {
      "restart the retries of an exit" in {
        val (stateRepo, disp) = mocks
        when(stateRepo.find(any[UserId], any[CurrencyPair]))
          .thenReturnSome(Markets.state.copy(pendingOrder = Some(pending(TradeAction.ClosePosition))))

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.resumePendingOrder(Users.uid, Markets.gbpeur, requestedAt)
        yield ()

        result.asserting { _ =>
          verify(stateRepo).find(Users.uid, Markets.gbpeur)
          verifyNoMoreInteractions(stateRepo)
          disp.submittedActions mustBe List(Action.RetryPendingOrder(Users.uid, Markets.gbpeur, requestedAt, 1))
        }
      }

      "reduce a flip to its exit before restarting its retries" in {
        val (stateRepo, disp) = mocks
        val flipping          = Markets.state.copy(pendingOrder = Some(pending(TradeAction.FlipToShort)))
        when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnSome(flipping)
        when(stateRepo.save(any[MarketState])).thenReturnIO(true)

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.resumePendingOrder(Users.uid, Markets.gbpeur, requestedAt)
        yield ()

        result.asserting { _ =>
          verify(stateRepo).save(flipping.copy(pendingOrder = Some(closeOf(TradeAction.FlipToShort))))
          disp.submittedActions mustBe List(Action.RetryPendingOrder(Users.uid, Markets.gbpeur, requestedAt, 1))
        }
      }

      "discard an entry" in {
        val (stateRepo, disp) = mocks
        val entering          = Markets.state.copy(pendingOrder = Some(pending(TradeAction.OpenLong)))
        when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnSome(entering)
        when(stateRepo.save(any[MarketState])).thenReturnIO(true)

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.resumePendingOrder(Users.uid, Markets.gbpeur, requestedAt)
        yield ()

        result.asserting { _ =>
          verify(stateRepo).save(entering.copy(pendingOrder = None))
          disp.submittedActions mustBe empty
        }
      }

      List[(String, Option[PendingOrder])](
        (
          "an order stored since the restart, which has retries of its own",
          Some(pending(TradeAction.FlipToShort).at(Markets.ts))
        ),
        ("no order, the listed one having been settled", None)
      ).foreach { case (description, held) =>
        s"change nothing when the state holds $description" in {
          val (stateRepo, disp) = mocks
          when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnSome(Markets.state.copy(pendingOrder = held))

          val result = for
            svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
            _   <- svc.resumePendingOrder(Users.uid, Markets.gbpeur, requestedAt)
          yield ()

          result.asserting { _ =>
            verify(stateRepo).find(Users.uid, Markets.gbpeur)
            verifyNoMoreInteractions(stateRepo)
            disp.submittedActions mustBe empty
          }
        }
      }

      "fail when the state cannot be read, so that the resume is repeated" in {
        val (stateRepo, disp) = mocks
        when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturn(IO.raiseError(new RuntimeException("state could not be read")))

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.resumePendingOrder(Users.uid, Markets.gbpeur, requestedAt)
        yield ()

        result.attempt.asserting { res =>
          res.left.map(_.getMessage) mustBe Left("state could not be read")
          disp.submittedActions mustBe empty
        }
      }
    }

    "reconcileEntryPrice" should {
      val unpriced = Markets.state.copy(
        currentPosition = Some(PositionState(TradeOrder.Position.Buy, Markets.ts)),
        version = Some(1),
        configRevision = Some(0L),
        sources = Processing.sources
      )
      val price    = BigDecimal("1.1002")
      val repaired = unpriced.copy(currentPosition = Some(PositionState(TradeOrder.Position.Buy, Markets.ts, Some(price))))

      "save the broker's entry price against the state read before the broker" in {
        val (stateRepo, disp) = mocks
        when(stateRepo.save(any[MarketState])).thenReturnIO(true)

        val result = for
          svc   <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          state <- svc.reconcileEntryPrice(unpriced, BrokerPosition.Open(TradeOrder.Position.Buy, price))
        yield state

        result.asserting { res =>
          verify(stateRepo).save(repaired)
          verifyNoMoreInteractions(stateRepo)
          disp.submittedActions mustBe empty
          res mustBe repaired
        }
      }

      "replace incomplete execution trade IDs with the complete broker trade list while preserving openedAt" in {
        val (stateRepo, disp) = mocks
        val openedAt          = Markets.ts.minusSeconds(18)
        val incomplete        = unpriced.copy(
          currentPosition = Some(PositionState(TradeOrder.Position.Buy, openedAt, None, Some(List("20"))))
        )
        val expected = incomplete.copy(
          currentPosition = Some(PositionState(TradeOrder.Position.Buy, openedAt, Some(price), Some(List("2", "20"))))
        )
        when(stateRepo.save(any[MarketState])).thenReturnIO(true)

        val result = for
          svc   <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          state <- svc.reconcileEntryPrice(incomplete, BrokerPosition.Open(TradeOrder.Position.Buy, price, List("2", "20")))
        yield state

        result.asserting { res =>
          verify(stateRepo).save(expected)
          verifyNoMoreInteractions(stateRepo)
          res mustBe expected
        }
      }

      "repair a missing price without loading or validating strategy configuration" in {
        val (stateRepo, disp) = mocks
        when(stateRepo.save(any[MarketState])).thenReturnIO(true)
        val invalid = Processing.runtime(_ => IO.raiseError(new IllegalStateException("invalid strategy")))
        (for
          service <- MarketService.make[IO](stateRepo, disp, invalid)
          result  <- service.reconcileEntryPrice(unpriced, BrokerPosition.Open(TradeOrder.Position.Buy, price))
        yield result).asserting { result =>
          result mustBe repaired
          verify(stateRepo).save(repaired)
          verifyNoMoreInteractions(stateRepo)
          disp.submittedActions mustBe empty
        }
      }

      List[(String, MarketState, BrokerPosition)](
        ("the broker's position is flat", unpriced, BrokerPosition.Flat),
        ("the broker's position is unknown", unpriced, BrokerPosition.Unknown),
        ("the broker's position is on the opposite side", unpriced, BrokerPosition.Open(TradeOrder.Position.Sell, price)),
        (
          "the entry price is already known",
          unpriced.copy(currentPosition = Some(PositionState(TradeOrder.Position.Buy, Markets.ts, Some(BigDecimal("1.2"))))),
          BrokerPosition.Open(TradeOrder.Position.Buy, price)
        ),
        ("no position is held", unpriced.copy(currentPosition = None), BrokerPosition.Open(TradeOrder.Position.Buy, price))
      ).foreach { case (description, state, brokerPosition) =>
        s"return the state as it was read when $description" in {
          val (stateRepo, disp) = mocks

          val result = for
            svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
            res <- svc.reconcileEntryPrice(state, brokerPosition)
          yield res

          result.asserting { res =>
            verifyNoInteractions(stateRepo)
            disp.submittedActions mustBe empty
            res mustBe state
          }
        }
      }

      List[(String, MarketState)](
        ("closed", unpriced.copy(currentPosition = None, version = Some(2))),
        (
          "replaced by another same-side position without a price",
          unpriced.copy(currentPosition = Some(PositionState(TradeOrder.Position.Buy, Markets.ts.plusSeconds(60))), version = Some(3))
        )
      ).foreach { case (description, latest) =>
        s"discard the broker's price when the position was $description while it was being read" in {
          val (stateRepo, disp) = mocks
          when(stateRepo.save(any[MarketState])).thenReturnIO(false)
          when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnSome(latest)

          val result = for
            svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
            res <- svc.reconcileEntryPrice(unpriced, BrokerPosition.Open(TradeOrder.Position.Buy, price))
          yield res

          result.asserting { res =>
            verify(stateRepo).save(repaired)
            verify(stateRepo).find(Users.uid, Markets.gbpeur)
            verifyNoMoreInteractions(stateRepo)
            disp.submittedActions mustBe empty
            res mustBe latest
          }
        }
      }
    }

    "processSignals" should {
      "reject batches from inactive configurations before saving state" in {
        val settings = mock[SettingsRepository[IO]]
        val states   = mock[MarketStateRepository[IO]]
        val config   = StrategyConfiguration.from(Settings.global.copy(revision = 2L)).toOption.get
        when(settings.get(Users.uid)).thenReturnIO(Settings.global.copy(revision = 2L))
        val batch    = Processing.batch(Nil).copy(revision = 2L, sources = config.sources, closureGap = Some(71.hours))
        val obsolete = List(batch.copy(revision = 1L), batch.copy(sources = Map.empty))
        when(states.find(Users.uid, Markets.gbpeur)).thenReturnSome(Markets.state)
        val dispatcher = MockActionDispatcher[IO]
        (for
          service <- MarketService.make[IO](states, dispatcher, StrategyRuntime.make(settings))
          _       <- obsolete.traverse_(service.processSignals(Users.uid, Markets.gbpeur, _))
        yield ()).asserting { _ =>
          verify(states, times(obsolete.size)).find(Users.uid, Markets.gbpeur)
          verifyNoMoreInteractions(states)
          dispatcher.submittedActions mustBe empty
        }
      }

      "recheck the configuration after an optimistic write conflict" in {
        val states  = mock[MarketStateRepository[IO]]
        val runtime = mock[StrategyRuntime[IO]]
        val batch   = Processing.batch(List(Signals.trend(Direction.Downward)))
        when(states.find(Users.uid, Markets.gbpeur)).thenReturnSome(Markets.state)
        when(runtime.load(Users.uid)).thenReturn(
          Processing.fixed.load(Users.uid),
          Processing.fixed.load(Users.uid).map(_.copy(revision = 1L))
        )
        when(states.save(any[MarketState])).thenReturnIO(false)
        val dispatcher = MockActionDispatcher[IO]
        (for
          service <- MarketService.make[IO](states, dispatcher, runtime)
          _       <- service.processSignals(Users.uid, Markets.gbpeur, batch)
        yield ()).asserting { _ =>
          verify(states, times(2)).find(Users.uid, Markets.gbpeur)
          verify(states).save(any[MarketState])
          verify(runtime, times(2)).load(Users.uid)
          dispatcher.submittedActions mustBe empty
        }
      }

      "save the updated state and evaluate rules when the profile changes" in {
        val signal            = Signals.trend(Direction.Downward)
        val (stateRepo, disp) = mocks
        when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnSome(configuredState)
        when(stateRepo.save(any[MarketState])).thenReturnIO(true)

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.processSignals(Users.uid, Markets.gbpeur, Processing.batch(List(signal)))
        yield ()

        result.asserting { _ =>
          verify(stateRepo).find(Users.uid, Markets.gbpeur)
          verify(stateRepo).save(
            configuredState.copy(
              profile = MarketProfileUpdater.update(configuredState.profile, signal),
              previousProfile = Some(configuredState.profile),
              lastCandleTime = Some(signal.time),
              lastTimeStateCandle = Some(signal.time)
            )
          )
          disp.submittedActions mustBe List(Action.ProcessMarketStateUpdate(Users.uid, Markets.gbpeur, Some(signal.time), Some(0L)))
        }
      }

      "save the candle watermark without evaluating rules when the profile is unchanged" in {
        val signal            = Signals.trend(Direction.Upward)
        val (stateRepo, disp) = mocks
        when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnSome(configuredState)
        when(stateRepo.save(any[MarketState])).thenReturnIO(true)

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.processSignals(Users.uid, Markets.gbpeur, Processing.batch(List(signal)))
        yield ()

        result.asserting { _ =>
          verify(stateRepo).save(configuredState.copy(lastCandleTime = Some(signal.time), lastTimeStateCandle = Some(signal.time)))
          disp.submittedActions mustBe empty
        }
      }

      "skip older and repeated candles without saving" in {
        val candleTime        = Markets.ts.plus(2.hours)
        val (stateRepo, disp) = mocks
        when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnSome(configuredState.copy(lastCandleTime = Some(candleTime)))

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.processSignals(
            Users.uid,
            Markets.gbpeur,
            Processing.batch(List(Signals.trend(Direction.Downward, time = candleTime.minus(1.hour))))
          )
          _ <- svc.processSignals(Users.uid, Markets.gbpeur, Processing.batch(List(Signals.trend(Direction.Downward, time = candleTime))))
        yield ()

        result.asserting { _ =>
          verify(stateRepo, times(2)).find(Users.uid, Markets.gbpeur)
          verifyNoMoreInteractions(stateRepo)
          disp.submittedActions mustBe empty
        }
      }

      "create the state when it does not exist yet" in {
        val signal            = Signals.trend(Direction.Downward)
        val (stateRepo, disp) = mocks
        when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnNone
        when(stateRepo.save(any[MarketState])).thenReturnIO(true)

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.processSignals(Users.uid, Markets.gbpeur, Processing.batch(List(signal)))
        yield ()

        result.asserting { _ =>
          verify(stateRepo).save(
            MarketState
              .initial(Users.uid, Markets.gbpeur, Markets.ts)
              .copy(
                profile = MarketProfileUpdater.update(MarketProfile(), signal),
                previousProfile = Some(MarketProfile()),
                configRevision = Some(0L),
                sources = Processing.sources,
                interval = Some(Interval.H1),
                lastCandleTime = Some(signal.time),
                lastTimeStateCandle = Some(signal.time)
              )
          )
          disp.submittedActions mustBe List(Action.ProcessMarketStateUpdate(Users.uid, Markets.gbpeur, Some(signal.time), Some(0L)))
        }
      }

      "reload and recompute from the latest state after a version conflict" in {
        val olderTime  = Markets.ts.plus(1.hour)
        val candleTime = Markets.ts.plus(2.hours)
        val committed  =
          configuredState.copy(
            profile = MarketProfileUpdater.update(configuredState.profile, Signals.trend(Direction.Downward, time = olderTime)),
            version = Some(1)
          )
        val signal = Signals.make(Users.uid, candleTime, Markets.gbpeur, Condition.ValueUpdated(ValueRole.Price, BigDecimal("1.25")))
        val (stateRepo, disp) = mocks
        when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturn(IO.pure(Some(configuredState)), IO.pure(Some(committed)))
        when(stateRepo.save(any[MarketState])).thenReturn(IO.pure(false), IO.pure(true))

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.processSignals(Users.uid, Markets.gbpeur, Processing.batch(List(signal)))
        yield ()

        result.asserting { _ =>
          verify(stateRepo).save(
            configuredState.copy(
              profile = MarketProfileUpdater.update(configuredState.profile, signal),
              previousProfile = Some(configuredState.profile),
              lastCandleTime = Some(candleTime),
              lastTimeStateCandle = Some(candleTime)
            )
          )
          verify(stateRepo).save(
            committed.copy(
              profile = MarketProfileUpdater.update(committed.profile, signal),
              previousProfile = Some(committed.profile),
              lastCandleTime = Some(candleTime),
              lastTimeStateCandle = Some(candleTime)
            )
          )
          disp.submittedActions mustBe List(Action.ProcessMarketStateUpdate(Users.uid, Markets.gbpeur, Some(candleTime), Some(0L)))
        }
      }

      "stop after a bounded number of conflicting attempts" in {
        val (stateRepo, disp) = mocks
        when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnSome(configuredState)
        when(stateRepo.save(any[MarketState])).thenReturnIO(false)

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          res <- svc.processSignals(Users.uid, Markets.gbpeur, Processing.batch(List(Signals.trend(Direction.Downward)))).attempt
        yield res

        result.asserting { res =>
          res.left.map(_.getClass) mustBe Left(classOf[IllegalStateException])
          verify(stateRepo, times(5)).find(Users.uid, Markets.gbpeur)
          verify(stateRepo, times(5)).save(any[MarketState])
          disp.submittedActions mustBe empty
        }
      }

      "log the configuration guard's reason even when the rejected batch is empty" in {
        val underlying        = summon[Logger[IO]]
        val (stateRepo, disp) = mocks
        when(stateRepo.find(Users.uid, Markets.gbpeur)).thenReturnSome(configuredState)
        (for
          messages <- Ref.of[IO, List[String]](Nil)
          logger = new Logger[IO]:
            export underlying.{debug, error, trace, warn}
            def info(message: => String): IO[Unit]               = messages.update(_ :+ message)
            def info(t: Throwable)(message: => String): IO[Unit] = info(message)
          service <- MarketService.make[IO](stateRepo, disp, Processing.fixed)(using
            MonadThrow[IO],
            summon[Clock[IO]],
            logger
          )
          _      <- service.processSignals(Users.uid, Markets.gbpeur, Processing.batch(Nil).copy(revision = 1L))
          logged <- messages.get
        yield logged).asserting { messages =>
          messages mustBe List(
            s"rejecting signal batch for ${Users.uid}/${Markets.gbpeur} at ${Markets.ts}: " +
              "configuration revision 1 is no longer active (0)"
          )
          verify(stateRepo).find(Users.uid, Markets.gbpeur)
          verifyNoMoreInteractions(stateRepo)
          disp.submittedActions mustBe empty
        }
      }

      "warn once with the true reason when readings are withdrawn for zero volume vs a short candle window" in {
        val underlying        = summon[Logger[IO]]
        val (stateRepo, disp) = mocks
        val regime            = Indicator.VolatilityRegimeDetection(13, ValueTransformation.SMA(30))
        val cmf               = Indicator.ValueTracking(ValueRole.Momentum, ValueSource.Close, ValueTransformation.CMF(20))
        val regimeId          = regime.resolvedId.get
        val cmfId             = cmf.resolvedId.get
        val composite         = Indicator.compositeAllOf(regime, cmf)
        val sources           = Map(regimeId -> regime, cmfId -> cmf)
        val runtime           = Processing.signals(_ => IO.pure(currexx.core.settings.SignalSettings(List(composite))))
        val initial           = Markets.state.copy(configRevision = Some(0L), interval = Some(Interval.H1), sources = sources)

        (for
          stateRef <- Ref.of[IO, MarketState](initial)
          warnings <- Ref.of[IO, List[String]](Nil)
          _ = when(stateRepo.find(Users.uid, Markets.gbpeur)).thenAnswer(_ => stateRef.get.map(Some(_)))
          _ = when(stateRepo.save(any[MarketState])).thenAnswer { call =>
            stateRef.set(call.getArgument[MarketState](0)).as(true)
          }
          logger = new Logger[IO]:
            export underlying.{debug, error, info, trace}
            def warn(message: => String): IO[Unit]               = warnings.update(_ :+ message)
            def warn(t: Throwable)(message: => String): IO[Unit] = warn(message)
          service <- MarketService.make[IO](stateRepo, disp, runtime)(using MonadThrow[IO], summon[Clock[IO]], logger)
          t1 = Markets.ts
          t2 = Markets.ts.plus(1.hour)
          t3 = Markets.ts.plus(2.hours)
          t4 = Markets.ts.plus(3.hours)
          t5 = Markets.ts.plus(4.hours)
          // Regime inside an All composite with a volume child withdrawn because of zero volume, NOT a short window.
          zeroVolBatch = SignalBatch(
            interval = Interval.H1,
            revision = 0L,
            candleTime = t1,
            closureGap = None,
            sources = sources,
            signals = Nil,
            missingVolume = Set(regimeId, cmfId)
          )
          _ <- service.processSignals(Users.uid, Markets.gbpeur, zeroVolBatch)
          _ <- service.processSignals(Users.uid, Markets.gbpeur, zeroVolBatch.copy(candleTime = t2))
          // Volume returns and regime is read again, clearing unreadable.
          restoredBatch = SignalBatch(
            interval = Interval.H1,
            revision = 0L,
            candleTime = t3,
            closureGap = None,
            sources = sources,
            signals = List(
              currexx.core.signal.Signal(
                Users.uid,
                Markets.gbpeur,
                Interval.H1,
                Condition.VolatilityLevel(currexx.domain.signal.VolatilityRegime.Low),
                regime,
                t3
              )
            )
          )
          _ <- service.processSignals(Users.uid, Markets.gbpeur, restoredBatch)
          // Now the candle window itself is too short; warns once with the required candle count.
          shortBatch = SignalBatch(
            interval = Interval.H1,
            revision = 0L,
            candleTime = t4,
            closureGap = None,
            sources = sources,
            signals = Nil,
            unavailable = Set(regimeId)
          )
          _      <- service.processSignals(Users.uid, Markets.gbpeur, shortBatch)
          _      <- service.processSignals(Users.uid, Markets.gbpeur, shortBatch.copy(candleTime = t5))
          logged <- warnings.get
        yield logged).asserting { messages =>
          messages must have size 2
          messages(0) must include("zero volume")
          messages(0) must include(regimeId.value)
          (messages(0) must not).include("too short")
          messages(1) must include("too short")
          messages(1) must include(s"at least ${regime.requiredCandles} candles")
        }
      }

      "advance only the time cursor for empty batches without evaluating rules" in {
        val (stateRepo, disp) = mocks
        when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnSome(configuredState)
        when(stateRepo.save(any[MarketState])).thenReturnIO(true)
        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.processSignals(Users.uid, Markets.gbpeur, Processing.batch(Nil))
        yield ()

        result.asserting { _ =>
          verify(stateRepo).save(configuredState.copy(lastTimeStateCandle = Some(Markets.ts)))
          disp.submittedActions mustBe empty
        }
      }

      List[(String, PendingOrder)](
        ("reconciliation", pending(TradeAction.OpenLong).toReconcile),
        ("a pending close", pending(TradeAction.ClosePosition)),
        ("a pending flip", pending(TradeAction.FlipToShort))
      ).foreach { case (description, blockingOrder) =>
        s"suppress rule evaluation dispatch while $description blocks evaluation" in {
          val (stateRepo, disp) = mocks
          val blocked           = configuredState.copy(
            lastCandleTime = Some(candleTime),
            lastTimeStateCandle = Some(candleTime),
            pendingOrder = Some(blockingOrder)
          )
          when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnSome(blocked)
          when(stateRepo.save(any[MarketState])).thenReturnIO(true)

          val result = for
            svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
            _   <- svc.processSignals(Users.uid, Markets.gbpeur, Processing.batch(List(Signals.trend(Direction.Downward))))
          yield ()

          result.asserting { _ =>
            verify(stateRepo).save(any[MarketState])
            disp.submittedActions mustBe empty
          }
        }
      }
    }

    "closure adjustment in a batch" should {
      val candleTime  = Markets.ts.plus(1.day)
      val dataWithGap = Markets.timeSeriesData.copy(prices = Markets.priceRanges.head.copy(time = candleTime) :: Markets.priceRanges)

      "shift the state when the gap between the latest two candles is greater than two intervals" in {
        val (stateRepo, disp) = mocks
        when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnSome(configuredState)
        when(stateRepo.save(any[MarketState])).thenReturnIO(true)

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.processSignals(
            Users.uid,
            dataWithGap.currencyPair,
            Processing
              .batch(Nil)
              .copy(interval = dataWithGap.interval, candleTime = dataWithGap.latestTime, closureGap = SignalBatch.closureGap(dataWithGap))
          )
        yield ()

        result.asserting { _ =>
          verify(stateRepo).save(
            configuredState
              .adjustForMarketClosure(1.day - 1.hour, candleTime)
              .copy(lastTimeStateCandle = Some(candleTime))
          )
          disp.submittedActions mustBe empty
        }
      }

      "only record the candle when there is no significant gap" in {
        val (stateRepo, disp) = mocks
        when(stateRepo.find(any[UserId], any[CurrencyPair])).thenReturnSome(configuredState)
        when(stateRepo.save(any[MarketState])).thenReturnIO(true)

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.processSignals(
            Users.uid,
            Markets.timeSeriesData.currencyPair,
            Processing
              .batch(Nil)
              .copy(
                interval = Markets.timeSeriesData.interval,
                candleTime = Markets.timeSeriesData.latestTime,
                closureGap = SignalBatch.closureGap(Markets.timeSeriesData)
              )
          )
        yield ()

        result.asserting { _ =>
          verify(stateRepo).save(
            configuredState.copy(
              lastTimeStateCandle = Some(Markets.timeSeriesData.latestTime)
            )
          )
          disp.submittedActions mustBe empty
        }
      }

      "skip a gap that was already applied" in {
        val (stateRepo, disp) = mocks
        when(stateRepo.find(any[UserId], any[CurrencyPair]))
          .thenReturnSome(configuredState.copy(lastCandleTime = Some(candleTime), lastTimeStateCandle = Some(candleTime)))

        val result = for
          svc <- MarketService.make[IO](stateRepo, disp, Processing.fixed)
          _   <- svc.processSignals(
            Users.uid,
            dataWithGap.currencyPair,
            Processing
              .batch(Nil)
              .copy(interval = dataWithGap.interval, candleTime = dataWithGap.latestTime, closureGap = SignalBatch.closureGap(dataWithGap))
          )
        yield ()

        result.asserting { _ =>
          verify(stateRepo).find(Users.uid, Markets.gbpeur)
          verifyNoMoreInteractions(stateRepo)
          disp.submittedActions mustBe empty
        }
      }
    }
  }

  private val configuredState = Markets.state.copy(
    configRevision = Some(0L),
    interval = Some(Interval.H1),
    sources = Processing.sources
  )

  def mocks: (MarketStateRepository[IO], MockActionDispatcher[IO]) =
    (mock[MarketStateRepository[IO]], MockActionDispatcher[IO])
}
