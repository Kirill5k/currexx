package currexx.core.market.db

import cats.data.NonEmptyList
import cats.effect.unsafe.IORuntime
import cats.effect.{IO, Ref}
import cats.syntax.parallel.*
import cats.syntax.traverse.*
import currexx.core.common.action.{Action, ActionDispatcher}
import currexx.core.common.db.Repository
import currexx.core.fixtures.{Markets, Processing, Signals, Trades, Users}
import currexx.core.market.{MarketProfile, MarketService, MarketState, PositionState, ProfileTransition, Reading}
import currexx.core.signal.SignalBatch
import currexx.core.trade.{BrokerPosition, EntrySignal, ExitGuard, OrderTrigger, PendingOrder, PendingSettlement, TradeAction}
import currexx.core.{MockActionDispatcher, MongoSpec}
import currexx.domain.errors.AppError
import currexx.domain.market.{CurrencyPair, Interval, TradeOrder}
import currexx.domain.signal.{Condition, Direction, Indicator, IndicatorId, ValueRole, ValueSource, ValueTransformation}
import currexx.domain.user.UserId
import io.circe.syntax.*
import kirill5k.common.cats.Clock
import mongo4cats.circe.given
import mongo4cats.client.MongoClient
import mongo4cats.database.MongoDatabase
import mongo4cats.operations.{Filter, Update}
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.time.Instant
import scala.concurrent.Future

class MarketStateRepositorySpec extends MongoSpec {
  override protected val mongoPort: Int = 12354

  given Logger[IO] = Slf4jLogger.getLogger[IO]

  val ts = Instant.parse("2026-01-02T20:00:00Z")

  given Clock[IO] = Clock.mock[IO](ts)

  val initial: MarketState = MarketState.initial(Users.uid, Markets.gbpeur, ts)

  // Stored with millisecond precision, which is what the database keeps
  val exitGuard: ExitGuard = ExitGuard(NonEmptyList.one("43"), Some(BigDecimal("1.23")))
  // The close that is left of a flip, which keeps the rule that asked for it
  val flipTrigger: OrderTrigger        = OrderTrigger(TradeAction.FlipToShort, Some(ts.minusSeconds(3600)), Some(3L))
  val pendingClose: PendingOrder.Close = PendingOrder.Close(ts.minusSeconds(30), Trades.account, exitGuard, Some(flipTrigger))

  "A MarketStateRepository" when {
    "save" should {
      "round-trip named readings, source definitions and lifecycle metadata without losing decimal precision" in withEmbeddedMongoDb { db =>
        val id      = IndicatorId("flow")
        val source  = Indicator.Named(id, Indicator.ValueTracking(ValueRole.Momentum, ValueSource.Close, ValueTransformation.CMF(20)))
        val profile = MarketProfile().updated(id, Reading.Value(BigDecimal("0.12345678901234567890123456789")))
        val state   = initial.copy(
          profile = profile,
          previousProfile = Some(profile),
          configRevision = Some(3L),
          interval = Some(Interval.H1),
          invalidated = Set(IndicatorId.Trend),
          unreadable = Set(IndicatorId.VolatilityRegime),
          sources = Map(id -> source)
        )
        (for
          repo       <- MarketStateRepository.make(db)
          _          <- repo.save(state)
          loaded     <- repo.find(Users.uid, Markets.gbpeur)
          collection <- db.getCollection(Repository.Collection.MarketState)
          raw        <- collection.find(Filter.eq("userId", Users.uid.toObjectId)).first
        yield (loaded, raw)).map { (loaded, raw) =>
          loaded.map(_.withTime(ts)) mustBe Some(state.copy(version = Some(1L)))
          raw.get.asJson.hcursor.downField("profile").downField("trend").succeeded mustBe false
        }
      }

      "read a state that was stored before short candle windows were recorded" in withEmbeddedMongoDb { db =>
        val state = initial.copy(unreadable = Set(IndicatorId.VolatilityRegime))
        (for
          repo       <- MarketStateRepository.make(db)
          _          <- repo.save(state)
          recorded   <- repo.find(Users.uid, Markets.gbpeur)
          collection <- db.getCollection(Repository.Collection.MarketState)
          _          <- collection.updateOne(Filter.eq("userId", Users.uid.toObjectId), Update.unset("unreadable"))
          legacy     <- repo.find(Users.uid, Markets.gbpeur)
          accepted   <- repo.save(legacy.get.copy(unreadable = Set(IndicatorId.Trend)))
          saved      <- repo.find(Users.uid, Markets.gbpeur)
        yield (recorded, legacy, accepted, saved)).map { (recorded, legacy, accepted, saved) =>
          recorded.map(_.unreadable) mustBe Some(Set(IndicatorId.VolatilityRegime))
          legacy.map(_.unreadable) mustBe Some(Set.empty)
          accepted mustBe true
          saved.map(_.unreadable) mustBe Some(Set(IndicatorId.Trend))
        }
      }

      "replace both snapshots with readings-only documents on a full save" in withEmbeddedMongoDb { db =>
        val previous = MarketProfile().updated(IndicatorId.Trend, Reading.Trend(Direction.Downward, ts.minusSeconds(3600)))
        val state    = initial.copy(
          profile = MarketProfile().updated(IndicatorId.Trend, Reading.Trend(Direction.Upward, ts)),
          previousProfile = Some(previous),
          configRevision = Some(0L),
          sources = Map(IndicatorId.Trend -> Processing.sources(IndicatorId.Trend))
        )
        val filter = Filter.eq("userId", Users.uid.toObjectId)
        (for
          repo       <- MarketStateRepository.make(db)
          _          <- repo.save(state)
          collection <- db.getCollection(Repository.Collection.MarketState)
          _          <- collection.updateOne(filter, Update.set("profile.extra", true).set("previousProfile.extra", true))
          stored     <- repo.find(Users.uid, Markets.gbpeur)
          accepted   <- repo.save(stored.get)
          raw        <- collection.find(filter).first
          loaded     <- repo.find(Users.uid, Markets.gbpeur)
        yield (accepted, raw, loaded)).map { (accepted, raw, loaded) =>
          accepted mustBe true
          val document = raw.get.asJson.hcursor
          document.downField("profile").keys.map(_.toSet) mustBe Some(Set("readings"))
          document.downField("previousProfile").keys.map(_.toSet) mustBe Some(Set("readings"))
          loaded.map(_.withTime(ts)) mustBe Some(state.copy(version = Some(2L)))
        }
      }

      "preserve candle cursors through position updates and entry price reconciliation" in withEmbeddedMongoDb { db =>
        val state = initial.copy(
          profile = MarketProfile().updated(IndicatorId.Trend, Reading.Trend(Direction.Upward, ts)),
          configRevision = Some(0L),
          lastCandleTime = Some(ts),
          lastTimeStateCandle = Some(ts),
          sources = Processing.sources
        )
        val signal     = Signals.trend(Direction.Downward, time = ts)
        val dispatcher = MockActionDispatcher[IO]
        (for
          repo       <- MarketStateRepository.make(db)
          _          <- repo.save(state)
          service    <- MarketService.make[IO](repo, dispatcher, Processing.fixed)
          _          <- service.processTradeOrderPlacement(Trades.order.copy(time = ts))
          positioned <- service.getState(Users.uid, Markets.gbpeur)
          _          <- service.reconcileEntryPrice(positioned, BrokerPosition.Open(TradeOrder.Position.Buy, BigDecimal("1.25")))
          _          <- service.processSignals(Users.uid, Markets.gbpeur, Processing.batch(List(signal)))
          sameCandle <- service.getState(Users.uid, Markets.gbpeur)
          sameActions = dispatcher.submittedActions.toList
          _          <- service.processSignals(Users.uid, Markets.gbpeur, Processing.batch(List(signal.copy(time = ts.plusSeconds(3600)))))
          nextCandle <- service.getState(Users.uid, Markets.gbpeur)
        yield (sameCandle, sameActions, nextCandle)).map { (sameCandle, sameActions, nextCandle) =>
          sameCandle.profile mustBe state.profile
          sameCandle.lastCandleTime mustBe Some(ts)
          sameCandle.lastTimeStateCandle mustBe Some(ts)
          sameCandle.currentPosition.flatMap(_.openPrice) mustBe Some(BigDecimal("1.25"))
          sameActions mustBe empty
          nextCandle.profile.trend() mustBe Some(Reading.Trend(Direction.Downward, ts.plusSeconds(3600)))
          nextCandle.previousProfile mustBe Some(state.profile)
          dispatcher.submittedActions mustBe List(Action.ProcessMarketStateUpdate(Users.uid, Markets.gbpeur))
        }
      }

      "create a state that has not been stored yet" in withEmbeddedMongoDb { db =>
        val state  = initial.copy(profile = Markets.profile, previousProfile = Some(MarketProfile()), lastCandleTime = Some(ts))
        val result = for
          repo     <- MarketStateRepository.make(db)
          accepted <- repo.save(state)
          res      <- repo.find(Users.uid, Markets.gbpeur)
        yield (accepted, res)

        result.map { case (accepted, res) =>
          accepted mustBe true
          res.map(_.withTime(ts)) mustBe Some(state.copy(version = Some(1)))
        }
      }

      "update an existing state when the version matches and increment it" in withEmbeddedMongoDb { db =>
        val result = for
          repo     <- MarketStateRepository.make(db)
          _        <- repo.save(initial)
          created  <- repo.find(Users.uid, Markets.gbpeur).map(_.get)
          accepted <- repo.save(created.copy(profile = Markets.profile, lastTimeStateCandle = Some(ts)))
          res      <- repo.find(Users.uid, Markets.gbpeur)
        yield (accepted, res)

        result.map { case (accepted, res) =>
          accepted mustBe true
          res.map(_.profile) mustBe Some(Markets.profile)
          res.flatMap(_.lastTimeStateCandle) mustBe Some(ts)
          res.flatMap(_.version) mustBe Some(2)
        }
      }

      "reject a state read before another write" in withEmbeddedMongoDb { db =>
        val result = for
          repo     <- MarketStateRepository.make(db)
          _        <- repo.save(initial)
          stale    <- repo.find(Users.uid, Markets.gbpeur).map(_.get)
          _        <- repo.save(stale.copy(lastCandleTime = Some(ts)))
          current  <- repo.find(Users.uid, Markets.gbpeur)
          accepted <- repo.save(stale.copy(profile = Markets.profile))
          res      <- repo.find(Users.uid, Markets.gbpeur)
        yield (accepted, current, res)

        result.map { case (accepted, current, res) =>
          accepted mustBe false
          res mustBe current
        }
      }

      "reject a state read before a position update" in withEmbeddedMongoDb { db =>
        val result = for
          repo     <- MarketStateRepository.make(db)
          _        <- repo.save(initial)
          stale    <- repo.find(Users.uid, Markets.gbpeur).map(_.get)
          _        <- setPosition(repo, Markets.gbpeur, Some(Markets.positionState))
          accepted <- repo.save(stale.copy(profile = Markets.profile))
          res      <- repo.find(Users.uid, Markets.gbpeur)
        yield (accepted, res)

        result.map { case (accepted, res) =>
          accepted mustBe false
          res.flatMap(_.currentPosition) mustBe Some(Markets.positionState)
          res.map(_.profile) mustBe Some(MarketProfile())
        }
      }

      "accept only one of several concurrent writes from the same version" in withEmbeddedMongoDb { db =>
        List(false, true)
          .traverse { existing =>
            val cp = if (existing) Markets.gbpusd else Markets.gbpeur
            for
              repo     <- MarketStateRepository.make(db)
              _        <- IO.whenA(existing)(repo.save(initial.copy(currencyPair = cp)).void)
              base     <- repo.find(Users.uid, cp).map(_.getOrElse(initial.copy(currencyPair = cp)))
              accepted <- List.tabulate(8)(i => repo.save(base.copy(lastCandleTime = Some(ts.plusSeconds(i))))).parSequence
              states   <- repo.getAll(Users.uid).map(_.filter(_.currencyPair == cp))
            yield (accepted.count(identity), states.size)
          }
          .map(_ mustBe List((1, 1), (1, 1)))
      }

      "save a state stored before versioning as version 0" in withEmbeddedMongoDb { db =>
        val result = for
          repo        <- MarketStateRepository.make(db)
          unversioned <- storeUnversionedState(db, repo)
          accepted    <- repo.save(unversioned.copy(profile = Markets.profile))
          res         <- repo.find(Users.uid, Markets.gbpeur)
        yield (unversioned, accepted, res)

        result.map { case (unversioned, accepted, res) =>
          unversioned.version mustBe Some(0)
          accepted mustBe true
          res.flatMap(_.version) mustBe Some(1)
          res.map(_.profile) mustBe Some(Markets.profile)
        }
      }

      "not recreate a state stored before versioning from a snapshot read before its deletion" in withEmbeddedMongoDb { db =>
        val result = for
          repo        <- MarketStateRepository.make(db)
          unversioned <- storeUnversionedState(db, repo)
          _           <- repo.delete(Users.uid, Markets.gbpeur)
          accepted    <- repo.save(unversioned.copy(profile = Markets.profile))
          res         <- repo.find(Users.uid, Markets.gbpeur)
        yield (accepted, res)

        result.map { case (accepted, res) =>
          accepted mustBe false
          res mustBe None
        }
      }

      "reject a snapshot of a state that was deleted and recreated at the same version" in withEmbeddedMongoDb { db =>
        val result = for
          repo      <- MarketStateRepository.make(db)
          _         <- repo.save(initial)
          stale     <- repo.find(Users.uid, Markets.gbpeur).map(_.get)
          _         <- repo.delete(Users.uid, Markets.gbpeur)
          _         <- repo.save(initial.copy(createdAt = ts.plusSeconds(3600), lastCandleTime = Some(ts)))
          recreated <- repo.find(Users.uid, Markets.gbpeur)
          accepted  <- repo.save(stale.copy(profile = Markets.profile))
          res       <- repo.find(Users.uid, Markets.gbpeur)
        yield (recreated, accepted, res)

        result.map { case (recreated, accepted, res) =>
          recreated.flatMap(_.version) mustBe Some(1)
          accepted mustBe false
          res mustBe recreated
        }
      }

      "not recreate a state deleted after it was read" in withEmbeddedMongoDb { db =>
        val result = for
          repo     <- MarketStateRepository.make(db)
          _        <- repo.save(initial)
          stale    <- repo.find(Users.uid, Markets.gbpeur).map(_.get)
          _        <- repo.delete(Users.uid, Markets.gbpeur)
          accepted <- repo.save(stale.copy(profile = Markets.profile))
          res      <- repo.find(Users.uid, Markets.gbpeur)
        yield (accepted, res)

        result.map { case (accepted, res) =>
          accepted mustBe false
          res mustBe None
        }
      }
    }

    "used by MarketService" should {
      "reject older and repeated candles without changing state or evaluating rules" in withEmbeddedMongoDb { db =>
        val dispatcher = MockActionDispatcher[IO]
        val newer      = Signals.trend(Direction.Upward, time = ts.plusSeconds(3600))
        val older      = Signals.trend(Direction.Downward, time = ts)
        val result     = for
          repo          <- MarketStateRepository.make(db)
          service       <- MarketService.make[IO](repo, dispatcher, Processing.fixed)
          _             <- service.processSignals(Users.uid, Markets.gbpeur, Processing.batch(List(newer)))
          acceptedState <- repo.find(Users.uid, Markets.gbpeur)
          _             <- service.processSignals(Users.uid, Markets.gbpeur, Processing.batch(List(older)))
          _             <- service.processSignals(Users.uid, Markets.gbpeur, Processing.batch(List(newer)))
          state         <- repo.find(Users.uid, Markets.gbpeur)
        yield (acceptedState, state)

        result.map { case (acceptedState, state) =>
          state mustBe acceptedState
          state.flatMap(_.profile.trend()) mustBe Some(Reading.Trend(Direction.Upward, newer.time))
          dispatcher.submittedActions.toList mustBe List(Action.ProcessMarketStateUpdate(Users.uid, Markets.gbpeur))
        }
      }

      "advance the candle watermark and preserve readings across detected batches" in withEmbeddedMongoDb { db =>
        val previousCandle  = Instant.parse("2026-01-05T09:00:00Z")
        val completedCandle = Instant.parse("2026-01-05T10:00:00Z")
        val followingCandle = Instant.parse("2026-01-05T11:00:00Z")
        val trendSignal     = Signals.trend(Direction.Upward, time = completedCandle)
        val candleSignal    =
          Signals.make(Users.uid, followingCandle, Markets.gbpeur, Condition.ValueUpdated(ValueRole.Price, BigDecimal("1.25")))
        val dispatcher = MockActionDispatcher[IO]
        val result     = for
          repo    <- MarketStateRepository.make(db)
          service <- MarketService.make[IO](repo, dispatcher, Processing.fixed)
          _       <- service.processSignals(
            Users.uid,
            Markets.gbpeur,
            Processing.batch(List(Signals.trend(Direction.Downward, time = previousCandle)))
          )
          _          <- service.processSignals(trendSignal.userId, trendSignal.currencyPair, Processing.batch(List(trendSignal)))
          trendState <- repo.find(Users.uid, Markets.gbpeur)
          _          <- service.processSignals(Users.uid, Markets.gbpeur, Processing.batch(List(candleSignal)))
          state      <- repo.find(Users.uid, Markets.gbpeur)
        yield (trendState, state)

        result.map { case (trendState, state) =>
          trendState.flatMap(_.lastCandleTime) mustBe Some(completedCandle)
          state.flatMap(_.lastCandleTime) mustBe Some(followingCandle)
          state.flatMap(s => s.profile.number(IndicatorId.forValue(ValueRole.Price))) mustBe Some(BigDecimal("1.25"))
          state.flatMap(_.profile.trend()) mustBe Some(Reading.Trend(Direction.Upward, trendSignal.time))
          dispatcher.submittedActions.toList mustBe List.fill(3)(Action.ProcessMarketStateUpdate(Users.uid, Markets.gbpeur))
        }
      }

      "apply a weekend adjustment and its signals once across a downstream failure" in withEmbeddedMongoDb { db =>
        val dispatcher = MockActionDispatcher[IO]
        val reopenedAt = ts.plusSeconds(72 * 3600)
        val shiftedAt  = ts.plusSeconds(71 * 3600)
        val data       = weekendData(reopenedAt)
        val failure    = new RuntimeException("downstream signal processing failed")
        val result     = for
          repo <- MarketStateRepository.make(db)
          _    <- repo.save(
            initial.copy(
              profile = MarketProfile().updated(IndicatorId.Trend, Reading.Trend(Direction.Upward, ts)),
              lastCandleTime = Some(ts),
              configRevision = Some(0L),
              sources = Processing.sources
            )
          )
          _            <- setPosition(repo, Markets.gbpeur, Some(PositionState(TradeOrder.Position.Buy, ts)))
          service      <- MarketService.make[IO](repo, dispatcher, Processing.fixed)
          firstAttempt <- (service.processSignals(
            Users.uid,
            data.currencyPair,
            Processing
              .batch(List(Signals.trend(Direction.Downward, time = reopenedAt)))
              .copy(interval = data.interval, candleTime = data.latestTime, closureGap = SignalBatch.closureGap(data))
          ) *> IO.raiseError[Unit](failure)).attempt
          firstShift <- repo.find(Users.uid, Markets.gbpeur)
          _          <- service.processSignals(
            Users.uid,
            data.currencyPair,
            Processing
              .batch(List(Signals.trend(Direction.Downward, time = reopenedAt)))
              .copy(interval = data.interval, candleTime = data.latestTime, closureGap = SignalBatch.closureGap(data))
          )
          repeatedShift <- repo.find(Users.uid, Markets.gbpeur)
          _             <- service.processSignals(
            Users.uid,
            Markets.gbpeur,
            Processing.batch(List(Signals.trend(Direction.Downward, time = reopenedAt)))
          )
          state <- repo.find(Users.uid, Markets.gbpeur)
        yield (firstAttempt, firstShift, repeatedShift, state)

        result.map { case (firstAttempt, firstShift, repeatedShift, state) =>
          firstAttempt mustBe Left(failure)
          repeatedShift mustBe firstShift
          firstShift.flatMap(_.profile.trend()) mustBe Some(Reading.Trend(Direction.Downward, reopenedAt))
          firstShift.flatMap(_.currentPosition).map(_.openedAt) mustBe Some(shiftedAt)
          state.flatMap(_.lastCandleTime) mustBe Some(reopenedAt)
          state.flatMap(_.profile.trend()) mustBe Some(Reading.Trend(Direction.Downward, reopenedAt))
          dispatcher.submittedActions.toList mustBe List(Action.ProcessMarketStateUpdate(Users.uid, Markets.gbpeur))
        }
      }

      "apply the first post-weekend candle atomically so replay cannot shift new state" in withEmbeddedMongoDb { db =>
        val dispatcher = MockActionDispatcher[IO]
        val reopenedAt = ts.plusSeconds(72 * 3600)
        val data       = weekendData(reopenedAt)
        val result     = for
          repo    <- MarketStateRepository.make(db)
          service <- MarketService.make[IO](repo, dispatcher, Processing.fixed)
          _       <- service.processSignals(
            Users.uid,
            data.currencyPair,
            Processing
              .batch(List(Signals.trend(Direction.Upward, time = reopenedAt)))
              .copy(interval = data.interval, candleTime = data.latestTime, closureGap = SignalBatch.closureGap(data))
          )
          _ <- service.processSignals(Users.uid, Markets.gbpeur, Processing.batch(List(Signals.trend(Direction.Upward, time = reopenedAt))))
          signaledState <- repo.find(Users.uid, Markets.gbpeur)
          _             <- service.processSignals(
            Users.uid,
            data.currencyPair,
            Processing
              .batch(List(Signals.trend(Direction.Upward, time = reopenedAt)))
              .copy(interval = data.interval, candleTime = data.latestTime, closureGap = SignalBatch.closureGap(data))
          )
          state <- repo.find(Users.uid, Markets.gbpeur)
        yield (signaledState, state)

        result.map { case (signaledState, state) =>
          state mustBe signaledState
          state.flatMap(_.profile.trend()) mustBe Some(Reading.Trend(Direction.Upward, reopenedAt))
        }
      }

      "clear the position and the pending order that an exit was made for in one write" in withEmbeddedMongoDb { db =>
        val exit   = Trades.order.copy(order = TradeOrder.Exit(Markets.gbpeur, Some(BigDecimal("1.3"))))
        val result = for
          repo    <- MarketStateRepository.make(db)
          service <- MarketService.make[IO](repo, MockActionDispatcher[IO], Processing.fixed)
          _       <- repo.save(
            initial.copy(profile = Markets.profile, currentPosition = Some(Markets.positionState), pendingOrder = Some(pendingClose))
          )
          _       <- service.processTradeOrderPlacement(exit, PendingSettlement.Settled(pendingClose.requestedAt))
          stored  <- repo.find(Users.uid, Markets.gbpeur)
          pending <- repo.findAllWithPendingOrder
        yield (stored, pending)

        result.map { (stored, pending) =>
          stored.map(_.currentPosition) mustBe Some(None)
          stored.map(_.pendingOrder) mustBe Some(None)
          stored.map(_.profile) mustBe Some(Markets.profile)
          stored.flatMap(_.version) mustBe Some(2)
          pending mustBe Nil
        }
      }

      "commit a flip's close and remaining entry once even when dispatching its first retry fails" in withEmbeddedMongoDb { db =>
        val exit        = Trades.order.copy(order = TradeOrder.Exit(Markets.gbpeur, Some(BigDecimal("1.3"))), time = ts)
        val entrySignal = EntrySignal(TradeOrder.Position.Buy, Some(ts.minusSeconds(3600)), Some(3L))
        val flip        = PendingOrder.Flip(
          pendingClose.requestedAt,
          Trades.account,
          ExitGuard(NonEmptyList.one("43"), Some(BigDecimal("1.29"))),
          entrySignal
        )
        val entry: PendingOrder.Open = PendingOrder.Open(flip.requestedAt, Trades.account, entrySignal)
        val settlement               = PendingSettlement.PartialFlip(Some(flip.requestedAt), entry)
        val state                    = initial.copy(
          currentPosition = Some(PositionState(TradeOrder.Position.Sell, ts.minusSeconds(7200))),
          lastTimeStateCandle = entrySignal.candleTime,
          configRevision = entrySignal.configRevision,
          pendingOrder = Some(flip)
        )
        val dispatcher = mock[ActionDispatcher[IO]]
        val retry      = Action.RetryPendingOrder(Users.uid, Markets.gbpeur, flip.requestedAt, 1)
        val failure    = new RuntimeException("dispatch failed")
        when(dispatcher.dispatch(retry)).thenReturn(IO.raiseError[Unit](failure), IO.unit)

        (for
          repo     <- MarketStateRepository.make(db)
          service  <- MarketService.make[IO](repo, dispatcher, Processing.fixed)
          _        <- repo.save(state)
          first    <- service.processTradeOrderPlacement(exit, settlement).attempt
          stored   <- repo.find(Users.uid, Markets.gbpeur)
          _        <- service.processTradeOrderPlacement(exit, settlement)
          replayed <- repo.find(Users.uid, Markets.gbpeur)
        yield (first, stored, replayed)).map { (first, stored, replayed) =>
          first mustBe Left(failure)
          stored.map(_.withTime(ts)) mustBe Some(state.copy(currentPosition = None, pendingOrder = Some(entry), version = Some(2L)))
          replayed mustBe stored
          verify(dispatcher, times(2)).dispatch(retry)
          succeed
        }
      }

      "keep a close that was requested after the entry whose placement is applied late" in withEmbeddedMongoDb { db =>
        val result = for
          repo    <- MarketStateRepository.make(db)
          service <- MarketService.make[IO](repo, MockActionDispatcher[IO], Processing.fixed)
          _       <- repo.save(initial.copy(pendingOrder = Some(pendingClose)))
          _       <- service.processTradeOrderPlacement(Trades.order)
          stored  <- repo.find(Users.uid, Markets.gbpeur)
        yield stored

        result.map { stored =>
          stored.flatMap(_.currentPosition).map(_.position) mustBe Some(TradeOrder.Position.Buy)
          stored.flatMap(_.pendingOrder) mustBe Some(pendingClose)
        }
      }

      "recompute a candle from fresh state when an older candle commits between its read and write" in withEmbeddedMongoDb { db =>
        val olderTime = ts.plusSeconds(3600)
        val laterTime = ts.plusSeconds(7200)
        val older     = Signals.trend(Direction.Downward, time = olderTime)
        val later     = Signals.make(Users.uid, laterTime, Markets.gbpeur, Condition.ValueUpdated(ValueRole.Price, BigDecimal("1.25")))
        val result    = for
          realRepo <- MarketStateRepository.make(db)
          repo     <- interceptFirstSave(realRepo) {
            realRepo.find(Users.uid, Markets.gbpeur).flatMap { s =>
              realRepo.save(ProfileTransition(s.getOrElse(initial), Processing.batch(List(older))).state).void
            }
          }
          service <- MarketService.make[IO](repo, MockActionDispatcher[IO], Processing.fixed)
          _       <- service.processSignals(Users.uid, Markets.gbpeur, Processing.batch(List(later)))
          state   <- realRepo.find(Users.uid, Markets.gbpeur)
        yield state

        result.map { state =>
          state.flatMap(_.profile.trend()) mustBe Some(Reading.Trend(Direction.Downward, olderTime))
          state.flatMap(s => s.profile.number(IndicatorId.forValue(ValueRole.Price))) mustBe Some(BigDecimal("1.25"))
          state.flatMap(_.lastCandleTime) mustBe Some(laterTime)
        }
      }

      "keep a position opened during a weekend adjustment and not shift it" in withEmbeddedMongoDb { db =>
        val reopenedAt  = ts.plusSeconds(72 * 3600)
        val replacement = PositionState(TradeOrder.Position.Sell, reopenedAt.plusSeconds(60), Some(BigDecimal("1.30")))
        val result      = for
          realRepo <- MarketStateRepository.make(db)
          _        <- realRepo.save(
            initial.copy(
              profile = MarketProfile().updated(IndicatorId.Trend, Reading.Trend(Direction.Upward, ts)),
              configRevision = Some(0L),
              sources = Processing.sources
            )
          )
          _       <- setPosition(realRepo, Markets.gbpeur, Some(PositionState(TradeOrder.Position.Buy, ts)))
          repo    <- interceptFirstSave(realRepo)(setPosition(realRepo, Markets.gbpeur, Some(replacement)))
          service <- MarketService.make[IO](repo, MockActionDispatcher[IO], Processing.fixed)
          _       <- service.processSignals(
            Users.uid,
            Markets.gbpeur,
            Processing
              .batch(Nil)
              .copy(candleTime = reopenedAt, closureGap = SignalBatch.closureGap(weekendData(reopenedAt)))
          )
          state <- realRepo.find(Users.uid, Markets.gbpeur)
        yield state

        result.map { state =>
          state.flatMap(_.currentPosition) mustBe Some(replacement)
          state.flatMap(_.profile.trend()) mustBe Some(Reading.Trend(Direction.Upward, ts.plusSeconds(71 * 3600)))
          state.flatMap(_.lastTimeStateCandle) mustBe Some(reopenedAt)
        }
      }
    }

    "pending order" should {
      "round-trip every variant through a save" in withEmbeddedMongoDb { db =>
        val pendingFlip = PendingOrder.Flip(
          ts.minusSeconds(90),
          Trades.account,
          ExitGuard(NonEmptyList.of("43", "44"), Some(BigDecimal("1.23456"))),
          EntrySignal(TradeOrder.Position.Sell, Some(ts.minusSeconds(3600)), Some(3L))
        )
        val pendingOpen = PendingOrder.Open(
          ts.minusSeconds(45),
          Trades.account,
          EntrySignal(TradeOrder.Position.Buy, Some(ts.minusSeconds(3600)), Some(3L))
        )
        val unpricedClose = PendingOrder.Close(
          ts.minusSeconds(30),
          Trades.account,
          ExitGuard(NonEmptyList.one("45"), None)
        )
        val result = for
          repo          <- MarketStateRepository.make(db)
          _             <- repo.save(initial.copy(pendingOrder = Some(pendingFlip)))
          storedFlip    <- repo.find(Users.uid, Markets.gbpeur)
          _             <- repo.save(storedFlip.get.copy(pendingOrder = Some(pendingOpen)))
          storedOpen    <- repo.find(Users.uid, Markets.gbpeur)
          _             <- repo.save(storedOpen.get.copy(pendingOrder = Some(pendingClose)))
          storedClose   <- repo.find(Users.uid, Markets.gbpeur)
          _             <- repo.save(storedClose.get.copy(pendingOrder = Some(unpricedClose)))
          storedNoPrice <- repo.find(Users.uid, Markets.gbpeur)
        yield (storedFlip, storedOpen, storedClose, storedNoPrice)

        result.map { (storedFlip, storedOpen, storedClose, storedNoPrice) =>
          storedFlip.flatMap(_.pendingOrder) mustBe Some(pendingFlip)
          storedOpen.flatMap(_.pendingOrder) mustBe Some(pendingOpen)
          storedClose.flatMap(_.pendingOrder) mustBe Some(pendingClose)
          storedNoPrice.flatMap(_.pendingOrder) mustBe Some(unpricedClose)
        }
      }

      "be read back with the time that its retries were dispatched with" in withEmbeddedMongoDb { db =>
        val dispatcher = MockActionDispatcher[IO]
        val precise    = pendingClose.copy(requestedAt = ts.plusNanos(123456789))
        val result     = for
          repo    <- MarketStateRepository.make(db)
          service <- MarketService.make[IO](repo, dispatcher, Processing.fixed)
          _       <- service.storePendingOrder(Users.uid, Markets.gbpeur, precise)
          stored  <- repo.find(Users.uid, Markets.gbpeur)
        yield stored

        result.map { stored =>
          // A retry stops when the stored order was not requested at the time it carries
          stored.flatMap(_.pendingOrder).map(_.requestedAt) mustBe Some(ts.plusMillis(123))
          dispatcher.submittedActions.toList mustBe List(Action.RetryPendingOrder(Users.uid, Markets.gbpeur, ts.plusMillis(123), 1))
        }
      }

      "be absent from a state stored before the field existed" in withEmbeddedMongoDb { db =>
        val result = for
          repo       <- MarketStateRepository.make(db)
          _          <- repo.save(initial.copy(pendingOrder = Some(pendingClose)))
          collection <- db.getCollection(Repository.Collection.MarketState)
          _          <- collection.updateOne(Filter.eq("userId", Users.uid.toObjectId), Update.unset("pendingOrder"))
          stored     <- repo.find(Users.uid, Markets.gbpeur)
          pending    <- repo.findAllWithPendingOrder
        yield (stored, pending)

        result.map { (stored, pending) =>
          stored.map(_.pendingOrder) mustBe Some(None)
          pending mustBe Nil
        }
      }

      "be removed by a save that no longer has it" in withEmbeddedMongoDb { db =>
        val result = for
          repo    <- MarketStateRepository.make(db)
          _       <- repo.save(initial.copy(pendingOrder = Some(pendingClose)))
          held    <- repo.find(Users.uid, Markets.gbpeur)
          saved   <- repo.save(held.get.copy(pendingOrder = None))
          stored  <- repo.find(Users.uid, Markets.gbpeur)
          pending <- repo.findAllWithPendingOrder
        yield (saved, stored, pending)

        result.map { (saved, stored, pending) =>
          saved mustBe true
          stored.map(_.pendingOrder) mustBe Some(None)
          pending mustBe Nil
        }
      }

      "be found across users and pairs, leaving out states without one" in withEmbeddedMongoDb { db =>
        val otherOrder = pendingClose.copy(exit = exitGuard.copy(tradeIds = NonEmptyList.one("51")))
        val otherUser  = initial.copy(userId = Users.uid2, pendingOrder = Some(otherOrder))
        val result     = for
          repo    <- MarketStateRepository.make(db)
          _       <- repo.save(initial.copy(pendingOrder = Some(pendingClose)))
          _       <- repo.save(initial.copy(currencyPair = Markets.gbpusd))
          _       <- repo.save(otherUser)
          pending <- repo.findAllWithPendingOrder
        yield pending

        result.map { pending =>
          pending.map(s => (s.userId, s.currencyPair, s.pendingOrder)) must contain theSameElementsAs List(
            (Users.uid, Markets.gbpeur, Some(pendingClose)),
            (Users.uid2, Markets.gbpeur, otherUser.pendingOrder)
          )
        }
      }

      "survive a save made from a snapshot that is out of date" in withEmbeddedMongoDb { db =>
        val result = for
          repo     <- MarketStateRepository.make(db)
          _        <- repo.save(initial)
          snapshot <- repo.find(Users.uid, Markets.gbpeur)
          stored   <- repo.save(snapshot.get.copy(pendingOrder = Some(pendingClose)))
          stale    <- repo.save(snapshot.get.copy(profile = Markets.profile))
          state    <- repo.find(Users.uid, Markets.gbpeur)
        yield (stored, stale, state)

        result.map { (stored, stale, state) =>
          stored mustBe true
          stale mustBe false
          state.flatMap(_.pendingOrder) mustBe Some(pendingClose)
          state.map(_.profile) mustBe Some(MarketProfile())
        }
      }
    }

    "find" should {
      "return empty option when state does not exist" in withEmbeddedMongoDb { db =>
        val result = for
          repo <- MarketStateRepository.make(db)
          res  <- repo.find(Users.uid, Markets.gbpusd)
        yield res

        result.map(_ mustBe None)
      }
    }

    "getAll" should {
      "return all market currency states" in withEmbeddedMongoDb { db =>
        val result = for
          repo <- MarketStateRepository.make(db)
          _    <- setPosition(repo, Markets.gbpeur, None)
          _    <- setPosition(repo, Markets.gbpusd, None)
          res  <- repo.getAll(Users.uid)
        yield res

        result.map {
          _.map(_.withTime(ts)) mustBe List(
            MarketState(Users.uid, Markets.gbpeur, None, MarketProfile(), ts, ts, version = Some(1)),
            MarketState(Users.uid, Markets.gbpusd, None, MarketProfile(), ts, ts, version = Some(1))
          )
        }
      }
    }

    "deleteAll" should {
      "delete all market currency states" in withEmbeddedMongoDb { db =>
        val result = for
          repo <- MarketStateRepository.make(db)
          _    <- setPosition(repo, Markets.gbpeur, None)
          _    <- setPosition(repo, Markets.gbpusd, None)
          _    <- repo.deleteAll(Users.uid)
          res  <- repo.getAll(Users.uid)
        yield res

        result.map(_ mustBe Nil)
      }
    }

    "delete" should {
      "delete market currency state" in withEmbeddedMongoDb { db =>
        val result = for
          repo <- MarketStateRepository.make(db)
          _    <- setPosition(repo, Markets.gbpeur, None)
          _    <- repo.delete(Users.uid, Markets.gbpeur)
          res  <- repo.find(Users.uid, Markets.gbpeur)
        yield res

        result.map(_ mustBe None)
      }

      "return error when market state does not exist" in withEmbeddedMongoDb { db =>
        val result = for
          repo <- MarketStateRepository.make(db)
          _    <- repo.delete(Users.uid, Markets.gbpeur)
        yield ()

        result.attempt.map(_ mustBe Left(AppError.NotTracked(List(Markets.gbpeur))))
      }
    }
  }

  extension (s: MarketState) def withTime(ts: Instant): MarketState = s.copy(createdAt = ts, lastUpdatedAt = ts)

  // Sets the position on the latest state, creating the state when there is none
  private def setPosition(repo: MarketStateRepository[IO], cp: CurrencyPair, position: Option[PositionState]): IO[Unit] =
    repo
      .find(Users.uid, cp)
      .flatMap(found => repo.save(found.getOrElse(initial.copy(currencyPair = cp)).copy(currentPosition = position)))
      .void

  private def storeUnversionedState(db: MongoDatabase[IO], repo: MarketStateRepository[IO]): IO[MarketState] =
    for
      _           <- repo.save(initial)
      collection  <- db.getCollection(Repository.Collection.MarketState)
      _           <- collection.updateOne(Filter.eq("userId", Users.uid.toObjectId), Update.unset("version"))
      unversioned <- repo.find(Users.uid, Markets.gbpeur)
    yield unversioned.get

  private def weekendData(reopenedAt: Instant) =
    Markets.timeSeriesData.copy(prices = NonEmptyList.of(Markets.priceRange.copy(time = reopenedAt), Markets.priceRange.copy(time = ts)))

  // Runs `concurrentWrite` just before the first save goes through, simulating another writer committing in between.
  private def interceptFirstSave(delegate: MarketStateRepository[IO])(concurrentWrite: IO[Unit]): IO[MarketStateRepository[IO]] =
    Ref.of[IO, Boolean](false).map { intercepted =>
      new MarketStateRepository[IO] {
        override def save(state: MarketState): IO[Boolean] =
          intercepted.getAndSet(true).flatMap(done => IO.unlessA(done)(concurrentWrite)) *> delegate.save(state)
        override def getAll(uid: UserId): IO[List[MarketState]]                   = delegate.getAll(uid)
        override def findAllWithPendingOrder: IO[List[MarketState]]               = delegate.findAllWithPendingOrder
        override def deleteAll(uid: UserId): IO[Unit]                             = delegate.deleteAll(uid)
        override def delete(uid: UserId, cp: CurrencyPair): IO[Unit]              = delegate.delete(uid, cp)
        override def find(uid: UserId, cp: CurrencyPair): IO[Option[MarketState]] = delegate.find(uid, cp)
      }
    }

  def withEmbeddedMongoDb[A](test: MongoDatabase[IO] => IO[A]): Future[A] =
    withRunningEmbeddedMongo {
      MongoClient
        .fromConnectionString[IO](s"mongodb://localhost:$mongoPort")
        .use(_.getDatabase("currexx").flatMap(test))
    }.unsafeToFuture()(using IORuntime.global)
}
