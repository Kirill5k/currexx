package currexx.core.trade

import cats.data.NonEmptyList
import cats.effect.implicits.parallelForGenSpawn
import cats.effect.kernel.Temporal
import cats.effect.std.KeyedMutex
import cats.syntax.applicativeError.*
import cats.syntax.apply.*
import cats.syntax.flatMap.*
import cats.syntax.foldable.*
import cats.syntax.functor.*
import cats.syntax.monadError.*
import cats.syntax.parallel.*
import cats.syntax.traverse.*
import currexx.clients.broker.{BrokerClient, BrokerParameters}
import currexx.clients.data.MarketDataClient
import currexx.core.common.action.{Action, ActionDispatcher}
import currexx.core.common.http.SearchParams
import currexx.core.market.{MarketProfile, MarketState}
import currexx.core.settings.{StrategyRuntime, TradeSettings}
import currexx.core.trade.db.{OrderStatusRepository, TradeOrderRepository}
import currexx.domain.errors.AppError
import currexx.domain.market.{CandleCount, CurrencyPair, Interval, OpenedTradeOrder, OrderPlacementResult, OrderPlacementStatus, TradeOrder}
import currexx.domain.monitor.Limits
import currexx.domain.user.UserId
import fs2.Stream
import kirill5k.common.cats.Clock
import org.typelevel.log4cats.Logger

import java.time.Instant
import java.time.temporal.ChronoUnit
import scala.concurrent.duration.*

trait TradeService[F[_]]:
  // Lock before reading market state. Do not nest calls for the same user and pair.
  def withPairLock[A](uid: UserId, cp: CurrencyPair)(fa: F[A]): F[A]

  def getAllOrders(uid: UserId, sp: SearchParams): F[List[TradeOrderPlacement]]
  def getOrderStatistics(uid: UserId, sp: SearchParams): F[OrderStatistics]
  // The caller commits the returned state update before releasing the pair lock.
  def processMarketStateUpdate(state: MarketState): F[Option[Action.StateUpdate]]
  def evaluateExitRules(state: MarketState): F[Option[Action.StateUpdate]]
  def saveOrderStatus(top: TradeOrderPlacement, status: OrderPlacementStatus): F[Unit]
  def saveTradeOrder(top: TradeOrderPlacement): F[Unit]
  def placeOrder(uid: UserId, order: TradeOrder, closePendingOrders: Boolean): F[Unit]
  def closeOpenOrders(uid: UserId): F[Unit]
  def closeOpenOrders(uid: UserId, cp: CurrencyPair): F[Unit]
  def closeOrderIfProfitIsOutsideRange(uid: UserId, cps: NonEmptyList[CurrencyPair], limits: Limits): F[Unit]
  def fetchMarketData(uid: UserId, cps: NonEmptyList[CurrencyPair], interval: Interval, candleCount: CandleCount): F[Unit]
  def findBrokerPosition(uid: UserId, cp: CurrencyPair): F[BrokerPosition]
  def retryPendingOrder(state: MarketState, requestedAt: Instant): F[RetryResult]
  // Reconcile a possible fill or already-recorded flip exit without submitting an order.
  // Returns the placement to apply directly under the pair lock, or None when no fill was found.
  def recoverPendingEntry(state: MarketState, order: PendingOrder): F[Option[TradeOrderPlacement]]

enum RetryResult:
  case Done, MarketClosed, Discard

final private class LiveTradeService[F[_]](
    private val orderRepository: TradeOrderRepository[F],
    private val orderStatusRepository: OrderStatusRepository[F],
    private val brokerClient: BrokerClient[F],
    private val marketDataClient: MarketDataClient[F],
    private val dispatcher: ActionDispatcher[F],
    private val runtime: StrategyRuntime[F],
    private val tradeMutex: KeyedMutex[F, (UserId, CurrencyPair)],
    private val quoteTimeout: FiniteDuration
)(using
    F: Temporal[F],
    clock: Clock[F],
    logger: Logger[F]
) extends TradeService[F] {

  private enum PublishMode:
    case Publish(pending: PendingSettlement)
    case DeferEvent(isRetry: Boolean)

    def retried: Boolean = this match
      case Publish(settlement) => settlement.keepsPendingOrder
      case DeferEvent(isRetry) => isRetry

    def settlement: Option[PendingSettlement] = this match
      case Publish(s)    => Some(s)
      case DeferEvent(_) => None

  private enum CloseOutcome:
    case Closed(placement: TradeOrderPlacement)
    case MarketClosed(tradeIds: List[String])
    case Unconfirmed(error: AppError.CloseOutcomeUnknown)
    case Refused

  private enum EntryOutcome:
    case Placed(placement: TradeOrderPlacement)
    case MarketClosed
    case Cancelled

  override def withPairLock[A](uid: UserId, cp: CurrencyPair)(fa: F[A]): F[A] =
    tradeMutex.lock((uid, cp)).surround(fa)

  override def getAllOrders(uid: UserId, sp: SearchParams): F[List[TradeOrderPlacement]] =
    orderRepository.getAll(uid, sp)

  override def getOrderStatistics(uid: UserId, sp: SearchParams): F[OrderStatistics] =
    orderStatusRepository.getStatistics(uid, sp)

  override def saveOrderStatus(top: TradeOrderPlacement, status: OrderPlacementStatus): F[Unit] =
    orderStatusRepository.save(top, status)

  override def saveTradeOrder(top: TradeOrderPlacement): F[Unit] =
    orderRepository.save(top)

  override def fetchMarketData(uid: UserId, cps: NonEmptyList[CurrencyPair], interval: Interval, candleCount: CandleCount): F[Unit] =
    cps.parTraverse_ { cp =>
      marketDataClient
        .timeSeriesData(cp, interval, candleCount)
        .map(Action.ProcessMarketData(uid, _))
        .flatMap(dispatcher.dispatch)
        .handleErrorWith(error => logger.warn(error)(s"failed to fetch market data for $uid/$cp ($interval)"))
    }

  // The processor locks rule evaluation and retries before reading state. Direct submissions take the same lock here.
  // The HTTP caller waits for the result, so refusals are reported back instead of scheduling a later order.
  override def placeOrder(uid: UserId, order: TradeOrder, closePendingOrders: Boolean): F[Unit] =
    withPairLock(uid, order.currencyPair) {
      def submit(broker: BrokerParameters, top: TradeOrderPlacement): F[OrderPlacementResult] =
        placeWithBroker(broker, top, PublishMode.Publish(PendingSettlement.Direct)).map(_._2)

      for
        ts          <- runtime.loadTradeSettings(uid)
        open        <- if closePendingOrders then findOpenOrder(uid, order.currencyPair) else F.pure(None)
        closeResult <- open.fold(F.pure((OrderPlacementStatus.NoPosition, Option.empty[Instant]))) { _ =>
          for
            exit   <- exitPlacement(uid, order.currencyPair, ts.broker)
            result <- submit(ts.broker, exit)
          yield (result.status, Some(exit.time))
        }
        (closeStatus, closedAt) = closeResult
        _ <- F.raiseUnless(closeStatus.canOpenAfterClose) {
          val reason = closeStatus match
            case OrderPlacementStatus.Cancelled(reason) => s"prerequisite close was cancelled by broker: $reason"
            case OrderPlacementStatus.MarketClosed      => "prerequisite close was refused because the market is closed"
            case _                                      => "prerequisite close is still pending"
          AppError.OrderPlacementBlocked(order.currencyPair, reason)
        }
        time   <- closedAt.fold(clock.now)(entryTimeAfter)
        result <- submit(ts.broker, TradeOrderPlacement(uid, order, ts.broker.account, time))
        _      <- result.status match
          case OrderPlacementStatus.Cancelled(reason) => AppError.OrderPlacementCancelled(order.currencyPair, reason).raiseError
          case OrderPlacementStatus.MarketClosed      => AppError.OrderPlacementCancelled(order.currencyPair, "market is closed").raiseError
          case _                                      => F.unit
      yield ()
    }

  override def closeOpenOrders(uid: UserId): F[Unit] =
    Stream
      .evalSeq(orderRepository.getAllTradedCurrencies(uid))
      .evalMap(closeOpenOrders(uid, _))
      .compile
      .drain

  override def closeOpenOrders(uid: UserId, cp: CurrencyPair): F[Unit] =
    withPairLock(uid, cp) {
      findOpenOrder(uid, cp).flatMap(_.traverse_ { _ =>
        runtime
          .loadTradeSettings(uid)
          .flatMap(ts => exitPlacement(uid, cp, ts.broker).flatMap(submitExit(ts.broker, _)))
      })
    }

  // The orders on record say whether a position is expected to be open
  private def findOpenOrder(uid: UserId, cp: CurrencyPair): F[Option[TradeOrderPlacement]] =
    orderRepository.findLatestBy(uid, cp).map(_.filter(_.order.isEnter))

  private def exitPlacement(
      uid: UserId,
      cp: CurrencyPair,
      broker: BrokerParameters,
      trigger: Option[OrderTrigger] = None
  ): F[TradeOrderPlacement] =
    for
      time  <- clock.now
      price <- fetchExitPrice(uid, cp)
    yield TradeOrderPlacement(uid, TradeOrder.Exit(cp, price), broker.account, time, trigger = trigger)

  override def closeOrderIfProfitIsOutsideRange(uid: UserId, cps: NonEmptyList[CurrencyPair], limits: Limits): F[Unit] =
    // One broker snapshot covers the whole batch. Overlapping batches must acquire their locks in the same order.
    val locks = cps.toList.distinct.sortBy(_.toString).traverse(cp => tradeMutex.lock((uid, cp)))
    locks.surround {
      for
        settings    <- runtime.loadTradeSettings(uid)
        foundOrders <- brokerClient.find(settings.broker, cps)
        _           <- foundOrders
          .filter(o => limits.min.exists(o.profit < _) || limits.max.exists(o.profit > _))
          .traverse_ { o =>
            exitPlacement(uid, o.currencyPair, settings.broker).flatMap(submitExit(settings.broker, _))
          }
      yield ()
    }

  private def submitExit(broker: BrokerParameters, exit: TradeOrderPlacement): F[Unit] =
    closeUpdate(broker, exit).flatMap(_.traverse_(dispatcher.dispatch))

  private def closeUpdate(broker: BrokerParameters, exit: TradeOrderPlacement): F[Option[Action.StateUpdate]] =
    submitClose(broker, exit, PublishMode.DeferEvent(isRetry = false)).flatMap {
      case CloseOutcome.Closed(placed)         => F.pure(Some(Action.ProcessTradeOrderPlacement(placed, PendingSettlement.Direct)))
      case CloseOutcome.Refused                => F.pure(None)
      case CloseOutcome.MarketClosed(tradeIds) => pendingExit(exit, tradeIds, None)
      case CloseOutcome.Unconfirmed(error)     =>
        logger.warn(error)(s"Checking original trades before retrying the close for ${exit.userId}/${exit.order.currencyPair}") >>
          pendingExit(exit, error.tradeIds.toList, None)
    }

  // The exit is held as a close, or as a flip when an entry is to follow it
  private def pendingExit(exit: TradeOrderPlacement, tradeIds: List[String], entry: Option[EntrySignal]): F[Option[Action.StateUpdate]] =
    ExitGuard.from(tradeIds, exit.order.referencePrice) match
      case Some(guard) =>
        val pending = entry match
          case Some(signal) => PendingOrder.Flip(exit.time, exit.broker, guard, signal)
          case None         => PendingOrder.Close(exit.time, exit.broker, guard, exit.trigger)
        F.pure(Some(Action.StorePendingOrder(exit.userId, exit.order.currencyPair, pending)))
      case None =>
        logger
          .error(s"Cannot identify the trades for ${exit.userId}/${exit.order.currencyPair}; check the broker position manually")
          .as(None)

  override def processMarketStateUpdate(state: MarketState): F[Option[Action.StateUpdate]] =
    evaluateRules(state, "rule evaluation")(findTriggeredAction(state, _))

  override def evaluateExitRules(state: MarketState): F[Option[Action.StateUpdate]] =
    if state.currentPosition.isEmpty then F.pure(None)
    else
      evaluateRules(state, "exit evaluation") { settings =>
        val previousProfile = state.previousProfile.getOrElse(MarketProfile())
        Rule.findTriggeredAction(settings.strategy.closeRules, state, previousProfile).filter(_ == TradeAction.ClosePosition)
      }

  private def evaluateRules(state: MarketState, context: String)(
      selectAction: TradeSettings => Option[TradeAction]
  ): F[Option[Action.StateUpdate]] = {
    val (uid, cp)            = (state.userId, state.currencyPair)
    val noUpdate             = Option.empty[Action.StateUpdate]
    def skip(reason: String) = logger.info(s"skipping $context for $uid/$cp: $reason").as(noUpdate)
    for
      config   <- runtime.load(uid)
      settings <- F.fromOption(config.trade, AppError.NotSetup("Trade"))
      update   <-
        if !state.configRevision.contains(config.revision) || state.sources != config.sources then skip("configuration changed")
        else if state.pendingOrder.exists(_.blocksRuleEvaluation) then skip("a pending order awaits confirmation")
        else selectAction(settings).fold(F.pure(noUpdate))(executeFreshRule(state, settings, _))
    yield update
  }

  private def executeFreshRule(state: MarketState, settings: TradeSettings, action: TradeAction): F[Option[Action.StateUpdate]] =
    val (uid, cp) = (state.userId, state.currencyPair)
    // Every order the rule leads to records the action, and the candle and configuration the rule was evaluated under
    val trigger = Some(OrderTrigger(action, state.lastTimeStateCandle, state.configRevision))

    def withEntryPrice(run: (Instant, BigDecimal) => F[Option[Action.StateUpdate]]): F[Option[Action.StateUpdate]] =
      for
        time   <- clock.now
        price  <- fetchLatestPrice(cp)
        update <- run(time, price)
      yield update

    action match
      case TradeAction.ClosePosition =>
        exitPlacement(uid, cp, settings.broker, trigger).flatMap(closeUpdate(settings.broker, _))
      case TradeAction.OpenLong    => withEntryPrice(openFresh(state, settings, TradeOrder.Position.Buy, _, _, trigger))
      case TradeAction.OpenShort   => withEntryPrice(openFresh(state, settings, TradeOrder.Position.Sell, _, _, trigger))
      case TradeAction.FlipToLong  => withEntryPrice(flipFresh(state, settings, TradeOrder.Position.Buy, _, _, trigger))
      case TradeAction.FlipToShort => withEntryPrice(flipFresh(state, settings, TradeOrder.Position.Sell, _, _, trigger))

  private def openFresh(
      state: MarketState,
      settings: TradeSettings,
      side: TradeOrder.Position,
      time: Instant,
      price: BigDecimal,
      trigger: Option[OrderTrigger]
  ): F[Option[Action.StateUpdate]] =
    val (uid, cp, broker) = (state.userId, state.currencyPair, settings.broker)
    val entry             = TradeOrderPlacement(uid, settings.trading.toOrder(side, cp, price), broker.account, time, trigger = trigger)
    positionAtBroker(broker, cp).flatMap {
      case Some(opened) if opened.position == side =>
        recordOpened(uid, broker, opened, time, PublishMode.DeferEvent(isRetry = false))
          .map(placed => Some(Action.ProcessTradeOrderPlacement(placed, PendingSettlement.Direct)))
      case _ =>
        submitFreshEntry(broker, entry, side).map {
          case EntryOutcome.Placed(placed) => Some(Action.ProcessTradeOrderPlacement(placed, PendingSettlement.Direct))
          case EntryOutcome.MarketClosed   =>
            val pending = PendingOrder.Open(time, broker.account, EntrySignal(side, state.lastTimeStateCandle, state.configRevision))
            Some(Action.StorePendingOrder(uid, cp, pending))
          case EntryOutcome.Cancelled => None
        }
    }

  private def flipFresh(
      state: MarketState,
      settings: TradeSettings,
      side: TradeOrder.Position,
      time: Instant,
      price: BigDecimal,
      trigger: Option[OrderTrigger]
  ): F[Option[Action.StateUpdate]] =
    val (uid, cp, broker) = (state.userId, state.currencyPair, settings.broker)
    val entrySignal       = EntrySignal(side, state.lastTimeStateCandle, state.configRevision)
    val exit              = TradeOrderPlacement(uid, TradeOrder.Exit(cp, Some(price)), broker.account, time, trigger = trigger)
    positionAtBroker(broker, cp).flatMap {
      case Some(opened) if opened.position == side =>
        recordOpened(uid, broker, opened, time, PublishMode.DeferEvent(isRetry = false))
          .map(placed => Some(Action.ProcessTradeOrderPlacement(placed, PendingSettlement.Direct)))
      case _ =>
        submitClose(broker, exit, PublishMode.DeferEvent(isRetry = false)).flatMap {
          case CloseOutcome.Closed(placedExit) =>
            entryTimeAfter(placedExit.time).flatMap { entryTime =>
              val entry = TradeOrderPlacement(
                uid,
                settings.trading.toOrder(side, cp, price),
                broker.account,
                entryTime,
                trigger = trigger
              )
              enterAfterFreshClose(broker, placedExit, entry, side)
            }
          case CloseOutcome.MarketClosed(tradeIds) =>
            pendingExit(exit, tradeIds, Some(entrySignal))
          case CloseOutcome.Unconfirmed(error) =>
            logger.warn(error)(s"Checking original trades before retrying the close for $uid/$cp") >>
              pendingExit(exit, error.tradeIds.toList, Some(entrySignal))
          case CloseOutcome.Refused => F.pure(None)
        }
    }

  // Publish one state transition: separate exit and entry events can arrive in either order.
  // Once the close succeeds, a failed fresh reversal entry leaves the pair flat rather than retrying or holding a pending entry.
  private def enterAfterFreshClose(
      broker: BrokerParameters,
      exit: TradeOrderPlacement,
      entry: TradeOrderPlacement,
      side: TradeOrder.Position
  ): F[Option[Action.StateUpdate]] =
    val (uid, cp)                            = (entry.userId, entry.order.currencyPair)
    val exitOnly: Option[Action.StateUpdate] = Some(Action.ProcessTradeOrderPlacement(exit, PendingSettlement.Direct))
    submitFreshEntry(broker, entry, side).attempt.flatMap {
      case Right(EntryOutcome.Placed(placed)) => F.pure(Some(Action.ProcessTradeOrderPlacement(placed, PendingSettlement.Direct)))
      case Right(EntryOutcome.MarketClosed | EntryOutcome.Cancelled) => F.pure(exitOnly)
      case Left(error: AppError.OrderOutcomeUnknown)                 =>
        logger
          .error(error)(s"could not verify the reversal entry for $uid/$cp after closing; check the broker position manually")
          .as(exitOnly)
      case Left(error) =>
        logger
          .warn(error)(s"entry failed after closing $uid/$cp during reversal; leaving the pair flat")
          .as(exitOnly)
    }

  // If the order-ID lookups failed, the position may still show the fill. A failed read here must never retry the POST.
  // Stored entries have their own read-only recovery via ResumePendingOrder.
  private def submitFreshEntry(broker: BrokerParameters, entry: TradeOrderPlacement, side: TradeOrder.Position): F[EntryOutcome] =
    val cp = entry.order.currencyPair
    placeWithBroker(broker, entry, PublishMode.DeferEvent(isRetry = false))
      .map { (placed, result) =>
        result.status match
          case OrderPlacementStatus.Success | OrderPlacementStatus.Pending => EntryOutcome.Placed(placed)
          case OrderPlacementStatus.MarketClosed                           => EntryOutcome.MarketClosed
          case _                                                           => EntryOutcome.Cancelled
      }
      .recoverWith { case unknown: AppError.OrderOutcomeUnknown =>
        positionAtBroker(broker, cp).attempt.flatMap {
          case Right(Some(opened)) if opened.position == side =>
            recordOpened(entry.userId, broker, opened, entry.time, PublishMode.DeferEvent(isRetry = false))
              .map(EntryOutcome.Placed(_))
          case _ => F.raiseError(unknown)
        }
      }

  override def retryPendingOrder(state: MarketState, requestedAt: Instant): F[RetryResult] = {
    val (uid, cp) = (state.userId, state.currencyPair)
    state.pendingOrder.filter(_.requestedAt == requestedAt) match
      case Some(order: PendingOrder.Submittable) =>
        runtime.loadTradeSettings(uid).flatMap { settings =>
          if settings.broker.account != order.account then
            logger.warn(s"Discarding pending ${order.action.print} for $uid/$cp: broker account changed").as(RetryResult.Discard)
          else
            orderToRetry(state, order).flatMap {
              case Some(close: PendingOrder.Close) =>
                retryExit(
                  state,
                  settings.broker,
                  close.exit,
                  close.trigger,
                  PublishMode.Publish(PendingSettlement.Settled(close.requestedAt))
                )(_ => F.pure(RetryResult.Done))
              case Some(open: PendingOrder.Open) => retryOpen(state, settings, open)
              case Some(flip: PendingOrder.Flip) => retryFlip(state, settings, flip)
              case None                          => F.pure(RetryResult.Discard)
            }
        }
      case _ => F.pure(RetryResult.Done)
  }

  // Oanda closes by instrument, not price. Use the original reference quote directly so weekend retries never hit market-data feeds.
  private def retryExit(
      state: MarketState,
      broker: BrokerParameters,
      guard: ExitGuard,
      trigger: Option[OrderTrigger],
      mode: PublishMode
  )(onClosed: TradeOrderPlacement => F[RetryResult]): F[RetryResult] =
    clock.now.flatMap { time =>
      val exit = TradeOrderPlacement(
        state.userId,
        TradeOrder.Exit(state.currencyPair, guard.referencePrice),
        broker.account,
        time,
        trigger = trigger
      )
      submitClose(broker, exit, mode, Some(guard.tradeIds)).flatMap {
        case CloseOutcome.Closed(placed)  => onClosed(placed)
        case CloseOutcome.MarketClosed(_) => F.pure(RetryResult.MarketClosed)
        case CloseOutcome.Refused         => F.pure(RetryResult.Discard)
        case CloseOutcome.Unconfirmed(e)  => F.raiseError(e)
      }
    }

  private def settleIfAlreadyOpen(
      state: MarketState,
      broker: BrokerParameters,
      opened: OpenedTradeOrder,
      settlement: PendingSettlement
  ): F[RetryResult] =
    if state.currentPosition.exists(_.position == opened.position) then F.pure(RetryResult.Discard)
    else clock.now.flatMap(recordOpened(state.userId, broker, opened, _, PublishMode.Publish(settlement))).as(RetryResult.Done)

  private def retryOpen(state: MarketState, settings: TradeSettings, open: PendingOrder.Open): F[RetryResult] =
    val (uid, cp, broker) = (state.userId, state.currencyPair, settings.broker)
    val side              = open.entry.side
    val settlement        = PendingSettlement.Settled(open.requestedAt)
    positionAtBroker(broker, cp).flatMap {
      case Some(opened) if opened.position == side => settleIfAlreadyOpen(state, broker, opened, settlement)
      case Some(_)                                 =>
        logger.warn(s"Discarding pending ${open.action.print} for $uid/$cp: the pair is no longer flat").as(RetryResult.Discard)
      case None if state.currentPosition.nonEmpty =>
        logger.warn(s"Discarding pending ${open.action.print} for $uid/$cp: the pair is no longer flat").as(RetryResult.Discard)
      case None =>
        for
          time  <- clock.now
          price <- fetchLatestPrice(cp)
          entry = TradeOrderPlacement(
            uid,
            settings.trading.toOrder(side, cp, price),
            broker.account,
            time,
            trigger = OrderTrigger.from(open)
          )
          (_, result) <- placeWithBroker(broker, entry, PublishMode.Publish(settlement))
        yield result.status match
          case OrderPlacementStatus.MarketClosed => RetryResult.MarketClosed
          case OrderPlacementStatus.Cancelled(_) => RetryResult.Discard
          case _                                 => RetryResult.Done
    }

  private def retryFlip(state: MarketState, settings: TradeSettings, flip: PendingOrder.Flip): F[RetryResult] =
    val (cp, broker) = (state.currencyPair, settings.broker)
    val settlement   = PendingSettlement.Settled(flip.requestedAt)
    positionAtBroker(broker, cp).flatMap {
      case Some(opened) if opened.position == flip.entry.side => settleIfAlreadyOpen(state, broker, opened, settlement)
      case _                                                  =>
        retryExit(state, broker, flip.exit, OrderTrigger.from(flip), PublishMode.DeferEvent(isRetry = true))(
          enterAfterRetriedFlipClose(_, settings, flip)
        )
    }

  // The exit is already confirmed at the broker. Fetch a fresh quote for the entry; if the feed is unavailable,
  // record only the confirmed close rather than opening on a stale quote.
  // An entry that the broker could not take yet leaves the flip stored: its next retry finds nothing to close and enters again.
  private def enterAfterRetriedFlipClose(
      exit: TradeOrderPlacement,
      settings: TradeSettings,
      flip: PendingOrder.Flip
  ): F[RetryResult] =
    val (uid, cp, broker) = (exit.userId, exit.order.currencyPair, settings.broker)
    val settlement        = PendingSettlement.Settled(flip.requestedAt)

    def publishExitOnly: F[RetryResult] =
      dispatcher.dispatch(Action.ProcessTradeOrderPlacement(exit, settlement)).as(RetryResult.Done)

    fetchLatestPrice(cp).attempt.flatMap {
      case Left(error) =>
        logger.warn(error)(s"Closing $uid/$cp without a fresh quote; skipping the flip entry") >>
          publishExitOnly
      case Right(price) =>
        entryTimeAfter(exit.time).flatMap { entryTime =>
          val entry = TradeOrderPlacement(
            uid,
            settings.trading.toOrder(flip.entry.side, cp, price),
            broker.account,
            entryTime,
            trigger = OrderTrigger.from(flip)
          )
          placeWithBroker(broker, entry, PublishMode.Publish(settlement))
            .map(_._2.status)
            .redeemWith(
              {
                // Leave the stored flip available for reconciliation unless the broker definitively rejected its entry.
                case error: AppError.ClientFailure =>
                  logger.warn(error)(s"entry rejected after closing $uid/$cp") >> publishExitOnly
                case error => F.raiseError(error)
              },
              {
                case OrderPlacementStatus.MarketClosed => F.pure(RetryResult.MarketClosed)
                case OrderPlacementStatus.Cancelled(_) => publishExitOnly
                case _ => F.pure(RetryResult.Done) // The entry placement already updates both sides of the flip.
              }
            )
        }
    }

  // Give the entry leg a timestamp strictly after the exit at MongoDB's millisecond precision,
  // so a delayed retry of the exit write cannot sort ahead of the entry in trade-orders.
  private def entryTimeAfter(exitTime: Instant): F[Instant] =
    val minNext = exitTime.truncatedTo(ChronoUnit.MILLIS).plusMillis(1)
    clock.now.map(now => if now.isAfter(minNext) then now else minNext)

  private def fetchLatestPrice(cp: CurrencyPair): F[BigDecimal] =
    F.timeout(marketDataClient.latestPrice(cp), quoteTimeout).map(p => BigDecimal(p.close))

  // Oanda closes by instrument, not price, so a missing quote never blocks an exit.
  private def fetchExitPrice(uid: UserId, cp: CurrencyPair): F[Option[BigDecimal]] =
    fetchLatestPrice(cp)
      .map(Some(_))
      .handleErrorWith { error =>
        logger.warn(error)(s"Could not fetch live quote for exit on $uid/$cp; closing without a reference price").as(None)
      }

  override def recoverPendingEntry(state: MarketState, order: PendingOrder): F[Option[TradeOrderPlacement]] =
    val (uid, cp) = (state.userId, state.currencyPair)
    order.entrySide match
      case None       => F.pure(None)
      case Some(side) =>
        runtime.loadTradeSettings(uid).flatMap { settings =>
          if settings.broker.account != order.account then F.pure(None)
          else
            positionAtBroker(settings.broker, cp).flatMap {
              case Some(opened) if opened.position == side =>
                restorePlacement(uid, settings.broker, order, opened).map(Some(_))
              case None if order.hasExit =>
                // A flip whose close already succeeded before its entry failed or restarted leaves the broker flat
                // with the Exit recorded in orderRepository. Replay that Exit instead of retrying an empty close.
                orderRepository
                  .findLatestBy(uid, cp)
                  .map(_.filter { saved =>
                    !saved.order.isEnter && saved.broker == order.account && !saved.time.isBefore(order.requestedAt)
                  })
              case _ => F.pure(None)
            }
        }

  // A restart can fall between the fill, saving the order and applying it to market state.
  private def restorePlacement(
      uid: UserId,
      broker: BrokerParameters,
      order: PendingOrder,
      opened: OpenedTradeOrder
  ): F[TradeOrderPlacement] =
    def matches(saved: TradeOrderPlacement): Boolean = saved.order match
      case entry: TradeOrder.Enter =>
        entry.position == opened.position && saved.broker == order.account && !saved.time.isBefore(order.requestedAt)
      case _ => false

    orderRepository.findLatestBy(uid, opened.currencyPair).flatMap {
      case Some(saved) if matches(saved) =>
        F.pure(saved.copy(brokerPosition = Some(BrokerPosition.from(opened))))
      case _ =>
        clock.now.flatMap(recordOpened(uid, broker, opened, _, PublishMode.DeferEvent(isRetry = true)))
    }

  // The exit is sent under any configuration, including one that no longer loads. The entry is sent only under the candle and
  // the configuration that signalled it. A configuration that could not be read says nothing about either, so the attempt
  // fails and the next one reads it again.
  private def orderToRetry(state: MarketState, order: PendingOrder.Submittable): F[Option[PendingOrder.Submittable]] = order match
    case close: PendingOrder.Close => F.pure(Some(close))
    case _                         =>
      runtime.load(state.userId).attempt.flatMap {
        case Right(config) =>
          val sameConfig = state.configRevision.contains(config.revision) && state.sources == config.sources
          F.pure(if sameConfig then order.validFor(state.lastTimeStateCandle, state.configRevision) else order.withoutEntry)
        case Left(_: AppError.FailedValidation) => F.pure(order.withoutEntry)
        case Left(error)                        => F.raiseError(error)
      }

  private def findTriggeredAction(state: MarketState, settings: TradeSettings): Option[TradeAction] = {
    val previousProfile = state.previousProfile.getOrElse(MarketProfile())
    val closeAction     = Rule.findTriggeredAction(settings.strategy.closeRules, state, previousProfile)
    val openAction      = Rule.findTriggeredAction(settings.strategy.openRules, state, previousProfile)
    // An explicit close takes priority over a reversal.
    (state.currentPosition, closeAction, openAction) match {
      case (Some(_), Some(action), _)                                                                => Some(action)
      case (Some(pos), None, Some(TradeAction.OpenShort)) if pos.position == TradeOrder.Position.Buy =>
        Some(TradeAction.FlipToShort)
      case (Some(pos), None, Some(TradeAction.OpenLong)) if pos.position == TradeOrder.Position.Sell =>
        Some(TradeAction.FlipToLong)
      case (None, _, action) => action
      case _                 => None
    }
  }

  private def recordOpened(
      uid: UserId,
      broker: BrokerParameters,
      opened: OpenedTradeOrder,
      time: Instant,
      mode: PublishMode
  ): F[TradeOrderPlacement] =
    val cp = opened.currencyPair
    brokerClient
      .findEntryExecutions(broker, cp, opened.position)
      .handleErrorWith(error => logger.warn(s"Could not retrieve fills for $cp: $error").as(Nil))
      .flatMap { executions =>
        val order     = TradeOrder.Enter(opened.position, cp, opened.openPrice, opened.volume)
        val recovered = TradeOrderPlacement(uid, order, broker.account, time, executions, Some(BrokerPosition.from(opened)))
        recordOrderPlacement(recovered, OrderPlacementStatus.Success, mode).as(recovered)
      }

  private def submitClose(
      broker: BrokerParameters,
      exit: TradeOrderPlacement,
      mode: PublishMode,
      guard: Option[NonEmptyList[String]] = None
  ): F[CloseOutcome] =
    placeWithBroker(broker, exit, mode, guard).attempt.flatMap {
      case Left(error: AppError.CloseOutcomeUnknown)                  => F.pure(CloseOutcome.Unconfirmed(error))
      case Left(error)                                                => F.raiseError(error)
      case Right((placed, result)) if result.status.canOpenAfterClose => F.pure(CloseOutcome.Closed(placed))
      case Right((_, OrderPlacementResult.MarketClosed(ids)))         => F.pure(CloseOutcome.MarketClosed(ids))
      case Right(_)                                                   => F.pure(CloseOutcome.Refused)
    }

  private def placeWithBroker(
      broker: BrokerParameters,
      top: TradeOrderPlacement,
      mode: PublishMode,
      guard: Option[NonEmptyList[String]] = None
  ): F[(TradeOrderPlacement, OrderPlacementResult)] =
    for
      result <- (guard, top.order) match
        case (Some(tradeIds), exit: TradeOrder.Exit) => brokerClient.closeIfUnchanged(broker, exit, tradeIds)
        case _                                       => brokerClient.submit(broker, top.order)
      brokerPosition <- (top.order, result.status) match
        case (enter: TradeOrder.Enter, OrderPlacementStatus.Success) => readBrokerPosition(broker, enter.currencyPair).map(Some(_))
        case _                                                       => F.pure(None)
      placed = top.copy(executions = result.executions, brokerPosition = brokerPosition)
      _ <- result match
        case OrderPlacementResult.Pending(ref) if top.order.isEnter =>
          logger.warn(s"Entry order is pending at broker ($ref), its entry price is unknown until it fills: ${top.order}")
        case OrderPlacementResult.FilledWithoutExecution(orderId) =>
          logger.warn(s"Order filled at broker (order $orderId) without execution details, its fill price is unknown: ${top.order}")
        case _ => F.unit
      _ <- recordOrderPlacement(placed, result.status, mode)
    yield placed -> result

  override def findBrokerPosition(uid: UserId, cp: CurrencyPair): F[BrokerPosition] =
    runtime.loadTradeSettings(uid).flatMap(ts => readBrokerPosition(ts.broker, cp))

  // A pair has at most one position at the broker: the read fails when both of its sides are open.
  private def positionAtBroker(broker: BrokerParameters, cp: CurrencyPair): F[Option[OpenedTradeOrder]] =
    brokerClient.find(broker, NonEmptyList.one(cp)).map(_.find(_.currencyPair == cp))

  // The broker tracks the position's entry price across all of its trades, so it is read back rather than derived from fills
  private def readBrokerPosition(broker: BrokerParameters, cp: CurrencyPair): F[BrokerPosition] =
    positionAtBroker(broker, cp)
      .map(_.fold(BrokerPosition.Flat)(BrokerPosition.from))
      .handleErrorWith { error =>
        logger.warn(s"Could not read the $cp position at the broker, its entry price is unknown: $error").as(BrokerPosition.Unknown)
      }

  // Isolate persistence failures after the broker has already confirmed the order so only the failed write retries, never the decision.
  private def persistStatus(top: TradeOrderPlacement, status: OrderPlacementStatus): F[Unit] =
    orderStatusRepository.save(top, status).handleErrorWith { error =>
      logger.warn(error)(s"Failed to save order status for ${top.userId}/${top.order.currencyPair}; retrying write") *>
        dispatcher.dispatch(Action.Retried(Action.SaveOrderStatus(top, status), 1))
    }

  private def persistOrder(top: TradeOrderPlacement): F[Unit] =
    orderRepository.save(top).handleErrorWith { error =>
      logger.warn(error)(s"Failed to save trade order for ${top.userId}/${top.order.currencyPair}; retrying write") *>
        dispatcher.dispatch(Action.Retried(Action.SaveTradeOrder(top), 1))
    }

  private def recordOrderPlacement(
      top: TradeOrderPlacement,
      status: OrderPlacementStatus,
      mode: PublishMode
  ): F[Unit] = {
    val retried = mode.retried
    // A flip may find its original position already closed.
    val nothingToClose = mode.settlement.isEmpty && status == OrderPlacementStatus.NoPosition

    def publish: F[Unit] =
      mode.settlement.traverse_(settlement => dispatcher.dispatch(Action.ProcessTradeOrderPlacement(top, settlement)))

    for
      // A pending order may be sent hundreds of times over a weekend: only an attempt that changed something is recorded
      _ <- F.unlessA(retried && (status == OrderPlacementStatus.MarketClosed || nothingToClose))(persistStatus(top, status))
      _ <- status match
        case OrderPlacementStatus.Pending if !top.order.isEnter =>
          logger.warn(s"Close order is pending at broker: ${top.order}")
        case OrderPlacementStatus.Success | OrderPlacementStatus.Pending =>
          persistOrder(top) *> publish
        case OrderPlacementStatus.Cancelled(reason) =>
          logger.warn(s"Order was cancelled by broker: ${top.userId}-${top.order} - Reason: $reason")
        case OrderPlacementStatus.MarketClosed =>
          logger.info(s"Order was refused by broker because the market is closed: ${top.userId}-${top.order}")
        case OrderPlacementStatus.NoPosition =>
          val message = s"Order skipped, no open position to close: ${top.order}"
          (if retried then logger.info(message) else logger.warn(message)) *> publish
    yield ()
  }
}

object TradeService:
  def make[F[_]: {Temporal, Clock, Logger}](
      orderRepository: TradeOrderRepository[F],
      orderStatusRepository: OrderStatusRepository[F],
      brokerClient: BrokerClient[F],
      marketDataClient: MarketDataClient[F],
      dispatcher: ActionDispatcher[F],
      runtime: StrategyRuntime[F],
      quoteTimeout: FiniteDuration = 10.seconds
  ): F[TradeService[F]] =
    KeyedMutex[F, (UserId, CurrencyPair)].map { mutex =>
      LiveTradeService[F](orderRepository, orderStatusRepository, brokerClient, marketDataClient, dispatcher, runtime, mutex, quoteTimeout)
    }
