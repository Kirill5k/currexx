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
import scala.concurrent.duration.*

trait TradeService[F[_]]:
  // Lock before reading market state. Do not nest calls for the same user and pair.
  def withPairLock[A](uid: UserId, cp: CurrencyPair)(fa: F[A]): F[A]

  def getAllOrders(uid: UserId, sp: SearchParams): F[List[TradeOrderPlacement]]
  def getOrderStatistics(uid: UserId, sp: SearchParams): F[OrderStatistics]
  def processMarketStateUpdate(state: MarketState): F[Unit]
  def placeOrder(uid: UserId, order: TradeOrder, closePendingOrders: Boolean): F[Unit]
  def closeOpenOrders(uid: UserId): F[Unit]
  def closeOpenOrders(uid: UserId, cp: CurrencyPair): F[Unit]
  def closeOrderIfProfitIsOutsideRange(uid: UserId, cps: NonEmptyList[CurrencyPair], limits: Limits): F[Unit]
  def fetchMarketData(uid: UserId, cps: NonEmptyList[CurrencyPair], interval: Interval, candleCount: CandleCount): F[Unit]
  def findBrokerPosition(uid: UserId, cp: CurrencyPair): F[BrokerPosition]
  def retryPendingOrder(state: MarketState, requestedAt: Instant): F[RetryResult]
  // Reconcile a possible fill or already-recorded flip exit without submitting an order. True if a placement was published.
  def recoverPendingEntry(state: MarketState, order: PendingOrder): F[Boolean]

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
      case Publish(PendingSettlement.Direct) => false
      case Publish(_)                        => true
      case DeferEvent(isRetry)               => isRetry

    def settlement: Option[PendingSettlement] = this match
      case Publish(s)    => Some(s)
      case DeferEvent(_) => None

  private enum CloseOutcome:
    case Closed(placement: TradeOrderPlacement)
    case MarketClosed(tradeIds: List[String])
    case Unconfirmed(tradeIds: NonEmptyList[String], error: AppError.CloseOutcomeUnknown)
    case Refused

  override def withPairLock[A](uid: UserId, cp: CurrencyPair)(fa: F[A]): F[A] =
    tradeMutex.lock((uid, cp)).surround(fa)

  override def getAllOrders(uid: UserId, sp: SearchParams): F[List[TradeOrderPlacement]] =
    orderRepository.getAll(uid, sp)

  override def getOrderStatistics(uid: UserId, sp: SearchParams): F[OrderStatistics] =
    orderStatusRepository.getStatistics(uid, sp)

  override def fetchMarketData(uid: UserId, cps: NonEmptyList[CurrencyPair], interval: Interval, candleCount: CandleCount): F[Unit] =
    cps.parTraverse_ { cp =>
      marketDataClient
        .timeSeriesData(cp, interval, candleCount)
        .map(Action.ProcessMarketData(uid, _))
        .flatMap(dispatcher.dispatch)
        .handleErrorWith(error => logger.warn(error)(s"failed to fetch market data for $uid/$cp ($interval)"))
    }

  // The processor locks rule evaluation and retries before reading state. Direct submissions take the same lock here.
  override def placeOrder(uid: UserId, order: TradeOrder, closePendingOrders: Boolean): F[Unit] =
    withPairLock(uid, order.currencyPair)(placeManualOrder(uid, order, closePendingOrders))

  // The HTTP caller waits for the result, so refusals are reported back instead of scheduling a later order.
  private def placeManualOrder(uid: UserId, order: TradeOrder, closePendingOrders: Boolean): F[Unit] =
    for
      ts          <- runtime.loadTradeSettings(uid)
      open        <- if closePendingOrders then findOpenOrder(uid, order.currencyPair) else F.pure(None)
      closeStatus <- open.fold(F.pure(OrderPlacementStatus.NoPosition)) { _ =>
        exitPlacement(uid, order.currencyPair, ts.broker).flatMap(submitDirectOrder(ts.broker, _)).map(_.status)
      }
      _ <- F.raiseUnless(closeStatus.canOpenAfterClose) {
        val reason = closeStatus match
          case OrderPlacementStatus.Cancelled(reason) => s"prerequisite close was cancelled by broker: $reason"
          case OrderPlacementStatus.MarketClosed      => "prerequisite close was refused because the market is closed"
          case _                                      => "prerequisite close is still pending"
        AppError.OrderPlacementBlocked(order.currencyPair, reason)
      }
      time   <- clock.now
      result <- submitDirectOrder(ts.broker, TradeOrderPlacement(uid, order, ts.broker.account, time))
      _      <- result.status match
        case OrderPlacementStatus.Cancelled(reason) => AppError.OrderPlacementCancelled(order.currencyPair, reason).raiseError
        case OrderPlacementStatus.MarketClosed      => AppError.OrderPlacementCancelled(order.currencyPair, "market is closed").raiseError
        case _                                      => F.unit
    yield ()

  override def closeOpenOrders(uid: UserId): F[Unit] =
    Stream
      .evalSeq(orderRepository.getAllTradedCurrencies(uid))
      .evalMap(cp => closeOpenOrders(uid, cp))
      .compile
      .drain

  override def closeOpenOrders(uid: UserId, cp: CurrencyPair): F[Unit] =
    withPairLock(uid, cp) {
      findOpenOrder(uid, cp).flatMap(_.traverse_ { _ =>
        runtime.loadTradeSettings(uid)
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
    locks.surround(checkProfit(uid, cps, limits))

  private def checkProfit(uid: UserId, cps: NonEmptyList[CurrencyPair], limits: Limits): F[Unit] =
    for
      settings    <- runtime.loadTradeSettings(uid)
      foundOrders <- brokerClient.find(settings.broker, cps)
      _           <- foundOrders
        .filter(o => limits.min.exists(o.profit < _) || limits.max.exists(o.profit > _))
        .traverse_ { o =>
          exitPlacement(uid, o.currencyPair, settings.broker).flatMap(submitExit(settings.broker, _))
        }
    yield ()

  private def submitExit(broker: BrokerParameters, exit: TradeOrderPlacement): F[Unit] =
    submitClose(broker, exit, PublishMode.Publish(PendingSettlement.Direct)).flatMap {
      case CloseOutcome.Closed(_) | CloseOutcome.Refused => F.unit
      case CloseOutcome.MarketClosed(tradeIds)           => storePendingClose(exit, tradeIds)
      case CloseOutcome.Unconfirmed(tradeIds, error)     =>
        logger.warn(error)(s"Checking original trades before retrying the close for ${exit.userId}/${exit.order.currencyPair}") >>
          storePendingClose(exit, tradeIds.toList)
    }

  private def storePendingClose(exit: TradeOrderPlacement, tradeIds: List[String]): F[Unit] =
    ExitGuard.from(tradeIds, exit.order.referencePrice) match
      case Some(guard) =>
        dispatcher.dispatch(
          Action.StorePendingOrder(
            exit.userId,
            exit.order.currencyPair,
            PendingOrder.Close(exit.time, exit.broker, guard, exit.trigger)
          )
        )
      case None =>
        logger.error(s"Cannot identify the trades for ${exit.userId}/${exit.order.currencyPair}; check the broker position manually")

  private def storePendingFlip(exit: TradeOrderPlacement, tradeIds: List[String], entry: EntrySignal): F[Unit] =
    ExitGuard.from(tradeIds, exit.order.referencePrice) match
      case Some(guard) =>
        dispatcher.dispatch(
          Action.StorePendingOrder(exit.userId, exit.order.currencyPair, PendingOrder.Flip(exit.time, exit.broker, guard, entry))
        )
      case None =>
        logger.error(s"Cannot identify the trades for ${exit.userId}/${exit.order.currencyPair}; check the broker position manually")

  override def processMarketStateUpdate(state: MarketState): F[Unit] = {
    val (uid, cp) = (state.userId, state.currencyPair)
    for
      config   <- runtime.load(uid)
      settings <- F.fromOption(config.trade, AppError.NotSetup("Trade"))
      _        <-
        if !state.configRevision.contains(config.revision) || state.sources != config.sources then
          logger.info(s"skipping rule evaluation for $uid/$cp: configuration changed")
        // Until a pending exit is confirmed the broker may still hold the position, so the rules have nothing reliable to act on
        else if state.pendingOrder.exists(_.hasExit) then logger.info(s"skipping rule evaluation for $uid/$cp: an exit is pending")
        else findTriggeredAction(state, settings).traverse_(executeFreshRule(state, settings, _))
    yield ()
  }

  private def executeFreshRule(state: MarketState, settings: TradeSettings, action: TradeAction): F[Unit] =
    val (uid, cp) = (state.userId, state.currencyPair)
    // Every order the rule leads to records the action, and the candle and configuration the rule was evaluated under
    val trigger = Some(OrderTrigger(action, state.lastTimeStateCandle, state.configRevision))

    def withEntryPrice(run: (Instant, BigDecimal) => F[Unit]): F[Unit] =
      for
        time  <- clock.now
        price <- fetchLatestPrice(cp)
        _     <- run(time, price)
      yield ()

    action match
      case TradeAction.ClosePosition =>
        exitPlacement(uid, cp, settings.broker, trigger).flatMap(submitExit(settings.broker, _))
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
  ): F[Unit] =
    val (uid, cp, broker) = (state.userId, state.currencyPair, settings.broker)
    val entry             = TradeOrderPlacement(uid, settings.trading.toOrder(side, cp, price), broker.account, time, trigger = trigger)
    brokerClient.find(broker, NonEmptyList.one(cp)).map(_.find(_.currencyPair == cp)).flatMap {
      case Some(opened) if opened.position == side =>
        recordOpened(uid, broker, opened, time, PendingSettlement.Direct)
      case _ =>
        submitFreshEntry(broker, entry, side).flatMap {
          case OrderPlacementStatus.MarketClosed =>
            val pending = PendingOrder.Open(time, broker.account, EntrySignal(side, state.lastTimeStateCandle, state.configRevision))
            dispatcher.dispatch(Action.StorePendingOrder(uid, cp, pending))
          case _ => F.unit
        }
    }

  private def flipFresh(
      state: MarketState,
      settings: TradeSettings,
      side: TradeOrder.Position,
      time: Instant,
      price: BigDecimal,
      trigger: Option[OrderTrigger]
  ): F[Unit] =
    val (uid, cp, broker) = (state.userId, state.currencyPair, settings.broker)
    val entrySignal       = EntrySignal(side, state.lastTimeStateCandle, state.configRevision)
    val exit              = TradeOrderPlacement(uid, TradeOrder.Exit(cp, Some(price)), broker.account, time, trigger = trigger)
    val entry             = TradeOrderPlacement(uid, settings.trading.toOrder(side, cp, price), broker.account, time, trigger = trigger)
    brokerClient.find(broker, NonEmptyList.one(cp)).map(_.find(_.currencyPair == cp)).flatMap {
      case Some(opened) if opened.position == side =>
        recordOpened(uid, broker, opened, time, PendingSettlement.Direct)
      case _ =>
        submitClose(broker, exit, PublishMode.DeferEvent(isRetry = false)).flatMap {
          case CloseOutcome.Closed(placedExit) =>
            enterAfterFreshClose(broker, placedExit, entry, entrySignal)
          case CloseOutcome.MarketClosed(tradeIds) =>
            storePendingFlip(exit, tradeIds, entrySignal)
          case CloseOutcome.Unconfirmed(tradeIds, error) =>
            logger.warn(error)(s"Checking original trades before retrying the close for $uid/$cp") >>
              storePendingFlip(exit, tradeIds.toList, entrySignal)
          case CloseOutcome.Refused => F.unit
        }
    }

  // Publish one state transition: separate exit and entry events can arrive in either order.
  private def enterAfterFreshClose(
      broker: BrokerParameters,
      exit: TradeOrderPlacement,
      entry: TradeOrderPlacement,
      entrySignal: EntrySignal
  ): F[Unit] =
    val remainingEntry: PendingOrder.Open = PendingOrder.Open(entry.time, entry.broker, entrySignal)

    def publishExitOnly: F[Unit] =
      dispatcher.dispatch(Action.ProcessTradeOrderPlacement(exit, PendingSettlement.Direct))

    def publishPartialFlip: F[Unit] =
      dispatcher.dispatch(Action.ProcessTradeOrderPlacement(exit, PendingSettlement.PartialFlip(None, remainingEntry)))

    submitFreshEntry(broker, entry, entrySignal.side).redeemWith(
      {
        case _: AppError.BrokerUnavailable => publishPartialFlip
        case error                         => publishExitOnly >> F.raiseError(error)
      },
      {
        case OrderPlacementStatus.MarketClosed => publishPartialFlip
        case OrderPlacementStatus.Cancelled(_) => publishExitOnly
        case _                                 => F.unit // The entry placement already updates both sides of the flip.
      }
    )

  // If the order-ID lookups failed, the position may still show the fill. A failed read here must never retry the POST.
  // Stored entries have their own read-only recovery via ResumePendingOrder.
  private def submitFreshEntry(broker: BrokerParameters, entry: TradeOrderPlacement, side: TradeOrder.Position): F[OrderPlacementStatus] =
    val cp = entry.order.currencyPair
    placeWithBroker(broker, entry, PublishMode.Publish(PendingSettlement.Direct)).map(_._2.status).recoverWith {
      case unknown: AppError.OrderOutcomeUnknown =>
        brokerClient
          .find(broker, NonEmptyList.one(cp))
          .map(_.find(p => p.currencyPair == cp && p.position == side))
          .attempt
          .flatMap {
            case Right(Some(opened)) =>
              recordOpened(entry.userId, broker, opened, entry.time, PendingSettlement.Direct).as(OrderPlacementStatus.Success)
            case _ => F.raiseError(unknown)
          }
    }

  override def retryPendingOrder(state: MarketState, requestedAt: Instant): F[RetryResult] = {
    val (uid, cp) = (state.userId, state.currencyPair)
    state.pendingOrder.filter(_.requestedAt == requestedAt) match
      case None        => F.pure(RetryResult.Done)
      case Some(order) =>
        runtime.loadTradeSettings(uid).flatMap { settings =>
          if settings.broker.account != order.account then
            logger.warn(s"Discarding pending ${order.action.print} for $uid/$cp: broker account changed").as(RetryResult.Discard)
          else
            orderToRetry(state, order).flatMap {
              case Some(close: PendingOrder.Close) => retryClose(state, settings, close)
              case Some(open: PendingOrder.Open)   => retryOpen(state, settings, open)
              case Some(flip: PendingOrder.Flip)   => retryFlip(state, settings, flip)
              case None                            => F.pure(RetryResult.Discard)
            }
        }
  }

  // Oanda closes by instrument, not price. Use the original reference quote directly so weekend retries never hit market-data feeds.
  private def retryClose(state: MarketState, settings: TradeSettings, close: PendingOrder.Close): F[RetryResult] =
    clock.now.flatMap { time =>
      val exit = TradeOrderPlacement(
        state.userId,
        TradeOrder.Exit(state.currencyPair, close.exit.referencePrice),
        settings.broker.account,
        time,
        trigger = close.trigger
      )
      submitClose(settings.broker, exit, PublishMode.Publish(PendingSettlement.Settled(close.requestedAt)), Some(close.exit.tradeIds))
        .flatMap {
          case CloseOutcome.Closed(_)         => F.pure(RetryResult.Done)
          case CloseOutcome.MarketClosed(_)   => F.pure(RetryResult.MarketClosed)
          case CloseOutcome.Refused           => F.pure(RetryResult.Discard)
          case CloseOutcome.Unconfirmed(_, e) => F.raiseError(e)
        }
    }

  private def retryOpen(state: MarketState, settings: TradeSettings, open: PendingOrder.Open): F[RetryResult] =
    val (uid, cp, broker) = (state.userId, state.currencyPair, settings.broker)
    val side              = open.entry.side
    val settlement        = PendingSettlement.Settled(open.requestedAt)
    brokerClient.find(broker, NonEmptyList.one(cp)).map(_.find(_.currencyPair == cp)).flatMap {
      case Some(opened) if opened.position == side =>
        if state.currentPosition.exists(_.position == side) then F.pure(RetryResult.Discard)
        else clock.now.flatMap(time => recordOpened(uid, broker, opened, time, settlement)).as(RetryResult.Done)
      case Some(_) =>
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
    val (uid, cp, broker) = (state.userId, state.currencyPair, settings.broker)
    val side              = flip.entry.side
    val settlement        = PendingSettlement.Settled(flip.requestedAt)
    brokerClient.find(broker, NonEmptyList.one(cp)).map(_.find(_.currencyPair == cp)).flatMap {
      case Some(opened) if opened.position == side =>
        if state.currentPosition.exists(_.position == side) then F.pure(RetryResult.Discard)
        else clock.now.flatMap(time => recordOpened(uid, broker, opened, time, settlement)).as(RetryResult.Done)
      case _ =>
        clock.now.flatMap { time =>
          val exit =
            TradeOrderPlacement(uid, TradeOrder.Exit(cp, flip.exit.referencePrice), broker.account, time, trigger = OrderTrigger.from(flip))
          submitClose(broker, exit, PublishMode.DeferEvent(isRetry = true), Some(flip.exit.tradeIds)).flatMap {
            case CloseOutcome.Closed(placedExit) =>
              enterAfterRetriedFlipClose(placedExit, settings, flip).as(RetryResult.Done)
            case CloseOutcome.MarketClosed(_)   => F.pure(RetryResult.MarketClosed)
            case CloseOutcome.Refused           => F.pure(RetryResult.Discard)
            case CloseOutcome.Unconfirmed(_, e) => F.raiseError(e)
          }
        }
    }

  // The exit is already confirmed at the broker. Fetch a fresh quote for the entry; if the feed is unavailable,
  // record only the confirmed close rather than opening on a stale quote.
  private def enterAfterRetriedFlipClose(
      exit: TradeOrderPlacement,
      settings: TradeSettings,
      flip: PendingOrder.Flip
  ): F[Unit] =
    val (uid, cp, broker)                 = (exit.userId, exit.order.currencyPair, settings.broker)
    val settlement                        = PendingSettlement.Settled(flip.requestedAt)
    val remainingEntry: PendingOrder.Open = PendingOrder.Open(flip.requestedAt, broker.account, flip.entry)

    def publishExitOnly: F[Unit] =
      dispatcher.dispatch(Action.ProcessTradeOrderPlacement(exit, settlement))

    def publishPartialFlip: F[Unit] =
      dispatcher.dispatch(Action.ProcessTradeOrderPlacement(exit, PendingSettlement.PartialFlip(Some(flip.requestedAt), remainingEntry)))

    fetchLatestPrice(cp).attempt.flatMap {
      case Left(error) =>
        logger.warn(error)(s"Closing $uid/$cp without a fresh quote; skipping the flip entry") >>
          publishExitOnly
      case Right(price) =>
        val entry = TradeOrderPlacement(
          uid,
          settings.trading.toOrder(flip.entry.side, cp, price),
          broker.account,
          exit.time,
          trigger = OrderTrigger.from(flip)
        )
        placeWithBroker(broker, entry, PublishMode.Publish(settlement))
          .map(_._2.status)
          .redeemWith(
            {
              case _: AppError.BrokerUnavailable => publishPartialFlip
              // Leave the stored flip available for reconciliation unless the broker definitively rejected its entry.
              case error: AppError.ClientFailure =>
                logger.warn(error)(s"entry rejected after closing $uid/$cp") >> publishExitOnly
              case error => F.raiseError(error)
            },
            {
              case OrderPlacementStatus.MarketClosed => publishPartialFlip
              case OrderPlacementStatus.Cancelled(_) => publishExitOnly
              case _                                 => F.unit // The entry placement already updates both sides of the flip.
            }
          )
    }

  private def fetchLatestPrice(cp: CurrencyPair): F[BigDecimal] =
    F.timeout(marketDataClient.latestPrice(cp), quoteTimeout).map(p => BigDecimal(p.close))

  // Oanda closes by instrument, not price, so a missing quote never blocks an exit.
  private def fetchExitPrice(uid: UserId, cp: CurrencyPair): F[Option[BigDecimal]] =
    fetchLatestPrice(cp)
      .map(Some(_))
      .handleErrorWith { error =>
        logger.warn(error)(s"Could not fetch live quote for exit on $uid/$cp; closing without a reference price").as(None)
      }

  override def recoverPendingEntry(state: MarketState, order: PendingOrder): F[Boolean] =
    val (uid, cp) = (state.userId, state.currencyPair)
    order.entrySide match
      case None       => F.pure(false)
      case Some(side) =>
        runtime.loadTradeSettings(uid).flatMap { settings =>
          if settings.broker.account != order.account then F.pure(false)
          else
            brokerClient.find(settings.broker, NonEmptyList.one(cp)).flatMap { positions =>
              positions.find(p => p.currencyPair == cp && p.position == side) match
                case Some(opened) =>
                  restorePlacement(uid, settings.broker, order, opened).as(true)
                case None if order.hasExit && positions.forall(_.currencyPair != cp) =>
                  // A flip whose close already succeeded before its entry failed or restarted leaves the broker flat
                  // with the Exit recorded in orderRepository. Replay that Exit instead of retrying an empty close.
                  restoreFlipExit(uid, cp, order)
                case None => F.pure(false)
            }
        }

  // A restart can fall between the fill, saving the order and applying it to market state.
  private def restorePlacement(uid: UserId, broker: BrokerParameters, order: PendingOrder, opened: OpenedTradeOrder): F[Unit] =
    def matches(saved: TradeOrderPlacement): Boolean = saved.order match
      case entry: TradeOrder.Enter =>
        entry.position == opened.position && saved.broker == order.account && !saved.time.isBefore(order.requestedAt)
      case _ => false

    val settlement = PendingSettlement.Settled(order.requestedAt)
    orderRepository.findLatestBy(uid, opened.currencyPair).flatMap {
      case Some(saved) if matches(saved) =>
        val recovered = saved.copy(brokerPosition = Some(BrokerPosition.from(opened)))
        dispatcher.dispatch(Action.ProcessTradeOrderPlacement(recovered, settlement))
      case _ => clock.now.flatMap(time => recordOpened(uid, broker, opened, time, settlement))
    }

  private def restoreFlipExit(uid: UserId, cp: CurrencyPair, order: PendingOrder): F[Boolean] =
    def matches(saved: TradeOrderPlacement): Boolean = saved.order match
      case _: TradeOrder.Exit => saved.broker == order.account && !saved.time.isBefore(order.requestedAt)
      case _                  => false

    orderRepository.findLatestBy(uid, cp).flatMap {
      case Some(saved) if matches(saved) =>
        dispatcher.dispatch(Action.ProcessTradeOrderPlacement(saved, PendingSettlement.Settled(order.requestedAt))).as(true)
      case _ => F.pure(false)
    }

  // The exit is sent under any configuration, including one that no longer loads. The entry is sent only under the candle and
  // the configuration that signalled it. A configuration that could not be read says nothing about either, so the attempt
  // fails and the next one reads it again.
  private def orderToRetry(state: MarketState, order: PendingOrder): F[Option[PendingOrder]] = order match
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
      settlement: PendingSettlement
  ): F[Unit] =
    val cp = opened.currencyPair
    brokerClient
      .findEntryExecutions(broker, cp, opened.position)
      .handleErrorWith(error => logger.warn(s"Could not retrieve fills for $cp: $error").as(Nil))
      .flatMap { executions =>
        val order     = TradeOrder.Enter(opened.position, cp, opened.openPrice, opened.volume)
        val recovered = TradeOrderPlacement(uid, order, broker.account, time, executions, Some(BrokerPosition.from(opened)))
        recordOrderPlacement(recovered, OrderPlacementStatus.Success, PublishMode.Publish(settlement))
      }

  private def submitDirectOrder(broker: BrokerParameters, top: TradeOrderPlacement): F[OrderPlacementResult] =
    placeWithBroker(broker, top, PublishMode.Publish(PendingSettlement.Direct)).map(_._2)

  private def submitClose(
      broker: BrokerParameters,
      exit: TradeOrderPlacement,
      mode: PublishMode,
      guard: Option[NonEmptyList[String]] = None
  ): F[CloseOutcome] =
    placeWithBroker(broker, exit, mode, guard).attempt.flatMap {
      case Left(error: AppError.CloseOutcomeUnknown)                  => F.pure(CloseOutcome.Unconfirmed(error.tradeIds, error))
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

  // The broker tracks the position's entry price across all of its trades, so it is read back rather than derived from fills
  private def readBrokerPosition(broker: BrokerParameters, cp: CurrencyPair): F[BrokerPosition] =
    brokerClient
      .find(broker, NonEmptyList.one(cp))
      .map(_.find(_.currencyPair == cp).fold(BrokerPosition.Flat)(BrokerPosition.from))
      .handleErrorWith { error =>
        logger.warn(s"Could not read the $cp position at the broker, its entry price is unknown: $error").as(BrokerPosition.Unknown)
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
      _ <- F.unlessA(retried && (status == OrderPlacementStatus.MarketClosed || nothingToClose))(orderStatusRepository.save(top, status))
      _ <- status match
        case OrderPlacementStatus.Pending if !top.order.isEnter =>
          logger.warn(s"Close order is pending at broker: ${top.order}")
        case OrderPlacementStatus.Success | OrderPlacementStatus.Pending =>
          orderRepository.save(top) *> publish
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
