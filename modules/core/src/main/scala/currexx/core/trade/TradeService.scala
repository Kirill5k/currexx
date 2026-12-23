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
  // The caller commits the returned state update before releasing the pair lock.
  def processMarketStateUpdate(state: MarketState): F[Option[Action.StateUpdate]]
  def evaluateExitRules(state: MarketState): F[Option[Action.StateUpdate]]
  def saveOrderStatus(top: TradeOrderPlacement, status: OrderPlacementStatus): F[Unit]
  def saveTradeOrder(top: TradeOrderPlacement): F[Unit]
  def placeOrder(uid: UserId, order: TradeOrder): F[Unit]
  def closeOpenOrders(uid: UserId): F[Unit]
  def closeOpenOrders(uid: UserId, cp: CurrencyPair): F[Unit]
  def closeOrderIfProfitIsOutsideRange(uid: UserId, cps: NonEmptyList[CurrencyPair], limits: Limits): F[Unit]
  def fetchMarketData(uid: UserId, cps: NonEmptyList[CurrencyPair], interval: Interval, candleCount: CandleCount): F[Unit]
  def findBrokerPosition(uid: UserId, cp: CurrencyPair): F[BrokerPosition]
  // The caller applies a settled placement before releasing the pair lock.
  def retryPendingOrder(state: MarketState, requestedAt: Instant): F[RetryResult]
  // Reconcile a possible fill or already-recorded flip exit without submitting an order.
  // Returns the placement to apply directly under the pair lock, or None when no fill was found.
  def recoverPendingEntry(state: MarketState, order: PendingOrder): F[Option[TradeOrderPlacement]]

enum RetryResult:
  case Settled(placement: TradeOrderPlacement)
  case MarketClosed, Discard
  // The state no longer holds the order, or holds it only for reconciliation
  case NothingToRetry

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

  private enum CloseOutcome:
    case Closed(placement: TradeOrderPlacement)
    case MarketClosed(tradeIds: List[String])
    case Unconfirmed(error: AppError.CloseOutcomeUnknown)
    case Refused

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

  override def placeOrder(uid: UserId, order: TradeOrder): F[Unit] =
    withPairLock(uid, order.currencyPair) {
      for
        settings         <- runtime.loadTradeSettings(uid)
        time             <- clock.now
        (placed, result) <- placeWithBroker(settings.broker, TradeOrderPlacement(uid, order, settings.broker.account, time))
        _                <- result.status match
          case OrderPlacementStatus.Success | OrderPlacementStatus.NoPosition =>
            dispatcher.dispatch(Action.ProcessTradeOrderPlacement(placed, PendingSettlement.Direct))
          case OrderPlacementStatus.Pending if placed.order.isEnter =>
            dispatcher.dispatch(Action.ProcessTradeOrderPlacement(placed, PendingSettlement.Direct))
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
    submitClose(broker, exit).flatMap {
      case CloseOutcome.Closed(placed)         => F.pure(Some(Action.ProcessTradeOrderPlacement(placed, PendingSettlement.Direct)))
      case CloseOutcome.Refused                => F.pure(None)
      case CloseOutcome.MarketClosed(tradeIds) => pendingExit(exit, tradeIds)
      case CloseOutcome.Unconfirmed(error)     =>
        logger.warn(error)(s"Checking original trades before retrying the close for ${exit.userId}/${exit.order.currencyPair}") >>
          pendingExit(exit, error.tradeIds.toList)
    }

  private def pendingExit(exit: TradeOrderPlacement, tradeIds: List[String]): F[Option[Action.StateUpdate]] =
    ExitGuard.from(tradeIds, exit.order.referencePrice) match
      case Some(guard) =>
        val pending = PendingOrder.Close(exit.time, exit.broker, guard, exit.trigger)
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
    val trigger = Some(OrderTrigger(action, state.lastTimeStateCandle, state.configRevision))
    action match
      case TradeAction.ClosePosition =>
        exitPlacement(state.userId, state.currencyPair, settings.broker, trigger).flatMap(closeUpdate(settings.broker, _))
      case TradeAction.OpenLong    => enterFresh(state, settings, TradeOrder.Position.Buy, trigger)
      case TradeAction.OpenShort   => enterFresh(state, settings, TradeOrder.Position.Sell, trigger)
      case TradeAction.FlipToLong  => enterFresh(state, settings, TradeOrder.Position.FlipToBuy, trigger)
      case TradeAction.FlipToShort => enterFresh(state, settings, TradeOrder.Position.FlipToSell, trigger)

  private def enterFresh(
      state: MarketState,
      settings: TradeSettings,
      position: TradeOrder.Position,
      trigger: Option[OrderTrigger]
  ): F[Option[Action.StateUpdate]] =
    val (uid, cp, broker) = (state.userId, state.currencyPair, settings.broker)
    for
      time    <- clock.now
      price   <- fetchLatestPrice(cp)
      current <- positionAtBroker(broker, cp)
      update  <- current match
        case Some(opened) if opened.position == position.target =>
          recordOpened(uid, broker, opened, time)
            .map[Option[Action.StateUpdate]](placed => Some(Action.ProcessTradeOrderPlacement(placed, PendingSettlement.Direct)))
        case _ =>
          current
            .filter(_ => position.isFlip)
            .traverse { opened =>
              F.fromOption(
                ExitGuard.from(opened.tradeIds, Some(price)),
                AppError.OrderPlacementBlocked(cp, "Cannot identify the original trades for reversal")
              )
            }
            .flatMap { guard =>
              val signal = EntrySignal(position.target, state.lastTimeStateCandle, state.configRevision)
              val pending: PendingOrder.Open | PendingOrder.Flip = guard match
                case Some(exit) => PendingOrder.Flip(time, broker.account, exit, signal)
                case None       => PendingOrder.Open(time, broker.account, signal)
              val command = if guard.nonEmpty then position else position.target
              val order   = settings.trading.toOrder(command, cp, price).copy(expectedTradeIds = guard.map(_.tradeIds))
              val entry   = TradeOrderPlacement(uid, order, broker.account, time, trigger = trigger)
              submitFreshEntry(broker, entry, pending)
            }
    yield update

  private def submitFreshEntry(
      broker: BrokerParameters,
      entry: TradeOrderPlacement,
      pending: PendingOrder.Open | PendingOrder.Flip
  ): F[Option[Action.StateUpdate]] =
    val (uid, cp)                        = (entry.userId, entry.order.currencyPair)
    val held: Option[Action.StateUpdate] = Some(Action.StorePendingOrder(uid, cp, pending))
    placeWithBroker(broker, entry)
      .map[Option[Action.StateUpdate]] { (placed, result) =>
        result.status match
          case OrderPlacementStatus.Success | OrderPlacementStatus.Pending =>
            Some(Action.ProcessTradeOrderPlacement(placed, PendingSettlement.Direct))
          case OrderPlacementStatus.NoPosition if entry.order.isFlip =>
            Some(Action.ProcessTradeOrderPlacement(placed, PendingSettlement.Direct))
          case OrderPlacementStatus.MarketClosed => held
          case _                                 => None
      }
      .recoverWith {
        case unknown: AppError.OrderOutcomeUnknown =>
          pending match
            case flip: PendingOrder.Flip =>
              val reconcile =
                PendingOrder.Reconcile(flip.requestedAt, flip.account, flip.entry.side, Some(flip.exit), entry.trigger, unknown.orderRef)
              logger
                .warn(unknown)(s"Checking the broker before recovering the reversal for $uid/$cp")
                .as(Some(Action.StorePendingOrder(uid, cp, reconcile)))
            case open: PendingOrder.Open =>
              // A failed read must propagate the unknown outcome rather than repeat the entry POST.
              positionAtBroker(broker, cp).attempt.flatMap {
                case Right(Some(opened)) if opened.position == open.entry.side =>
                  recordOpened(uid, broker, opened, entry.time)
                    .map(placed => Some(Action.ProcessTradeOrderPlacement(placed, PendingSettlement.Direct)))
                case _ => F.raiseError(unknown)
              }
        case _: AppError.BrokerUnavailable if entry.order.isFlip => F.pure(held)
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
              case Some(close: PendingOrder.Close)                      => retryExit(state, settings.broker, close.exit, close.trigger)
              case Some(entry: (PendingOrder.Open | PendingOrder.Flip)) => retryEntry(state, settings, entry)
              case None                                                 => F.pure(RetryResult.Discard)
            }
        }
      case _ => F.pure(RetryResult.NothingToRetry)
  }

  // Oanda closes by instrument, not price. Use the original reference quote directly so weekend retries never hit market-data feeds.
  private def retryExit(
      state: MarketState,
      broker: BrokerParameters,
      guard: ExitGuard,
      trigger: Option[OrderTrigger]
  ): F[RetryResult] =
    clock.now.flatMap { time =>
      val exit = TradeOrderPlacement(
        state.userId,
        TradeOrder.Exit(state.currencyPair, guard.referencePrice, Some(guard.tradeIds)),
        broker.account,
        time,
        trigger = trigger
      )
      submitClose(broker, exit, isRetry = true).flatMap {
        case CloseOutcome.Closed(placed)  => F.pure(RetryResult.Settled(placed))
        case CloseOutcome.MarketClosed(_) => F.pure(RetryResult.MarketClosed)
        case CloseOutcome.Refused         => F.pure(RetryResult.Discard)
        case CloseOutcome.Unconfirmed(e)  => F.raiseError(e)
      }
    }

  private def settleIfAlreadyOpen(state: MarketState, broker: BrokerParameters, opened: OpenedTradeOrder): F[RetryResult] =
    if state.currentPosition.exists(_.position == opened.position) then F.pure(RetryResult.Discard)
    else clock.now.flatMap(recordOpened(state.userId, broker, opened, _)).map(RetryResult.Settled(_))

  private def retryEntry(
      state: MarketState,
      settings: TradeSettings,
      pending: PendingOrder.Open | PendingOrder.Flip
  ): F[RetryResult] =
    val (uid, cp, broker) = (state.userId, state.currencyPair, settings.broker)
    val (signal, guard)   = pending match
      case open: PendingOrder.Open => (open.entry, None)
      case flip: PendingOrder.Flip => (flip.entry, Some(flip.exit))

    positionAtBroker(broker, cp).flatMap { current =>
      (current, guard) match
        case (Some(opened), _) if opened.position == signal.side => settleIfAlreadyOpen(state, broker, opened)
        case (None, Some(exit))                                  =>
          // The original position is gone. Settle its guarded exit without opening a replacement.
          retryExit(state, broker, exit, OrderTrigger.from(pending))
        case (_, None) if current.nonEmpty || state.currentPosition.nonEmpty =>
          logger.warn(s"Discarding pending ${pending.action.print} for $uid/$cp: the pair is no longer flat").as(RetryResult.Discard)
        case _ =>
          for
            time  <- clock.now
            price <- fetchLatestPrice(cp)
            position = if guard.nonEmpty then signal.side.asFlip else signal.side
            order    = settings.trading.toOrder(position, cp, price).copy(expectedTradeIds = guard.map(_.tradeIds))
            entry    = TradeOrderPlacement(uid, order, broker.account, time, trigger = OrderTrigger.from(pending))
            (placed, result) <- placeWithBroker(broker, entry, isRetry = true)
          yield result.status match
            case OrderPlacementStatus.MarketClosed => RetryResult.MarketClosed
            case OrderPlacementStatus.Cancelled(_) => RetryResult.Discard
            case _                                 => RetryResult.Settled(placed)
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

  override def recoverPendingEntry(state: MarketState, order: PendingOrder): F[Option[TradeOrderPlacement]] =
    val (uid, cp) = (state.userId, state.currencyPair)
    order.entrySide match
      case None       => F.pure(None)
      case Some(side) =>
        runtime.loadTradeSettings(uid).flatMap { settings =>
          if settings.broker.account != order.account then
            order match
              case r: PendingOrder.Reconcile if r.orderRef.nonEmpty =>
                F.raiseError(AppError.BrokerUnavailable(s"Cannot check the unresolved reversal for $uid/$cp: broker account changed"))
              case _ => F.pure(None)
          else
            order match
              case r @ PendingOrder.Reconcile(_, _, _, _, _, Some(ref)) =>
                brokerClient.findOrder(settings.broker, ref).flatMap {
                  case Some(_: OrderPlacementResult.Pending) =>
                    F.raiseError(AppError.BrokerUnavailable(s"Reversal order for $uid/$cp still awaits confirmation"))
                  case Some(result) if result.status == OrderPlacementStatus.Success =>
                    restoreConfirmedEntry(state, settings, r, result).map(Some(_))
                  case _ => recoverFromPosition(state, settings.broker, order, side)
                }
              case _ => recoverFromPosition(state, settings.broker, order, side)
        }

  private def recoverFromPosition(
      state: MarketState,
      broker: BrokerParameters,
      order: PendingOrder,
      side: TradeOrder.Position
  ): F[Option[TradeOrderPlacement]] =
    positionAtBroker(broker, state.currencyPair).flatMap {
      case Some(opened) if opened.position == side =>
        restorePlacement(state.userId, broker, order, opened).map(Some(_))
      case None if order.hasExit =>
        // Recovery may find an exit already recorded by an earlier application build.
        orderRepository
          .findLatestBy(state.userId, state.currencyPair)
          .map(_.filter { saved =>
            !saved.order.isEnter && saved.broker == order.account && !saved.time.isBefore(order.requestedAt)
          })
      case _ => F.pure(None)
    }

  private def restoreConfirmedEntry(
      state: MarketState,
      settings: TradeSettings,
      pending: PendingOrder.Reconcile,
      result: OrderPlacementResult
  ): F[TradeOrderPlacement] =
    positionAtBroker(settings.broker, state.currencyPair).flatMap { current =>
      val execution = result.executions.headOption
      val price     = execution
        .map(_.price)
        .orElse(current.map(_.openPrice))
        .orElse(pending.exit.flatMap(_.referencePrice))
        .getOrElse(BigDecimal(0))
      val volume    = execution.map(_.volume).orElse(current.map(_.volume)).getOrElse(settings.trading.volume)
      val recovered = TradeOrderPlacement(
        state.userId,
        TradeOrder.Enter(pending.side, state.currencyPair, price, volume),
        pending.account,
        pending.requestedAt,
        result.executions,
        Some(current.fold[BrokerPosition](BrokerPosition.Flat)(BrokerPosition.from)),
        pending.trigger
      )
      recordOrderPlacement(recovered, result.status, isRetry = false).as(recovered)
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
        clock.now.flatMap(recordOpened(uid, broker, opened, _))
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
      time: Instant
  ): F[TradeOrderPlacement] =
    val cp = opened.currencyPair
    brokerClient
      .findEntryExecutions(broker, cp, opened.position)
      .handleErrorWith(error => logger.warn(s"Could not retrieve fills for $cp: $error").as(Nil))
      .flatMap { executions =>
        val order     = TradeOrder.Enter(opened.position, cp, opened.openPrice, opened.volume)
        val recovered = TradeOrderPlacement(uid, order, broker.account, time, executions, Some(BrokerPosition.from(opened)))
        recordOrderPlacement(recovered, OrderPlacementStatus.Success, isRetry = false).as(recovered)
      }

  private def submitClose(
      broker: BrokerParameters,
      exit: TradeOrderPlacement,
      isRetry: Boolean = false
  ): F[CloseOutcome] =
    placeWithBroker(broker, exit, isRetry)
      .map {
        case (placed, OrderPlacementResult.Filled(_) | OrderPlacementResult.FilledWithoutExecution(_) | OrderPlacementResult.NoPosition) =>
          CloseOutcome.Closed(placed)
        case (_, OrderPlacementResult.MarketClosed(ids)) => CloseOutcome.MarketClosed(ids)
        case _                                           => CloseOutcome.Refused
      }
      .recover { case error: AppError.CloseOutcomeUnknown => CloseOutcome.Unconfirmed(error) }

  private def placeWithBroker(
      broker: BrokerParameters,
      top: TradeOrderPlacement,
      isRetry: Boolean = false
  ): F[(TradeOrderPlacement, OrderPlacementResult)] =
    for
      result <- brokerClient.submit(broker, top.order)
      executed = top.order match
        case entry: TradeOrder.Enter => entry.copy(position = entry.position.target, expectedTradeIds = None)
        case exit: TradeOrder.Exit   => exit.copy(expectedTradeIds = None)
      placement = top.copy(order = executed)
      placed <- result match
        case pending: OrderPlacementResult.Pending if top.order.isFlip =>
          persistStatus(placement, pending.status) >> F.raiseError(
            AppError.OrderOutcomeUnknown(s"Reversal order ${pending.ref} is pending", Some(pending.ref))
          )
        case OrderPlacementResult.NoPosition if top.order.isFlip =>
          recordBrokerResult(broker, top.copy(order = TradeOrder.Exit(top.order.currencyPair, top.order.referencePrice)), result, isRetry)
        case _ => recordBrokerResult(broker, placement, result, isRetry)
    yield placed

  private def recordBrokerResult(
      broker: BrokerParameters,
      top: TradeOrderPlacement,
      result: OrderPlacementResult,
      isRetry: Boolean
  ): F[(TradeOrderPlacement, OrderPlacementResult)] =
    for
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
      _ <- recordOrderPlacement(placed, result.status, isRetry)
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

  private def recordOrderPlacement(top: TradeOrderPlacement, status: OrderPlacementStatus, isRetry: Boolean): F[Unit] =
    for
      // A pending order may be sent hundreds of times over a weekend: only an attempt that changed something is recorded
      _ <- F.unlessA(isRetry && status == OrderPlacementStatus.MarketClosed)(persistStatus(top, status))
      _ <- status match
        case OrderPlacementStatus.Pending if !top.order.isEnter =>
          logger.warn(s"Close order is pending at broker: ${top.order}")
        case OrderPlacementStatus.Success | OrderPlacementStatus.Pending =>
          persistOrder(top)
        case OrderPlacementStatus.Cancelled(reason) =>
          logger.warn(s"Order was cancelled by broker: ${top.userId}-${top.order} - Reason: $reason")
        case OrderPlacementStatus.MarketClosed =>
          logger.info(s"Order was refused by broker because the market is closed: ${top.userId}-${top.order}")
        case OrderPlacementStatus.NoPosition =>
          val message = s"Order skipped, no open position to close: ${top.order}"
          if isRetry then logger.info(message) else logger.warn(message)
    yield ()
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
