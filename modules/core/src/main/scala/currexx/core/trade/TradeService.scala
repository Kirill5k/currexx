package currexx.core.trade

import cats.syntax.applicativeError.*
import cats.data.{NonEmptyList, OptionT}
import cats.effect.implicits.parallelForGenSpawn
import cats.effect.kernel.Temporal
import cats.effect.std.KeyedMutex
import cats.syntax.apply.*
import cats.syntax.functor.*
import cats.syntax.flatMap.*
import cats.syntax.foldable.*
import cats.syntax.monadError.*
import cats.syntax.parallel.*
import cats.syntax.traverse.*
import currexx.clients.broker.{BrokerClient, BrokerParameters}
import currexx.clients.data.MarketDataClient
import currexx.core.common.action.{Action, ActionDispatcher}
import currexx.core.common.http.SearchParams
import currexx.core.market.{MarketProfile, MarketState}
import currexx.core.settings.{StrategyRuntime, TradeSettings}
import currexx.core.trade.db.{OrderStatusRepository, TradeOrderRepository, TradeSettingsRepository}
import currexx.domain.errors.AppError
import currexx.domain.market.{CandleCount, CurrencyPair, Interval, OpenedTradeOrder, OrderPlacementResult, OrderPlacementStatus, TradeOrder}
import currexx.domain.monitor.Limits
import kirill5k.common.cats.Clock
import currexx.domain.user.UserId
import fs2.Stream
import org.typelevel.log4cats.Logger

import java.time.Instant
import scala.concurrent.duration.*

trait TradeService[F[_]]:
  // Lock before reading market state. Do not nest calls for the same user and pair.
  private[core] def withPairLock[A](uid: UserId, cp: CurrencyPair)(fa: F[A]): F[A]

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
  // Reconcile a possible fill without submitting an order. True if a placement was published.
  def recoverPendingEntry(state: MarketState, order: PendingOrder): F[Boolean]

enum RetryResult:
  case Done, MarketClosed

final private class LiveTradeService[F[_]](
    private val settingsRepository: TradeSettingsRepository[F],
    private val orderRepository: TradeOrderRepository[F],
    private val orderStatusRepository: OrderStatusRepository[F],
    private val brokerClient: BrokerClient[F],
    private val marketDataClient: MarketDataClient[F],
    private val dispatcher: ActionDispatcher[F],
    private val runtime: StrategyRuntime[F],
    private val tradeMutex: KeyedMutex[F, (UserId, CurrencyPair)]
)(using
    F: Temporal[F],
    clock: Clock[F],
    logger: Logger[F]
) extends TradeService[F] {
  override private[core] def withPairLock[A](uid: UserId, cp: CurrencyPair)(fa: F[A]): F[A] =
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
    }

  // The processor locks rule evaluation and retries before reading state. Direct submissions take the same lock here.
  override def placeOrder(uid: UserId, order: TradeOrder, closePendingOrders: Boolean): F[Unit] =
    withPairLock(uid, order.currencyPair)(placeManualOrder(uid, order, closePendingOrders))

  // The HTTP caller waits for the result, so refusals are reported back instead of scheduling a later order.
  private def placeManualOrder(uid: UserId, order: TradeOrder, closePendingOrders: Boolean): F[Unit] =
    for
      open        <- if closePendingOrders then findOpenOrder(uid, order.currencyPair) else F.pure(None)
      closeStatus <- open.fold(F.pure(OrderPlacementStatus.NoPosition)) { top =>
        exitPlacement(top).flatMap(submitOrderPlacement(_)).map(_.status)
      }
      _ <- F.raiseUnless(canOpenAfterClose(closeStatus)) {
        val reason = closeStatus match
          case OrderPlacementStatus.Cancelled(reason) => s"prerequisite close was cancelled by broker: $reason"
          case OrderPlacementStatus.MarketClosed      => "prerequisite close was refused because the market is closed"
          case _                                      => "prerequisite close is still pending"
        AppError.OrderPlacementBlocked(order.currencyPair, reason)
      }
      ts     <- settingsRepository.get(uid)
      time   <- clock.now
      result <- submitOrderPlacement(TradeOrderPlacement(uid, order, ts.broker, time))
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
      findOpenOrder(uid, cp).flatMap(_.traverse_(top => exitPlacement(top).flatMap(submitExit)))
    }

  // The orders on record say whether a position is expected to be open
  private def findOpenOrder(uid: UserId, cp: CurrencyPair): F[Option[TradeOrderPlacement]] =
    orderRepository.findLatestBy(uid, cp).map(_.filter(_.order.isEnter))

  private def exitPlacement(top: TradeOrderPlacement): F[TradeOrderPlacement] =
    for
      time  <- clock.now
      price <- marketDataClient.latestPrice(top.order.currencyPair)
    yield TradeOrderPlacement(top.userId, TradeOrder.Exit(top.order.currencyPair, price.close), top.broker, time)

  private def canOpenAfterClose(status: OrderPlacementStatus): Boolean = status match
    case OrderPlacementStatus.Success | OrderPlacementStatus.NoPosition => true
    case _                                                              => false

  override def closeOrderIfProfitIsOutsideRange(uid: UserId, cps: NonEmptyList[CurrencyPair], limits: Limits): F[Unit] =
    // One broker snapshot covers the whole batch. Overlapping batches must acquire their locks in the same order.
    val locks = cps.toList.distinct.sortBy(_.toString).traverse(cp => tradeMutex.lock((uid, cp)))
    locks.surround(checkProfit(uid, cps, limits))

  private def checkProfit(uid: UserId, cps: NonEmptyList[CurrencyPair], limits: Limits): F[Unit] =
    for
      settings    <- settingsRepository.get(uid)
      foundOrders <- brokerClient.find(settings.broker, cps)
      time        <- clock.now
      _           <- foundOrders
        .filter(o => limits.min.exists(o.profit < _) || limits.max.exists(o.profit > _))
        .traverse_ { o =>
          val exit = TradeOrder.Exit(o.currencyPair, o.currentPrice)
          submitExit(TradeOrderPlacement(uid, exit, settings.broker, time))
        }
    yield ()

  private def submitExit(exit: TradeOrderPlacement): F[Unit] =
    submitAutomatedClose(exit, TradeAction.ClosePosition, None, None)(_ => F.unit).void

  // An unconfirmed PUT must never cause another unguarded close, even when the original request was a flip.
  private def submitAutomatedClose(
      exit: TradeOrderPlacement,
      action: TradeAction,
      signal: Option[MarketState],
      pending: Option[PendingOrder]
  )(onClosed: TradeOrderPlacement => F[Unit]): F[RetryResult] =
    placeWithBroker(exit, skipEvent = action != TradeAction.ClosePosition, pending).attempt.flatMap {
      case Left(error: AppError.CloseOutcomeUnknown) =>
        logger.warn(error)(s"Checking original trades before retrying the close for ${exit.userId}/${exit.order.currencyPair}") >>
          storePendingOrder(exit, action, error.tradeIds.toList, signal, "close outcome unknown").as(RetryResult.Done)
      case Left(error)                                                          => F.raiseError(error)
      case Right((placed, result)) if canOpenAfterClose(result.status)          => onClosed(placed).as(RetryResult.Done)
      case Right((_, OrderPlacementResult.MarketClosed(_))) if pending.nonEmpty => F.pure(RetryResult.MarketClosed)
      case Right((_, OrderPlacementResult.MarketClosed(Nil)))                   =>
        logger
          .error(s"Cannot identify the trades for ${exit.userId}/${exit.order.currencyPair}; check the broker position manually")
          .as(RetryResult.Done)
      case Right((_, OrderPlacementResult.MarketClosed(ids))) =>
        storePendingOrder(exit, action, ids, signal).as(RetryResult.Done)
      case Right(_) =>
        pending
          .traverse_(p => dispatcher.dispatch(Action.DiscardPendingOrder(exit.userId, exit.order.currencyPair, p.requestedAt)))
          .as(RetryResult.Done)
    }

  private def storePendingOrder(
      placement: TradeOrderPlacement,
      action: TradeAction,
      tradeIds: List[String],
      signal: Option[MarketState],
      reason: String = "market is closed"
  ): F[Unit] =
    val cp    = placement.order.currencyPair
    val order = PendingOrder(
      action,
      placement.time,
      placement.broker.account,
      tradeIds,
      signal.flatMap(_.lastTimeStateCandle),
      signal.flatMap(_.configRevision),
      reason = reason,
      referencePrice = Option.when(!placement.order.isEnter)(placement.order.price)
    )
    dispatcher.dispatch(Action.StorePendingOrder(placement.userId, cp, order))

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
        else findTriggeredAction(state, settings).traverse_(RuleExecution(state, settings, None).run)
    yield ()
  }

  override def retryPendingOrder(state: MarketState, requestedAt: Instant): F[RetryResult] = {
    val (uid, cp) = (state.userId, state.currencyPair)
    state.pendingOrder.filter(_.requestedAt == requestedAt) match
      case None                                     => F.pure(RetryResult.Done)
      case Some(order) if order.hasUnidentifiedExit =>
        logger.error(
          s"Cannot safely retry ${order.action.print} for $uid/$cp without original trade IDs; check the broker position manually"
        ) >>
          discard(state, requestedAt)
      case Some(order) =>
        settingsRepository.get(uid).flatMap { settings =>
          if settings.broker.account != order.account then
            logger.warn(s"Discarding pending ${order.action.print} for $uid/$cp: broker account changed") >>
              discard(state, requestedAt)
          else
            actionToRetry(state, order).flatMap {
              case Some(action) => RuleExecution(state, settings, Some(order)).run(action)
              case None         => discard(state, requestedAt)
            }
        }
  }

  private def discard(state: MarketState, requestedAt: Instant): F[RetryResult] =
    dispatcher.dispatch(Action.DiscardPendingOrder(state.userId, state.currencyPair, requestedAt)).as(RetryResult.Done)

  override def recoverPendingEntry(state: MarketState, order: PendingOrder): F[Boolean] =
    val (uid, cp) = (state.userId, state.currencyPair)
    val recovery  = for
      side      <- OptionT.fromOption[F](order.entrySide)
      settings  <- OptionT.liftF(settingsRepository.get(uid)) if settings.broker.account == order.account
      positions <- OptionT.liftF(brokerClient.find(settings.broker, NonEmptyList.one(cp)))
      opened    <- OptionT.fromOption[F](positions.find(p => p.currencyPair == cp && p.position == side))
      _         <- OptionT.liftF(restorePlacement(uid, settings.broker, order, opened))
    yield ()
    recovery.isDefined

  // A restart can fall between the fill, saving the order and applying it to market state.
  private def restorePlacement(uid: UserId, broker: BrokerParameters, order: PendingOrder, opened: OpenedTradeOrder): F[Unit] =
    def matches(saved: TradeOrderPlacement): Boolean = saved.order match
      case entry: TradeOrder.Enter =>
        entry.position == opened.position && saved.broker.account == order.account && !saved.time.isBefore(order.requestedAt)
      case _ => false

    orderRepository.findLatestBy(uid, opened.currencyPair).flatMap {
      case Some(saved) if matches(saved) =>
        val recovered = saved.copy(brokerPosition = Some(BrokerPosition.from(opened)))
        dispatcher.dispatch(Action.ProcessTradeOrderPlacement(recovered, Some(order.requestedAt)))
      case _ => clock.now.flatMap(time => recordOpened(uid, broker, opened, time, Some(order)))
    }

  // The exit is sent under any configuration, including one that no longer loads. The entry is sent only under the candle and
  // the configuration that signalled it. A configuration that could not be read says nothing about either, so the attempt
  // fails and the next one reads it again.
  private def actionToRetry(state: MarketState, order: PendingOrder): F[Option[TradeAction]] =
    if !order.hasEntry then F.pure(Some(order.action))
    else
      runtime.load(state.userId).attempt.flatMap {
        case Right(config) =>
          val sameConfig = state.configRevision.contains(config.revision) && state.sources == config.sources
          val sendable   = if sameConfig then order.validFor(state.lastTimeStateCandle, state.configRevision) else order.withoutEntry
          F.pure(sendable.map(_.action))
        case Left(_: AppError.FailedValidation) => F.pure(order.withoutEntry.map(_.action))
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
      pending: Option[PendingOrder]
  ): F[Unit] =
    val cp = opened.currencyPair
    brokerClient
      .findEntryExecutions(broker, cp, opened.position)
      .handleErrorWith(error => logger.warn(s"Could not retrieve fills for $cp: $error").as(Nil))
      .flatMap { executions =>
        val order     = TradeOrder.Enter(opened.position, cp, opened.openPrice, opened.volume)
        val recovered = TradeOrderPlacement(uid, order, broker, time, executions, Some(BrokerPosition.from(opened)))
        recordOrderPlacement(recovered, OrderPlacementStatus.Success, pending = pending)
      }

  final private class RuleExecution(state: MarketState, settings: TradeSettings, pending: Option[PendingOrder]):
    private val uid            = state.userId
    private val cp             = state.currencyPair
    private val broker         = settings.broker
    private val pendingOrderId = pending.map(_.requestedAt)

    def run(action: TradeAction): F[RetryResult] =
      clock.now.flatMap { time =>
        quote(action).flatMap {
          case (TradeAction.ClosePosition, price) =>
            val exit = TradeOrderPlacement(uid, TradeOrder.Exit(cp, price), broker, time)
            submitAutomatedClose(exit, TradeAction.ClosePosition, Some(state), pending)(_ => F.unit)
          case (TradeAction.OpenLong | TradeAction.FlipToLong, price)   => enter(TradeOrder.Position.Buy, action, time, price)
          case (TradeAction.OpenShort | TradeAction.FlipToShort, price) => enter(TradeOrder.Position.Sell, action, time, price)
        }
      }

    // Oanda closes by instrument, not price. The original quote is for the audit record only; never open on a stale quote.
    private def quote(action: TradeAction): F[(TradeAction, BigDecimal)] =
      val live = marketDataClient.latestPrice(cp).map(p => action -> BigDecimal(p.close))
      pending.filter(_.hasExit).flatMap(_.referencePrice) match
        case None           => live
        case Some(original) =>
          F.timeout(live, 10.seconds).handleErrorWith { error =>
            logger
              .warn(error)(s"Closing $uid/$cp without a fresh quote; retaining the original reference price")
              .as(TradeAction.ClosePosition -> original)
          }

    private def enter(side: TradeOrder.Position, action: TradeAction, time: Instant, price: BigDecimal): F[RetryResult] =
      val entry = TradeOrderPlacement(uid, settings.trading.toOrder(side, cp, price), broker, time)
      brokerClient.find(broker, NonEmptyList.one(cp)).map(_.find(_.currencyPair == cp)).flatMap {
        case Some(opened) if opened.position == side =>
          if pending.nonEmpty && state.currentPosition.exists(_.position == side) then discardRetry
          else recordOpened(uid, broker, opened, time, pending).as(RetryResult.Done)
        case _ if action == TradeAction.FlipToLong || action == TradeAction.FlipToShort =>
          val exit = entry.copy(order = TradeOrder.Exit(cp, price))
          submitAutomatedClose(exit, action, Some(state), pending)(enterAfterClose(_, entry, side))
        case held if pending.nonEmpty && (held.nonEmpty || state.currentPosition.nonEmpty) =>
          logger.warn(s"Discarding pending ${action.print} for $uid/$cp: the pair is no longer flat") >> discardRetry
        case _ =>
          submitEntry(entry, side).flatMap {
            case OrderPlacementStatus.MarketClosed if pending.nonEmpty => F.pure(RetryResult.MarketClosed)
            case OrderPlacementStatus.MarketClosed => storePendingOrder(entry, action, Nil, Some(state)).as(RetryResult.Done)
            case OrderPlacementStatus.Cancelled(_) => discardRetry
            case _                                 => F.pure(RetryResult.Done)
          }
      }

    // If the order-ID lookups failed, the position may still show the fill. A failed read here must never retry the POST.
    // Stored entries have their own read-only recovery via ResumePendingOrder.
    private def submitEntry(entry: TradeOrderPlacement, side: TradeOrder.Position): F[OrderPlacementStatus] =
      submitOrderPlacement(entry, pending).map(_.status).recoverWith {
        case unknown: AppError.OrderOutcomeUnknown if pending.isEmpty =>
          brokerClient.find(broker, NonEmptyList.one(cp)).map(_.find(p => p.currencyPair == cp && p.position == side)).attempt.flatMap {
            case Right(Some(opened)) => recordOpened(uid, broker, opened, entry.time, None).as(OrderPlacementStatus.Success)
            case _                   => F.raiseError(unknown)
          }
      }

    // Publish one state transition: separate exit and entry events can arrive in either order.
    private def enterAfterClose(exit: TradeOrderPlacement, entry: TradeOrderPlacement, side: TradeOrder.Position): F[Unit] =
      def publishExit(remaining: Option[PendingOrder] = None): F[Unit] =
        dispatcher.dispatch(Action.ProcessTradeOrderPlacement(exit, pendingOrderId, remaining))

      def keepEntry(reason: String): F[Unit] =
        val order = PendingOrder(
          if side == TradeOrder.Position.Buy then TradeAction.OpenLong else TradeAction.OpenShort,
          pendingOrderId.getOrElse(entry.time),
          broker.account,
          candleTime = state.lastTimeStateCandle,
          configRevision = state.configRevision,
          reason = reason
        )
        publishExit(Some(order))

      def onFailure(error: Throwable): F[Unit] = error match
        case _: AppError.BrokerUnavailable => keepEntry("broker unavailable")
        case _ if pending.isEmpty          => publishExit() >> F.raiseError(error)
        // Leave the stored flip available for reconciliation unless the broker definitively rejected its entry.
        case _: AppError.ClientFailure => logger.warn(error)(s"entry rejected after closing $uid/$cp") >> publishExit()
        case _                         => F.raiseError(error)

      submitEntry(entry, side).redeemWith(
        onFailure,
        {
          case OrderPlacementStatus.MarketClosed => keepEntry("market is closed")
          case OrderPlacementStatus.Cancelled(_) => publishExit()
          case _                                 => F.unit // The entry placement already updates both sides of the flip.
        }
      )

    private def discardRetry: F[RetryResult] =
      pendingOrderId.fold(F.pure(RetryResult.Done))(discard(state, _))

  private def submitOrderPlacement(top: TradeOrderPlacement, pending: Option[PendingOrder] = None): F[OrderPlacementResult] =
    placeWithBroker(top, skipEvent = false, pending).map(_._2)

  private def placeWithBroker(
      top: TradeOrderPlacement,
      skipEvent: Boolean,
      pending: Option[PendingOrder]
  ): F[(TradeOrderPlacement, OrderPlacementResult)] =
    for
      result <- (pending, top.order) match
        case (Some(held), exit: TradeOrder.Exit) =>
          F.fromOption(held.exitTradeIds, AppError.OrderPlacementBlocked(exit.currencyPair, "missing trade IDs"))
            .flatMap(brokerClient.closeIfUnchanged(top.broker, exit, _))
        case _ => brokerClient.submit(top.broker, top.order)
      brokerPosition <- (top.order, result.status) match
        case (enter: TradeOrder.Enter, OrderPlacementStatus.Success) => readBrokerPosition(top.broker, enter.currencyPair).map(Some(_))
        case _                                                       => F.pure(None)
      placed = top.copy(executions = result.executions, brokerPosition = brokerPosition)
      _ <- result match
        case OrderPlacementResult.Pending(ref) if top.order.isEnter =>
          logger.warn(s"Entry order is pending at broker ($ref), its entry price is unknown until it fills: ${top.order}")
        case OrderPlacementResult.FilledWithoutExecution(orderId) =>
          logger.warn(s"Order filled at broker (order $orderId) without execution details, its fill price is unknown: ${top.order}")
        case _ => F.unit
      _ <- recordOrderPlacement(placed, result.status, skipEvent, pending)
    yield placed -> result

  override def findBrokerPosition(uid: UserId, cp: CurrencyPair): F[BrokerPosition] =
    settingsRepository.get(uid).flatMap(ts => readBrokerPosition(ts.broker, cp))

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
      skipEvent: Boolean = false,
      pending: Option[PendingOrder]
  ): F[Unit] = {
    val retried = pending.nonEmpty
    // A flip may find its original position already closed.
    val nothingToClose = skipEvent && status == OrderPlacementStatus.NoPosition

    def publish: F[Unit] = F.whenA(!skipEvent)(dispatcher.dispatch(Action.ProcessTradeOrderPlacement(top, pending.map(_.requestedAt))))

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
      settingsRepo: TradeSettingsRepository[F],
      orderRepository: TradeOrderRepository[F],
      orderStatusRepository: OrderStatusRepository[F],
      brokerClient: BrokerClient[F],
      marketDataClient: MarketDataClient[F],
      dispatcher: ActionDispatcher[F],
      runtime: StrategyRuntime[F]
  ): F[TradeService[F]] =
    KeyedMutex[F, (UserId, CurrencyPair)].map { mutex =>
      LiveTradeService[F](settingsRepo, orderRepository, orderStatusRepository, brokerClient, marketDataClient, dispatcher, runtime, mutex)
    }
