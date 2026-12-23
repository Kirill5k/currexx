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
import currexx.domain.market.{
  CandleCount,
  CurrencyPair,
  EntryResult,
  Interval,
  OpenedTradeOrder,
  OrderPlacementResult,
  OrderPlacementStatus,
  TradeOrder
}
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
  def placeOrder(uid: UserId, order: TradeOrder): F[Unit]
  def closeOpenOrders(uid: UserId): F[Unit]
  def closeOpenOrders(uid: UserId, cp: CurrencyPair): F[Unit]
  def closeOrderIfProfitIsOutsideRange(uid: UserId, cps: NonEmptyList[CurrencyPair], limits: Limits): F[Unit]
  def fetchMarketData(uid: UserId, cps: NonEmptyList[CurrencyPair], interval: Interval, candleCount: CandleCount): F[Unit]
  def findBrokerPosition(uid: UserId, cp: CurrencyPair): F[BrokerPosition]
  // The caller applies a settled placement before releasing the pair lock.
  def retryPendingOrder(state: MarketState, requestedAt: Instant): F[RetryResult]
  // Reconcile a possible fill without submitting an order.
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
    // The pair is flat, whether or not there was still a position to close
    case Closed(placement: TradeOrderPlacement)
    case MarketClosed(tradeIds: List[String])
    case Unconfirmed(error: AppError.CloseOutcomeUnknown)
    case Refused(reason: String)
    case Pending

  // What became of an entry, once every order that the broker answered is on record
  private enum EntryOutcome:
    case Placed(placement: TradeOrderPlacement)
    case AlreadyOpen(position: OpenedTradeOrder)
    // The pair was flat, and still is
    case MarketClosed
    case Refused(reason: String)
    // The opposite position is not closed, so the entry was not sent
    case NotClosed(close: CloseOutcome)
    // The opposite position is closed, but the entry is not confirmed open
    case ClosedOnly(exit: TradeOrderPlacement, reason: String)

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

  // The HTTP caller waits for the result, so a refusal is reported back instead of scheduling a later order.
  override def placeOrder(uid: UserId, order: TradeOrder): F[Unit] =
    withPairLock(uid, order.currencyPair) {
      for
        settings <- runtime.loadTradeSettings(uid)
        time     <- clock.now
        placement = TradeOrderPlacement(uid, order, settings.broker.account, time)
        _ <- order match
          case enter: TradeOrder.Enter => placeEntry(settings.broker, placement, enter)
          case _: TradeOrder.Exit      => submitClose(settings.broker, placement).flatMap(finishManualClose(placement, _))
      yield ()
    }

  private def placeEntry(broker: BrokerParameters, entry: TradeOrderPlacement, order: TradeOrder.Enter): F[Unit] =
    val cp = order.currencyPair
    submitEntry(broker, entry, order).flatMap {
      case EntryOutcome.Placed(placed)           => dispatcher.dispatch(applied(placed))
      case EntryOutcome.ClosedOnly(exit, reason) =>
        dispatcher.dispatch(applied(exit)) >> F.raiseError(AppError.ReversalIncomplete(cp, reason))
      case EntryOutcome.AlreadyOpen(position) =>
        F.raiseError(AppError.OrderPlacementBlocked(cp, s"a ${position.position.print} position is already open"))
      case EntryOutcome.MarketClosed                    => F.raiseError(AppError.OrderPlacementCancelled(cp, "market is closed"))
      case EntryOutcome.Refused(reason)                 => F.raiseError(AppError.OrderPlacementCancelled(cp, reason))
      case EntryOutcome.NotClosed(CloseOutcome.Pending) =>
        F.raiseError(AppError.OrderPlacementBlocked(cp, "the close of the opposite position is still pending"))
      case EntryOutcome.NotClosed(close) => finishManualClose(exitBefore(entry), close)
    }

  private def finishManualClose(exit: TradeOrderPlacement, close: CloseOutcome): F[Unit] =
    val cp = exit.order.currencyPair
    close match
      case CloseOutcome.MarketClosed(_) => F.raiseError(AppError.OrderPlacementCancelled(cp, "market is closed"))
      case CloseOutcome.Refused(reason) => F.raiseError(AppError.OrderPlacementCancelled(cp, reason))
      // It may still have closed, so it is checked and retried like any other close while the caller is told.
      case CloseOutcome.Unconfirmed(error)               => dispatchCloseUpdate(exit, close) >> F.raiseError(error)
      case CloseOutcome.Closed(_) | CloseOutcome.Pending => dispatchCloseUpdate(exit, close)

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
    submitClose(broker, exit).flatMap(dispatchCloseUpdate(exit, _))

  private def dispatchCloseUpdate(exit: TradeOrderPlacement, close: CloseOutcome): F[Unit] =
    closeUpdate(exit, close).flatMap(_.traverse_(dispatcher.dispatch))

  private def applied(placed: TradeOrderPlacement): Action.StateUpdate =
    Action.ProcessTradeOrderPlacement(placed, PendingSettlement.Direct)

  // An unfinished close is held as a close, or as a flip when an entry is to follow it.
  private def closeUpdate(
      exit: TradeOrderPlacement,
      close: CloseOutcome,
      entry: Option[EntrySignal] = None
  ): F[Option[Action.StateUpdate]] =
    val (uid, cp)                                                   = (exit.userId, exit.order.currencyPair)
    def hold(tradeIds: List[String]): F[Option[Action.StateUpdate]] =
      ExitGuard.from(tradeIds, exit.order.referencePrice) match
        case Some(guard) =>
          val pending = entry match
            case Some(signal) => PendingOrder.Flip(exit.time, exit.broker, guard, signal)
            case None         => PendingOrder.Close(exit.time, exit.broker, guard, exit.trigger)
          F.pure(Some(Action.StorePendingOrder(uid, cp, pending)))
        case None =>
          logger.error(s"Cannot identify the trades for $uid/$cp; check the broker position manually").as(None)

    close match
      case CloseOutcome.Closed(placed)                    => F.pure(Some(applied(placed)))
      case CloseOutcome.Refused(_) | CloseOutcome.Pending => F.pure(None)
      case CloseOutcome.MarketClosed(tradeIds)            => hold(tradeIds)
      case CloseOutcome.Unconfirmed(error)                =>
        logger.warn(error)(s"Checking original trades before retrying the close for $uid/$cp") >> hold(error.tradeIds.toList)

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
        for
          exit   <- exitPlacement(state.userId, state.currencyPair, settings.broker, trigger)
          close  <- submitClose(settings.broker, exit)
          update <- closeUpdate(exit, close)
        yield update
      // The broker's position, not the state's, decides whether there is an opposite one to close.
      case TradeAction.OpenLong | TradeAction.FlipToLong   => enterFresh(state, settings, TradeOrder.Position.Buy, trigger)
      case TradeAction.OpenShort | TradeAction.FlipToShort => enterFresh(state, settings, TradeOrder.Position.Sell, trigger)

  // An entry that is not placed after the close leaves the pair flat, and is neither held nor sent again.
  private def enterFresh(
      state: MarketState,
      settings: TradeSettings,
      side: TradeOrder.Position,
      trigger: Option[OrderTrigger]
  ): F[Option[Action.StateUpdate]] =
    val (uid, cp, broker) = (state.userId, state.currencyPair, settings.broker)
    val signal            = EntrySignal(side, state.lastTimeStateCandle, state.configRevision)
    for
      time  <- clock.now
      order <- entryOrder(settings, side, cp)
      entry = TradeOrderPlacement(uid, order, broker.account, time, trigger = trigger)
      update <- submitEntry(broker, entry, order).flatMap[Option[Action.StateUpdate]] {
        case EntryOutcome.Placed(placed)        => F.pure(Some(applied(placed)))
        case EntryOutcome.ClosedOnly(exit, _)   => F.pure(Some(applied(exit)))
        case EntryOutcome.AlreadyOpen(position) => recordOpened(uid, broker, position, time).map(placed => Some(applied(placed)))
        case EntryOutcome.MarketClosed          =>
          F.pure(Some(Action.StorePendingOrder(uid, cp, PendingOrder.Open(time, broker.account, signal))))
        case EntryOutcome.Refused(_)       => F.pure(None)
        case EntryOutcome.NotClosed(close) => closeUpdate(exitBefore(entry), close, Some(signal))
      }
    yield update

  private def entryOrder(settings: TradeSettings, side: TradeOrder.Position, cp: CurrencyPair): F[TradeOrder.Enter] =
    fetchLatestPrice(cp).map(settings.trading.toOrder(side, cp, _))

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
        TradeOrder.Exit(state.currencyPair, guard.referencePrice),
        broker.account,
        time,
        trigger = trigger
      )
      submitClose(broker, exit, Some(guard.tradeIds)).flatMap(closeRetryResult)
    }

  private def closeRetryResult(close: CloseOutcome): F[RetryResult] = close match
    case CloseOutcome.Closed(placed)                    => F.pure(RetryResult.Settled(placed))
    case CloseOutcome.MarketClosed(_)                   => F.pure(RetryResult.MarketClosed)
    case CloseOutcome.Refused(_) | CloseOutcome.Pending => F.pure(RetryResult.Discard)
    case CloseOutcome.Unconfirmed(error)                => F.raiseError(error)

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
            order <- entryOrder(settings, signal.side, cp)
            entry = TradeOrderPlacement(uid, order, broker.account, time, trigger = OrderTrigger.from(pending))
            outcome <- submitEntry(broker, entry, order, guard.map(_.tradeIds), isRetry = true)
            result  <- outcome match
              case EntryOutcome.Placed(placed)        => F.pure(RetryResult.Settled(placed))
              case EntryOutcome.ClosedOnly(exit, _)   => F.pure(RetryResult.Settled(exit))
              case EntryOutcome.AlreadyOpen(position) => settleIfAlreadyOpen(state, broker, position)
              case EntryOutcome.MarketClosed          => F.pure(RetryResult.MarketClosed)
              case EntryOutcome.Refused(_)            => F.pure(RetryResult.Discard)
              case EntryOutcome.NotClosed(close)      => closeRetryResult(close)
          yield result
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
          if settings.broker.account != order.account then F.pure(None)
          else
            positionAtBroker(settings.broker, cp)
              .flatMap(_.filter(_.position == side).traverse(restorePlacement(uid, settings.broker, order, _)))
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

  private def exitBefore(entry: TradeOrderPlacement): TradeOrderPlacement =
    entry.copy(order = TradeOrder.Exit(entry.order.currencyPair, entry.order.referencePrice))

  // Only a retry is guarded by the trades that the close was first requested for.
  private def submitClose(
      broker: BrokerParameters,
      exit: TradeOrderPlacement,
      guard: Option[NonEmptyList[String]] = None
  ): F[CloseOutcome] =
    brokerClient
      .close(broker, exit.order.currencyPair, guard)
      .flatMap(recordClose(broker, exit, _, isRetry = guard.nonEmpty))
      .recover { case error: AppError.CloseOutcomeUnknown => CloseOutcome.Unconfirmed(error) }

  private def recordClose(
      broker: BrokerParameters,
      exit: TradeOrderPlacement,
      result: OrderPlacementResult,
      isRetry: Boolean
  ): F[CloseOutcome] =
    recordBrokerResult(broker, exit, result, isRetry).map { placed =>
      result match
        case OrderPlacementResult.MarketClosed(tradeIds) => CloseOutcome.MarketClosed(tradeIds)
        case OrderPlacementResult.Cancelled(reason)      => CloseOutcome.Refused(reason)
        case OrderPlacementResult.Pending(_)             => CloseOutcome.Pending
        case _                                           => CloseOutcome.Closed(placed)
    }

  // The broker closes an opposite position first. Both orders are recorded, and an error is raised only when nothing was closed.
  private def submitEntry(
      broker: BrokerParameters,
      entry: TradeOrderPlacement,
      order: TradeOrder.Enter,
      guard: Option[NonEmptyList[String]] = None,
      isRetry: Boolean = false
  ): F[EntryOutcome] =
    brokerClient
      .enter(broker, order, guard)
      .flatMap {
        case EntryResult.AlreadyOpen(position)     => F.pure(EntryOutcome.AlreadyOpen(position))
        case EntryResult.Opened(result)            => recordEntry(broker, entry, result, isRetry)
        case EntryResult.NotClosed(result)         => recordClose(broker, exitBefore(entry), result, isRetry).map(EntryOutcome.NotClosed(_))
        case EntryResult.Reversed(closed, entered) => recordReversal(broker, entry, order.position, closed, entered)
      }
      .recoverWith {
        case error: AppError.CloseOutcomeUnknown   => F.pure(EntryOutcome.NotClosed(CloseOutcome.Unconfirmed(error)))
        case unknown: AppError.OrderOutcomeUnknown =>
          findUnconfirmedEntry(broker, entry, order.position).flatMap(F.fromOption(_, unknown)).map(EntryOutcome.Placed(_))
      }

  private def recordEntry(
      broker: BrokerParameters,
      entry: TradeOrderPlacement,
      result: OrderPlacementResult,
      isRetry: Boolean
  ): F[EntryOutcome] =
    recordBrokerResult(broker, entry, result, isRetry).map { placed =>
      result match
        case OrderPlacementResult.MarketClosed(_)   => EntryOutcome.MarketClosed
        case OrderPlacementResult.Cancelled(reason) => EntryOutcome.Refused(reason)
        case OrderPlacementResult.NoPosition        => EntryOutcome.Refused("no position")
        case _                                      => EntryOutcome.Placed(placed)
    }

  private def recordReversal(
      broker: BrokerParameters,
      requested: TradeOrderPlacement,
      side: TradeOrder.Position,
      closed: OrderPlacementResult,
      entered: Either[Throwable, OrderPlacementResult]
  ): F[EntryOutcome] =
    val (uid, cp) = (requested.userId, requested.order.currencyPair)
    // Strictly after the exit at MongoDB's millisecond precision, so a delayed write of the exit cannot sort ahead of the entry.
    val entry = requested.copy(time = requested.time.truncatedTo(ChronoUnit.MILLIS).plusMillis(1))
    recordBrokerResult(broker, exitBefore(requested), closed, isRetry = false).flatMap { exit =>
      def closedOnly(reason: String): EntryOutcome = EntryOutcome.ClosedOnly(exit, reason)
      entered match
        case Right(result) =>
          recordEntry(broker, entry, result, isRetry = false).map {
            case EntryOutcome.MarketClosed    => closedOnly("market is closed")
            case EntryOutcome.Refused(reason) => closedOnly(reason)
            case outcome                      => outcome
          }
        case Left(unknown: AppError.OrderOutcomeUnknown) =>
          findUnconfirmedEntry(broker, entry, side).flatMap {
            case Some(placed) => F.pure(EntryOutcome.Placed(placed))
            case None         =>
              logger
                .error(unknown)(s"could not verify the reversal entry for $uid/$cp after closing; check the broker position manually")
                .as(closedOnly(unknown.getMessage))
          }
        case Left(error) =>
          logger.warn(error)(s"entry failed after closing $uid/$cp during a reversal; leaving the pair flat") >>
            recordEntry(broker, entry, OrderPlacementResult.Cancelled(error.getMessage), isRetry = false).as(closedOnly(error.getMessage))
    }

  // If the order lookups failed, the position may still show the fill. A failed read here must never repeat the entry.
  private def findUnconfirmedEntry(
      broker: BrokerParameters,
      entry: TradeOrderPlacement,
      side: TradeOrder.Position
  ): F[Option[TradeOrderPlacement]] =
    positionAtBroker(broker, entry.order.currencyPair)
      .handleErrorWith { error =>
        logger.warn(error)(s"Could not read the position to verify an entry: ${entry.order}").as(None)
      }
      .flatMap(_.filter(_.position == side).traverse(recordOpened(entry.userId, broker, _, entry.time)))

  private def recordBrokerResult(
      broker: BrokerParameters,
      top: TradeOrderPlacement,
      result: OrderPlacementResult,
      isRetry: Boolean
  ): F[TradeOrderPlacement] =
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
    yield placed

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
