package currexx.core.common.action

import cats.effect.{Deferred, Temporal}
import cats.syntax.apply.*
import cats.syntax.applicativeError.*
import cats.syntax.flatMap.*
import cats.syntax.foldable.*
import cats.syntax.functor.*
import currexx.core.monitor.MonitorService
import currexx.core.market.{MarketService, MarketState}
import currexx.core.settings.SettingsService
import currexx.core.signal.SignalService
import currexx.core.trade.{BrokerPosition, PendingOrder, PendingSettlement, RetryResult, TradeService}
import currexx.domain.errors.AppError
import currexx.domain.market.CurrencyPair
import currexx.domain.user.UserId
import fs2.Stream
import org.typelevel.log4cats.Logger

import java.time.Instant
import scala.concurrent.duration.*

trait ActionProcessor[F[_]]:
  def run: Stream[F, Unit]

final private class LiveActionProcessor[F[_]](
    private val dispatcher: ActionDispatcher[F],
    private val monitorService: MonitorService[F],
    private val signalService: SignalService[F],
    private val marketService: MarketService[F],
    private val tradeService: TradeService[F],
    private val settingsService: SettingsService[F],
    private val prepared: Deferred[F, Unit]
)(using
    F: Temporal[F],
    logger: Logger[F]
) extends ActionProcessor[F] {
  val MaxRetries = 5

  override def run: Stream[F, Unit] =
    dispatcher.actions.map(a => Stream.eval(handle(a))).parJoinUnbounded

  private def handle(action: Action): F[Unit] = {
    // The action to process, how many times it has been retried, and the wait that a retry starts with
    val (act, retries, delay) = action match
      case Action.Retried(retried, attempt) => (retried, attempt, Some(retryDelay(retried, attempt)))
      case first                            => (first, 0, None)

    val waited = delay.fold(F.unit)(d => logger.info(s"retrying ${act.logName} in $d (attempt $retries)") *> F.sleep(d))

    (waited *> processAction(act)).handleErrorWith(handleFailure(act, retries, _))
  }

  private def handleFailure(act: Action, retries: Int, error: Throwable): F[Unit] =
    (act, error) match
      case (retry: Action.RetryPendingOrder, _)              => handleRetryFailure(retry, error)
      case _ if isPersistent(act) && isRetryable(act, error) =>
        val message = s"failed to process ${act.logName} after $retries retries, it is repeated until it succeeds"
        // Reported where any other action would be given up, and then about once an hour
        val isReportDue = retries == MaxRetries || PendingOrder.isWarningDue(retries - MaxRetries)
        (if isReportDue then logger.error(error)(message) else logger.info(error)(message)) *>
          dispatcher.dispatch(Action.Retried(act, retries + 1))
      case _ if isPersistent(act) =>
        logger.error(error)(s"failed to process ${act.logName}: non-retryable domain error")
      case (_, _: AppError.BrokerUnavailable | _: AppError.MarketDataUnavailable) if retries < MaxRetries =>
        dispatcher.dispatch(Action.Retried(act, retries + 1))
      case (_, _: AppError.BrokerUnavailable | _: AppError.MarketDataUnavailable) =>
        logger.error(error)(s"failed to process ${act.logName} after $MaxRetries retries")
      case (Action.ProcessMarketStateUpdate(uid, cp, _, _, _), _: AppError.OrderOutcomeUnknown) =>
        logger.error(error)(s"could not verify the entry for $uid/$cp; check the broker position manually before resubmitting")
      case (_, _: AppError) =>
        logger.warn(error)(s"domain error while processing ${act.logName}")
      case _ if retries >= MaxRetries =>
        logger.error(error)(s"failed to process ${act.logName} after $MaxRetries retries")
      case _ =>
        dispatcher.dispatch(Action.Retried(act, retries + 1))

  private def handleRetryFailure(retry: Action.RetryPendingOrder, error: Throwable): F[Unit] =
    val Action.RetryPendingOrder(uid, cp, _, attempt) = retry
    val message                                       = s"failed to retry the pending order for $uid/$cp (attempt $attempt)"
    (if PendingOrder.isWarningDue(attempt) then logger.warn(error)(message) else logger.info(error)(message)) *>
      dispatcher.dispatch(retry.copy(attempt = attempt + 1))

  private def isRetryable(action: Action, error: Throwable): Boolean = (action, error) match
    // Missing trade settings prevent querying the broker during recovery; keep the reconciliation marker until settings return.
    case (_: Action.ResumePendingOrder, _: AppError.NotSetup)                                              => true
    case (_, _: AppError.BrokerUnavailable | _: AppError.MarketDataUnavailable | _: AppError.AccessDenied) => true
    case (_, _: AppError)                                                                                  => false
    case _                                                                                                 => true

  // Actions whose loss would stall a pending order, drop a monitor schedule, or lose confirmed order history are repeated until they succeed.
  private def isPersistent(action: Action): Boolean = action match
    case _: Action.StorePendingOrder | _: Action.DiscardPendingOrder => true
    case _: Action.ResumePendingOrder | Action.ResumePendingOrders   => true
    case Action.ProcessTradeOrderPlacement(_, settlement)            => settlement.keepsPendingOrder
    case _: Action.SaveTradeOrder | _: Action.SaveOrderStatus        => true
    case _: Action.TriggerMonitor | Action.RescheduleAllMonitors     => true
    case _                                                           => false

  // Doubles from 2 seconds. An action that is never given up waits no longer than a pending order does between its attempts.
  private def retryDelay(action: Action, attempt: Int): FiniteDuration =
    val longest = if isPersistent(action) then PendingOrder.MaxRetryDelay else 1.hour
    math.min(scala.math.pow(2, attempt).toLong, longest.toSeconds).seconds

  private def processAction(action: Action): F[Unit] = action match
    case Action.RescheduleAllMonitors =>
      logger.info("rescheduling all monitors") *>
        monitorService.rescheduleAll
    case Action.ScheduleMonitor(uid, mid, period, generation) =>
      F.sleep(period) *> dispatcher.dispatch(Action.TriggerMonitor(uid, mid, generation))
    case Action.TriggerMonitor(uid, mid, generation) =>
      logger.info(s"triggering monitor $uid/$mid") *>
        monitorService.runScheduled(uid, mid, generation)
    case Action.FetchMarketData(uid, cps, interval, candleCount) =>
      logger.info(s"fetching market data for $uid/${cps.toList.mkString("[", ",", "]")}") *>
        tradeService.fetchMarketData(uid, cps, interval, candleCount)
    case Action.ProcessMarketData(uid, data) =>
      logger.info(s"processing market data for $uid/${data.currencyPair} (time=${data.latestTime}, source=${data.source})") *>
        signalService.processMarketData(uid, data)
    case Action.ProcessSignals(uid, cp, batch) =>
      // Levels come with every candle, so only what happened on this one is worth a line
      F.whenA(batch.events.nonEmpty)(logger.info(s"processing ${batch.events.size} signals for $uid/$cp")) *>
        // Wait outside the pair lock: startup preparation needs that lock to mark pre-existing orders.
        prepared.get *>
        tradeService.withPairLock(uid, cp) {
          marketService
            .processSignals(uid, cp, batch)
            .flatMap(_.traverse_(evaluateSignalState))
        }
    case Action.AssertProfit(uid, cps, limits) =>
      logger.info(s"verifying current position for $uid/$cps") *>
        tradeService.closeOrderIfProfitIsOutsideRange(uid, cps, limits)
    case Action.CloseAllOpenOrders(uid) =>
      logger.info(s"closing all opened orders for $uid") *>
        tradeService.closeOpenOrders(uid)
    case Action.CloseOpenOrders(uid, pair) =>
      logger.info(s"closing opened order for $uid/$pair currency pair") *>
        tradeService.closeOpenOrders(uid, pair)
    case update: Action.ProcessMarketStateUpdate =>
      withMarketState(update.uid, update.currencyPair)(evaluateUpdate(update, _))
    case Action.EvaluateExitRules(uid, cp) =>
      logger.info(s"evaluating exit rules after recovery for $uid/$cp") *>
        withMarketState(uid, cp)(evaluateExit)
    case Action.ProcessTradeOrderPlacement(order, settlement) =>
      logger.info(s"processing trade order placement for ${order.userId}: ${order.order}") *>
        tradeService.withPairLock(order.userId, order.order.currencyPair) {
          marketService.processTradeOrderPlacement(order, settlement)
        }
    case Action.SaveOrderStatus(order, status) =>
      tradeService.saveOrderStatus(order, status)
    case Action.SaveTradeOrder(order) =>
      tradeService.saveTradeOrder(order)
    case Action.StorePendingOrder(uid, cp, order) =>
      logger.info(s"storing pending ${order.action.print} for $uid/$cp") *>
        tradeService.withPairLock(uid, cp)(marketService.storePendingOrder(uid, cp, order))
    case Action.DiscardPendingOrder(uid, cp, requestedAt) =>
      logger.info(s"discarding pending order for $uid/$cp") *>
        tradeService.withPairLock(uid, cp)(marketService.discardPendingOrder(uid, cp, requestedAt))
    case retry @ Action.RetryPendingOrder(uid, cp, requestedAt, attempt) =>
      F.sleep(PendingOrder.retryDelay(attempt)) *>
        withMarketState(uid, cp) { state =>
          tradeService.retryPendingOrder(state, requestedAt).attempt.flatMap {
            case Right(RetryResult.Settled(placement)) =>
              commitStateUpdate(Some(Action.ProcessTradeOrderPlacement(placement, PendingSettlement.Settled(requestedAt))))
            case Right(RetryResult.NothingToRetry)         => F.unit
            case Right(RetryResult.MarketClosed)           => dispatcher.dispatch(retry.copy(attempt = attempt + 1))
            case Right(RetryResult.Discard)                => discardPendingOrder(uid, cp, requestedAt)
            case Left(error: AppError.OrderOutcomeUnknown) =>
              // Never resubmit with a new client order ID. Mark reconcile-only under this lock and recover persistently.
              logger.warn(error)(s"unknown entry outcome for $uid/$cp; checking the broker without resubmitting") *>
                (error.orderRef match
                  case Some(ref) =>
                    state.pendingOrder
                      .map(_.toReconcile)
                      .collect { case r: PendingOrder.Reconcile => r.copy(orderRef = Some(ref)) }
                      .traverse_(order => commitStateUpdate(Some(Action.StorePendingOrder(uid, cp, order))))
                  case None =>
                    marketService
                      .markForReconciliation(uid, cp, requestedAt)
                      .handleErrorWith(e =>
                        logger.error(e)(
                          s"failed to persist reconciliation marker for $uid/$cp; verify the broker position manually if recovery cannot settle it"
                        )
                      ) *> dispatcher.dispatch(Action.ResumePendingOrder(uid, cp, requestedAt)))
            case Left(error @ (_: AppError.ClientFailure | _: AppError.OrderPlacementBlocked)) =>
              logger.warn(error)(s"stopping retries of the pending order for $uid/$cp") *>
                discardPendingOrder(uid, cp, requestedAt)
            case Left(error) => F.raiseError(error)
          }
        }
    case Action.ResumePendingOrders =>
      logger.info("resuming pending orders") *>
        preparePendingOrders *> dispatcher.dispatch(Action.RescheduleAllMonitors)
    case Action.ResumePendingOrder(uid, cp, requestedAt) =>
      withMarketState(uid, cp) { state =>
        state.pendingOrder.filter(_.requestedAt == requestedAt).traverse_(reconcilePendingOrder(state, _))
      }
    case Action.SetupNewUser(uid) =>
      logger.info(s"setting up new user account for $uid") *>
        settingsService.createFor(uid)
    case _: Action.Retried => F.unit

  private def preparePendingOrders: F[Unit] =
    marketService.findPendingOrders.flatMap { states =>
      val orders = states.flatMap(found => found.pendingOrder.map(order => (found.userId, found.currencyPair, order)))
      orders.traverse_ { case (uid, cp, order) =>
        if order.entrySide.nonEmpty && !order.needsReconciliation then
          tradeService.withPairLock(uid, cp)(marketService.markForReconciliation(uid, cp, order.requestedAt))
        else F.unit
      } *> prepared.complete(()) *> orders.traverse_ { case (uid, cp, order) =>
        dispatcher.dispatch(Action.ResumePendingOrder(uid, cp, order.requestedAt))
      }
    }

  private def samePosition(original: MarketState, current: MarketState): Boolean =
    original.createdAt == current.createdAt && original.interval == current.interval &&
      original.lastPlacement == current.lastPlacement && original.currentPosition.exists { pos =>
        current.currentPosition.exists(_.position == pos.position)
      }

  // Evaluate immediately under the signal lock; retain the original candle context only when a failed evaluation needs a delayed retry.
  private def evaluateSignalState(state: MarketState): F[Unit] =
    withEntryPrice(state)
      .flatMap(tradeService.processMarketStateUpdate)
      .flatMap(commitStateUpdate)
      .handleErrorWith { error =>
        val retry = Action.ProcessMarketStateUpdate(
          state.userId,
          state.currencyPair,
          state.lastTimeStateCandle,
          state.configRevision,
          Option.when(state.currentPosition.nonEmpty)(state)
        )
        handleFailure(retry, 0, error)
      }

  // Each candle owns its exits. A later price change can hide a reversal or introduce a different one.
  private def evaluateUpdate(update: Action.ProcessMarketStateUpdate, state: MarketState): F[Unit] =
    val currentCandle = update.signalCandle.forall(state.lastTimeStateCandle.contains)
    if !update.configRevision.forall(state.configRevision.contains) || state.pendingOrder.exists(_.blocksRuleEvaluation) then F.unit
    else if !currentCandle && update.exitSnapshot.isEmpty then F.unit
    else if !update.exitSnapshot.forall(samePosition(_, state)) then F.unit
    else
      withEntryPrice(state).flatMap { current =>
        update.exitSnapshot match
          case Some(original) if !samePosition(original, current) => F.unit
          case Some(original) if !currentCandle                   =>
            tradeService.evaluateExitRules(original.copy(currentPosition = current.currentPosition)).flatMap(commitStateUpdate)
          case _ => tradeService.processMarketStateUpdate(current).flatMap(commitStateUpdate)
      }

  // Already under the pair lock. A failed state write retries only the write, never the broker request.
  private def commitStateUpdate(update: Option[Action.StateUpdate]): F[Unit] =
    update.traverse_ { action =>
      val save = action match
        case Action.ProcessTradeOrderPlacement(order, settlement) => marketService.processTradeOrderPlacement(order, settlement)
        case Action.StorePendingOrder(uid, cp, order)             => marketService.storePendingOrder(uid, cp, order)
      save.handleErrorWith(handleFailure(action, 0, _))
    }

  private def evaluateExit(state: MarketState): F[Unit] =
    F.whenA(state.currentPosition.nonEmpty)(withEntryPrice(state).flatMap(tradeService.evaluateExitRules).flatMap(commitStateUpdate))

  // Isolate discard failures from RetryPendingOrder so a transient DB error never resubmits a rejected order.
  private def discardPendingOrder(uid: UserId, cp: CurrencyPair, requestedAt: Instant): F[Unit] =
    marketService.discardPendingOrder(uid, cp, requestedAt).handleErrorWith { error =>
      logger.warn(error)(s"failed to discard pending order for $uid/$cp; scheduling persistent discard") *>
        dispatcher.dispatch(Action.DiscardPendingOrder(uid, cp, requestedAt))
    }

  private def reconcilePendingOrder(state: MarketState, order: PendingOrder): F[Unit] =
    val (uid, cp, requestedAt) = (state.userId, state.currencyPair, order.requestedAt)
    tradeService.recoverPendingEntry(state, order).attempt.flatMap {
      case Right(Some(recovered)) =>
        marketService.processTradeOrderPlacement(recovered, PendingSettlement.Settled(requestedAt)) *>
          F.whenA(recovered.order.isEnter && !recovered.brokerPosition.contains(BrokerPosition.Flat))(
            evaluateRecoveredExit(uid, cp)
          )
      case Right(None) =>
        marketService.resumePendingOrder(uid, cp, requestedAt)
      case Left(error: AppError.OrderPlacementBlocked) =>
        logger.error(error)(
          s"cannot safely resume pending ${order.action.print} for $uid/$cp; check the broker position manually"
        ) *>
          discardPendingOrder(uid, cp, requestedAt)
      case Left(error) => F.raiseError(error)
    }

  // Runs under the same pair lock as recovery so no candle can interleave between committing the fill and checking exits.
  private def evaluateRecoveredExit(uid: UserId, cp: CurrencyPair): F[Unit] =
    marketService.getState(uid, cp).flatMap(evaluateExit).handleErrorWith(handleFailure(Action.EvaluateExitRules(uid, cp), 0, _))

  private def withMarketState(uid: UserId, cp: CurrencyPair)(f: MarketState => F[Unit]): F[Unit] =
    tradeService.withPairLock(uid, cp) {
      marketService.getState(uid, cp).attempt.flatMap {
        case Right(state)                         => f(state)
        case Left(_: AppError.MissingMarketState) => F.unit
        case Left(error)                          => F.raiseError(error)
      }
    }

  // No other path revisits a held position, so one whose entry price is unknown is read from the broker on every evaluation
  private def withEntryPrice(state: MarketState): F[MarketState] =
    if state.currentPosition.exists(_.openPrice.isEmpty) then
      tradeService
        .findBrokerPosition(state.userId, state.currencyPair)
        .flatMap(marketService.reconcileEntryPrice(state, _))
    else F.pure(state)
}

object ActionProcessor:
  def make[F[_]: {Temporal, Logger}](
      dispatcher: ActionDispatcher[F],
      monitorService: MonitorService[F],
      signalService: SignalService[F],
      marketService: MarketService[F],
      tradeService: TradeService[F],
      settingsService: SettingsService[F]
  ): F[ActionProcessor[F]] =
    Deferred[F, Unit].map { prepared =>
      LiveActionProcessor[F](
        dispatcher,
        monitorService,
        signalService,
        marketService,
        tradeService,
        settingsService,
        prepared
      )
    }
