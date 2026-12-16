package currexx.core.common.action

import cats.effect.Temporal
import cats.syntax.apply.*
import cats.syntax.applicativeError.*
import cats.syntax.flatMap.*
import currexx.core.monitor.MonitorService
import currexx.core.market.{MarketService, MarketState}
import currexx.core.settings.SettingsService
import currexx.core.signal.SignalService
import currexx.core.trade.{PendingOrder, RetryResult, TradeService}
import currexx.domain.errors.AppError
import currexx.domain.market.CurrencyPair
import currexx.domain.user.UserId
import fs2.Stream
import org.typelevel.log4cats.Logger

import scala.concurrent.duration.*

trait ActionProcessor[F[_]]:
  def run: Stream[F, Unit]

final private class LiveActionProcessor[F[_]](
    private val dispatcher: ActionDispatcher[F],
    private val monitorService: MonitorService[F],
    private val signalService: SignalService[F],
    private val marketService: MarketService[F],
    private val tradeService: TradeService[F],
    private val settingsService: SettingsService[F]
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

    (waited *> processAction(act)).handleErrorWith { error =>
      (act, error) match
        case (retry: Action.RetryPendingOrder, _)         => handleRetryFailure(retry, error)
        case _ if isPersistent(act) && isRetryable(error) =>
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
        case (Action.ProcessMarketStateUpdate(uid, cp), _: AppError.OrderOutcomeUnknown) =>
          logger.error(error)(s"could not verify the entry for $uid/$cp; check the broker position manually before resubmitting")
        case (_, _: AppError) =>
          logger.warn(error)(s"domain error while processing ${act.logName}")
        case _ if retries >= MaxRetries =>
          logger.error(error)(s"failed to process ${act.logName} after $MaxRetries retries")
        case _ =>
          dispatcher.dispatch(Action.Retried(act, retries + 1))
    }
  }

  private def handleRetryFailure(retry: Action.RetryPendingOrder, error: Throwable): F[Unit] =
    val Action.RetryPendingOrder(uid, cp, _, attempt) = retry
    val message                                       = s"failed to retry the pending order for $uid/$cp (attempt $attempt)"
    (if PendingOrder.isWarningDue(attempt) then logger.warn(error)(message) else logger.info(error)(message)) *>
      dispatcher.dispatch(retry.copy(attempt = attempt + 1))

  private def isRetryable(error: Throwable): Boolean = error match
    case _: AppError.BrokerUnavailable | _: AppError.MarketDataUnavailable | _: AppError.AccessDenied => true
    case _: AppError                                                                                  => false
    case _                                                                                            => true

  // Actions whose loss would stall a pending order or permanently drop a monitor schedule are repeated until they succeed.
  private def isPersistent(action: Action): Boolean = action match
    case _: Action.StorePendingOrder                               => true
    case _: Action.ResumePendingOrder | Action.ResumePendingOrders => true
    case Action.ProcessTradeOrderPlacement(_, settlement)          => settlement.keepsPendingOrder
    case _: Action.TriggerMonitor | Action.RescheduleAllMonitors   => true
    case _                                                         => false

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
        tradeService.withPairLock(uid, cp)(marketService.processSignals(uid, cp, batch))
    case Action.AssertProfit(uid, cps, limits) =>
      logger.info(s"verifying current position for $uid/$cps") *>
        tradeService.closeOrderIfProfitIsOutsideRange(uid, cps, limits)
    case Action.CloseAllOpenOrders(uid) =>
      logger.info(s"closing all opened orders for $uid") *>
        tradeService.closeOpenOrders(uid)
    case Action.CloseOpenOrders(uid, pair) =>
      logger.info(s"closing opened order for $uid/$pair currency pair") *>
        tradeService.closeOpenOrders(uid, pair)
    case Action.ProcessMarketStateUpdate(uid, cp) =>
      logger.info(s"processing market state update for $uid/$cp") *>
        // Read the state after acquiring the same lock as retries; neither path may submit against the other's stale lookup.
        tradeService.withPairLock(uid, cp) {
          marketService.getState(uid, cp).flatMap(withEntryPrice).flatMap(tradeService.processMarketStateUpdate)
        }
    case Action.ProcessTradeOrderPlacement(order, settlement) =>
      logger.info(s"processing trade order placement for ${order.userId}: ${order.order}") *>
        tradeService.withPairLock(order.userId, order.order.currencyPair) {
          marketService.processTradeOrderPlacement(order, settlement)
        }
    case Action.StorePendingOrder(uid, cp, order) =>
      logger.info(s"storing pending ${order.action.print} for $uid/$cp") *>
        tradeService.withPairLock(uid, cp)(marketService.storePendingOrder(uid, cp, order))
    case retry @ Action.RetryPendingOrder(uid, cp, requestedAt, attempt) =>
      F.sleep(PendingOrder.retryDelay(attempt)) *>
        withMarketState(uid, cp) { state =>
          tradeService.retryPendingOrder(state, requestedAt).attempt.flatMap {
            case Right(RetryResult.Done)                   => F.unit
            case Right(RetryResult.MarketClosed)           => dispatcher.dispatch(retry.copy(attempt = attempt + 1))
            case Right(RetryResult.Discard)                => marketService.discardPendingOrder(uid, cp, requestedAt)
            case Left(error: AppError.OrderOutcomeUnknown) =>
              // A new client order ID would risk a duplicate. Only reconcile the possible fill.
              logger.warn(error)(s"unknown entry outcome for $uid/$cp; checking the broker without resubmitting") *>
                dispatcher.dispatch(Action.ResumePendingOrder(uid, cp, requestedAt))
            case Left(error @ (_: AppError.ClientFailure | _: AppError.OrderPlacementBlocked)) =>
              logger.warn(error)(s"stopping retries of the pending order for $uid/$cp") *>
                marketService.discardPendingOrder(uid, cp, requestedAt)
            case Left(error) => F.raiseError(error)
          }
        }
    case Action.ResumePendingOrders =>
      logger.info("resuming pending orders") *>
        marketService.resumePendingOrders
    case Action.ResumePendingOrder(uid, cp, requestedAt) =>
      withMarketState(uid, cp) { state =>
        state.pendingOrder.filter(_.requestedAt == requestedAt) match
          case None        => F.unit
          case Some(order) =>
            tradeService.recoverPendingEntry(state, order).attempt.flatMap {
              case Right(true)                                 => F.unit
              case Right(false)                                => marketService.resumePendingOrder(uid, cp, requestedAt)
              case Left(error: AppError.OrderPlacementBlocked) =>
                logger.error(error)(
                  s"cannot safely resume pending ${order.action.print} for $uid/$cp; check the broker position manually"
                ) *>
                  marketService.discardPendingOrder(uid, cp, requestedAt)
              case Left(error) => F.raiseError(error)
            }
      }
    case Action.SetupNewUser(uid) =>
      logger.info(s"setting up new user account for $uid") *>
        settingsService.createFor(uid)
    case _: Action.Retried => F.unit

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
  def apply[F[_]: {Temporal, Logger}](
      dispatcher: ActionDispatcher[F],
      monitorService: MonitorService[F],
      signalService: SignalService[F],
      marketService: MarketService[F],
      tradeService: TradeService[F],
      settingsService: SettingsService[F]
  ): ActionProcessor[F] =
    LiveActionProcessor[F](dispatcher, monitorService, signalService, marketService, tradeService, settingsService)
