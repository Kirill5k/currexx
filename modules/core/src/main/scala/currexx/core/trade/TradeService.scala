package currexx.core.trade

import cats.syntax.applicative.*
import cats.syntax.applicativeError.*
import cats.data.NonEmptyList
import cats.effect.implicits.parallelForGenSpawn
import cats.effect.kernel.Temporal
import cats.syntax.apply.*
import cats.syntax.functor.*
import cats.syntax.flatMap.*
import cats.syntax.foldable.*
import cats.syntax.parallel.*
import cats.syntax.applicativeError.*
import currexx.clients.broker.{BrokerClient, BrokerParameters}
import currexx.clients.data.MarketDataClient
import currexx.core.common.action.{Action, ActionDispatcher}
import currexx.core.common.http.SearchParams
import currexx.core.market.{MarketProfile, MarketState}
import currexx.core.settings.{StrategyRuntime, TradeSettings}
import currexx.core.trade.TradeAction
import currexx.core.trade.db.{OrderStatusRepository, TradeOrderRepository, TradeSettingsRepository}
import currexx.domain.errors.AppError
import currexx.domain.market.{CandleCount, CurrencyPair, Interval, OpenedTradeOrder, OrderPlacementResult, OrderPlacementStatus, TradeOrder}
import currexx.domain.monitor.Limits
import kirill5k.common.cats.Clock
import currexx.domain.user.UserId
import fs2.Stream
import org.typelevel.log4cats.Logger

import java.time.Instant

trait TradeService[F[_]]:
  def getAllOrders(uid: UserId, sp: SearchParams): F[List[TradeOrderPlacement]]
  def getOrderStatistics(uid: UserId, sp: SearchParams): F[OrderStatistics]
  def processMarketStateUpdate(state: MarketState): F[Unit]
  def placeOrder(uid: UserId, order: TradeOrder, closePendingOrders: Boolean): F[Unit]
  def closeOpenOrders(uid: UserId): F[Unit]
  def closeOpenOrders(uid: UserId, cp: CurrencyPair): F[Unit]
  def closeOrderIfProfitIsOutsideRange(uid: UserId, cps: NonEmptyList[CurrencyPair], limits: Limits): F[Unit]
  def fetchMarketData(uid: UserId, cps: NonEmptyList[CurrencyPair], interval: Interval, candleCount: CandleCount): F[Unit]
  def findBrokerPosition(uid: UserId, cp: CurrencyPair): F[BrokerPosition]
  // Sends the pending order of `state` again, provided it is still the one requested at `requestedAt`
  def retryPendingOrder(state: MarketState, requestedAt: Instant, attempt: Int): F[Unit]

/** What became of an order, or of a trade action made of several orders. */
private enum Outcome:
  // Confirmed by the broker. Nothing is sent again, and the placement that was published settles a pending order.
  case Settled
  // Not placed and not to be sent again, so a pending order is discarded. `warn` says whether that is still to be reported.
  case Dropped(reason: String, warn: Boolean)
  // Not confirmed, so it is stored as pending and sent again. `tradeIds` are the trades its exit was sent for.
  case Unconfirmed(reason: String, marketClosed: Boolean, tradeIds: List[String])

private object Outcome:
  // A position made of other trades was opened after the exit was requested, and closing it is not what was asked
  val replaced: Outcome     = Dropped("the position open at the broker is not the one it was to close", warn = true)
  val otherAccount: Outcome = Dropped("the broker account it was sent to is no longer the configured one", warn = true)
  val expired: Outcome      = Dropped("the candle or the configuration that signalled it is no longer current", warn = false)

  def marketClosed(tradeIds: List[String] = Nil): Outcome             = Unconfirmed("market is closed", marketClosed = true, tradeIds)
  def describe(error: Throwable): String                              = Option(error.getMessage).getOrElse(error.getClass.getSimpleName)
  def failed(error: Throwable, tradeIds: List[String] = Nil): Outcome = Unconfirmed(describe(error), marketClosed = false, tradeIds)

  // An exit only reduces exposure, so it is repeated until the broker reports the position closed or absent
  def ofExit(status: OrderPlacementStatus, tradeIds: List[String] = Nil): Outcome = status match
    case OrderPlacementStatus.Success | OrderPlacementStatus.NoPosition => Settled
    case OrderPlacementStatus.MarketClosed                              => marketClosed(tradeIds)
    case OrderPlacementStatus.Pending           => Unconfirmed("close order is pending at broker", marketClosed = false, tradeIds)
    case OrderPlacementStatus.Cancelled(reason) => Unconfirmed(s"cancelled by broker: $reason", marketClosed = false, tradeIds)

  // An entry adds exposure, so it is repeated only when the market was closed; any other refusal drops it
  def ofEntry(status: OrderPlacementStatus): Outcome = status match
    case OrderPlacementStatus.MarketClosed      => marketClosed()
    case OrderPlacementStatus.Cancelled(reason) => Dropped(s"cancelled by broker: $reason", warn = false)
    case _                                      => Settled

  def of(order: TradeOrder, status: OrderPlacementStatus): Outcome =
    if order.isEnter then ofEntry(status) else ofExit(status)

/** Who deals with an order that the broker did not place. */
private enum Attempt:
  // Nothing sends the order again: the caller is told, and every refusal is a warning
  case Single
  // An unconfirmed order is stored as pending, which warns once
  case First
  // One of the retries of a pending order: only an attempt that changes something is recorded
  case Repeat(order: PendingOrder)

  def isRepeat: Boolean = this match
    case _: Repeat => true
    case _         => false

  // The pending order that a placement made by this attempt settles
  def settles: Option[Instant] = this match
    case Repeat(order) => Some(order.requestedAt)
    case _             => None

  // The trades that an exit made by this attempt is limited to. Empty when it is not limited.
  def trades: List[String] = this match
    case Repeat(order) => order.tradeIds
    case _             => Nil

final private class LiveTradeService[F[_]](
    private val settingsRepository: TradeSettingsRepository[F],
    private val orderRepository: TradeOrderRepository[F],
    private val orderStatusRepository: OrderStatusRepository[F],
    private val brokerClient: BrokerClient[F],
    private val marketDataClient: MarketDataClient[F],
    private val dispatcher: ActionDispatcher[F],
    private val runtime: StrategyRuntime[F]
)(using
    F: Temporal[F],
    clock: Clock[F],
    logger: Logger[F]
) extends TradeService[F] {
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

  // The caller waits for the result, so nothing is stored as pending: an order the broker did not place is reported back
  override def placeOrder(uid: UserId, order: TradeOrder, closePendingOrders: Boolean): F[Unit] =
    for
      closeStatus <-
        if closePendingOrders then findOpenOrder(uid, order.currencyPair).flatMap(_.fold(F.pure(OrderPlacementStatus.NoPosition))(close(_)))
        else F.pure(OrderPlacementStatus.NoPosition)
      _ <- F.raiseUnless(canOpenAfterClose(closeStatus)) {
        val reason = closeStatus match
          case OrderPlacementStatus.Cancelled(reason) => s"prerequisite close was cancelled by broker: $reason"
          case OrderPlacementStatus.MarketClosed      => "prerequisite close was refused because the market is closed"
          case _                                      => "prerequisite close is still pending"
        AppError.OrderPlacementBlocked(order.currencyPair, reason)
      }
      ts     <- settingsRepository.get(uid)
      time   <- clock.now
      status <- submitOrderPlacement(TradeOrderPlacement(uid, order, ts.broker, time))
      _      <- status match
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
    findOpenOrder(uid, cp)
      .flatMap {
        case None      => F.unit
        case Some(top) =>
          tradesToClose(top.broker, cp)
            .flatMap(trades => holdUnconfirmedExit(uid, cp, top.broker, trades)(close(top, Attempt.First)))
      }

  // The trades an exit is about to close. The exit is sent even when they cannot be read, and is then held for its account alone.
  private def tradesToClose(broker: BrokerParameters, cp: CurrencyPair): F[List[String]] =
    brokerClient
      .find(broker, NonEmptyList.one(cp))
      .map(_.find(_.currencyPair == cp).toList.flatMap(_.tradeIds))
      .handleError(_ => Nil)

  // The orders on record say whether a position is expected to be open
  private def findOpenOrder(uid: UserId, cp: CurrencyPair): F[Option[TradeOrderPlacement]] =
    orderRepository.findLatestBy(uid, cp).map(_.filter(_.order.isEnter))

  private def close(top: TradeOrderPlacement, attempt: Attempt = Attempt.Single): F[OrderPlacementStatus] =
    for
      time   <- clock.now
      price  <- marketDataClient.latestPrice(top.order.currencyPair)
      status <- submitOrderPlacement(top.copy(time = time, order = TradeOrder.Exit(top.order.currencyPair, price.close)), attempt = attempt)
    yield status

  private def canOpenAfterClose(status: OrderPlacementStatus): Boolean = status match
    case OrderPlacementStatus.Success | OrderPlacementStatus.NoPosition => true
    case _                                                              => false

  override def closeOrderIfProfitIsOutsideRange(uid: UserId, cps: NonEmptyList[CurrencyPair], limits: Limits): F[Unit] =
    for
      settings    <- settingsRepository.get(uid)
      foundOrders <- brokerClient.find(settings.broker, cps)
      time        <- clock.now
      _           <- foundOrders
        .filter(o => limits.min.exists(o.profit < _) || limits.max.exists(o.profit > _))
        .traverse_ { o =>
          val exit = TradeOrder.Exit(o.currencyPair, o.currentPrice)
          holdUnconfirmedExit(uid, o.currencyPair, settings.broker, o.tradeIds) {
            submitOrderPlacement(TradeOrderPlacement(uid, exit, settings.broker, time), attempt = Attempt.First)
          }
        }
    yield ()

  // An exit that fails, including with an error, is stored as pending instead of being lost: nothing else would send it again
  private def holdUnconfirmedExit(uid: UserId, cp: CurrencyPair, broker: BrokerParameters, tradeIds: List[String])(
      exit: F[OrderPlacementStatus]
  ): F[Unit] =
    exit.attempt
      .map(_.fold(Outcome.failed(_, tradeIds), Outcome.ofExit(_, tradeIds)))
      .flatMap(hold(uid, cp, TradeAction.ClosePosition, broker))

  // The pending order records what it was requested for, which is all it may be sent again for: the account, the trades of
  // the position, and the market state whose rules signalled it, if any did.
  private def hold(uid: UserId, cp: CurrencyPair, action: TradeAction, broker: BrokerParameters, signalledBy: Option[MarketState] = None)(
      outcome: Outcome
  ): F[Unit] = outcome match
    case Outcome.Settled | _: Outcome.Dropped     => F.unit
    case Outcome.Unconfirmed(reason, _, tradeIds) =>
      clock.now.flatMap { time =>
        val candleTime = signalledBy.flatMap(_.lastTimeStateCandle)
        val revision   = signalledBy.flatMap(_.configRevision)
        dispatcher.dispatch(
          Action.StorePendingOrder(uid, cp, PendingOrder(action, time, reason, broker.account, tradeIds, candleTime, revision))
        )
      }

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
        else
          findTriggeredAction(state, settings).traverse_ { action =>
            executeAction(action, state, settings, Attempt.First).flatMap(hold(uid, cp, action, settings.broker, Some(state)))
          }
    yield ()
  }

  override def retryPendingOrder(state: MarketState, requestedAt: Instant, attempt: Int): F[Unit] = {
    val (uid, cp) = (state.userId, state.currencyPair)
    state.pendingOrder.filter(_.requestedAt == requestedAt) match
      case None        => logger.info(s"the order pending for $uid/$cp since $requestedAt is no longer held, its retries stop")
      case Some(order) =>
        val name = s"${order.action.print} on $uid/$cp"

        // A closed market is expected to stay closed for days; any other reason is reported again about once an hour
        def sendAgain(reason: String, marketClosed: Boolean): F[Unit] =
          val message = s"$name is still pending after attempt $attempt: $reason"
          (if !marketClosed && PendingOrder.isWarningDue(attempt) then logger.warn(message) else logger.info(message)) >>
            dispatcher.dispatch(Action.RetryPendingOrder(uid, cp, requestedAt, attempt + 1))

        // No placement settles an order that is not sent, so it is removed from the state explicitly
        def discard(reason: String, warn: Boolean): F[Unit] =
          val message = s"pending $name is not sent again: $reason"
          (if warn then logger.warn(message) else logger.info(message)) >>
            dispatcher.dispatch(Action.DiscardPendingOrder(uid, cp, requestedAt))

        // The credentials of the account are not kept with the order, so it can only be sent while that account is configured
        def send(settings: TradeSettings): F[Outcome] =
          if settings.broker.account != order.account then F.pure(Outcome.otherAccount)
          else
            actionToRetry(state, order).flatMap {
              case Some(action) => executeAction(action, state, settings, Attempt.Repeat(order))
              case None         => F.pure(Outcome.expired)
            }

        settingsRepository.get(uid).flatMap(send).attempt.flatMap {
          case Right(Outcome.Settled)                              => logger.info(s"pending $name is settled")
          case Right(Outcome.Dropped(reason, warn))                => discard(reason, warn)
          case Right(Outcome.Unconfirmed(reason, marketClosed, _)) => sendAgain(reason, marketClosed)
          case Left(error)                                         => sendAgain(Outcome.describe(error), marketClosed = false)
        }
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
        case Left(_: AppError) => F.pure(order.withoutEntry.map(_.action))
        case Left(error)       => F.raiseError(error)
      }

  private def findTriggeredAction(state: MarketState, settings: TradeSettings): Option[TradeAction] = {
    val previousProfile = state.previousProfile.getOrElse(MarketProfile())
    val closeAction     = Rule.findTriggeredAction(settings.strategy.closeRules, state, previousProfile)
    val openAction      = Rule.findTriggeredAction(settings.strategy.openRules, state, previousProfile)
    (state.currentPosition, closeAction, openAction) match {
      // --- Case 1: We are in a position AND a close rule was triggered. ---
      // The close rule takes highest priority. We exit the position.
      case (Some(_), Some(action), _) => Some(action) // `action` will be `ClosePosition`
      // --- Case 2: We are in a position AND an *opposite* open rule was triggered. ---
      // This is the "Stop and Reverse" (SAR) logic.
      case (Some(pos), None, Some(TradeAction.OpenShort)) if pos.position == TradeOrder.Position.Buy =>
        // We are long, but an OpenShort signal appeared. We need a new "FlipToShort" action.
        Some(TradeAction.FlipToShort)
      case (Some(pos), None, Some(TradeAction.OpenLong)) if pos.position == TradeOrder.Position.Sell =>
        // We are short, but an OpenLong signal appeared.
        Some(TradeAction.FlipToLong)
      // --- Case 3: We are flat AND an open rule was triggered. ---
      case (None, _, Some(action)) => Some(action) // `action` will be `OpenLong` or `OpenShort`
      // --- Default Case: No action to be taken ---
      case _ => None
    }
  }

  // Reads the position and a fresh price on every call, so sending the same action again is safe: an exit that already
  // happened finds no position, and an entry that already happened finds its position open.
  private def executeAction(action: TradeAction, state: MarketState, settings: TradeSettings, attempt: Attempt): F[Outcome] = {
    val cp = state.currencyPair

    def submit(order: TradeOrder, time: Instant): F[OrderPlacementStatus] =
      submitOrderPlacement(TradeOrderPlacement(state.userId, order, settings.broker, time), attempt = attempt)

    def findPosition: F[Option[OpenedTradeOrder]] =
      brokerClient.find(settings.broker, NonEmptyList.one(cp)).map(_.find(_.currencyPair == cp))

    // A pending exit is sent only for the trades it was requested for. Fewer of them may be left, but none may have been added.
    def isReplaced(held: OpenedTradeOrder): Boolean =
      attempt.trades.nonEmpty && (held.tradeIds.isEmpty || !held.tradeIds.forall(attempt.trades.contains))

    // The position is confirmed open, so it is recorded even when its fills cannot be retrieved
    def recordOpened(opened: OpenedTradeOrder, time: Instant): F[Outcome] =
      brokerClient
        .findEntryExecutions(settings.broker, cp, opened.position)
        .handleErrorWith { error =>
          logger.warn(s"Could not retrieve fills of the open ${opened.position} position on $cp: $error").as(Nil)
        }
        .flatMap { executions =>
          val filledOrder = TradeOrder.Enter(opened.position, cp, opened.openPrice, opened.volume)
          val recovered   =
            TradeOrderPlacement(state.userId, filledOrder, settings.broker, time, executions, Some(BrokerPosition.from(opened)))
          recordOrderPlacement(recovered, OrderPlacementStatus.Success, attempt = attempt).as(Outcome.Settled)
        }

    // An action sent again after its entry was filled but not recorded must neither close nor repeat that entry.
    // A pending order whose position the state already holds has nothing left to record either.
    def alreadyOpen(opened: OpenedTradeOrder, time: Instant): F[Outcome] =
      if attempt.isRepeat && state.currentPosition.exists(_.position == opened.position) then
        F.pure(Outcome.Dropped("the position it was to open is already open", warn = false))
      else recordOpened(opened, time)

    def closeThenOpen(openOrder: TradeOrder, price: BigDecimal, time: Instant, trades: List[String]): F[Outcome] = {
      val exit = TradeOrderPlacement(state.userId, TradeOrder.Exit(cp, price), settings.broker, time)
      placeWithBroker(exit, skipEvent = true, attempt).attempt.flatMap {
        case Left(error)                                                => F.pure(Outcome.failed(error, trades))
        case Right((_, closeStatus)) if !canOpenAfterClose(closeStatus) => F.pure(Outcome.ofExit(closeStatus, trades))
        case Right((placedExit, _))                                     =>
          def publishExit: F[Unit] = dispatcher.dispatch(Action.ProcessTradeOrderPlacement(placedExit, attempt.settles))
          // ActionProcessor handles events concurrently, so publishing both could apply the exit after the entry.
          // Publish only the entry on success, or the confirmed exit if opening fails.
          submit(openOrder, time)
            .onError { case _ => publishExit }
            .flatMap {
              case OrderPlacementStatus.Cancelled(_) => publishExit.as(Outcome.Settled)
              // The exit is not published while the entry is still to be sent: applied for a retry it would settle the
              // flip and lose its entry. The whole flip stays pending instead: when it is sent again the close finds no
              // position, and the entry follows.
              case OrderPlacementStatus.MarketClosed => F.pure(Outcome.marketClosed(trades))
              case _                                 => F.pure(Outcome.Settled)
            }
      }
    }

    val prepared: F[(Instant, BigDecimal, Option[OpenedTradeOrder])] =
      for
        time  <- clock.now
        price <- marketDataClient.latestPrice(cp)
        held  <- findPosition
      yield (time, price.close, held)

    // Nothing is added to a position that cannot be read, so a failure to prepare the entry fails the attempt
    def enter(side: TradeOrder.Position): F[Outcome] =
      prepared.flatMap {
        case (time, _, Some(opened)) if opened.position == side => alreadyOpen(opened, time)
        case (time, price, _) => submit(settings.trading.toOrder(side, cp, price), time).map(Outcome.ofEntry)
      }

    // A flip starts with an exit, which is held rather than lost when the price or the position cannot be read
    def flip(side: TradeOrder.Position): F[Outcome] =
      prepared.attempt.flatMap {
        case Left(error)                                               => F.pure(Outcome.failed(error))
        case Right((time, _, Some(opened))) if opened.position == side => alreadyOpen(opened, time)
        case Right((_, _, Some(held))) if isReplaced(held)             => F.pure(Outcome.replaced)
        case Right((time, price, held))                                =>
          closeThenOpen(settings.trading.toOrder(side, cp, price), price, time, held.toList.flatMap(_.tradeIds))
      }

    // The position is read first: its trades are what the exit is held for when it is not confirmed, and what a pending
    // exit is checked against. Only an exit that is not limited to any trades is sent without the position being read.
    def close: F[Outcome] =
      findPosition.attempt.flatMap {
        case Left(error) if attempt.trades.nonEmpty => F.pure(Outcome.failed(error))
        case Right(Some(held)) if isReplaced(held)  => F.pure(Outcome.replaced)
        case position                               =>
          val trades = position.toOption.flatten.toList.flatMap(_.tradeIds)
          (for
            time   <- clock.now
            price  <- marketDataClient.latestPrice(cp)
            status <- submit(TradeOrder.Exit(cp, price.close), time)
          yield Outcome.ofExit(status, trades)).handleError(Outcome.failed(_, trades))
      }

    action match
      case TradeAction.OpenLong      => enter(TradeOrder.Position.Buy)
      case TradeAction.OpenShort     => enter(TradeOrder.Position.Sell)
      case TradeAction.FlipToLong    => flip(TradeOrder.Position.Buy)
      case TradeAction.FlipToShort   => flip(TradeOrder.Position.Sell)
      case TradeAction.ClosePosition => close
  }

  private def submitOrderPlacement(top: TradeOrderPlacement, attempt: Attempt = Attempt.Single): F[OrderPlacementStatus] =
    placeWithBroker(top, skipEvent = false, attempt).map(_._2)

  private def placeWithBroker(
      top: TradeOrderPlacement,
      skipEvent: Boolean,
      attempt: Attempt
  ): F[(TradeOrderPlacement, OrderPlacementStatus)] =
    for
      result         <- brokerClient.submit(top.broker, top.order)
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
      _ <- recordOrderPlacement(placed, result.status, skipEvent, attempt)
    yield placed -> result.status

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
      attempt: Attempt
  ): F[Unit] = {
    val retried = attempt.isRepeat
    // The order is stored as pending and the store warns once, so each refusal of it is only informational
    val sentAgain = attempt != Attempt.Single && Outcome.of(top.order, status).isInstanceOf[Outcome.Unconfirmed]
    // A flip that is sent again finds its position already closed every time, until its entry goes through
    val nothingToClose = skipEvent && status == OrderPlacementStatus.NoPosition

    def refused(message: String): F[Unit] = if sentAgain then logger.info(message) else logger.warn(message)
    def publish: F[Unit] = F.whenA(!skipEvent)(dispatcher.dispatch(Action.ProcessTradeOrderPlacement(top, attempt.settles)))

    for
      // A pending order may be sent hundreds of times over a weekend: only an attempt that changed something is recorded
      _ <- F.unlessA(retried && (sentAgain || nothingToClose))(orderStatusRepository.save(top, status))
      _ <- status match
        case OrderPlacementStatus.Pending if !top.order.isEnter =>
          refused(s"Close order is pending at broker: ${top.order}")
        case OrderPlacementStatus.Success | OrderPlacementStatus.Pending =>
          orderRepository.save(top) *> publish
        case OrderPlacementStatus.Cancelled(reason) =>
          refused(s"Order was cancelled by broker: ${top.userId}-${top.order} - Reason: $reason")
        case OrderPlacementStatus.MarketClosed =>
          refused(s"Order was refused by broker because the market is closed: ${top.userId}-${top.order}")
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
    LiveTradeService[F](
      settingsRepo,
      orderRepository,
      orderStatusRepository,
      brokerClient,
      marketDataClient,
      dispatcher,
      runtime
    ).pure[F]
