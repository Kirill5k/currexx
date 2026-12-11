package currexx.core.market

import cats.MonadThrow
import cats.syntax.applicative.*
import cats.syntax.flatMap.*
import cats.syntax.foldable.*
import cats.syntax.functor.*
import currexx.core.common.action.{Action, ActionDispatcher}
import currexx.core.market.db.MarketStateRepository
import currexx.core.settings.StrategyRuntime
import currexx.core.signal.SignalBatch
import currexx.core.trade.{BrokerPosition, PendingOrder, TradeOrderPlacement}
import currexx.domain.errors.AppError
import currexx.domain.market.{CurrencyPair, TradeOrder}
import currexx.domain.user.UserId
import kirill5k.common.cats.Clock
import org.typelevel.log4cats.Logger

import java.time.Instant
import java.time.temporal.ChronoUnit

trait MarketService[F[_]]:
  def getState(uid: UserId): F[List[MarketState]]
  def getState(uid: UserId, cp: CurrencyPair): F[MarketState]
  def clearState(uid: UserId, closePendingOrders: Boolean): F[Unit]
  def clearState(uid: UserId, cp: CurrencyPair, closePendingOrders: Boolean): F[Unit]
  def processSignals(uid: UserId, cp: CurrencyPair, batch: SignalBatch): F[Unit]
  // `settles` names the pending order that the placement was made for, when a retry made it
  def processTradeOrderPlacement(top: TradeOrderPlacement, settles: Option[Instant]): F[Unit]
  def reconcileEntryPrice(state: MarketState, brokerPosition: BrokerPosition): F[MarketState]
  def storePendingOrder(uid: UserId, cp: CurrencyPair, order: PendingOrder): F[Unit]
  def discardPendingOrder(uid: UserId, cp: CurrencyPair, requestedAt: Instant): F[Unit]
  def resumePendingOrders: F[Unit]
  def resumePendingOrder(uid: UserId, cp: CurrencyPair, requestedAt: Instant): F[Unit]

final private class LiveMarketService[F[_]](
    private val stateRepo: MarketStateRepository[F],
    private val dispatcher: ActionDispatcher[F],
    private val runtime: StrategyRuntime[F]
)(using
    F: MonadThrow[F],
    clock: Clock[F],
    logger: Logger[F]
) extends MarketService[F] {
  val MaxSaveAttempts = 5

  override def getState(uid: UserId): F[List[MarketState]]             = stateRepo.getAll(uid)
  override def getState(uid: UserId, cp: CurrencyPair): F[MarketState] =
    stateRepo.find(uid, cp).flatMap(F.fromOption(_, AppError.MissingMarketState(cp)))
  override def clearState(uid: UserId, closePendingOrders: Boolean): F[Unit] =
    stateRepo.deleteAll(uid) >> F.whenA(closePendingOrders)(dispatcher.dispatch(Action.CloseAllOpenOrders(uid)))

  override def clearState(uid: UserId, cp: CurrencyPair, closePendingOrders: Boolean): F[Unit] =
    stateRepo.delete(uid, cp) >> F.whenA(closePendingOrders)(dispatcher.dispatch(Action.CloseOpenOrders(uid, cp)))

  // The write that applies a placement also removes the pending order that the placement was made for, so no retry can
  // read the new position together with the order it settled. Any other pending order stays: it was requested for
  // something that this placement does not confirm.
  override def processTradeOrderPlacement(top: TradeOrderPlacement, settles: Option[Instant]): F[Unit] =
    modifyState(top.userId, top.order.currencyPair) { state =>
      val position = top.order match
        case _: TradeOrder.Exit      => None
        case enter: TradeOrder.Enter => positionAfterEntry(state.currentPosition, enter, top)
      val pending = state.pendingOrder.filterNot(order => settles.contains(order.requestedAt))
      Option.when(position != state.currentPosition || pending != state.pendingOrder)(
        state.copy(currentPosition = position, pendingOrder = pending)
      )
    }.void

  // The entry leg is stored only while the state still has the candle and the configuration that signalled it: the
  // request may arrive after the state has moved on. A request that the held order already covers keeps the retries
  // of that order running. Any other request replaces the held order: its `requestedAt` differs, which stops the
  // retries of the order it replaced. A held order with the same `requestedAt` is the request itself, stored by an
  // attempt that failed after its write: its retries were not started then, so they are started now.
  override def storePendingOrder(uid: UserId, cp: CurrencyPair, order: PendingOrder): F[Unit] = {
    // The retries find their order by `requestedAt`, so they must carry it exactly as the database keeps it
    val requested = order.copy(requestedAt = order.requestedAt.truncatedTo(ChronoUnit.MILLIS))
    modifyStateWithResult(uid, cp) { state =>
      val stored = requested.validFor(state.lastTimeStateCandle, state.configRevision) match
        case None => Left("the candle or the configuration that signalled it is no longer current")
        case Some(held) if state.pendingOrder.exists(other => other.requestedAt != held.requestedAt && other.covers(held)) =>
          Left("it is already pending")
        case Some(held) => Right(held)
      F.pure(Some(stored.fold(_ => state, held => state.copy(pendingOrder = Some(held))) -> stored))
    }.flatMap(_.traverse_ {
      case (_, Right(held)) =>
        logger.warn(s"${held.action.print} on $uid/$cp is pending and will be sent again: ${held.reason}") >>
          dispatcher.dispatch(Action.RetryPendingOrder(uid, cp, held.requestedAt, 1))
      case (_, Left(why)) =>
        logger.info(s"${requested.action.print} on $uid/$cp was not confirmed (${requested.reason}) and is not stored: $why")
    })
  }

  override def discardPendingOrder(uid: UserId, cp: CurrencyPair, requestedAt: Instant): F[Unit] =
    modifyState(uid, cp) { state =>
      Option.when(state.pendingOrder.exists(_.requestedAt == requestedAt))(state.copy(pendingOrder = None))
    }.flatMap {
      case Some(_) => logger.info(s"the order pending for $uid/$cp since $requestedAt is discarded")
      case None    => logger.info(s"the order pending for $uid/$cp since $requestedAt is no longer held, there is nothing to discard")
    }

  // Retries are held in memory, so they end with the process. Each order is resumed by an action of its own, so that
  // a failure is retried for that order alone.
  override def resumePendingOrders: F[Unit] =
    for
      pendingOrders <- stateRepo.findAllWithPendingOrder
      _             <- pendingOrders.traverse_ { found =>
        found.pendingOrder.traverse_ { order =>
          dispatcher.dispatch(Action.ResumePendingOrder(found.userId, found.currencyPair, order.requestedAt))
        }
      }
    yield ()

  // The restart may have taken any amount of time, so only the exit is sent again: an entry is valid only while its
  // candle is the latest one. An order stored since the restart has retries of its own and is left alone.
  override def resumePendingOrder(uid: UserId, cp: CurrencyPair, requestedAt: Instant): F[Unit] =
    modifyState(uid, cp) { state =>
      state.pendingOrder
        .filter(_.requestedAt == requestedAt)
        .map(order => state.copy(pendingOrder = order.withoutEntry))
    }.flatMap {
      case None        => F.unit
      case Some(state) =>
        state.pendingOrder
          .traverse_ { order =>
            logger.info(s"resuming pending ${order.action.print} on $uid/$cp") >>
              dispatcher.dispatch(Action.RetryPendingOrder(uid, cp, order.requestedAt, 1))
          }
    }

  // A filled entry takes the broker's position as a whole, so applying the same placement again changes nothing.
  // An entry that has not filled yet leaves a position on its side as it was, or opens one without a price.
  private def positionAfterEntry(
      current: Option[PositionState],
      enter: TradeOrder.Enter,
      top: TradeOrderPlacement
  ): Option[PositionState] = {
    def onSide(side: TradeOrder.Position): Option[PositionState]                        = current.filter(_.position == side)
    def filled(side: TradeOrder.Position, openPrice: Option[BigDecimal]): PositionState =
      val filledAt = top.executions.map(_.time).minOption.getOrElse(top.time)
      PositionState(side, onSide(side).fold(filledAt)(_.openedAt), openPrice)

    top.brokerPosition match
      case Some(BrokerPosition.Flat)              => None
      case Some(BrokerPosition.Open(side, price)) => Some(filled(side, Some(price)))
      case Some(BrokerPosition.Unknown)           => Some(filled(enter.position, None))
      case None                                   => Some(onSide(enter.position).getOrElse(PositionState(enter.position, top.time)))
  }

  // The broker's position describes the one held when `state` was read, so its price is saved only against that snapshot.
  // Only a missing price is filled in: a flat broker position may still have an entry pending, so it clears nothing.
  override def reconcileEntryPrice(state: MarketState, brokerPosition: BrokerPosition): F[MarketState] = {
    def warnIfUnpriced(s: MarketState): F[Unit] =
      s.currentPosition.filter(_.openPrice.isEmpty).traverse_ { pos =>
        logger.warn(
          s"entry price of the ${pos.position} position on ${s.userId}/${s.currencyPair} is unknown, price-distance exits cannot trigger"
        )
      }

    (state.currentPosition, brokerPosition) match
      case (Some(pos), BrokerPosition.Open(side, price)) if pos.openPrice.isEmpty && pos.position == side =>
        val repaired = state.copy(currentPosition = Some(pos.copy(openPrice = Some(price))))
        stateRepo.save(repaired).flatMap {
          case true  => F.pure(repaired)
          case false => getState(state.userId, state.currencyPair).flatTap(warnIfUnpriced)
        }
      case _ => warnIfUnpriced(state).as(state)
  }

  override def processSignals(uid: UserId, cp: CurrencyPair, batch: SignalBatch): F[Unit] =
    modifyStateWithResult(uid, cp) { state =>
      runtime.load(uid).flatMap { config =>
        if config.revision != batch.revision then
          logger
            .info(
              s"rejecting signal batch for $uid/$cp at ${batch.candleTime}: " +
                s"configuration revision ${batch.revision} is no longer active (${config.revision})"
            )
            .as(None)
        else if config.sources != batch.sources then
          logger.info(s"rejecting signal batch for $uid/$cp at ${batch.candleTime}: indicator definitions changed").as(None)
        else
          val transition = ProfileTransition(state, batch)
          F.pure(Some(transition.state -> transition.outcome))
      }
    }.flatMap(_.traverse_ { (_, outcome) =>
      outcome match
        case ProfileTransition.Outcome.Changed   => dispatcher.dispatch(Action.ProcessMarketStateUpdate(uid, cp))
        case ProfileTransition.Outcome.Unchanged => F.unit
        case ProfileTransition.Outcome.Skipped   =>
          F.whenA(batch.signals.nonEmpty)(
            logger.info(
              s"skipping signal application for $uid/$cp at ${batch.candleTime}: candle was already applied or is older than the latest poll"
            )
          )
    })

  // Returns the state after the accepted change, or None when `f` decides there is nothing to change.
  private def modifyState(uid: UserId, cp: CurrencyPair)(f: MarketState => Option[MarketState]): F[Option[MarketState]] =
    modifyStateWithResult(uid, cp)(s => F.pure(f(s).map(_ -> ()))).map(_.map((state, _) => state))

  private def modifyStateWithResult[A](uid: UserId, cp: CurrencyPair)(
      f: MarketState => F[Option[(MarketState, A)]]
  ): F[Option[(MarketState, A)]] =
    def attempt(n: Int): F[Option[(MarketState, A)]] =
      for
        stored     <- stateRepo.find(uid, cp)
        current    <- stored.fold(clock.now.map(MarketState.initial(uid, cp, _)))(F.pure)
        transition <- f(current)
        result     <- transition match
          case None                                         => F.pure(None)
          case Some((updated, value)) if updated == current => F.pure(Some((current, value)))
          case Some((updated, value))                       =>
            stateRepo.save(updated).flatMap {
              case true                         => F.pure(Some((updated, value)))
              case false if n < MaxSaveAttempts => attempt(n + 1)
              case false => F.raiseError(new IllegalStateException(s"market state for $uid/$cp kept changing after $n attempts"))
            }
      yield result
    attempt(1)

}

object MarketService:
  def make[F[_]: {MonadThrow, Clock, Logger}](
      stateRepo: MarketStateRepository[F],
      dispatcher: ActionDispatcher[F],
      runtime: StrategyRuntime[F]
  ): F[MarketService[F]] =
    LiveMarketService[F](stateRepo, dispatcher, runtime).pure[F]
