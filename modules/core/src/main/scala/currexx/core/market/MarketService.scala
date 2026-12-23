package currexx.core.market

import cats.MonadThrow
import cats.syntax.applicative.*
import cats.syntax.flatMap.*
import cats.syntax.foldable.*
import cats.syntax.functor.*
import cats.syntax.traverse.*
import currexx.core.common.action.{Action, ActionDispatcher}
import currexx.core.market.db.MarketStateRepository
import currexx.core.settings.StrategyRuntime
import currexx.core.signal.SignalBatch
import currexx.core.trade.{BrokerPosition, PendingOrder, PendingSettlement, TradeOrderPlacement}
import currexx.domain.errors.AppError
import currexx.domain.market.{CurrencyPair, TradeOrder}
import currexx.domain.signal.IndicatorId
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
  def processSignals(uid: UserId, cp: CurrencyPair, batch: SignalBatch): F[Option[MarketState]]
  def processTradeOrderPlacement(top: TradeOrderPlacement, settlement: PendingSettlement): F[Unit]
  def reconcileEntryPrice(state: MarketState, brokerPosition: BrokerPosition): F[MarketState]
  def storePendingOrder(uid: UserId, cp: CurrencyPair, order: PendingOrder): F[Unit]
  def markForReconciliation(uid: UserId, cp: CurrencyPair, requestedAt: Instant): F[Unit]
  def discardPendingOrder(uid: UserId, cp: CurrencyPair, requestedAt: Instant): F[Unit]
  def findPendingOrders: F[List[MarketState]]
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

  private enum StoreOutcome:
    case Stored(order: PendingOrder)
    case Skipped(reason: String)

  override def getState(uid: UserId): F[List[MarketState]]             = stateRepo.getAll(uid)
  override def getState(uid: UserId, cp: CurrencyPair): F[MarketState] =
    stateRepo.find(uid, cp).flatMap(F.fromOption(_, AppError.MissingMarketState(cp)))
  override def clearState(uid: UserId, closePendingOrders: Boolean): F[Unit] =
    stateRepo.deleteAll(uid) >> F.whenA(closePendingOrders)(dispatcher.dispatch(Action.CloseAllOpenOrders(uid)))

  override def clearState(uid: UserId, cp: CurrencyPair, closePendingOrders: Boolean): F[Unit] =
    stateRepo.delete(uid, cp) >> F.whenA(closePendingOrders)(dispatcher.dispatch(Action.CloseOpenOrders(uid, cp)))

  // A retry must never see the new position together with the order that the placement settled.
  override def processTradeOrderPlacement(top: TradeOrderPlacement, settlement: PendingSettlement): F[Unit] =
    modifyState(top.userId, top.order.currencyPair) { state =>
      Some(applyPlacement(state, top).copy(pendingOrder = settlePending(state.pendingOrder, top, settlement)))
    }.void

  private def applyPlacement(state: MarketState, top: TradeOrderPlacement): MarketState =
    val incoming = PlacementMark.from(top)
    if state.lastPlacement.exists(incoming.isBefore) then state
    else
      val nextPosition = top.order match
        case enter: TradeOrder.Enter => positionAfterEntry(state.currentPosition, enter, top)
        case _: TradeOrder.Exit      =>
          // Legacy states persisted before `lastPlacement` existed still fall back to `openedAt`.
          state.currentPosition.filter(_ => state.lastPlacement.isEmpty).filter(_.openedAt.isAfter(incoming.time))
      state.copy(currentPosition = nextPosition, lastPlacement = Some(incoming))

  private def settlePending(
      pending: Option[PendingOrder],
      top: TradeOrderPlacement,
      settlement: PendingSettlement
  ): Option[PendingOrder] = settlement match
    case PendingSettlement.Settled(requestedAt) =>
      pending.filterNot(held => held.requestedAt == requestedAt && held.account == top.broker)
    case PendingSettlement.Direct => pending

  // Recheck the request on each optimistic attempt, but only dispatch after the write succeeds.
  override def storePendingOrder(uid: UserId, cp: CurrencyPair, order: PendingOrder): F[Unit] =
    modifyStateWithResult(uid, cp) { state =>
      // Retries must carry the same millisecond timestamp the database keeps.
      val request                        = order.at(order.requestedAt.truncatedTo(ChronoUnit.MILLIS))
      val eligible: Option[PendingOrder] = request match
        case r: PendingOrder.Reconcile => Some(r)
        case other                     => other.validFor(state.lastTimeStateCandle, state.configRevision)
      val outcome = eligible match
        case None => StoreOutcome.Skipped("the candle or the configuration that signalled it is no longer current")
        case Some(_: PendingOrder.Open)
            if state.lastPlacement
              .map(_.time)
              .orElse(state.currentPosition.map(_.openedAt))
              .exists(!_.isBefore(request.requestedAt)) =>
          StoreOutcome.Skipped("a position was placed after this entry was requested")
        // A previous attempt may have saved this exact order but failed to dispatch its first retry.
        case Some(r: PendingOrder.Reconcile) if state.pendingOrder.exists { held =>
              val original = r.copy(orderRef = None)
              held.toReconcile == original || original.withoutEntry.contains(held)
            } =>
          StoreOutcome.Stored(r)
        case Some(next) if state.pendingOrder.contains(next)                                    => StoreOutcome.Stored(next)
        case Some(next) if state.pendingOrder.exists(!_.requestedAt.isBefore(next.requestedAt)) =>
          StoreOutcome.Skipped("a different order is pending at the same time or later")
        case Some(next) if state.pendingOrder.exists(_.covers(next)) => StoreOutcome.Skipped("it is already pending")
        case Some(next)                                              => StoreOutcome.Stored(next)
      val pending = outcome match
        case StoreOutcome.Stored(next) => Some(next)
        case StoreOutcome.Skipped(_)   => state.pendingOrder
      val position = outcome match
        case StoreOutcome.Stored(_: PendingOrder.Open) => None // A held standalone entry was checked while the broker was flat.
        case _                                         => state.currentPosition
      F.pure(Some(state.copy(pendingOrder = pending, currentPosition = position) -> outcome))
    }.flatMap(_.traverse_ {
      case (_, StoreOutcome.Stored(held)) =>
        logger.warn(s"${held.action.print} on $uid/$cp is pending and will be retried") >>
          dispatcher.dispatch(
            if held.needsReconciliation then Action.ResumePendingOrder(uid, cp, held.requestedAt)
            else Action.RetryPendingOrder(uid, cp, held.requestedAt, 1)
          )
      case (_, StoreOutcome.Skipped(why)) => logger.info(s"order on $uid/$cp is not stored: $why")
    })

  override def markForReconciliation(uid: UserId, cp: CurrencyPair, requestedAt: Instant): F[Unit] =
    modifyState(uid, cp) { state =>
      state.pendingOrder
        .filter(_.requestedAt == requestedAt)
        .map(order => state.copy(pendingOrder = Some(order.toReconcile)))
    }.void

  override def discardPendingOrder(uid: UserId, cp: CurrencyPair, requestedAt: Instant): F[Unit] =
    modifyState(uid, cp) { state =>
      Option.when(state.pendingOrder.exists(_.requestedAt == requestedAt))(state.copy(pendingOrder = None))
    }.flatMap {
      case Some(_) => logger.info(s"the order pending for $uid/$cp since $requestedAt is discarded")
      case None    => logger.info(s"the order pending for $uid/$cp since $requestedAt is no longer held, there is nothing to discard")
    }

  override def findPendingOrders: F[List[MarketState]] =
    stateRepo.findAllWithPendingOrder

  // Check for fills first. Native reversals retain their entry only under the original candle and configuration.
  override def resumePendingOrder(uid: UserId, cp: CurrencyPair, requestedAt: Instant): F[Unit] =
    modifyState(uid, cp) { state =>
      state.pendingOrder
        .filter(_.requestedAt == requestedAt)
        .map(order => state.copy(pendingOrder = order.resumeAfterReconciliation(state.lastTimeStateCandle, state.configRevision)))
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
          case Some(saved) => F.pure(saved)
          case None        => getState(state.userId, state.currencyPair).flatTap(warnIfUnpriced)
        }
      case _ => warnIfUnpriced(state).as(state)
  }

  override def processSignals(uid: UserId, cp: CurrencyPair, batch: SignalBatch): F[Option[MarketState]] =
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
          F.pure(Some(transition.state -> transition))
      }
    }.flatMap(_.flatTraverse { case (saved, transition) =>
      warnOfWithdrawnReadings(uid, cp, batch, transition.withdrawn) >> (transition.outcome match
        case ProfileTransition.Outcome.Changed =>
          F.pure(Option.when(!saved.pendingOrder.exists(_.blocksRuleEvaluation))(saved))
        case ProfileTransition.Outcome.Unchanged => F.pure(None)
        case ProfileTransition.Outcome.Skipped   =>
          // A candle that is polled again restates its levels, which is not worth a line: only skipped events are
          F.whenA(batch.events.nonEmpty)(
            logger.info(
              s"skipping signal application for $uid/$cp at ${batch.candleTime}: candle was already applied or is older than the latest poll"
            )
          ).as(None))
    })

  // Logged once, on the first candle where a reading cannot be produced: until it is read again its rules stay silent, which
  // nothing else reports.
  private def warnOfWithdrawnReadings(uid: UserId, cp: CurrencyPair, batch: SignalBatch, withdrawn: Set[IndicatorId]): F[Unit] =
    val tooShort = withdrawn
      .intersect(batch.unavailable)
      .toList
      .flatMap(id => batch.sources.get(id).map(_.requiredCandles).filter(_ > 0).map(id -> _))
    val noVolume  = withdrawn.intersect(batch.missingVolume)
    val warnShort = tooShort.map(_._2).maxOption.traverse_ { required =>
      val names = tooShort.map(_._1.value).sorted.mkString(", ")
      logger.warn(
        s"the candle window for $uid/$cp at ${batch.candleTime} is too short to read $names. " +
          s"Rules that read it will not fire until the monitor requests at least $required candles"
      )
    }
    val warnVolume = F.whenA(noVolume.nonEmpty) {
      val names = noVolume.map(_.value).toList.sorted.mkString(", ")
      logger.warn(
        s"zero volume for $uid/$cp at ${batch.candleTime} prevented reading $names. " +
          "Rules that read it will not fire until volume returns"
      )
    }
    warnShort >> warnVolume

  // Returns Some(state) whenever `f` returns Some, even if the state is unchanged (skips saving without losing the caller's follow-up,
  // e.g. `resumePendingOrder` still dispatches retries when a pure Close needs no modification). Returns None only when `f` returns None.
  private def modifyState(uid: UserId, cp: CurrencyPair)(f: MarketState => Option[MarketState]): F[Option[MarketState]] =
    modifyStateWithResult(uid, cp)(s => F.pure(f(s).map(next => next -> ()))).map(_.map(_._1))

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
          case Some((updated, value)) if updated == current => F.pure(Some(current -> value))
          case Some((updated, value))                       =>
            stateRepo.save(updated).flatMap {
              case Some(saved)                 => F.pure(Some(saved -> value))
              case None if n < MaxSaveAttempts => attempt(n + 1)
              case None => F.raiseError(new IllegalStateException(s"market state for $uid/$cp kept changing after $n attempts"))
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
