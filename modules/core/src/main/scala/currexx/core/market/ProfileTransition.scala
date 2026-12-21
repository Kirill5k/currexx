package currexx.core.market

import currexx.core.signal.SignalBatch
import currexx.core.trade.PendingOrder
import currexx.domain.signal.IndicatorId

/** Pure transition applied against the latest optimistic-locking snapshot. */
object ProfileTransition:
  enum Outcome:
    case Changed, Unchanged, Skipped

  /** `withdrawn` names the readings that this candle is the first to find unreadable (short window or zero volume). */
  final case class Result(state: MarketState, outcome: Outcome, withdrawn: Set[IndicatorId] = Set.empty)

  def apply(state: MarketState, batch: SignalBatch): Result =
    applyCandle(reconcile(resetInterval(state, batch), batch), batch)

  private def resetInterval(state: MarketState, batch: SignalBatch): MarketState =
    if state.interval.forall(_ == batch.interval) then state
    else
      state.copy(
        profile = MarketProfile(),
        previousProfile = None,
        invalidated = state.invalidated ++ readingIds(state),
        unreadable = Set.empty,
        lastCandleTime = None,
        lastTimeStateCandle = None,
        pendingOrder = withoutPendingEntry(state)
      )

  // A pending entry is only sent while the candle and the configuration that signalled it are still the current ones.
  // A pending exit or unresolved fill reconciliation stays until confirmed with the broker.
  private def withoutPendingEntry(state: MarketState): Option[PendingOrder] =
    state.pendingOrder.flatMap(_.onSignalExpired)

  private def readingIds(state: MarketState): Set[IndicatorId] =
    state.profile.readings.keySet ++ state.previousProfile.toList.flatMap(_.readings.keySet)

  private def reconcile(state: MarketState, batch: SignalBatch): MarketState =
    val unchanged                                       = state.sources == batch.sources && state.configRevision.nonEmpty
    def redefined(id: IndicatorId): Boolean             = !batch.sources.get(id).exists(state.sources.get(id).contains)
    val dropped                                         = if unchanged then Set.empty[IndicatorId] else readingIds(state).filter(redefined)
    def retained(profile: MarketProfile): MarketProfile =
      if dropped.isEmpty then profile else profile.copy(readings = profile.readings -- dropped)
    val sameConfiguration = unchanged && state.configRevision.contains(batch.revision)

    state.copy(
      profile = retained(state.profile),
      previousProfile = state.previousProfile.map(retained),
      invalidated = (state.invalidated ++ dropped).intersect(batch.sources.keySet),
      // A reading that is defined differently is another reading: a window that is too short for it as well is reported again.
      unreadable = state.unreadable.filterNot(redefined),
      configRevision = Some(batch.revision),
      interval = Some(batch.interval),
      sources = batch.sources,
      pendingOrder = if sameConfiguration then state.pendingOrder else withoutPendingEntry(state)
    )

  // A reading the candle window could not produce is forgotten rather than left at its last value. Its rules then wait for it in the
  // same way as after a source change: a state condition until the reading returns, a history condition until it has been seen twice.
  // Returned with the state are the readings that no earlier candle found the window too short for.
  private def withdraw(state: MarketState, unavailable: Set[IndicatorId]): (MarketState, Set[IndicatorId]) =
    val withdrawn = unavailable.intersect(state.sources.keySet)
    if withdrawn.isEmpty then (state, Set.empty)
    else
      val next = state.copy(
        profile = state.profile.copy(readings = state.profile.readings -- withdrawn),
        previousProfile = state.previousProfile.map(profile => profile.copy(readings = profile.readings -- withdrawn)),
        invalidated = state.invalidated ++ withdrawn,
        unreadable = state.unreadable ++ withdrawn
      )
      (next, withdrawn -- state.unreadable)

  private def applyCandle(state: MarketState, batch: SignalBatch): Result =
    val unconsumed = state.lastCandleTime.forall(_.isBefore(batch.candleTime))
    val newTime    = unconsumed && state.lastTimeStateCandle.forall(_.isBefore(batch.candleTime))
    val newCandle  = unconsumed && state.lastTimeStateCandle.forall(!_.isAfter(batch.candleTime))
    val reopened   = if newTime then batch.closureGap.fold(state)(state.adjustForMarketClosure(_, batch.candleTime))
    else state
    val (adjusted, withdrawn) = if newCandle then withdraw(reopened, batch.allUnavailable) else (reopened, Set.empty[IndicatorId])
    val updated = if newCandle then batch.signals.foldLeft(adjusted.profile)(MarketProfileUpdater.update) else adjusted.profile
    // Withdrawing a reading is not a change: nothing that was false can become true by no longer being known.
    val changed = updated != adjusted.profile
    val next    = adjusted.copy(
      profile = updated,
      previousProfile = if changed then Some(adjusted.profile) else adjusted.previousProfile,
      lastCandleTime = if newCandle && batch.signals.nonEmpty then Some(batch.candleTime) else adjusted.lastCandleTime,
      lastTimeStateCandle = if newTime then Some(batch.candleTime) else adjusted.lastTimeStateCandle,
      // A reading that has returned can be read again, so a window that becomes too short for it later is reported again.
      unreadable =
        if newCandle && batch.detected then adjusted.unreadable.intersect(batch.allUnavailable)
        else adjusted.unreadable,
      pendingOrder = if newTime then withoutPendingEntry(adjusted) else adjusted.pendingOrder
    )
    val ready = if next.invalidated.isEmpty then Set.empty[IndicatorId]
    else next.profile.readings.keySet.intersect(next.previousProfile.toList.flatMap(_.readings.keySet).toSet)
    val outcome =
      if !newCandle then Outcome.Skipped
      else if changed then Outcome.Changed
      else Outcome.Unchanged
    Result(next.copy(invalidated = next.invalidated -- ready), outcome, withdrawn)
