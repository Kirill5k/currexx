package currexx.core.market

import currexx.core.signal.SignalBatch
import currexx.core.trade.PendingOrder
import currexx.domain.signal.IndicatorId

/** Pure transition applied against the latest optimistic-locking snapshot. */
object ProfileTransition:
  enum Outcome:
    case Changed, Unchanged, Skipped

  final case class Result(state: MarketState, outcome: Outcome)

  def apply(state: MarketState, batch: SignalBatch): Result =
    applyCandle(reconcile(resetInterval(state, batch), batch), batch)

  private def resetInterval(state: MarketState, batch: SignalBatch): MarketState =
    if state.interval.forall(_ == batch.interval) then state
    else
      state.copy(
        profile = MarketProfile(),
        previousProfile = None,
        invalidated = state.invalidated ++ readingIds(state),
        lastCandleTime = None,
        lastTimeStateCandle = None,
        pendingOrder = withoutPendingEntry(state)
      )

  // A pending entry is only sent while the candle and the configuration that signalled it are still the current ones.
  // A pending exit stays until the broker confirms it.
  private def withoutPendingEntry(state: MarketState): Option[PendingOrder] =
    state.pendingOrder.flatMap(_.withoutEntry)

  private def readingIds(state: MarketState): Set[IndicatorId] =
    state.profile.readings.keySet ++ state.previousProfile.toList.flatMap(_.readings.keySet)

  private def reconcile(state: MarketState, batch: SignalBatch): MarketState =
    val unchanged = state.sources == batch.sources && state.configRevision.nonEmpty
    val dropped   =
      if unchanged then Set.empty[IndicatorId]
      else readingIds(state).filterNot(id => batch.sources.get(id).exists(state.sources.get(id).contains))
    def retained(profile: MarketProfile): MarketProfile =
      if dropped.isEmpty then profile else profile.copy(readings = profile.readings -- dropped)
    val sameConfiguration = unchanged && state.configRevision.contains(batch.revision)

    state.copy(
      profile = retained(state.profile),
      previousProfile = state.previousProfile.map(retained),
      invalidated = (state.invalidated ++ dropped).intersect(batch.sources.keySet),
      configRevision = Some(batch.revision),
      interval = Some(batch.interval),
      sources = batch.sources,
      pendingOrder = if sameConfiguration then state.pendingOrder else withoutPendingEntry(state)
    )

  private def applyCandle(state: MarketState, batch: SignalBatch): Result =
    val unconsumed = state.lastCandleTime.forall(_.isBefore(batch.candleTime))
    val newTime    = unconsumed && state.lastTimeStateCandle.forall(_.isBefore(batch.candleTime))
    val newCandle  = unconsumed && state.lastTimeStateCandle.forall(!_.isAfter(batch.candleTime))
    val adjusted   = if newTime then batch.closureGap.fold(state)(state.adjustForMarketClosure(_, batch.candleTime))
    else state
    val updated = if newCandle then batch.signals.foldLeft(adjusted.profile)(MarketProfileUpdater.update) else adjusted.profile
    val changed = updated != adjusted.profile
    val next    = adjusted.copy(
      profile = updated,
      previousProfile = if changed then Some(adjusted.profile) else adjusted.previousProfile,
      lastCandleTime = if newCandle && batch.signals.nonEmpty then Some(batch.candleTime) else adjusted.lastCandleTime,
      lastTimeStateCandle = if newTime then Some(batch.candleTime) else adjusted.lastTimeStateCandle,
      pendingOrder = if newTime then withoutPendingEntry(adjusted) else adjusted.pendingOrder
    )
    val ready = if next.invalidated.isEmpty then Set.empty[IndicatorId]
    else next.profile.readings.keySet.intersect(next.previousProfile.toList.flatMap(_.readings.keySet).toSet)
    val outcome =
      if !newCandle then Outcome.Skipped
      else if changed then Outcome.Changed
      else Outcome.Unchanged
    Result(next.copy(invalidated = next.invalidated -- ready), outcome)
