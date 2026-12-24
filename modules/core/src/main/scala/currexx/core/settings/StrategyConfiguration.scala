package currexx.core.settings

import currexx.core.trade.StrategyCheck
import currexx.domain.errors.AppError
import currexx.domain.signal.{Indicator, IndicatorId}

final case class StrategyConfiguration(
    revision: Long,
    sources: Map[IndicatorId, Indicator],
    signal: Option[SignalSettings],
    trade: Option[TradeSettings]
):
  private lazy val requiredCandles: List[(IndicatorId, Int)] = sources.toList.map((id, source) => id -> source.requiredCandles)
  private lazy val candlesForAll: Int                        = requiredCandles.map(_._2).maxOption.getOrElse(0)

  /** Readings that need more candles than a window holds. */
  def unreadableWith(candles: Int): Set[IndicatorId] =
    if candles >= candlesForAll then Set.empty
    else requiredCandles.collect { case (id, required) if required > candles => id }.toSet

object StrategyConfiguration:
  def from(settings: GlobalSettings): Either[AppError, StrategyConfiguration] =
    val indicators = settings.signal.toList.flatMap(_.indicators)
    val strategy   = settings.trade.map(_.strategy)
    StrategyCheck
      .validate(indicators, strategy)
      .left
      .map(AppError.FailedValidation(_))
      .map { sources =>
        StrategyConfiguration(settings.revision, sources, settings.signal, settings.trade)
      }
