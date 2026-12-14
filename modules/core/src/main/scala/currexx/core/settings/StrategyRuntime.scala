package currexx.core.settings

import cats.MonadThrow
import cats.syntax.flatMap.*
import currexx.core.settings.db.SettingsRepository
import currexx.domain.errors.AppError
import currexx.domain.user.UserId

/** Provides settings for trading operations and validated snapshots for strategy evaluation. */
trait StrategyRuntime[F[_]]:
  def load(uid: UserId): F[StrategyConfiguration]
  // Manual trading and exits must remain available even when strategy validation fails.
  def loadTradeSettings(uid: UserId): F[TradeSettings]

final private class LiveStrategyRuntime[F[_]](
    private val settings: SettingsRepository[F]
)(using F: MonadThrow[F])
    extends StrategyRuntime[F] {
  override def load(uid: UserId): F[StrategyConfiguration] =
    settings.get(uid).flatMap(s => F.fromEither(StrategyConfiguration.from(s)))

  override def loadTradeSettings(uid: UserId): F[TradeSettings] =
    settings.get(uid).flatMap(s => F.fromOption(s.trade, AppError.NotSetup("Trade")))
}

object StrategyRuntime:
  def make[F[_]: MonadThrow](settings: SettingsRepository[F]): StrategyRuntime[F] =
    LiveStrategyRuntime[F](settings)
