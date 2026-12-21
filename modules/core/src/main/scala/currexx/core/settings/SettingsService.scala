package currexx.core.settings

import cats.effect.Async
import cats.effect.std.KeyedMutex
import cats.syntax.applicativeError.*
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import currexx.clients.broker.BrokerParameters
import currexx.core.settings.db.SettingsRepository
import currexx.domain.errors.AppError
import currexx.domain.user.UserId

trait SettingsService[F[_]] {
  def get(uid: UserId): F[GlobalSettings]
  def update(gs: GlobalSettings): F[Unit]
  def createFor(uid: UserId): F[Unit]
}

final private class LiveSettingsService[F[_]](
    private val repository: SettingsRepository[F],
    private val locks: KeyedMutex[F, UserId]
)(using
    F: Async[F]
) extends SettingsService[F] {
  override def get(uid: UserId): F[GlobalSettings] =
    repository
      .get(uid)
      .recoverWith { case _: AppError.NotSetup => repository.createFor(uid) >> get(uid) }

  override def update(gs: GlobalSettings): F[Unit] =
    for
      _ <- F.fromEither(StrategyConfiguration.from(gs))
      _ <- locks.lock(gs.userId).surround(resolveBrokerApiKey(gs).flatMap(repository.update))
    yield ()

  private def resolveBrokerApiKey(gs: GlobalSettings): F[GlobalSettings] =
    gs.trade match
      case Some(trade) if trade.broker.hasRedactedOrBlankApiKey =>
        repository
          .get(gs.userId)
          .map(Some(_))
          .recover { case _: AppError.NotSetup => None }
          .flatMap { existing =>
            (trade.broker, existing.flatMap(_.trade.map(_.broker))) match
              case (incoming: BrokerParameters.Oanda, Some(stored: BrokerParameters.Oanda)) if !stored.hasRedactedOrBlankApiKey =>
                if stored.demo == incoming.demo then
                  F.pure(gs.copy(trade = Some(trade.copy(broker = incoming.copy(apiKey = stored.apiKey)))))
                else
                  F.raiseError(
                    AppError.FailedValidation("Oanda API key is required when switching between demo and live accounts")
                  )
              case _ =>
                F.raiseError(AppError.FailedValidation("Broker API key is required"))
          }
      case _ => F.pure(gs)

  override def createFor(uid: UserId): F[Unit] =
    repository.createFor(uid)
}

object SettingsService:
  def make[F[_]: Async](repository: SettingsRepository[F]): F[SettingsService[F]] =
    KeyedMutex[F, UserId].map(LiveSettingsService(repository, _))
