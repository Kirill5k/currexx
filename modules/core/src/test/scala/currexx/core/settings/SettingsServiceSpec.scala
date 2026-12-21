package currexx.core.settings

import cats.effect.{Deferred, IO, Ref}
import currexx.core.fixtures.{Settings, Users}
import currexx.core.settings.db.SettingsRepository
import currexx.core.trade.{Rule, TradeAction, TradeStrategy}
import currexx.domain.errors.AppError
import currexx.domain.user.UserId
import kirill5k.common.cats.test.IOWordSpec

class SettingsServiceSpec extends IOWordSpec {

  "SettingsService" when {
    val settings = GlobalSettings(Users.uid, None, None, None)
    "update" should {
      "validate the replacement document without borrowing the stored signal configuration" in {
        val repo  = mock[SettingsRepository[IO]]
        val trade = Settings.trade.copy(strategy =
          TradeStrategy(
            List(Rule(TradeAction.OpenLong, Rule.Condition.trendIsUpward)),
            Nil
          )
        )
        val replacement = settings.copy(trade = Some(trade))
        (for
          svc    <- SettingsService.make(repo)
          result <- svc.update(replacement).attempt
        yield result).asserting { result =>
          result.left.toOption.get mustBe a[AppError.FailedValidation]
          verifyNoInteractions(repo)
          succeed
        }
      }

      "allow a complete valid replacement and reject duplicate derived identities" in {
        val repo = mock[SettingsRepository[IO]]
        when(repo.update(any[GlobalSettings])).thenReturnUnit
        val valid   = Settings.global
        val invalid = valid.copy(signal = valid.signal.map(s => s.copy(indicators = s.indicators ++ s.indicators)))
        (for
          svc    <- SettingsService.make(repo)
          _      <- svc.update(valid)
          result <- svc.update(invalid).attempt
        yield result).asserting { result =>
          result.isLeft mustBe true
          verify(repo).update(valid)
          verifyNoMoreInteractions(repo)
          succeed
        }
      }

      "preserve stored broker apiKey when incoming settings send a redacted or blank apiKey for the same demo mode" in {
        val repo     = mock[SettingsRepository[IO]]
        val stored   = Settings.global
        val redacted = stored.copy(trade = stored.trade.map(t => t.copy(broker = t.broker.redacted)))
        val blank    =
          stored.copy(trade = stored.trade.map(t => t.copy(broker = currexx.clients.broker.BrokerParameters.Oanda("", true, "account"))))
        when(repo.get(Users.uid)).thenReturnIO(stored)
        when(repo.update(any[GlobalSettings])).thenReturnUnit

        (for
          svc <- SettingsService.make(repo)
          _   <- svc.update(redacted)
          _   <- svc.update(blank)
        yield ()).asserting { _ =>
          verify(repo, times(2)).get(Users.uid)
          verify(repo, times(2)).update(stored)
          succeed
        }
      }

      "reject a redacted or blank apiKey when no real broker apiKey is stored" in {
        val repo     = mock[SettingsRepository[IO]]
        val redacted = Settings.global.copy(trade = Settings.global.trade.map(t => t.copy(broker = t.broker.redacted)))
        val blank    = Settings.global.copy(trade =
          Settings.global.trade.map(t => t.copy(broker = currexx.clients.broker.BrokerParameters.Oanda("   ", true, "account")))
        )
        val storedBlank = blank
        when(repo.get(Users.uid))
          .thenReturn(IO.raiseError(AppError.NotSetup("Global")))
          .thenReturnIO(settings)
          .thenReturnIO(storedBlank)

        (for
          svc <- SettingsService.make(repo)
          r1  <- svc.update(redacted).attempt
          r2  <- svc.update(blank).attempt
          r3  <- svc.update(redacted).attempt
        yield (r1, r2, r3)).asserting { case (r1, r2, r3) =>
          r1 mustBe Left(AppError.FailedValidation("Broker API key is required"))
          r2 mustBe Left(AppError.FailedValidation("Broker API key is required"))
          r3 mustBe Left(AppError.FailedValidation("Broker API key is required"))
          verify(repo, never).update(any[GlobalSettings])
          succeed
        }
      }

      "reject a redacted apiKey when switching between demo and live accounts, and accept a new real key" in {
        val repo             = mock[SettingsRepository[IO]]
        val stored           = Settings.global
        val switchedRedacted = stored.copy(trade =
          stored.trade.map(t =>
            t.copy(broker =
              currexx.clients.broker.BrokerParameters.Oanda(currexx.clients.broker.BrokerParameters.RedactedApiKey, false, "account")
            )
          )
        )
        val switchedWithNewKey = stored.copy(trade =
          stored.trade.map(t => t.copy(broker = currexx.clients.broker.BrokerParameters.Oanda("live-key", false, "account")))
        )
        when(repo.get(Users.uid)).thenReturnIO(stored)
        when(repo.update(any[GlobalSettings])).thenReturnUnit

        (for
          svc      <- SettingsService.make(repo)
          rejected <- svc.update(switchedRedacted).attempt
          _        <- svc.update(switchedWithNewKey)
        yield rejected).asserting { rejected =>
          rejected mustBe Left(AppError.FailedValidation("Oanda API key is required when switching between demo and live accounts"))
          verify(repo).get(Users.uid)
          verify(repo).update(switchedWithNewKey)
          verifyNoMoreInteractions(repo)
          succeed
        }
      }

      "serialize concurrent updates so a redacted-key update cannot reverse an API-key rotation" in {
        val oldSettings = Settings.global
        val rotated     = oldSettings.copy(trade =
          oldSettings.trade.map(t => t.copy(broker = currexx.clients.broker.BrokerParameters.Oanda("rotated-key", true, "account")))
        )
        val redactedUpdate = oldSettings.copy(trade = oldSettings.trade.map(t => t.copy(broker = t.broker.redacted)))

        val result = for
          store           <- Ref.of[IO, GlobalSettings](oldSettings)
          rotationEntered <- Deferred[IO, Unit]
          releaseRotation <- Deferred[IO, Unit]
          repo = new SettingsRepository[IO]:
            override def get(uid: UserId): IO[GlobalSettings] = store.get
            override def createFor(uid: UserId): IO[Unit]     = IO.unit
            override def update(gs: GlobalSettings): IO[Unit] =
              if gs == rotated then rotationEntered.complete(()) *> releaseRotation.get *> store.set(gs)
              else store.set(gs)
          svc           <- SettingsService.make(repo)
          rotateFiber   <- svc.update(rotated).start
          _             <- rotationEntered.get
          redactedFiber <- svc.update(redactedUpdate).start
          _             <- releaseRotation.complete(())
          _             <- rotateFiber.joinWithNever
          _             <- redactedFiber.joinWithNever
          finalSettings <- store.get
        yield finalSettings

        result.asserting { finalSettings =>
          finalSettings.trade.map(_.broker) mustBe rotated.trade.map(_.broker)
        }
      }
    }

    "get" should {
      "return settings from repository" in {
        val repo = mock[SettingsRepository[IO]]
        when(repo.get(any[UserId])).thenReturnIO(settings)

        val result = for
          svc <- SettingsService.make(repo)
          res <- svc.get(Users.uid)
        yield res

        result.asserting { res =>
          verify(repo).get(Users.uid)
          res mustBe GlobalSettings(Users.uid, None, None, None)
        }
      }

      "create new settings if these do not exist" in {
        val repo = mock[SettingsRepository[IO]]
        when(repo.get(any[UserId])).thenRaiseError(AppError.NotSetup("Global")).thenReturnIO(settings)
        when(repo.createFor(any[UserId])).thenReturn(IO.unit)

        val result = for
          svc <- SettingsService.make(repo)
          res <- svc.get(Users.uid)
        yield res

        result.asserting { res =>
          verify(repo, times(2)).get(Users.uid)
          verify(repo).createFor(Users.uid)
          res mustBe GlobalSettings(Users.uid, None, None, None)
        }
      }
    }
  }
}
