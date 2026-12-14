package currexx.core.settings

import cats.effect.IO
import currexx.core.fixtures.{Settings, Users}
import currexx.core.settings.db.SettingsRepository
import currexx.domain.errors.AppError
import currexx.domain.user.UserId
import kirill5k.common.cats.test.IOWordSpec

class StrategyRuntimeSpec extends IOWordSpec {

  "StrategyRuntime" when {
    "load" should {
      "return a validated snapshot of the stored settings" in {
        val repo = mock[SettingsRepository[IO]]
        when(repo.get(Users.uid)).thenReturnIO(Settings.global)

        StrategyRuntime.make(repo).load(Users.uid).asserting { configuration =>
          verify(repo).get(Users.uid)
          Right(configuration) mustBe StrategyConfiguration.from(Settings.global)
        }
      }
    }

    "loadTradeSettings" should {
      "return trade settings even when strategy validation fails" in {
        val repo    = mock[SettingsRepository[IO]]
        val invalid = Settings.global.copy(signal = Settings.global.signal.map(s => s.copy(indicators = s.indicators ++ s.indicators)))
        when(repo.get(Users.uid)).thenReturnIO(invalid)
        val runtime = StrategyRuntime.make(repo)

        (for
          validation <- runtime.load(Users.uid).attempt
          trade      <- runtime.loadTradeSettings(Users.uid)
        yield (validation, trade)).asserting { (validation, trade) =>
          validation.left.toOption.get mustBe a[AppError.FailedValidation]
          trade mustBe Settings.trade
        }
      }

      "raise NotSetup when trade settings are absent" in {
        val repo = mock[SettingsRepository[IO]]
        when(repo.get(Users.uid)).thenReturnIO(Settings.global.copy(trade = None))

        StrategyRuntime.make(repo).loadTradeSettings(Users.uid).attempt.asserting(_ mustBe Left(AppError.NotSetup("Trade")))
      }

      List(AppError.NotSetup("Global"), new RuntimeException("Settings unavailable")).foreach { error =>
        s"propagate a settings lookup failure: ${error.getMessage}" in {
          val repo = mock[SettingsRepository[IO]]
          when(repo.get(any[UserId])).thenReturn(IO.raiseError(error))

          StrategyRuntime.make(repo).loadTradeSettings(Users.uid).attempt.asserting(_ mustBe Left(error))
        }
      }
    }
  }
}
