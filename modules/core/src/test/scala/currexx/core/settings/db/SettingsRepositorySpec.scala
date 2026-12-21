package currexx.core.settings.db

import cats.effect.IO
import currexx.core.MongoSpec
import currexx.core.fixtures.{Settings, Users}
import currexx.core.settings.GlobalSettings
import currexx.domain.errors.AppError
import mongo4cats.operations.Filter

class SettingsRepositorySpec extends MongoSpec {
  override protected val mongoPort: Int = 12353

  "SettingsRepository" when {
    "get" should {
      "return an error when only another user's settings exist" in
        withEmbeddedMongoDb { db =>
          val result = for
            repo <- SettingsRepository.make[IO](db)
            _    <- repo.createFor(Users.uid2)
            res  <- repo.get(Users.uid)
          yield res

          result.attempt.map(_ mustBe Left(AppError.NotSetup("Global")))
        }
    }

    "update" should {
      "increment the revision after creating an empty account" in withEmbeddedMongoDb { db =>
        (for
          repo   <- SettingsRepository.make[IO](db)
          _      <- repo.createFor(Users.uid)
          before <- repo.get(Users.uid)
          _      <- repo.update(Settings.global)
          after  <- repo.get(Users.uid)
        yield (before, after)).map { (before, after) =>
          before mustBe GlobalSettings(Users.uid, None, None, None, revision = 0L)
          after mustBe Settings.global.copy(revision = 1L)
        }
      }

      "create new entry if settings do not exist" in
        withEmbeddedMongoDb { db =>
          val result = for
            repo <- SettingsRepository.make[IO](db)
            _    <- repo.update(Settings.global)
            res  <- repo.get(Users.uid)
          yield res

          result.map(_ mustBe Settings.global.copy(revision = 1L))
        }

      "update existing settings" in
        withEmbeddedMongoDb { db =>
          val result = for
            repo <- SettingsRepository.make[IO](db)
            _    <- repo.update(Settings.global)
            _    <- repo.update(Settings.global.copy(trade = None, note = Some("update")))
            res  <- repo.get(Users.uid)
          yield res

          result.map(_ mustBe Settings.global.copy(trade = None, note = Some("update"), revision = 2L))
        }
    }

    "createFor" should {
      "not create a config if it already exists" in
        withEmbeddedMongoDb { db =>
          val result = for
            repo <- SettingsRepository.make[IO](db)
            _    <- repo.createFor(Users.uid)
            _    <- repo.createFor(Users.uid)
            res  <- db.getCollection("settings").flatMap(_.count(Filter.eq("userId", Users.uid.toObjectId)))
          yield res

          result.map(_ mustBe 1)
        }
    }
  }

}
