package currexx.core.common.logging.db

import currexx.core.MongoSpec
import currexx.core.common.logging.{LogEvent, LogLevel}

import java.time.Instant
import java.time.temporal.ChronoField

class LogEventRepositorySpec extends MongoSpec {
  override protected val mongoPort: Int = 12352

  val ts = Instant.now.`with`(ChronoField.MILLI_OF_SECOND, 0)

  "LogEventRepository" when {
    "save" should {
      "store log-event in the repository" in withEmbeddedMongoDb { db =>
        val result = for
          repo <- LogEventRepository.make(db)
          _    <- repo.save(LogEvent(LogLevel.Error, ts, "uh-oh!"))
          res  <- repo.getAll
        yield res

        result.map(_ mustBe List(LogEvent(LogLevel.Error, ts, "uh-oh!")))
      }
    }
  }

}
