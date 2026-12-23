package currexx.core.signal.db

import currexx.core.MongoSpec
import currexx.core.common.db.Repository
import currexx.core.common.http.SearchParams
import currexx.core.fixtures.{Markets, Signals, Users}
import currexx.core.signal.SignalOrigin
import currexx.domain.signal.Direction
import mongo4cats.circe.deriveCirceCodecProvider
import mongo4cats.operations.{Filter, Update}

class SignalRepositorySpec extends MongoSpec {
  override protected val mongoPort: Int = 12348

  val emptySearchParams = SearchParams(None, None, None)
  val origin            = SignalOrigin("oanda", 104, 7L)

  "A SignalRepository" when {
    "save" should {
      "store each signal's origin, read signals stored without one and return them newest first without audit fields" in withEmbeddedMongoDb {
        db =>
          val earlier     = Signals.trend(Direction.Downward, time = Signals.ts.minusSeconds(3600))
          val recorded    = Signals.trend(Direction.Upward)
          val otherOrigin = SignalOrigin("twelve-data", 150, 8L)
          val result      = for
            repo       <- SignalRepository.make(db)
            _          <- repo.saveAll(List(earlier), origin)
            collection <- db.getCollection(Repository.Collection.Signals)
            _          <- collection.updateMany(Filter.empty, Update.unset("origin"))
            _          <- repo.saveAll(List(recorded), otherOrigin)
            entities   <- db.getCollectionWithCodec[SignalEntity](Repository.Collection.Signals).flatMap(_.find.all)
            res        <- repo.getAll(Users.uid, emptySearchParams)
          yield (entities.map(e => e.toDomain -> e.origin).toMap, res)

          result.map(_ mustBe (Map(earlier -> None, recorded -> Some(otherOrigin)), List(recorded, earlier)))
      }
    }

    "getAll" should {
      "return only the requested number of newest matching signals" in withEmbeddedMongoDb { db =>
        val oldest = Signals.trend(Direction.Upward, time = Signals.ts.minusSeconds(90))
        val middle = Signals.trend(Direction.Downward, time = Signals.ts.minusSeconds(60))
        val newest = Signals.trend(Direction.Upward, time = Signals.ts.minusSeconds(30))
        val sp     = SearchParams(
          from = Some(Signals.ts.minusSeconds(100)),
          to = Some(Signals.ts),
          currencyPair = Some(Markets.gbpeur),
          limit = Some(2)
        )
        val result = for
          repo <- SignalRepository.make(db)
          _    <- repo.saveAll(
            List(
              middle,
              Signals.trend(Direction.Upward, time = Signals.ts.minusSeconds(10), uid = Users.uid2),
              oldest,
              Signals.trend(Direction.Upward, time = Signals.ts.minusSeconds(10), cp = Markets.gbpusd),
              Signals.trend(Direction.Upward),
              newest,
              Signals.trend(Direction.Upward, time = Signals.ts.minusSeconds(120))
            ),
            origin
          )
          limited <- repo.getAll(Users.uid, sp)
          all     <- repo.getAll(Users.uid, sp.copy(limit = Some(10)))
        yield (limited, all)

        result.map(_ mustBe (List(newest, middle), List(newest, middle, oldest)))
      }

      "not return anything when there are no signals for provided user-id" in withEmbeddedMongoDb { db =>
        val result = for
          repo <- SignalRepository.make(db)
          _    <- repo.saveAll(List(Signals.trend(Direction.Upward)), origin)
          res  <- repo.getAll(Users.uid2, emptySearchParams)
        yield res

        result.map(_ mustBe Nil)
      }

      "return only signals within the requested time range" in withEmbeddedMongoDb { db =>
        val within = Signals.trend(Direction.Upward, time = Signals.ts.minusSeconds(75))
        val result = for
          repo <- SignalRepository.make(db)
          _    <- repo.saveAll(
            List(
              Signals.trend(Direction.Upward),
              within,
              Signals.trend(Direction.Upward, time = Signals.ts.minusSeconds(120))
            ),
            origin
          )
          sp = SearchParams(Some(Signals.ts.minusSeconds(100)), Some(Signals.ts.minusSeconds(50)), None)
          res <- repo.getAll(Users.uid, sp)
        yield res

        result.map(_ mustBe List(within))
      }

      "filter out signals by currencyPair" in withEmbeddedMongoDb { db =>
        val result = for
          repo <- SignalRepository.make(db)
          _    <- repo.saveAll(List(Signals.trend(Direction.Upward)), origin)
          sp = SearchParams(currencyPair = Some(Markets.gbpusd))
          res <- repo.getAll(Users.uid, sp)
        yield res

        result.map(_ mustBe Nil)
      }
    }
  }

}
