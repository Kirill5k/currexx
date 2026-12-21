package currexx.core

import cats.effect.IO
import cats.effect.unsafe.IORuntime
import kirill5k.common.cats.test.IOWordSpec
import mongo4cats.client.MongoClient
import mongo4cats.database.MongoDatabase
import mongo4cats.embedded.EmbeddedMongo

import scala.concurrent.Future

trait MongoSpec extends EmbeddedMongo with IOWordSpec {

  protected def withEmbeddedMongoDb[A](test: MongoDatabase[IO] => IO[A]): Future[A] =
    withRunningEmbeddedMongo {
      MongoClient
        .fromConnectionString[IO](s"mongodb://localhost:$mongoPort")
        .use(_.getDatabase("currexx").flatMap(test))
    }.unsafeToFuture()(using IORuntime.global)
}
