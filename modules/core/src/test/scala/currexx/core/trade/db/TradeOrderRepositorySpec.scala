package currexx.core.trade.db

import currexx.core.MongoSpec
import currexx.core.common.db.Repository
import currexx.core.common.http.SearchParams
import currexx.core.fixtures.{Markets, Trades, Users}
import currexx.domain.market.TradeOrder
import mongo4cats.operations.{Filter, Update}

class TradeOrderRepositorySpec extends MongoSpec {
  override protected val mongoPort: Int = 12355

  val emptySearchParams = SearchParams()

  "A TradeOrderRepository" when {
    "save" should {
      "store orders and executions without persisting the broker API key" in withEmbeddedMongoDb { db =>
        val earlier = Trades.order.copy(time = Trades.ts.minusSeconds(100))
        val filled  = Trades.order.copy(executions = List(Trades.execution))
        val result  = for
          repo       <- TradeOrderRepository.make(db)
          _          <- repo.save(earlier)
          _          <- repo.save(filled)
          collection <- db.getCollection(Repository.Collection.TradeOrders)
          rawDocs    <- collection.find.all
          res        <- repo.getAll(Users.uid, emptySearchParams)
        yield (rawDocs, res)

        result.map { case (rawDocs, res) =>
          rawDocs.foreach { doc =>
            doc.getDocument("broker").exists(_.contains("apiKey")) mustBe false
          }
          res mustBe List(filled, earlier)
        }
      }

      "read orders stored before executions were recorded and with legacy broker apiKey" in withEmbeddedMongoDb { db =>
        val result = for
          repo       <- TradeOrderRepository.make(db)
          _          <- repo.save(Trades.order)
          collection <- db.getCollection(Repository.Collection.TradeOrders)
          _          <- collection.updateMany(Filter.empty, Update.unset("executions").set("broker.apiKey", "legacy-secret"))
          res        <- repo.getAll(Users.uid, emptySearchParams)
        yield res

        result.map(_ mustBe List(Trades.order))
      }

      "store and read exit orders with or without a reference price" in withEmbeddedMongoDb { db =>
        val pricedExit   = Trades.order.copy(order = TradeOrder.Exit(Markets.gbpeur, Some(BigDecimal("1.3"))))
        val unpricedExit = Trades.order.copy(order = TradeOrder.Exit(Markets.gbpeur, None), time = Trades.ts.minusSeconds(10))
        val result       = for
          repo <- TradeOrderRepository.make(db)
          _    <- repo.save(pricedExit)
          _    <- repo.save(unpricedExit)
          res  <- repo.getAll(Users.uid, emptySearchParams)
        yield res

        result.map(_ mustBe List(pricedExit, unpricedExit))
      }

      "ignore duplicate saves when retrying a confirmed order write" in withEmbeddedMongoDb { db =>
        val filled = Trades.order.copy(executions = List(Trades.execution))
        val result = for
          repo <- TradeOrderRepository.make(db)
          _    <- repo.save(filled)
          _    <- repo.save(filled)
          _    <- repo.save(Trades.order)
          _    <- repo.save(Trades.order)
          res  <- repo.getAll(Users.uid, emptySearchParams)
        yield res

        result.map(_ mustBe List(filled, Trades.order))
      }
    }

    "getAll" should {
      "not return anything when there are no orders for provided user-id" in withEmbeddedMongoDb { db =>
        val result = for
          repo <- TradeOrderRepository.make(db)
          _    <- repo.save(Trades.order)
          res  <- repo.getAll(Users.uid2, emptySearchParams)
        yield res

        result.map(_ mustBe Nil)
      }

      "filter orders by placement time" in withEmbeddedMongoDb { db =>
        val result = for
          repo <- TradeOrderRepository.make(db)
          _    <- repo.save(Trades.order)
          _    <- repo.save(Trades.order.copy(time = Trades.ts.minusSeconds(100)))
          _    <- repo.save(Trades.order.copy(time = Trades.ts.plusSeconds(100)))
          sp = SearchParams(Some(Trades.ts.minusSeconds(10)), Some(Trades.ts.plusSeconds(10)))
          res <- repo.getAll(Users.uid, sp)
        yield res

        result.map(_ mustBe List(Trades.order))
      }
    }

    "findLatestBy" should {
      "return latest order" in withEmbeddedMongoDb { db =>
        val result = for
          repo <- TradeOrderRepository.make(db)
          _    <- repo.save(Trades.order)
          _    <- repo.save(Trades.order.copy(time = Trades.ts.minusSeconds(100)))
          res  <- repo.findLatestBy(Users.uid, Markets.gbpeur)
        yield res

        result.map(_ mustBe Some(Trades.order))
      }

      "keep an open reversal entry ahead of its exit when the exit write completes later" in withEmbeddedMongoDb { db =>
        val exit  = Trades.order.copy(order = TradeOrder.Exit(Markets.gbpeur, Some(BigDecimal("1.3"))), time = Trades.ts)
        val entry = Trades.order.copy(
          order = TradeOrder.Enter(TradeOrder.Position.Sell, Markets.gbpeur, BigDecimal("1.3"), BigDecimal("0.1")),
          time = Trades.ts.plusMillis(1)
        )
        val result = for
          repo   <- TradeOrderRepository.make(db)
          _      <- repo.save(entry)
          before <- repo.findLatestBy(Users.uid, Markets.gbpeur)
          _      <- repo.save(exit)
          after  <- repo.findLatestBy(Users.uid, Markets.gbpeur)
        yield (before, after)

        result.map(_ mustBe (Some(entry), Some(entry)))
      }

      "return empty option when there are no orders" in withEmbeddedMongoDb { db =>
        val result = for
          repo <- TradeOrderRepository.make(db)
          res  <- repo.findLatestBy(Users.uid, Markets.gbpeur)
        yield res

        result.map(_ mustBe None)
      }
    }

    "getAllTradedCurrencies" should {
      "return all traded currencies" in withEmbeddedMongoDb { db =>
        val result = for
          repo <- TradeOrderRepository.make(db)
          _    <- repo.save(Trades.order)
          _    <- repo.save(Trades.order.copy(order = TradeOrder.Enter(TradeOrder.Position.Sell, Markets.gbpusd, 5, 0.1)))
          res  <- repo.getAllTradedCurrencies(Users.uid)
        yield res

        result.map(_ mustBe List(Markets.gbpeur, Markets.gbpusd))
      }
    }
  }

}
