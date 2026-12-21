package currexx.core.trade.db

import currexx.core.MongoSpec
import currexx.core.common.db.Repository
import currexx.core.common.http.SearchParams
import currexx.core.fixtures.{Markets, Trades, Users}
import currexx.core.trade.{CurrencyStatistics, EnterOrderStats, OrderStatistics, OrderTrigger, TradeAction}
import currexx.domain.market.{OrderPlacementStatus, TradeOrder}
import mongo4cats.operations.{Filter, Update}

class OrderStatusRepositorySpec extends MongoSpec {
  override protected val mongoPort: Int = 12357

  val emptySearchParams = SearchParams()

  "An OrderStatusRepository" when {
    "save" should {
      "store the executions, rule trigger and build for an automated order and still read statuses stored without them" in withEmbeddedMongoDb {
        db =>
          val trigger = OrderTrigger(TradeAction.FlipToShort, Some(Trades.ts.minusSeconds(3600)), Some(7L))
          val placed  = Trades.order.copy(executions = List(Trades.execution), trigger = Some(trigger))
          val result  = for
            repo       <- OrderStatusRepository.make(db, Some("v1.2.3"))
            _          <- repo.save(Trades.order, OrderPlacementStatus.Success)
            collection <- db.getCollection(Repository.Collection.OrderStatus)
            _          <- collection.updateMany(Filter.empty, Update.unset("executions").unset("trigger").unset("build"))
            _          <- repo.save(placed, OrderPlacementStatus.Success)
            stored     <- collection.find.all
            entities   <- db.getCollectionWithCodec[OrderStatusEntity](Repository.Collection.OrderStatus).flatMap(_.find.all)
            stats      <- repo.getStatistics(Users.uid, emptySearchParams)
          yield (
            stored.toList.map(doc => (doc.contains("executions"), doc.contains("trigger"), doc.contains("build"))),
            entities.toList.map(e => (e.executions, e.trigger, e.build)),
            stats.successfulOrders
          )

          result.map { (stored, entities, successful) =>
            stored mustBe List((false, false, false), (true, true, true))
            entities mustBe List((None, None, None), (Some(placed.executions), Some(trigger), Some("v1.2.3")))
            successful mustBe 2
          }
      }

      "store no trigger for an order that no trading rule made and no build when the deployment names none" in withEmbeddedMongoDb { db =>
        val result = for
          repo     <- OrderStatusRepository.make(db, None)
          _        <- repo.save(Trades.order, OrderPlacementStatus.Success)
          entities <- db.getCollectionWithCodec[OrderStatusEntity](Repository.Collection.OrderStatus).flatMap(_.find.all)
        yield entities.toList.map(entity => entity.trigger -> entity.build)

        result.map(_ mustBe List(None -> None))
      }
      "store exit statuses with or without a reference price" in withEmbeddedMongoDb { db =>
        val pricedExit   = Trades.order.copy(order = TradeOrder.Exit(Markets.gbpeur, Some(BigDecimal("1.3"))))
        val unpricedExit = Trades.order.copy(order = TradeOrder.Exit(Markets.gbpeur, None))
        val result       = for
          repo     <- OrderStatusRepository.make(db)
          _        <- repo.save(pricedExit, OrderPlacementStatus.Success)
          _        <- repo.save(unpricedExit, OrderPlacementStatus.Success)
          entities <- db.getCollectionWithCodec[OrderStatusEntity](Repository.Collection.OrderStatus).flatMap(_.find.all)
          stats    <- repo.getStatistics(Users.uid, emptySearchParams)
        yield (entities.toList.map(_.price), stats.exitOrders)

        result.map(_ mustBe (List(Some(BigDecimal("1.3")), None), 2))
      }

      "ignore duplicate saves when retrying an order status write" in withEmbeddedMongoDb { db =>
        val filled = Trades.order.copy(executions = List(Trades.execution))
        val result = for
          repo  <- OrderStatusRepository.make(db)
          _     <- repo.save(filled, OrderPlacementStatus.Success)
          _     <- repo.save(filled, OrderPlacementStatus.Success)
          _     <- repo.save(Trades.order, OrderPlacementStatus.Success)
          _     <- repo.save(Trades.order, OrderPlacementStatus.Success)
          stats <- repo.getStatistics(Users.uid, emptySearchParams)
        yield stats.totalOrders

        result.map(_ mustBe 2)
      }
    }

    "getStatistics" should {
      "return empty statistics when there are no orders" in withEmbeddedMongoDb { db =>
        val result = for
          repo <- OrderStatusRepository.make(db)
          res  <- repo.getStatistics(Users.uid, emptySearchParams)
        yield res

        result.map { stats =>
          stats.totalOrders mustBe 0
          stats.successfulOrders mustBe 0
          stats.pendingOrders mustBe 0
          stats.cancelledOrders mustBe 0
          stats.noPositionOrders mustBe 0
          stats.enterOrders.total mustBe 0
          stats.exitOrders mustBe 0
          stats.currencyBreakdown mustBe Nil
        }
      }

      "not return statistics for orders belonging to a different user" in withEmbeddedMongoDb { db =>
        val result = for
          repo <- OrderStatusRepository.make(db)
          _    <- repo.save(Trades.order, OrderPlacementStatus.Success)
          res  <- repo.getStatistics(Users.uid2, emptySearchParams)
        yield res

        result.map(_.totalOrders mustBe 0)
      }

      "filter orders by placement time" in withEmbeddedMongoDb { db =>
        val result = for
          repo <- OrderStatusRepository.make(db)
          _    <- repo.save(Trades.order, OrderPlacementStatus.Success)
          _    <- repo.save(Trades.order.copy(time = Trades.ts.minusSeconds(200)), OrderPlacementStatus.Success)
          sp = SearchParams(Some(Trades.ts.minusSeconds(10)), Some(Trades.ts.plusSeconds(10)))
          res <- repo.getStatistics(Users.uid, sp)
        yield res

        result.map(_.totalOrders mustBe 1)
      }

      "return correct statistics for a single successful enter buy order" in withEmbeddedMongoDb { db =>
        val result = for
          repo <- OrderStatusRepository.make(db)
          _    <- repo.save(Trades.order, OrderPlacementStatus.Success)
          res  <- repo.getStatistics(Users.uid, emptySearchParams)
        yield res

        result.map { stats =>
          stats mustBe OrderStatistics(
            totalOrders = 1,
            successfulOrders = 1,
            pendingOrders = 0,
            cancelledOrders = 0,
            noPositionOrders = 0,
            enterOrders = EnterOrderStats(
              total = 1,
              successCount = 1,
              buyCount = 1,
              sellCount = 0,
              totalVolume = BigDecimal(0.1),
              averageVolume = Some(BigDecimal(0.1))
            ),
            exitOrders = 0,
            currencyBreakdown = List(
              CurrencyStatistics(
                currencyPair = Markets.gbpeur,
                totalOrders = 1,
                successfulOrders = 1,
                pendingOrders = 0,
                cancelledOrders = 0,
                noPositionOrders = 0,
                enterOrders = 1,
                exitOrders = 0,
                buyOrders = 1,
                sellOrders = 0,
                totalVolume = BigDecimal(0.1)
              )
            )
          )
        }
      }

      "aggregate statistics correctly across multiple orders with various statuses" in withEmbeddedMongoDb { db =>
        val sellOrder = Trades.order.copy(order = TradeOrder.Enter(TradeOrder.Position.Sell, Markets.gbpusd, 5, BigDecimal(0.2)))
        val exitOrder = Trades.order.copy(order = TradeOrder.Exit(Markets.gbpeur, Some(BigDecimal(Markets.priceRange.close))))

        val result = for
          repo <- OrderStatusRepository.make(db)
          _    <- repo.save(Trades.order, OrderPlacementStatus.Success)
          _    <- repo.save(sellOrder, OrderPlacementStatus.Success)
          _    <- repo.save(exitOrder, OrderPlacementStatus.Cancelled("timeout"))
          res  <- repo.getStatistics(Users.uid, emptySearchParams)
        yield res

        result.map { stats =>
          stats.totalOrders mustBe 3
          stats.successfulOrders mustBe 2
          stats.pendingOrders mustBe 0
          stats.cancelledOrders mustBe 1
          stats.enterOrders.total mustBe 2
          stats.enterOrders.buyCount mustBe 1
          stats.enterOrders.sellCount mustBe 1
          stats.enterOrders.totalVolume mustBe BigDecimal(0.3)
          stats.enterOrders.averageVolume mustBe Some((BigDecimal(0.1) + BigDecimal(0.2)) / 2)
          stats.exitOrders mustBe 1
          stats.currencyBreakdown.size mustBe 2
        }
      }

      "include currency breakdown with correct per-pair statistics" in withEmbeddedMongoDb { db =>
        val sellOrder = Trades.order.copy(order = TradeOrder.Enter(TradeOrder.Position.Sell, Markets.gbpusd, 5, BigDecimal(0.2)))

        val result = for
          repo <- OrderStatusRepository.make(db)
          _    <- repo.save(Trades.order, OrderPlacementStatus.Success)
          _    <- repo.save(sellOrder, OrderPlacementStatus.Pending)
          res  <- repo.getStatistics(Users.uid, emptySearchParams)
        yield res

        result.map { stats =>
          val gbpeurStats = stats.currencyBreakdown.find(_.currencyPair == Markets.gbpeur)
          val gbpusdStats = stats.currencyBreakdown.find(_.currencyPair == Markets.gbpusd)

          gbpeurStats mustBe Some(
            CurrencyStatistics(
              currencyPair = Markets.gbpeur,
              totalOrders = 1,
              successfulOrders = 1,
              pendingOrders = 0,
              cancelledOrders = 0,
              noPositionOrders = 0,
              enterOrders = 1,
              exitOrders = 0,
              buyOrders = 1,
              sellOrders = 0,
              totalVolume = BigDecimal(0.1)
            )
          )

          gbpusdStats mustBe Some(
            CurrencyStatistics(
              currencyPair = Markets.gbpusd,
              totalOrders = 1,
              successfulOrders = 0,
              pendingOrders = 1,
              cancelledOrders = 0,
              noPositionOrders = 0,
              enterOrders = 1,
              exitOrders = 0,
              buyOrders = 0,
              sellOrders = 1,
              totalVolume = BigDecimal(0.2)
            )
          )
        }
      }
    }
  }

}
