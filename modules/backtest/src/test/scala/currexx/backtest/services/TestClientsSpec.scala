package currexx.backtest.services

import cats.data.NonEmptyList
import cats.effect.{IO, Ref}
import currexx.clients.broker.BrokerParameters
import currexx.domain.errors.AppError
import currexx.domain.market.{
  CandleCount,
  CurrencyPair,
  Interval,
  MarketTimeSeriesData,
  OpenedTradeOrder,
  OrderExecution,
  OrderPlacementResult,
  PriceRange,
  TradeOrder
}
import kirill5k.common.cats.test.IOWordSpec

import java.time.Instant

class TestClientsSpec extends IOWordSpec {
  "TestMarketDataClient" should {
    "return the requested latest candles and preserve shorter available history" in {
      val prices = NonEmptyList.fromListUnsafe((1 to 4).toList.map { offset =>
        PriceRange(1, 1, 1, 1, 1, Instant.EPOCH.minusSeconds(offset.toLong))
      })
      val data = MarketTimeSeriesData(CurrencyPair.fromUnsafe("EURUSD"), Interval.H1, prices, "test")
      (for
        ref <- Ref.of[IO, Option[MarketTimeSeriesData]](Some(data))
        client = new TestMarketDataClient[IO](ref)
        limited <- client.timeSeriesData(data.currencyPair, data.interval, CandleCount.from(2).toOption.get)
        short   <- client.timeSeriesData(data.currencyPair, data.interval, CandleCount.Default)
        latest  <- client.latestPrice(data.currencyPair)
      yield {
        limited.prices.toList mustBe prices.toList.take(2)
        limited.currencyPair mustBe data.currencyPair
        limited.interval mustBe data.interval
        short mustBe data
        latest mustBe prices.head
      }).asserting(identity)
    }
  }

  "TestBrokerClient" should {
    val pair   = CurrencyPair.fromUnsafe("EURUSD")
    val broker = BrokerParameters.Oanda("key", true, "account")
    val time   = Instant.parse("2026-01-02T21:01:40Z")
    val enter  = TradeOrder.Enter(TradeOrder.Position.Buy, pair, BigDecimal("1.1"), BigDecimal("0.1"))
    val exit   = TradeOrder.Exit(pair, Some(BigDecimal("1.2")))
    val ids    = NonEmptyList.one("43")
    val opened = OpenedTradeOrder(pair, enter.position, enter.price, enter.volume, BigDecimal(0), ids.toList)

    def brokerClient(marketOpen: Boolean, positions: Map[CurrencyPair, OpenedTradeOrder] = Map.empty) =
      for
        clockRef      <- Ref.of[IO, Option[Instant]](Some(time))
        positionRef   <- Ref.of[IO, Map[CurrencyPair, OpenedTradeOrder]](positions)
        openRef       <- Ref.of[IO, Boolean](marketOpen)
        tradeSequence <- Ref.of[IO, Long](0L)
      yield (new TestBrokerClient[IO](new TestClock[IO](clockRef), positionRef, openRef, tradeSequence), positionRef, openRef)

    def execution(price: BigDecimal, tradeIds: List[String]): OrderPlacementResult =
      OrderPlacementResult.filled(OrderExecution(price, time, enter.volume, orderId = "", transactionId = "", tradeIds = tradeIds))

    "fill an entry and then the exit of its position while the market is open" in
      (for
        (client, positions, _) <- brokerClient(marketOpen = true)
        entered                <- client.submit(broker, enter)
        held                   <- positions.get
        exited                 <- client.submit(broker, exit)
        left                   <- positions.get
      yield {
        val tradeIds = held(pair).tradeIds
        tradeIds must not be empty
        entered mustBe execution(enter.price, tradeIds)
        held mustBe Map(pair -> opened.copy(tradeIds = tradeIds))
        exited mustBe execution(BigDecimal("1.2"), tradeIds)
        left mustBe empty
      }).asserting(identity)

    "fill an exit without a reference price using the open price when no market data is staged" in
      (for
        (client, positions, _) <- brokerClient(marketOpen = true, Map(pair -> opened))
        exited                 <- client.submit(broker, TradeOrder.Exit(pair, None))
        left                   <- positions.get
      yield {
        exited mustBe execution(opened.openPrice, opened.tradeIds)
        left mustBe empty
      }).asserting(identity)

    "refuse an entry while the market is closed, without opening a position" in
      (for
        (client, positions, _) <- brokerClient(marketOpen = false)
        result                 <- client.submit(broker, enter)
        held                   <- positions.get
      yield {
        result mustBe OrderPlacementResult.MarketClosed()
        held mustBe empty
      }).asserting(identity)

    "refuse the exit of an open position while the market is closed, keeping the position" in
      (for
        (client, positions, _) <- brokerClient(marketOpen = false, Map(pair -> opened))
        result                 <- client.submit(broker, exit)
        held                   <- positions.get
      yield {
        result mustBe OrderPlacementResult.MarketClosed(opened.tradeIds)
        held mustBe Map(pair -> opened)
      }).asserting(identity)

    "report that there is no position to exit even while the market is closed" in
      (for
        (client, _, _) <- brokerClient(marketOpen = false)
        result         <- client.submit(broker, exit)
      yield result mustBe OrderPlacementResult.NoPosition).asserting(identity)

    "retry an unchanged exit until the market reopens and report the position absent after it fills" in
      (for
        (client, positions, marketOpen) <- brokerClient(marketOpen = false, Map(pair -> opened))
        refused                         <- client.submit(broker, exit.copy(expectedTradeIds = Some(ids)))
        _                               <- marketOpen.set(true)
        filled                          <- client.submit(broker, exit.copy(expectedTradeIds = Some(ids)))
        absent                          <- client.submit(broker, exit.copy(expectedTradeIds = Some(ids)))
        left                            <- positions.get
      yield {
        refused mustBe OrderPlacementResult.MarketClosed(opened.tradeIds)
        filled mustBe execution(BigDecimal("1.2"), opened.tradeIds)
        absent mustBe OrderPlacementResult.NoPosition
        left mustBe empty
      }).asserting(identity)

    "close the remaining original trades after a partial exit" in
      (for
        (client, _, _) <- brokerClient(marketOpen = true, Map(pair -> opened))
        result         <- client.submit(broker, exit.copy(expectedTradeIds = Some(NonEmptyList.of("42", "43"))))
      yield result mustBe execution(BigDecimal("1.2"), opened.tradeIds)).asserting(identity)

    "block a stale exit even if a replacement opens at the same simulated time" in
      (for
        (client, positions, _) <- brokerClient(marketOpen = true)
        _                      <- client.submit(broker, enter)
        original               <- positions.get
        _                      <- client.submit(broker, enter)
        replacement            <- positions.get
        result <- client.submit(broker, exit.copy(expectedTradeIds = Some(NonEmptyList.fromListUnsafe(original(pair).tradeIds)))).attempt
        held   <- positions.get
      yield {
        replacement(pair).tradeIds must not be (original(pair).tradeIds)
        result.swap.toOption.get mustBe a[AppError.OrderPlacementBlocked]
        held mustBe replacement
      }).asserting(identity)

    "block a retry when the position's trade IDs are unknown" in {
      val unknown = Map(pair -> opened.copy(tradeIds = Nil))
      (for
        (client, positions, _) <- brokerClient(marketOpen = true, unknown)
        result                 <- client.submit(broker, exit.copy(expectedTradeIds = Some(ids))).attempt
        held                   <- positions.get
      yield {
        result.swap.toOption.get mustBe a[AppError.OrderPlacementBlocked]
        held mustBe unknown
      }).asserting(identity)
    }
  }
}
