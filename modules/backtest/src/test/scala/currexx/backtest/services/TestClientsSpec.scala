package currexx.backtest.services

import cats.data.NonEmptyList
import cats.effect.{IO, Ref}
import currexx.clients.broker.BrokerParameters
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
    val exit   = TradeOrder.Exit(pair, BigDecimal("1.2"))
    val opened = OpenedTradeOrder(pair, TradeOrder.Position.Buy, BigDecimal("1.1"), BigDecimal("1.1"), BigDecimal("0.1"), BigDecimal(0))

    def brokerClient(marketOpen: Boolean, positions: Map[CurrencyPair, OpenedTradeOrder] = Map.empty) =
      for
        clockRef    <- Ref.of[IO, Option[Instant]](Some(time))
        positionRef <- Ref.of[IO, Map[CurrencyPair, OpenedTradeOrder]](positions)
        openRef     <- Ref.of[IO, Boolean](marketOpen)
      yield (new TestBrokerClient[IO](new TestClock[IO](clockRef), positionRef, openRef), positionRef, openRef)

    def execution(order: TradeOrder, volume: BigDecimal): OrderPlacementResult =
      OrderPlacementResult.filled(OrderExecution(order.price, time, volume, orderId = "", transactionId = "", tradeIds = Nil))

    "fill an entry and then the exit of its position while the market is open" in
      (for
        (client, positions, _) <- brokerClient(marketOpen = true)
        entered                <- client.submit(broker, enter)
        held                   <- positions.get
        exited                 <- client.submit(broker, exit)
        left                   <- positions.get
      yield {
        entered mustBe execution(enter, enter.volume)
        held mustBe Map(pair -> opened)
        exited mustBe execution(exit, enter.volume)
        left mustBe empty
      }).asserting(identity)

    "refuse an entry while the market is closed, without opening a position" in
      (for
        (client, positions, _) <- brokerClient(marketOpen = false)
        result                 <- client.submit(broker, enter)
        held                   <- positions.get
      yield {
        result mustBe OrderPlacementResult.MarketClosed
        held mustBe empty
      }).asserting(identity)

    "refuse the exit of an open position while the market is closed, keeping the position" in
      (for
        (client, positions, _) <- brokerClient(marketOpen = false, Map(pair -> opened))
        result                 <- client.submit(broker, exit)
        held                   <- positions.get
      yield {
        result mustBe OrderPlacementResult.MarketClosed
        held mustBe Map(pair -> opened)
      }).asserting(identity)

    "report that there is no position to exit even while the market is closed" in
      (for
        (client, _, _) <- brokerClient(marketOpen = false)
        result         <- client.submit(broker, exit)
      yield result mustBe OrderPlacementResult.NoPosition).asserting(identity)

    "fill the order that was refused once the market reopens" in
      (for
        (client, positions, marketOpen) <- brokerClient(marketOpen = false, Map(pair -> opened))
        refused                         <- client.submit(broker, exit)
        _                               <- marketOpen.set(true)
        filled                          <- client.submit(broker, exit)
        left                            <- positions.get
      yield {
        refused mustBe OrderPlacementResult.MarketClosed
        filled mustBe execution(exit, opened.volume)
        left mustBe empty
      }).asserting(identity)
  }
}
