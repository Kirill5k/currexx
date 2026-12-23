package currexx.backtest.services

import cats.{Monad, MonadThrow}
import cats.data.NonEmptyList
import cats.effect.Ref
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import currexx.clients.broker.{BrokerParameters, ReversingBrokerClient}
import currexx.clients.data.MarketDataClient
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
import kirill5k.common.cats.Clock

import java.time.Instant

final class TestBrokerClient[F[_]](
    clock: Clock[F],
    positions: Ref[F, Map[CurrencyPair, OpenedTradeOrder]],
    marketOpen: Ref[F, Boolean],
    tradeSequence: Ref[F, Long],
    priceRef: Ref[F, Option[MarketTimeSeriesData]]
)(using F: MonadThrow[F])
    extends ReversingBrokerClient[F]:
  override def find(
      parameters: BrokerParameters,
      cps: NonEmptyList[CurrencyPair]
  ): F[List[OpenedTradeOrder]] =
    positions.get.map(opened => cps.toList.flatMap(opened.get))

  override def findEntryExecutions(
      parameters: BrokerParameters,
      cp: CurrencyPair,
      position: TradeOrder.Position
  ): F[List[OrderExecution]] = F.pure(Nil)

  override protected def open(parameters: BrokerParameters, order: TradeOrder.Enter): F[OrderPlacementResult] =
    marketOpen.get.flatMap {
      case false => F.pure(OrderPlacementResult.MarketClosed())
      case true  =>
        for
          time <- clock.now
          // A replacement can open at the same simulated instant as the trade it replaces.
          id <- tradeSequence.updateAndGet(_ + 1L)
          position = OpenedTradeOrder(order.currencyPair, order.position, order.price, order.volume, BigDecimal(0), List(id.toString))
          _ <- positions.update(_.updated(order.currencyPair, position))
        yield filled(order.price, time, position)
    }

  override def close(
      parameters: BrokerParameters,
      cp: CurrencyPair,
      allowedTradeIds: Option[NonEmptyList[String]]
  ): F[OrderPlacementResult] =
    def canClose(position: OpenedTradeOrder): Boolean = allowedTradeIds.forall { ids =>
      position.tradeIds.nonEmpty && !ids.exists(_.isBlank) && position.tradeIds.forall(ids.toList.contains)
    }

    for
      open        <- marketOpen.get
      time        <- clock.now
      marketPrice <- priceRef.get.map(_.map(d => BigDecimal(d.prices.head.close)))
      result      <- positions.modify[Either[AppError, OrderPlacementResult]] { opened =>
        opened.get(cp) match
          case None                                  => (opened, Right(OrderPlacementResult.NoPosition))
          case Some(position) if !canClose(position) =>
            (opened, Left(AppError.OrderPlacementBlocked(cp, "position trades have changed or are unknown")))
          case Some(position) if !open => (opened, Right(OrderPlacementResult.MarketClosed(position.tradeIds)))
          case Some(position)          =>
            (opened - cp, Right(filled(marketPrice.getOrElse(position.openPrice), time, position)))
      }
      placement <- F.fromEither(result)
    yield placement

  private def filled(price: BigDecimal, time: Instant, position: OpenedTradeOrder): OrderPlacementResult =
    OrderPlacementResult.filled(
      OrderExecution(price, time, position.volume, orderId = "", transactionId = "", tradeIds = position.tradeIds)
    )

final class TestMarketDataClient[F[_]](
    private val priceRef: Ref[F, Option[MarketTimeSeriesData]]
)(using F: Monad[F])
    extends MarketDataClient[F]:
  override def timeSeriesData(currencyPair: CurrencyPair, interval: Interval, candleCount: CandleCount): F[MarketTimeSeriesData] =
    priceRef.get.map(_.get).map(data => data.copy(prices = NonEmptyList(data.prices.head, data.prices.tail.take(candleCount.value - 1))))
  override def latestPrice(currencyPair: CurrencyPair): F[PriceRange] = priceRef.get.map(_.get.prices.head)
