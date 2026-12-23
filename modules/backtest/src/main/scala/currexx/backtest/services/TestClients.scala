package currexx.backtest.services

import cats.{Monad, MonadThrow}
import cats.data.NonEmptyList
import cats.effect.Ref
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import currexx.clients.broker.{BrokerClient, BrokerParameters}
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
  OrderRef,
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
    priceRef: Option[Ref[F, Option[MarketTimeSeriesData]]] = None
)(using F: MonadThrow[F])
    extends BrokerClient[F]:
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

  override def submit(parameters: BrokerParameters, order: TradeOrder): F[OrderPlacementResult] = order match
    case exit: TradeOrder.Exit                                      => close(exit, exit.expectedTradeIds.map(_.toList.toSet))
    case enter: TradeOrder.Enter if enter.position.isFlip           => reverse(parameters, enter)
    case enter: TradeOrder.Enter if enter.expectedTradeIds.nonEmpty =>
      F.raiseError(AppError.OrderPlacementBlocked(enter.currencyPair, "Original-trade guards apply to flip and exit commands"))
    case enter: TradeOrder.Enter =>
      marketOpen.get.flatMap {
        case false => F.pure(OrderPlacementResult.MarketClosed())
        case true  =>
          for
            time <- clock.now
            // A replacement can open at the same simulated instant as the trade it replaces.
            id <- tradeSequence.updateAndGet(_ + 1L)
            ids      = List(id.toString)
            position = OpenedTradeOrder(
              enter.currencyPair,
              enter.position,
              enter.price,
              enter.volume,
              BigDecimal(0),
              ids
            )
            _ <- positions.update(_.updated(enter.currencyPair, position))
          yield filled(enter.price, time, position)
      }

  private def reverse(
      parameters: BrokerParameters,
      order: TradeOrder.Enter
  ): F[OrderPlacementResult] =
    positions.get.flatMap(_.get(order.currencyPair) match
      case None                                                       => F.pure(OrderPlacementResult.NoPosition)
      case Some(current) if current.position == order.position.target =>
        F.raiseError(AppError.OrderOutcomeUnknown("The reversal position changed"))
      case Some(current)
          if current.tradeIds.nonEmpty && current.tradeIds.forall(order.expectedTradeIds.fold(current.tradeIds.toSet)(_.toList.toSet)) =>
        submit(parameters, order.copy(position = order.position.target, expectedTradeIds = None)).map {
          case OrderPlacementResult.Filled(fills) =>
            OrderPlacementResult.Filled(fills.map(fill => fill.copy(tradeIds = current.tradeIds ++ fill.tradeIds)))
          case result => result
        }
      case _ => F.raiseError(AppError.OrderPlacementBlocked(order.currencyPair, "The position contains new or unidentified trades")))

  override def findOrder(parameters: BrokerParameters, ref: OrderRef): F[Option[OrderPlacementResult]] = F.pure(None)

  private def close(order: TradeOrder.Exit, allowed: Option[Set[String]]): F[OrderPlacementResult] =
    def canClose(position: OpenedTradeOrder): Boolean = allowed.forall { ids =>
      position.tradeIds.nonEmpty && !ids.exists(_.isBlank) && position.tradeIds.forall(ids.contains)
    }

    for
      open        <- marketOpen.get
      time        <- clock.now
      marketPrice <- priceRef.fold(F.pure(Option.empty[BigDecimal]))(_.get.map(_.map(d => BigDecimal(d.prices.head.close))))
      result      <- positions.modify[Either[AppError, OrderPlacementResult]] { opened =>
        opened.get(order.currencyPair) match
          case None                                  => (opened, Right(OrderPlacementResult.NoPosition))
          case Some(position) if !canClose(position) =>
            (opened, Left(AppError.OrderPlacementBlocked(order.currencyPair, "position trades have changed or are unknown")))
          case Some(position) if !open => (opened, Right(OrderPlacementResult.MarketClosed(position.tradeIds)))
          case Some(position)          =>
            val fillPrice = marketPrice.orElse(order.price).getOrElse(position.openPrice)
            (opened - order.currencyPair, Right(filled(fillPrice, time, position)))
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
