package currexx.clients.broker

import cats.MonadThrow
import cats.data.NonEmptyList
import cats.syntax.applicative.*
import cats.syntax.applicativeError.*
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import currexx.clients.broker.oanda.OandaBrokerClient
import currexx.domain.market.{CurrencyPair, EntryResult, OpenedTradeOrder, OrderExecution, OrderPlacementResult, TradeOrder}

trait BrokerClient[F[_]]:
  // Opens a position, closing an opposite one first.
  // With `allowedTradeIds`, only those trades may be closed, never a new or unidentified one.
  def enter(
      parameters: BrokerParameters,
      order: TradeOrder.Enter,
      allowedTradeIds: Option[NonEmptyList[String]]
  ): F[EntryResult]
  def close(
      parameters: BrokerParameters,
      cp: CurrencyPair,
      allowedTradeIds: Option[NonEmptyList[String]]
  ): F[OrderPlacementResult]
  def find(parameters: BrokerParameters, cps: NonEmptyList[CurrencyPair]): F[List[OpenedTradeOrder]]
  // The fills that opened each trade of the currently open position on the given side, or none if any is unavailable
  def findEntryExecutions(parameters: BrokerParameters, cp: CurrencyPair, position: TradeOrder.Position): F[List[OrderExecution]]

/** Reverses a position with two orders, in the same way for every broker and for the backtest. */
abstract class ReversingBrokerClient[F[_]](using F: MonadThrow[F]) extends BrokerClient[F]:
  // Sends the order as it is. The pair must be flat.
  protected def open(parameters: BrokerParameters, order: TradeOrder.Enter): F[OrderPlacementResult]

  // Once the opposite position is closed, nothing is raised: the caller has to learn about the close in any case.
  final override def enter(
      parameters: BrokerParameters,
      order: TradeOrder.Enter,
      allowedTradeIds: Option[NonEmptyList[String]]
  ): F[EntryResult] =
    val cp                       = order.currencyPair
    def openFlat: F[EntryResult] = open(parameters, order).map(EntryResult.Opened(_))

    find(parameters, NonEmptyList.one(cp)).map(_.find(_.currencyPair == cp)).flatMap {
      case None                                          => openFlat
      case Some(held) if held.position == order.position => F.pure(EntryResult.AlreadyOpen(held))
      case Some(_)                                       =>
        close(parameters, cp, allowedTradeIds).flatMap {
          case closed @ (_: OrderPlacementResult.Filled | _: OrderPlacementResult.FilledWithoutExecution) =>
            open(parameters, order).attempt.map(EntryResult.Reversed(closed, _))
          case OrderPlacementResult.NoPosition => openFlat
          case notClosed                       => F.pure(EntryResult.NotClosed(notClosed))
        }
    }

final private class LiveBrokerClient[F[_]: MonadThrow](
    private val oandaClient: OandaBrokerClient[F]
) extends ReversingBrokerClient[F]:
  override def find(parameters: BrokerParameters, cps: NonEmptyList[CurrencyPair]): F[List[OpenedTradeOrder]] =
    parameters match
      case params: BrokerParameters.Oanda => oandaClient.getCurrentOrders(params, cps)

  override protected def open(parameters: BrokerParameters, order: TradeOrder.Enter): F[OrderPlacementResult] =
    parameters match
      case params: BrokerParameters.Oanda => oandaClient.open(params, order)

  override def close(
      parameters: BrokerParameters,
      cp: CurrencyPair,
      allowedTradeIds: Option[NonEmptyList[String]]
  ): F[OrderPlacementResult] =
    parameters match
      case params: BrokerParameters.Oanda => oandaClient.close(params, cp, allowedTradeIds)

  override def findEntryExecutions(
      parameters: BrokerParameters,
      cp: CurrencyPair,
      position: TradeOrder.Position
  ): F[List[OrderExecution]] =
    parameters match
      case params: BrokerParameters.Oanda => oandaClient.findEntryExecutions(params, cp, position)

object BrokerClient:
  def make[F[_]: MonadThrow](
      oandaClient: OandaBrokerClient[F]
  ): F[BrokerClient[F]] =
    LiveBrokerClient[F](oandaClient).pure[F]
