package currexx.clients.broker.oanda

import cats.data.NonEmptyList
import cats.syntax.applicative.*
import cats.syntax.applicativeError.*
import cats.effect.Async
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import cats.syntax.traverse.*
import currexx.clients.Fs2HttpClient
import currexx.clients.broker.BrokerParameters
import currexx.domain.errors.AppError
import currexx.domain.market.{CurrencyPair, OpenedTradeOrder, OrderExecution, OrderPlacementResult, OrderRef, TradeOrder}
import kirill5k.common.cats.Clock
import org.typelevel.log4cats.Logger
import sttp.capabilities.fs2.Fs2Streams
import sttp.client4.*
import sttp.client4.circe.asJson
import sttp.client4.WebSocketStreamBackend
import sttp.model.StatusCode

import java.util.UUID
import scala.concurrent.duration.*

private[clients] trait OandaBrokerClient[F[_]] extends Fs2HttpClient[F]:
  def submit(params: BrokerParameters.Oanda, order: TradeOrder): F[OrderPlacementResult]
  def closeIfUnchanged(params: BrokerParameters.Oanda, order: TradeOrder.Exit, tradeIds: NonEmptyList[String]): F[OrderPlacementResult]
  def getCurrentOrders(params: BrokerParameters.Oanda, cps: NonEmptyList[CurrencyPair]): F[List[OpenedTradeOrder]]
  def findEntryExecutions(params: BrokerParameters.Oanda, cp: CurrencyPair, position: TradeOrder.Position): F[List[OrderExecution]]

final private class LiveOandaBrokerClient[F[_]](
    override protected val backend: WebSocketStreamBackend[F, Fs2Streams[F]],
    private val config: OandaBrokerConfig,
    override protected val maxRetries: Int
)(using
    F: Async[F],
    logger: Logger[F],
    clock: Clock[F]
) extends OandaBrokerClient[F] {
  override protected val name: String                                    = "oanda"
  override protected val additionalRetryableStatusCodes: Set[StatusCode] = Set(StatusCode.Unauthorized)

  private enum CloseMode:
    case Unguarded
    case Guarded(allowedTradeIds: NonEmptyList[String])

  override def submit(params: BrokerParameters.Oanda, order: TradeOrder): F[OrderPlacementResult] = order match
    case enter: TradeOrder.Enter =>
      for
        accountId <- getAccountId(params)
        result    <- openPosition(accountId, params, enter)
      yield result
    case exit: TradeOrder.Exit => submitExit(params, exit, CloseMode.Unguarded)

  override def closeIfUnchanged(
      params: BrokerParameters.Oanda,
      order: TradeOrder.Exit,
      tradeIds: NonEmptyList[String]
  ): F[OrderPlacementResult] =
    submitExit(params, order, CloseMode.Guarded(tradeIds))

  private def submitExit(
      params: BrokerParameters.Oanda,
      order: TradeOrder.Exit,
      mode: CloseMode
  ): F[OrderPlacementResult] =
    for
      accountId <- getAccountId(params)
      position  <- getPosition(accountId, params, order.currencyPair)
      result    <- position.filter(_.isOpen) match
        case None          => F.pure(OrderPlacementResult.NoPosition)
        case Some(current) =>
          val check = mode match
            case CloseMode.Unguarded    => F.unit
            case CloseMode.Guarded(ids) => checkPosition(order.currencyPair, current, ids)
          check >> closePosition(accountId, params, current, mode)
    yield result

  private def checkPosition(cp: CurrencyPair, current: Position, allowed: NonEmptyList[String]): F[Unit] =
    current.retryableTradeIds match
      case Some(ids) if !allowed.exists(_.isBlank) =>
        F.raiseUnless(ids.forall(allowed.toList.toSet))(AppError.OrderPlacementBlocked(cp, "The position contains new trades"))
      case _ if current.isHedged => F.raiseError(hedgedPosition(cp))
      case _                     => F.raiseError(AppError.OrderPlacementBlocked(cp, "Cannot identify all trades in the position"))

  private def hedgedPosition(cp: CurrencyPair): AppError.OrderPlacementBlocked =
    AppError.OrderPlacementBlocked(cp, "Both sides are open, hedging is not supported")

  override def getCurrentOrders(params: BrokerParameters.Oanda, cps: NonEmptyList[CurrencyPair]): F[List[OpenedTradeOrder]] =
    for
      accountId <- getAccountId(params)
      positions <- getPositions(accountId, params)
      instruments = cps.toList.map(cp => cp.toInstrument -> cp).toMap
      requested   = positions.filter(p => instruments.contains(p.instrument))
      // An opened order describes a single side, so reporting either side of a hedged position would misstate it
      _ <- requested.find(_.isHedged).fold(F.unit)(p => F.raiseError[Unit](hedgedPosition(instruments(p.instrument))))
    yield requested.filter(_.isOpen).map(_.toOpenedTradeOrder)

  // Oanda derives a trade's ID from the ID of the fill transaction that opened it.
  // Only a complete set of fills is returned, since a partial one would misstate the position's entry price.
  override def findEntryExecutions(
      params: BrokerParameters.Oanda,
      cp: CurrencyPair,
      position: TradeOrder.Position
  ): F[List[OrderExecution]] =
    for
      accountId <- getAccountId(params)
      current   <- getPosition(accountId, params, cp)
      tradeIds = current.flatMap(_.side(position).tradeIDs).getOrElse(Nil)
      fills <- tradeIds.traverse(getFillTransaction(accountId, params, _))
      openedAll = fills.map(_.tradeOpened.map(_.tradeID)) == tradeIds.map(Some(_))
      _ <- F.unlessA(openedAll)(logger.warn(s"$name-client/find-entry-executions: fills of trades $tradeIds did not open them"))
    yield if openedAll then fills.map(_.toExecution) else Nil

  private def getPositions(accountId: String, params: BrokerParameters.Oanda): F[List[Position]] =
    dispatchRead("get-positions") {
      basicRequest
        .get(uri"${config.baseUri(params.demo)}/v3/accounts/$accountId/positions")
        .auth
        .bearer(params.apiKey)
        .response(asJson[PositionsResponse])
    }.map(_.positions)

  private def getPosition(
      accountId: String,
      params: BrokerParameters.Oanda,
      cp: CurrencyPair
  ): F[Option[Position]] =
    val instrument = cp.toInstrument
    dispatchRead("get-position") {
      basicRequest
        .get(uri"${config.baseUri(params.demo)}/v3/accounts/$accountId/positions/$instrument")
        .auth
        .bearer(params.apiKey)
        .response(asJson[PositionResponse].mapWithMetadata { (body, meta) =>
          if meta.code == StatusCode.NotFound then Right(None) else body.map(res => Some(res.position))
        })
    }.flatTap { position =>
      F.raiseWhen(position.exists(_.instrument != instrument))(AppError.OrderPlacementBlocked(cp, "Broker returned a different instrument"))
    }

  private def closePosition(
      accountId: String,
      params: BrokerParameters.Oanda,
      position: Position,
      mode: CloseMode
  ): F[OrderPlacementResult] = {
    val request  = position.toClosePositionRequest
    val tradeIds = position.retryableTradeIds

    def unconfirmed(reason: String): F[OrderPlacementResult] =
      val message = s"close-position for ${position.instrument} $reason"
      mode match
        case CloseMode.Guarded(_) => unavailable("close-position", s"${position.instrument} $reason")
        case CloseMode.Unguarded  =>
          tradeIds match
            case Some(ids) => F.raiseError(AppError.CloseOutcomeUnknown(ids, s"$name $message"))
            case None      => F.raiseError(AppError.ClientFailure(name, message))

    dispatch {
      basicRequest
        .put(uri"${config.baseUri(params.demo)}/v3/accounts/$accountId/positions/${position.instrument}/close")
        .auth
        .bearer(params.apiKey)
        .body(asJson(request))
        .response(asJson[ClosePositionResponse])
    }.attempt.flatMap {
      case Left(error)                              => unconfirmed(s"outcome unknown: ${error.getMessage}")
      case Right(r) if isTransientRejection(r.code) => unavailable("close-position", s"HTTP ${r.code.code}")
      case Right(r) if isAmbiguous(r.code)          => unconfirmed(s"returned HTTP ${r.code}")
      case Right(r)                                 =>
        r.body match
          case Right(res)                  => res.toResult(request, tradeIds.fold(List.empty[String])(_.toList)).fold(unconfirmed, F.pure)
          case Left(_) if r.code.isSuccess => unconfirmed("returned an unparseable response")
          case Left(err)                   => handleError("close-position", err)
    }
  }

  private def openPosition(
      accountId: String,
      params: BrokerParameters.Oanda,
      position: TradeOrder.Enter
  ): F[OrderPlacementResult] =
    F.delay(UUID.randomUUID().toString).flatMap { clientOrderId =>
      def lookUpOrder(reason: String): F[OrderPlacementResult] =
        logger.warn(s"$name-client/open-position-$reason: looking up order $clientOrderId") >>
          findOrderOutcome(accountId, params, clientOrderId)

      dispatch {
        basicRequest
          .post(uri"${config.baseUri(params.demo)}/v3/accounts/$accountId/orders")
          .auth
          .bearer(params.apiKey)
          .body(asJson(OpenPositionRequest.from(position, clientOrderId)))
          .response(asJson[OpenPositionResponse])
      }.attempt.flatMap {
        case Left(error) => lookUpOrder(error.getClass.getSimpleName.toLowerCase)
        case Right(r)    =>
          (r.code, r.body) match
            case (StatusCode.Created, Right(res))                       => F.pure(res.toResult(clientOrderId))
            case (status, _) if isTransientRejection(status)            => unavailable("open-position", s"HTTP ${status.code}")
            case (status, _) if status.isSuccess || isAmbiguous(status) => lookUpOrder(status.code.toString)
            case (status, body)                                         =>
              logger.error(s"$name-client/open-position-${status.code}\n${body.fold(identity, _ => "")}") >>
                F.raiseError(AppError.ClientFailure(name, s"Open position returned ${status.code}"))
      }
    }

  // Resubmitting after a lost response could open a duplicate position, so the order is looked up by its client id instead
  private def findOrderOutcome(accountId: String, params: BrokerParameters.Oanda, clientOrderId: String): F[OrderPlacementResult] =
    val request = basicRequest
      .get(uri"${config.baseUri(params.demo)}/v3/accounts/$accountId/orders/${s"@$clientOrderId"}")
      .auth
      .bearer(params.apiKey)
      .response(asJson[OrderResponse])

    // Use one GET per check, without nesting the general HTTP retry schedule inside this one.
    def lookUp(retriesLeft: Int): F[OrderPlacementResult] =
      request.send[F](backend).flatMap(r => F.fromEither(r.body.map(_.order))).attempt.flatMap {
        case Right(order @ Order(_, "FILLED", _))         => getOrderExecution(accountId, params, order)
        case Right(Order(id, "CANCELLED", _))             => F.pure(OrderPlacementResult.Cancelled(s"Order $id was cancelled"))
        case Right(Order(id, "PENDING" | "TRIGGERED", _)) => F.pure(OrderPlacementResult.Pending(OrderRef(clientOrderId, Some(id))))
        case _ if retriesLeft > 0                         => clock.sleep(15.seconds) >> lookUp(retriesLeft - 1)
        case failure                                      =>
          val reason = failure.fold(_.getMessage, order => s"unexpected order state ${order.state}")
          F.raiseError(AppError.OrderOutcomeUnknown(s"Could not verify order $clientOrderId: $reason"))
      }

    clock.sleep(5.seconds) >> lookUp(retriesLeft = 2)

  // The order is confirmed as filled, so failing to fetch its execution details must not discard the fill
  private def getOrderExecution(
      accountId: String,
      params: BrokerParameters.Oanda,
      order: Order
  ): F[OrderPlacementResult] =
    val withoutExecution = OrderPlacementResult.FilledWithoutExecution(Some(order.id))
    order.fillingTransactionID match
      case None =>
        logger.error(s"$name-client/get-order: Order ${order.id} is filled but has no filling transaction").as(withoutExecution)
      case Some(transactionId) =>
        getFillTransaction(accountId, params, transactionId)
          .map(fill => OrderPlacementResult.filled(fill.toExecution))
          .handleErrorWith { error =>
            logger
              .error(s"$name-client/get-transaction: Order ${order.id} is filled but its fill $transactionId is unavailable: $error")
              .as(withoutExecution)
          }

  private def getFillTransaction(
      accountId: String,
      params: BrokerParameters.Oanda,
      transactionId: String
  ): F[OrderFillTransaction] =
    dispatch {
      basicRequest
        .get(uri"${config.baseUri(params.demo)}/v3/accounts/$accountId/transactions/$transactionId")
        .auth
        .bearer(params.apiKey)
        .response(asJson[FillTransactionResponse])
    }.flatMap { r =>
      r.body match
        case Right(res) => F.pure(res.transaction)
        // Callers decide how to log fill-lookup failures, avoiding duplicate notifications.
        case Left(err) => F.raiseError(responseError("get-transaction", err))
    }

  private def getAccountId(params: BrokerParameters.Oanda): F[String] =
    dispatchRead("get-account") {
      basicRequest
        .get(uri"${config.baseUri(params.demo)}/v3/accounts")
        .auth
        .bearer(params.apiKey)
        .response(asJson[AccountsResponse])
    }.flatMap { res =>
      if res.accounts.exists(_.id == params.accountId) then F.pure(params.accountId)
      else unavailable("get-account", s"Account ${params.accountId} is not listed for this API key")
    }

  // A failed account or position read is safe to retry, including the flat-position check before an entry.
  private def dispatchRead[T](endpoint: String)(request: Request[Either[ResponseException[String], T]]): F[T] =
    dispatch(request).handleErrorWith(error => unavailable(endpoint, error.getMessage)).flatMap { response =>
      response.body match
        case Right(result)                       => F.pure(result)
        case Left(_) if !response.code.isSuccess => unavailable(endpoint, s"HTTP ${response.code}")
        case Left(error)                         => unavailable(endpoint, s"Invalid response: ${error.getMessage}")
    }

  // 401 and 429 reject the request before execution, so retrying them is safe; Oanda also returns transient 401s.
  private def isTransientRejection(status: StatusCode): Boolean =
    status == StatusCode.TooManyRequests || status == StatusCode.Unauthorized

  private def isAmbiguous(status: StatusCode): Boolean = status.isServerError || status == StatusCode.RequestTimeout

  private def unavailable[A](endpoint: String, reason: String): F[A] =
    F.raiseError(AppError.BrokerUnavailable(s"$name $endpoint: $reason"))

  private def responseError(endpoint: String, error: ResponseException[String]): AppError =
    error match
      case ResponseException.DeserializationException(responseBody, err, _) =>
        AppError.JsonParsingFailure(responseBody, s"${name} client returned $err")
      case ResponseException.UnexpectedStatusCode(body, meta) =>
        AppError.ClientFailure(name, s"$endpoint returned ${meta.code}: ${body.trim}")

  private def handleError[A](endpoint: String, error: ResponseException[String]): F[A] =
    val log = error match
      case ResponseException.DeserializationException(responseBody, err, _) =>
        logger.error(s"$name-client/json-parsing: ${err.getMessage}\n$responseBody")
      case ResponseException.UnexpectedStatusCode(body, meta) =>
        logger.error(s"$name-client/${meta.code.code}: ${body.trim}")
    log >> F.raiseError(responseError(endpoint, error))

  extension (cp: CurrencyPair)
    private def toInstrument: String =
      s"${cp.base}_${cp.quote}"

  extension (c: OandaBrokerConfig)
    private def baseUri(demo: Boolean): String =
      if (demo) c.demoBaseUri else c.liveBaseUri
}

object OandaBrokerClient {
  val LotSize = 100000

  def make[F[_]: {Async, Logger, Clock}](
      config: OandaBrokerConfig,
      backend: WebSocketStreamBackend[F, Fs2Streams[F]],
      // Broker reads can hold pair locks. Further retries belong to the processor, outside those locks.
      maxRetries: Int = 1
  ): F[OandaBrokerClient[F]] =
    LiveOandaBrokerClient(backend, config, maxRetries).pure[F]
}
