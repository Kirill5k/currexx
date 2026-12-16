package currexx.domain

import cats.data.NonEmptyList
import currexx.domain.market.CurrencyPair
import currexx.domain.session.SessionId
import currexx.domain.user.UserEmail

import scala.collection.immutable.Iterable

object errors {

  sealed trait AppError extends Throwable {
    def message: String
    override def getMessage: String = message
  }

  object AppError {
    sealed trait Unauth        extends AppError
    sealed trait NotFound      extends AppError
    sealed trait Conflict      extends AppError
    sealed trait BadReq        extends AppError
    sealed trait Forbidden     extends AppError
    sealed trait Unprocessable extends AppError
    sealed trait BadData       extends AppError

    final case class ClientFailure(client: String, error: String) extends AppError:
      override val message: String = s"Error sending a request to $client: $error"

    // The caller can retry after rechecking the order's preconditions.
    final case class BrokerUnavailable(message: String) extends AppError

    // A market-data feed failed to return candles or a quote; distinct from a broker rejection (ClientFailure).
    final case class MarketDataUnavailable(source: String, error: String) extends AppError:
      override val message: String = s"Market data unavailable from $source: $error"

    // The broker may have accepted the order. Submitting it again could duplicate a trade.
    final case class OrderOutcomeUnknown(message: String) extends AppError

    // The close may have filled. Only the remaining trades from this position may be closed on a retry.
    final case class CloseOutcomeUnknown(tradeIds: NonEmptyList[String], message: String) extends AppError

    final case class NotEnoughDataPoints(source: String, returnedCount: Int) extends BadData:
      override val message: String = s"$source response returned only $returnedCount data points"

    final case class FailedCalculation(message: String) extends BadData

    final case class JsonParsingFailure(original: String, error: String) extends AppError:
      override val message: String = s"Failed to parse json response: $error\n$original"

    final case class AccessDenied(message: String) extends AppError

    final case class AlreadyBeingMonitored(cps: Set[CurrencyPair]) extends Conflict:
      override val message: String =
        if (cps.size == 1) s"Monitor for currency pair ${cps.head} already exists"
        else s"Monitor for currency pairs ${cps.mkString(", ")} already exists"

    final case class AccountAlreadyExists(email: UserEmail) extends Conflict:
      override val message: String = s"An account with email $email already exists"

    final case class OrderPlacementBlocked(currencyPair: CurrencyPair, reason: String) extends Conflict:
      override val message: String = s"Order for $currencyPair was not submitted: $reason"

    final case class OrderPlacementCancelled(currencyPair: CurrencyPair, reason: String) extends Conflict:
      override val message: String = s"Order for $currencyPair was cancelled by broker: $reason"

    final case class EntityDoesNotExist(entityName: String, id: String) extends NotFound:
      override val message: String = s"$entityName with id $id does not exist"

    final case class NotSetup(entityName: String) extends NotFound:
      override val message: String = s"Current account doesn't have $entityName-settings set up"

    final case class NotTracked(cps: Iterable[CurrencyPair]) extends NotFound:
      override val message: String =
        if (cps.size == 1) s"Currency pair ${cps.head} is not being tracked"
        else s"Currency pairs ${cps.mkString(", ")} are not being tracked"

    final case class MissingMarketState(cp: CurrencyPair) extends NotFound:
      override val message: String = s"Market state for currency pair $cp does not exist"

    case object InvalidEmailOrPassword extends Unauth:
      override val message: String = "Invalid email or password"

    case object InvalidPassword extends Unauth:
      override val message: String = "Entered password appears to be incorrect"

    case object SomeoneElsesSession extends Forbidden:
      override val message: String = "The current session belongs to a different user"

    case object ExpiredSession extends Forbidden:
      override val message: String = "Session has expired"

    case object InvalidBearerToken extends Forbidden:
      override val message: String = "Invalid Bearer token"

    case object MissingAuthorizationHeader extends Forbidden:
      override val message: String = "Missing authorization header"

    final case class InvalidAuthorizationHeader(error: String) extends Forbidden:
      override val message: String = s"Invalid authorization header - $error"

    final case class SessionDoesNotExist(id: SessionId) extends Forbidden:
      override val message: String = s"Session with id $id does not exist"

    case object IdMismatch extends BadReq:
      override val message: String = "Id provided in the path does not match with id in the request body"

    final case class InvalidJwtEncryptionAlgorithm(alg: String) extends AppError:
      override val message = s"unrecognized jwt encryption algorithm $alg"

    final case class InvalidJwtToken(message: String) extends Forbidden

    final case class FailedValidation(message: String) extends Unprocessable

    final case class NotScheduled(scheduleKind: String) extends AppError:
      override val message = s"Missing schedule configuration for $scheduleKind"

    case object InvalidDateRange extends Unprocessable:
      override val message: String = "Date 'from' must be before date 'to'"

    final case class Internal(message: String) extends AppError
  }
}
