package currexx.clients.data

import cats.effect.Temporal
import cats.syntax.apply.*
import cats.syntax.flatMap.*
import currexx.clients.Fs2HttpClient
import currexx.domain.errors.AppError
import org.typelevel.log4cats.Logger
import sttp.client4.{Request, ResponseException}
import sttp.model.StatusCode

import scala.concurrent.duration.FiniteDuration

private[data] trait MarketDataHttpClient[F[_]] extends Fs2HttpClient[F] {
  protected val maxRateLimitRetries: Int = 3

  protected def isRateLimited(error: ResponseException[String]): Boolean = error match
    case ResponseException.UnexpectedStatusCode(_, meta) => meta.code == StatusCode.TooManyRequests
    case _                                               => false

  protected def dispatchMarketData[T](
      request: Request[Either[ResponseException[String], T]],
      rateLimitDelay: FiniteDuration = delayBetweenConnectionFailures
  )(using F: Temporal[F], logger: Logger[F]): F[T] = {
    def loop(attempt: Int): F[T] =
      dispatch(request).flatMap { r =>
        r.body match
          case Right(value)                    => F.pure(value)
          case Left(err) if isRateLimited(err) =>
            if attempt < maxRateLimitRetries then
              logger.warn(s"$name-client/429 (attempt ${attempt + 1}/$maxRateLimitRetries)") *>
                F.sleep(rateLimitDelay) *> loop(attempt + 1)
            else
              logger.error(s"$name-client/429: rate limit exceeded after $maxRateLimitRetries retries\n${err.getMessage}") *>
                F.raiseError(AppError.MarketDataUnavailable(name, s"Rate limit exceeded after $maxRateLimitRetries retries"))
          case Left(ResponseException.DeserializationException(responseBody, error, _)) =>
            logger.error(s"$name-client/json-parsing: ${error.getMessage}\n$responseBody") *>
              F.raiseError(AppError.JsonParsingFailure(responseBody, s"Failed to parse $name response: ${error.getMessage}"))
          case Left(ResponseException.UnexpectedStatusCode(body, meta))
              if meta.code == StatusCode.Forbidden || meta.code == StatusCode.Unauthorized =>
            logger.error(s"$name-client/${meta.code.code}\n$body") *>
              F.raiseError(AppError.AccessDenied(s"$name authentication has expired or is invalid"))
          case Left(ResponseException.UnexpectedStatusCode(body, meta)) =>
            logger.error(s"$name-client/${meta.code.code}\n$body") *>
              F.raiseError(AppError.MarketDataUnavailable(name, s"HTTP ${meta.code.code}: ${body.trim}"))
      }
    loop(0)
  }
}
