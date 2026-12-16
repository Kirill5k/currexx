package currexx.core.auth

import cats.effect.Sync
import cats.syntax.either.*
import cats.syntax.flatMap.*
import currexx.core.common.config.JwtConfig
import currexx.domain.types.StringType
import currexx.domain.session.SessionId
import currexx.domain.user.UserId
import currexx.domain.errors.AppError
import io.circe.*
import io.circe.syntax.*
import io.circe.Codec
import kirill5k.common.cats.Clock
import pdi.jwt.algorithms.{JwtAsymmetricAlgorithm, JwtHmacAlgorithm}
import pdi.jwt.{JwtAlgorithm, JwtCirce, JwtClaim}

import java.time.{Clock as JavaClock, ZoneOffset}
import scala.concurrent.duration.FiniteDuration
import scala.util.Failure

object jwt {

  final case class JwtToken(sessionId: SessionId, userId: UserId) derives Codec.AsObject

  opaque type BearerToken = String
  object BearerToken extends StringType[BearerToken]

  trait JwtEncoder[F[_]]:
    def encode(token: JwtToken): F[BearerToken]
    def decode(token: BearerToken): F[JwtToken]

  final private class CirceJwtEncoder[F[_]](
      private val secret: String,
      private val alg: JwtAlgorithm,
      private val ttl: FiniteDuration
  )(using
      F: Sync[F],
      clock: Clock[F]
  ) extends JwtEncoder[F] {

    override def encode(token: JwtToken): F[BearerToken] =
      clock.now.flatMap { instant =>
        F.delay {
          val now   = instant.getEpochSecond
          val claim = JwtClaim(
            content = token.asJson.noSpaces,
            issuedAt = Some(now),
            expiration = Some(now + ttl.toSeconds)
          )
          JwtCirce.encode(claim, secret, alg)
        }
      }

    override def decode(token: BearerToken): F[JwtToken] =
      clock.now.flatMap { instant =>
        val jwt     = JwtCirce(JavaClock.fixed(instant, ZoneOffset.UTC))
        val decoded = alg match
          case a if JwtAlgorithm.allHmac().contains(a) =>
            jwt.decodeJson(token, secret, List(a.asInstanceOf[JwtHmacAlgorithm]))
          case a if JwtAlgorithm.allAsymmetric().contains(a) =>
            jwt.decodeJson(token, secret, List(a.asInstanceOf[JwtAsymmetricAlgorithm]))
          case a =>
            Failure(AppError.InvalidJwtEncryptionAlgorithm(a.fullName))
        F.fromEither(decoded.toEither.flatMap(_.as[JwtToken]).leftMap(e => AppError.InvalidJwtToken(e.getMessage)))
      }
  }

  object JwtEncoder:
    def circeJwtEncoder[F[_]](config: JwtConfig)(using F: Sync[F], clock: Clock[F]): F[JwtEncoder[F]] =
      JwtAlgorithm.fromString(config.alg.toUpperCase) match
        case alg if JwtAlgorithm.allHmac().contains(alg) | JwtAlgorithm.allAsymmetric().contains(alg) =>
          F.pure(new CirceJwtEncoder(config.secret.value, alg, config.ttl))
        case alg =>
          F.raiseError(AppError.InvalidJwtEncryptionAlgorithm(alg.fullName))

}
