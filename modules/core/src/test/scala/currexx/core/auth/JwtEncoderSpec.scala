package currexx.core.auth

import cats.effect.IO
import jwt.*
import currexx.core.common.config.{JwtConfig, Secret}
import currexx.core.auth.jwt.JwtEncoder
import currexx.domain.session.SessionId
import currexx.domain.user.UserId
import currexx.domain.JsonCodecs
import currexx.domain.errors.AppError
import kirill5k.common.cats.Clock
import kirill5k.common.cats.test.IOWordSpec
import pdi.jwt.algorithms.JwtUnknownAlgorithm
import pdi.jwt.{JwtAlgorithm, JwtCirce}

import java.time.{Clock as JavaClock, Instant, ZoneOffset}
import scala.concurrent.duration.*

class JwtEncoderSpec extends IOWordSpec with JsonCodecs {

  val now            = Instant.parse("2026-06-01T12:00:00Z")
  val config         = JwtConfig("HS256", Secret("secret-key"), 30.days)
  val session        = JwtToken(SessionId("s1"), UserId("u1"))
  val legacyJwtToken = BearerToken(
    "eyJ0eXAiOiJKV1QiLCJhbGciOiJIUzI1NiJ9.eyJzZXNzaW9uSWQiOiJzMSIsInVzZXJJZCI6InUxIn0.6mnaHsD11IgZqficW13C9GVOxc9U7ureb8V42EJqlIU"
  )

  given Clock[IO] = Clock.mock[IO](now)

  "A CirceJwtEncoder" should {

    "create jwt token with issuedAt and expiration claims from Clock and decode it back" in {
      val result = for
        encoder <- JwtEncoder.circeJwtEncoder[IO](config)
        encoded <- encoder.encode(session)
        decoded <- encoder.decode(encoded)
      yield (encoded, decoded)

      result.asserting { case (encoded, decoded) =>
        decoded mustBe session
        val claim = JwtCirce(JavaClock.fixed(now, ZoneOffset.UTC)).decode(encoded.value, "secret-key", Seq(JwtAlgorithm.HS256)).get
        claim.issuedAt mustBe Some(now.getEpochSecond)
        claim.expiration mustBe Some(now.getEpochSecond + 30.days.toSeconds)
      }
    }

    "decode legacy jwt token without expiration claim" in {
      val result = for
        encoder     <- JwtEncoder.circeJwtEncoder[IO](config)
        accessToken <- encoder.decode(legacyJwtToken)
      yield accessToken

      result.asserting(_ mustBe session)
    }

    "accept a token before ttl elapses and reject it once Clock moves past expiration" in {
      val beforeExpiry = now.plusSeconds(29.days.toSeconds)
      val afterExpiry  = now.plusSeconds(31.days.toSeconds)
      val result       = for
        issuer       <- JwtEncoder.circeJwtEncoder[IO](config)
        encoded      <- issuer.encode(session)
        stillValid   <- JwtEncoder.circeJwtEncoder[IO](config)(using IO.asyncForIO, Clock.mock[IO](beforeExpiry)).flatMap(_.decode(encoded))
        afterExpired <- JwtEncoder
          .circeJwtEncoder[IO](config)(using IO.asyncForIO, Clock.mock[IO](afterExpiry))
          .flatMap(_.decode(encoded).attempt)
      yield (stillValid, afterExpired)

      result.asserting { case (stillValid, afterExpired) =>
        stillValid mustBe session
        afterExpired.isLeft mustBe true
        afterExpired.left.toOption.get mustBe a[AppError.InvalidJwtToken]
      }
    }

    "return error when invalid jwt token" in {
      val result = for
        encoder     <- JwtEncoder.circeJwtEncoder[IO](config)
        accessToken <- encoder.decode(BearerToken("foo-bar"))
      yield accessToken

      result.assertThrows(AppError.InvalidJwtToken("Expected token [foo-bar] to be composed of 2 or 3 parts separated by dots."))
    }

    "return error when unexpected json payload" in {
      val result = for
        encoder     <- JwtEncoder.circeJwtEncoder[IO](config)
        accessToken <- encoder.decode(BearerToken("IkpvaG4gRG9lIiwiaWF0IjoxNTE2MjM5MDIyfQ.SflKxwRJSMeKKF2QT4fwpMeJf36POk6yJV_adQssw5c"))
      yield accessToken

      result.assertThrows(AppError.InvalidJwtToken("""expected whitespace or eof got ',"iat"...' (line 1, column 11)"""))
    }

    "return error when unknown algo" in {
      val result = JwtEncoder.circeJwtEncoder[IO](config.copy(alg = "foo"))

      result.assertThrows(AppError.InvalidJwtEncryptionAlgorithm(JwtUnknownAlgorithm("FOO").fullName))
    }
  }
}
