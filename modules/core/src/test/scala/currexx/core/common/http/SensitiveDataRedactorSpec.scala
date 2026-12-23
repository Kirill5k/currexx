package currexx.core.common.http

import cats.effect.IO
import io.circe.Json
import org.scalatest.matchers.must.Matchers
import org.scalatest.wordspec.AnyWordSpec

class SensitiveDataRedactorSpec extends AnyWordSpec with Matchers {

  "A SensitiveDataRedactor" should {

    "redact a single sensitive field" in {
      val redactor = SensitiveDataRedactor[IO](Set("password"))
      redactor.redact("""{"email":"foo@bar.com","password":"secret123"}""") mustBe """{"email":"foo@bar.com","password":"***"}"""
    }

    "redact multiple sensitive fields" in {
      val redactor = SensitiveDataRedactor[IO](Set("password", "currentPassword", "newPassword"))
      redactor.redact(
        """{"currentPassword":"old-secret","newPassword":"new-secret"}"""
      ) mustBe """{"currentPassword":"***","newPassword":"***"}"""
    }

    "redact the login token using the HTTP logging configuration" in {
      val redactor = SensitiveDataRedactor[IO](Http.sensitiveFields)
      redactor.redact(
        """HTTP/1.1 200 OK body="{"access_token":"login-token","token_type":"Bearer"}""""
      ) mustBe """HTTP/1.1 200 OK body="{"access_token":"***","token_type":"Bearer"}""""
    }

    "redact complete sensitive values containing JSON escapes" in {
      val redactor = SensitiveDataRedactor[IO](Set("password", "currentPassword", "newPassword", "apiKey", "access_token"))
      val secrets  = List(
        "before\"after",
        "\"starts-with-a-quote",
        "ends-with-a-quote\"",
        "before\\\"after",
        "ends-with-a-backslash\\",
        "line-one\nline-two\ttab",
        "\\\"" * 10000
      )
      redactor.sensitiveFields.foreach { field =>
        secrets.foreach { secret =>
          val body = Json.obj(field -> Json.fromString(secret), "name" -> Json.fromString("visible")).noSpaces
          redactor.redact(body) mustBe s"""{"$field":"***","name":"visible"}"""
        }
      }
    }

    "redact sensitive fields with spaces around colon" in {
      val redactor = SensitiveDataRedactor[IO](Set("password"))
      redactor.redact("""{"password" : "secret123"}""") mustBe """{"password":"***"}"""
    }

    "not alter non-sensitive fields" in {
      val redactor = SensitiveDataRedactor[IO](Set("password"))
      redactor.redact("""{"email":"foo@bar.com","name":"John"}""") mustBe """{"email":"foo@bar.com","name":"John"}"""
    }

    "handle empty string" in {
      val redactor = SensitiveDataRedactor[IO](Set("password"))
      redactor.redact("") mustBe ""
    }

    "redact a sensitive field nested in an object" in {
      val redactor = SensitiveDataRedactor[IO](Set("password"))
      redactor.redact(
        """{"user":{"email":"foo@bar.com","password":"secret123"}}"""
      ) mustBe """{"user":{"email":"foo@bar.com","password":"***"}}"""
    }

    "redact all occurrences of a sensitive field" in {
      val redactor = SensitiveDataRedactor[IO](Set("password"))
      redactor.redact(
        """{"password":"first","other":"value","password":"second"}"""
      ) mustBe """{"password":"***","other":"value","password":"***"}"""
    }
  }
}
