package currexx.core.auth.user

import cats.effect.IO
import com.github.t3hnar.bcrypt.*
import currexx.domain.user.*
import kirill5k.common.cats.test.IOWordSpec

class PasswordEncryptorSpec extends IOWordSpec {

  "A PasswordEncryptor" should {

    "hash and validate password with a unique random salt per hash" in {
      val result = for
        e        <- PasswordEncryptor.make[IO]
        hash1    <- e.hash(Password("Password123!"))
        hash2    <- e.hash(Password("Password123!"))
        isValid1 <- e.isValid(Password("Password123!"), hash1)
        isValid2 <- e.isValid(Password("Password123!"), hash2)
        wrong    <- e.isValid(Password("WrongPassword!"), hash1)
      yield (hash1, hash2, isValid1, isValid2, wrong)

      result.asserting { case (hash1, hash2, isValid1, isValid2, wrong) =>
        hash1 must not be hash2
        isValid1 mustBe true
        isValid2 mustBe true
        wrong mustBe false
      }
    }

    "validate legacy password hashes created with the old static salt" in {
      val legacyHash = PasswordHash("Password123!".bcryptBounded("$2a$10$8K1p/a0dL1LXMIgoEDFrwO"))
      val result     = for
        e       <- PasswordEncryptor.make[IO]
        isValid <- e.isValid(Password("Password123!"), legacyHash)
      yield isValid

      result.asserting(_ mustBe true)
    }
  }
}
