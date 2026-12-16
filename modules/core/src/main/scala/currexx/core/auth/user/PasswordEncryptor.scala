package currexx.core.auth.user

import cats.effect.Sync
import cats.syntax.functor.*
import com.github.t3hnar.bcrypt.*
import currexx.domain.user.*

trait PasswordEncryptor[F[_]]:
  def hash(password: Password): F[PasswordHash]
  def isValid(password: Password, passwordHash: PasswordHash): F[Boolean]

object PasswordEncryptor:
  def make[F[_]](using F: Sync[F]): F[PasswordEncryptor[F]] =
    F.pure {
      new PasswordEncryptor[F] {
        // Generate a fresh random BCrypt salt for each password while remaining compatible with legacy stored hashes.
        override def hash(password: Password): F[PasswordHash] =
          F.delay(password.value.bcryptBounded(generateSalt)).map(s => PasswordHash(s))

        override def isValid(password: Password, passwordHash: PasswordHash): F[Boolean] =
          F.fromTry(password.value.isBcryptedSafeBounded(passwordHash.value))
      }
    }
