package lending.service

import java.time.Instant

import cats.effect.*
import cats.syntax.all.*

import lending.db.{LoginAttempts, Users}
import lending.domain.*
import com.password4j.Password

trait Auth[F[_]] {

  def signup(
      email: Email,
      phone: PhoneE164,
      password: String,
      fullName: FullName
  ): F[Either[Auth.Error, User]]

  def login(email: Email, password: String): F[Either[Auth.Error, User]]

}

object Auth {

  enum Error derives CanEqual {

    case EmailTaken, PasswordTooWeak, InvalidCredentials
    case TooManyAttempts(retryAfterSeconds: Long)

  }

  def make[F[_]: Sync](users: Users[F], attempts: LoginAttempts[F]): Auth[F] = new Auth[F] {
    def signup(
        email: Email,
        phone: PhoneE164,
        password: String,
        fullName: FullName
    ): F[Either[Error, User]] =
      validatePassword(password) match {
        case Left(err) => Sync[F].pure(Left(err))
        case Right(_)  =>
          users.findByEmail(email).flatMap {
            case Some(_) => Sync[F].pure(Left(Error.EmailTaken))
            case None    =>
              for {
                hash <- Sync[F].delay(
                          Password.hash(password).withBcrypt().getResult
                        )
                now <- Sync[F].delay(Instant.now())
                u    = User(
                      UserId.assume(Uuids.next()),
                      email,
                      phone,
                      PasswordHash.assume(hash),
                      fullName,
                      Role.Applicant,
                      None,
                      None,
                      None,
                      KycStatus.NotStarted,
                      now
                    )
                saved <- users.create(u)
                // None: somebody else took the email since the check above.
              } yield saved.toRight(Error.EmailTaken)
          }
      }

    def login(email: Email, password: String): F[Either[Error, User]] =
      attempts.start(email).flatMap {
        case LoginAttempts.Result.Refused(seconds) =>
          Sync[F].pure(Left(Error.TooManyAttempts(seconds)))
        case LoginAttempts.Result.Allowed =>
          users.findByEmail(email).flatMap {
            case None    => Sync[F].pure(Left(Error.InvalidCredentials))
            case Some(u) =>
              Sync[F]
                .delay(Password.check(password, u.passwordHash.value).withBcrypt())
                .flatMap {
                  case true  => attempts.clear(email).as(Right(u))
                  case false => Sync[F].pure(Left(Error.InvalidCredentials))
                }
          }
      }
  }

  private def validatePassword(p: String): Either[Error, Unit] =
    if (p.length < 8 || !p.exists(_.isDigit) || !p.exists(_.isLetter))
      Left(Error.PasswordTooWeak)
    else Right(())

}
