package lending.db

import cats.effect.*
import cats.syntax.all.*

import lending.domain.*
import skunk.*
import skunk.data.Completion
import skunk.implicits.*

/**
  * Limits password guesses: 5 logins for one email address in 15 minutes. Addresses without an
  * account are counted too, so that the limit doesn't show which ones exist.
  */
trait LoginAttempts[F[_]] {

  /**
    * Counts an attempt. Call it before looking at the password: attempts that arrive together are
    * then counted one by one, and only the first 5 get further.
    */
  def start(email: Email): F[LoginAttempts.Result]

  /**
    * After a successful login the count starts again.
    */
  def clear(email: Email): F[Unit]

  /**
    * Deletes the counts that ended, and says how many there were.
    */
  def deleteExpired: F[Int]

}

object LoginAttempts {

  enum Result derives CanEqual {

    case Allowed
    case Refused(retryAfterSeconds: Long)

  }

  import Codecs.email as emailC
  import skunk.codec.all.{int4, int8}

  private inline val DeleteBatch = 1000

  def make[F[_]: Concurrent](pool: Resource[F, Session[F]]): LoginAttempts[F] =
    new LoginAttempts[F] {

      def start(email: Email): F[Result] =
        pool.use { s =>
          s.prepare(Q.count).flatMap(_.option(email)).flatMap {
            case Some(_) => Result.Allowed.pure[F]
            case None    =>
              // No row when the 15 minutes ended just now.
              s.prepare(Q.secondsLeft)
                .flatMap(_.option(email))
                .map(left => Result.Refused(left.getOrElse(1L)))
          }
        }

      def clear(email: Email): F[Unit] =
        // Any number of rows is right: a login at the same moment may have cleared it already.
        pool.use(_.prepare(Q.clear).flatMap(_.execute(email))).void

      def deleteExpired: F[Int] =
        pool.use { s =>
          s.prepare(Q.deleteExpired).flatMap { delete =>
            0.tailRecM { total =>
              delete.execute(DeleteBatch).map {
                case Completion.Delete(DeleteBatch) => Left(total + DeleteBatch)
                case Completion.Delete(last)        => Right(total + last)
                case _                              => Right(total)
              }
            }
          }
        }
    }

  private object Q {

    // One statement, so that it is right when many arrive at once. No row means refused.
    // A refused attempt changes nothing, so it doesn't make the wait longer.
    val count: Query[Email, Int] =
      sql"""INSERT INTO login_attempts (email, attempts, ends_at)
            VALUES ($emailC, 1, now() + interval '15 minutes')
            ON CONFLICT (email) DO UPDATE
              SET attempts = CASE WHEN login_attempts.ends_at <= now() THEN 1
                                  ELSE login_attempts.attempts + 1 END,
                  ends_at  = CASE WHEN login_attempts.ends_at <= now() THEN EXCLUDED.ends_at
                                  ELSE login_attempts.ends_at END
              WHERE login_attempts.ends_at <= now() OR login_attempts.attempts < 5
            RETURNING attempts""".query(int4)

    val secondsLeft: Query[Email, Long] =
      sql"""SELECT ceil(extract(epoch FROM ends_at - now()))::bigint
            FROM login_attempts WHERE email = $emailC AND ends_at > now()""".query(int8)

    val clear: Command[Email] =
      sql"DELETE FROM login_attempts WHERE email = $emailC".command

    // SKIP LOCKED, so that servers that clean up at the same time don't wait for each other.
    val deleteExpired: Command[Int] =
      sql"""DELETE FROM login_attempts WHERE email IN (
              SELECT email FROM login_attempts WHERE ends_at <= now()
              ORDER BY ends_at LIMIT $int4::int
              FOR UPDATE SKIP LOCKED
            )""".command

  }

}
