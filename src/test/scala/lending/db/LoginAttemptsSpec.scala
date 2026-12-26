package lending.db

import cats.effect.IO

import lending.db.LoginAttempts.Result
import lending.domain.*

class LoginAttemptsSpec extends DatabaseSuite {

  private val email = Email("owner@example.com")

  database.test(
    "of many attempts at once only 5 are allowed, and other addresses aren't affected"
  ) { db =>
    val attempts = LoginAttempts.make[IO](db.pool)
    for {
      results <- atOnce(20)(attempts.start(email))
      other   <- attempts.start(Email("other@example.com"))
    } yield {
      assertEquals(results.count(_ == Result.Allowed), 5)
      assertEquals(other, Result.Allowed)
    }
  }

  database.test("a refused attempt doesn't make the wait longer") { db =>
    val attempts = LoginAttempts.make[IO](db.pool)
    for {
      _      <- atOnce(5)(attempts.start(email))
      before <- db.value("SELECT ends_at FROM login_attempts")
      _      <- atOnce(5)(attempts.start(email))
      after  <- db.value("SELECT ends_at FROM login_attempts")
    } yield assertEquals(after, before)
  }

  database.test("the cleanup deletes only counts that ended, however many there are") { db =>
    val attempts = LoginAttempts.make[IO](db.pool)
    for {
      _ <- db.run(
             """INSERT INTO login_attempts
                SELECT 'user' || n || '@example.com', 1, now() - interval '1 minute'
                FROM generate_series(1, 2500) n"""
           )
      _       <- attempts.start(email)
      deleted <- attempts.deleteExpired
      left    <- db.value("SELECT string_agg(email, ',') FROM login_attempts")
    } yield {
      assertEquals(deleted, 2500)
      assertEquals(left, email.value)
    }
  }

}
