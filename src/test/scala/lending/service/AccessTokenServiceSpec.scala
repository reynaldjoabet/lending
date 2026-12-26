package lending.service

import java.time.Instant

import cats.effect.IO

import com.auth0.jwt.{JWT, JWTCreator}
import com.auth0.jwt.algorithms.Algorithm
import lending.config.*
import lending.domain.*
import munit.CatsEffectSuite

class AccessTokenServiceSpec extends CatsEffectSuite {

  private val key     = "k" * 64
  private val secret  = JwtSecret.either(key).toOption.get
  private val service = AccessTokenService[IO](AccessTokenConfig(secret, TokenMinutes(5)))
  private val user    = UserId.assume(Uuids.next())
  private val signing = Algorithm.HMAC256(key)

  /**
    * A valid token, for each test to change one thing in.
    */
  private def valid: JWTCreator.Builder = JWT
    .create()
    .withIssuer("lending")
    .withAudience("lending-api")
    .withSubject(user.value.toString)
    .withExpiresAt(Instant.now().plusSeconds(60))

  private def accepted(token: String): IO[Boolean] =
    service.verify(token).map(_.exists(_.value.equals(user.value)))

  private def refuses(what: String)(token: => String): Unit =
    test(s"refuses $what")(service.verify(token).map(found => assert(found.isEmpty)))

  test("accepts a token it issued") {
    service.issue(user).flatMap(token => accepted(token.value)).assert
  }

  // Shows that the refusals below are for the one thing each of them changes.
  test("accepts the token that the other tests change")(accepted(valid.sign(signing)).assert)

  refuses("another key")(valid.sign(Algorithm.HMAC256("x" * 64)))
  refuses("another algorithm with the same key")(valid.sign(Algorithm.HMAC512(key)))
  refuses("an unsigned token")(valid.sign(Algorithm.none()))
  refuses("another issuer")(valid.withIssuer("somebody-else").sign(signing))
  refuses("another audience")(valid.withAudience("another-api").sign(signing))
  refuses("an expired token")(
    valid.withExpiresAt(Instant.now().minusSeconds(1)).sign(signing)
  )
  refuses("a token that never expires")(
    JWT
      .create()
      .withIssuer("lending")
      .withAudience("lending-api")
      .withSubject(user.value.toString)
      .sign(signing)
  )
  refuses("a subject that isn't a user id")(valid.withSubject("admin").sign(signing))
  refuses("something that isn't a token")("not-a-token")

  test("another user's id can't be put into a signed token") {
    val mine   = valid.sign(signing).split('.')
    val theirs = valid.withSubject(Uuids.next().toString).sign(signing).split('.')
    service.verify(s"${mine(0)}.${theirs(1)}.${mine(2)}").map(found => assert(found.isEmpty))
  }

  test("a short secret is refused, and a secret or token is never printed") {
    service.issue(user).map { token =>
      assert(JwtSecret.either("k" * 31).isLeft)
      assert(!AccessTokenConfig(secret, TokenMinutes(5)).toString.contains(key))
      assert(!token.toString.contains(token.value))
    }
  }

}
