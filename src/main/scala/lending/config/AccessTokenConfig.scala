package lending.config

import java.nio.charset.StandardCharsets.UTF_8

import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*

/**
  * The key that access tokens are signed with. A class of its own rather than an iron type, so that
  * it never prints its value.
  */
final class JwtSecret private (value: String) {

  def bytes: Array[Byte]        = value.getBytes(UTF_8)
  override def toString: String = "JwtSecret(***)"

}

object JwtSecret {

  // HMAC-SHA256 gives 256 bits, and a shorter key is easier to guess than that.
  private inline val MinBytes = 32

  def either(value: String): Either[String, JwtSecret] =
    Either.cond(
      value.getBytes(UTF_8).length >= MinBytes,
      new JwtSecret(value),
      s"must have at least $MinBytes bytes"
    )

}

/**
  * How long an access token is valid: at most a day, because it can't be taken back.
  */
type TokenMinutes = TokenMinutes.T
object TokenMinutes extends RefinedSubtype[Int, GreaterEqual[1] & LessEqual[1440]] {}

final case class AccessTokenConfig(secret: JwtSecret, lifetime: TokenMinutes)
