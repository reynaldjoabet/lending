package lending.service

import java.util.UUID

import scala.util.Try

import cats.effect.*
import cats.syntax.all.*

import com.auth0.jwt.algorithms.Algorithm
import com.auth0.jwt.JWT
import lending.config.AccessTokenConfig
import lending.domain.UserId

/**
  * A signed token that says who the caller is. Doesn't print its value.
  */
final class AccessToken(val value: String, val expiresInSeconds: Long) {
  override def toString: String = "AccessToken(***)"
}

/**
  * Issues the access tokens that login returns, and checks them on every other request.
  *
  * The token holds only the user's id. The role is read from the database for each request, so that
  * taking it away works at once.
  */
final class AccessTokenService[F[_]: Sync](cfg: AccessTokenConfig) {

  import AccessTokenService.*

  private val algorithm = Algorithm.HMAC256(cfg.secret.bytes)

  // Accepts this one algorithm only, whatever the token's header says.
  private val verifier = JWT
    .require(algorithm)
    .withIssuer(Issuer)
    .withAudience(Audience)
    .withClaimPresence("sub")
    // Without this a token that has no `exp` would be valid for ever.
    .withClaimPresence("exp")
    .build()

  def issue(user: UserId): F[AccessToken] =
    Sync[F].realTimeInstant.flatMap { now =>
      Sync[F].delay {
        val seconds = cfg.lifetime * 60L
        AccessToken(
          JWT
            .create()
            .withIssuer(Issuer)
            .withAudience(Audience)
            .withSubject(user.value.toString)
            .withIssuedAt(now)
            .withExpiresAt(now.plusSeconds(seconds))
            .sign(algorithm),
          seconds
        )
      }
    }

  /**
    * None for any token that isn't ours, was changed, or has expired.
    */
  def verify(token: String): F[Option[UserId]] =
    Sync[F].delay(
      Try(UUID.fromString(verifier.verify(token).getSubject)).toOption.map(UserId.assume(_))
    )

}

object AccessTokenService {

  inline val Issuer   = "lending"
  inline val Audience = "lending-api"

}
