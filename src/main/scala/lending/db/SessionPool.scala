package lending.db

import cats.effect.{IO, Resource}

import lending.config.DbConfig
import org.typelevel.otel4s.metrics.MeterProvider
import org.typelevel.otel4s.trace.TracerProvider
import skunk.Session

object SessionPool {

  // skunk 2.x's Session.Builder asks for providers rather than a Tracer/Meter.
  private given TracerProvider[IO] = TracerProvider.noop[IO]
  private given MeterProvider[IO]  = MeterProvider.noop[IO]

  // So that one stuck request can't keep its locks, or make others wait behind it, for ever.
  private val timeouts = Map(
    "lock_timeout"                        -> "5s",
    "statement_timeout"                   -> "30s",
    "idle_in_transaction_session_timeout" -> "30s"
  )

  def make(cfg: DbConfig): Resource[IO, Resource[IO, Session[IO]]] = {
    val server = Session
      .Builder[IO]
      .withHost(cfg.host)
      .withPort(cfg.port)
      .withDatabase(cfg.database)
      .withConnectionParameters(Session.DefaultConnectionParameters ++ timeouts)

    cfg.password
      .fold(server.withUser(cfg.user))(server.withUserAndPassword(cfg.user, _))
      .pooled(cfg.poolMax)
  }

}
