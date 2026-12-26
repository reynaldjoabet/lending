package lending.db

import java.sql.{Connection, DriverManager}
import java.util.UUID

import scala.io.Source
import scala.util.Using

import cats.effect.{IO, Resource}

import lending.config.DbConfig
import org.testcontainers.postgresql.PostgreSQLContainer
import org.testcontainers.utility.DockerImageName
import skunk.Session

/**
  * One PostgreSQL container for the test JVM, and a database of its own for every test: a copy of a
  * template that schema.sql was run on once.
  */
object TestDatabase {

  // PostgreSQL 19.0. Dependabot doesn't read this file: update tag and digest by hand,
  // together with the version that production runs.
  private val Image =
    "postgres:19-alpine@sha256:6b82e2d3451fb17269ec8993e3aaad8e02f8d729c8c207a0a3cb83a3e938b6b8"

  private val Template = "lending_template"

  // Random, because Docker opens the port to the local network.
  private val password = UUID.randomUUID().toString

  private lazy val container: PostgreSQLContainer = {
    val started = PostgreSQLContainer(
      DockerImageName.parse(Image).asCompatibleSubstituteFor("postgres")
    )
      .withUsername("postgres")
      .withPassword(password)
      .withCommand("postgres", "-c", "fsync=off", "-c", "max_connections=300")
    started.start()

    onDatabase(started, "postgres")(execute(_, s"CREATE DATABASE $Template"))
    onDatabase(started, Template)(execute(_, schema))
    // A database with an open connection can't be copied.
    onDatabase(started, "postgres")(
      execute(_, s"ALTER DATABASE $Template WITH ALLOW_CONNECTIONS false")
    )
    started
  }

  /**
    * The real schema, never a second copy of it.
    */
  def schema: String =
    Using.resource(Source.fromResource("db/schema.sql"))(_.mkString)

  /**
    * Starts the container, so that its start doesn't count towards the first test's timeout.
    */
  def start(): Unit = {
    val _ = container
  }

  final case class Database(name: String, pool: Resource[IO, Session[IO]]) {

    /**
      * Runs SQL text outside the code under test.
      */
    def run(sql: String): IO[Unit] = IO.blocking(onDatabase(container, name)(execute(_, sql)))

    /**
      * The first column of the first row, as text.
      */
    def value(sql: String): IO[String] =
      IO.blocking(onDatabase(container, name) { connection =>
        Using.resource(connection.createStatement()) { statement =>
          Using.resource(statement.executeQuery(sql)) { rows =>
            if (rows.next()) String.valueOf(rows.getString(1)) else sys.error(s"no row: $sql")
          }
        }
      })

  }

  val database: Resource[IO, Database] =
    for {
      name <- Resource.make(
                IO.blocking {
                  val copy = s"test_${UUID.randomUUID().toString.replace("-", "")}"
                  onDatabase(container, "postgres")(
                    execute(_, s"CREATE DATABASE $copy TEMPLATE $Template")
                  )
                  copy
                }
              )(copy =>
                IO.blocking(
                  onDatabase(container, "postgres")(
                    execute(_, s"DROP DATABASE $copy WITH (FORCE)")
                  )
                )
              )
      // The pool that Main uses, so its settings are tested too.
      pool <- SessionPool.make(
                DbConfig(
                  host = container.getHost,
                  port = container.getMappedPort(5432).intValue,
                  user = "postgres",
                  password = Some(password),
                  database = name,
                  poolMax = 8
                )
              )
    } yield Database(name, pool)

  private def onDatabase[A](server: PostgreSQLContainer, name: String)(use: Connection => A): A = {
    val url = s"jdbc:postgresql://${server.getHost}:${server.getMappedPort(5432)}/$name"
    Using.resource(DriverManager.getConnection(url, "postgres", password))(use)
  }

  private def execute(connection: Connection, sql: String): Unit =
    Using.resource(connection.createStatement()) { statement =>
      val _ = statement.execute(sql)
    }

}
