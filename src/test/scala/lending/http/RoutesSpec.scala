package lending.http

import cats.effect.IO
import cats.syntax.all.*

import lending.config.*
import lending.db.*
import lending.domain.*
import lending.external.*
import lending.service.*
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*

/**
  * Who may reach whose data.
  */
class RoutesSpec extends DatabaseSuite {

  private given CanEqual[Status, Status] = CanEqual.derived

  private val config =
    AccessTokenConfig(JwtSecret.either("k" * 32).toOption.get, TokenMinutes(5))

  private final case class Api(app: HttpApp[IO], tokens: AccessTokenService[IO]) {

    def send(
        method: Method,
        path: String,
        body: Option[io.circe.Json] = None,
        headers: Headers = Headers.empty
    ): IO[Response[IO]] = {
      val request = Request[IO](method, Uri.unsafeFromString(path), headers = headers)
      app.run(body.fold(request)(request.withEntity(_)))
    }

    def as(
        user: UserId,
        method: Method,
        path: String,
        body: Option[io.circe.Json] = None
    ): IO[Status] =
      tokens
        .issue(user)
        .flatMap(token => send(method, path, body, bearer(token.value)))
        .map(_.status)

  }

  private def bearer(token: String): Headers = Headers("Authorization" -> s"Bearer $token")

  private def api(db: TestDatabase.Database): IO[Api] = {
    val users        = Users.make[IO](db.pool)
    val businesses   = Businesses.make[IO](db.pool)
    val applications = Applications.make[IO](db.pool)
    val loans        = Loans.make[IO](db.pool)
    for {
      kyc      <- Kyc.sandbox[IO]
      bureau   <- CreditBureau.sandbox[IO]
      plaid    <- Plaid.sandbox[IO]
      engine   <- ScoringEngine.sandbox[IO]
      docusign <- DocuSign.sandbox[IO]
      mbanq    <- Mbanq.sandbox[IO]
      market   <- CollectionsMarketplace.sandbox[IO]
      pepper    = Onboarding.derivePepper("test")
      tokens    = AccessTokenService[IO](config)
    } yield Api(
      Routes[IO](
        Auth.make(users, LoginAttempts.make(db.pool)),
        tokens,
        Onboarding.make(users, businesses, kyc, bureau, plaid, pepper),
        UnderwritingService.make(users, businesses, applications, bureau, plaid, engine),
        LoanLifecycle.make(
          users,
          businesses,
          applications,
          loans,
          Agreements.make(db.pool),
          Cards.make(db.pool),
          docusign,
          mbanq
        ),
        BadDealService.make(loans, BadDeals.make(db.pool), market),
        users,
        businesses,
        applications,
        loans
      ).routes.orNotFound,
      tokens
    )
  }

  private def ownerOf(db: TestDatabase.Database, a: LoanApplication): IO[UserId] =
    Businesses.make[IO](db.pool).ownerOf(a.businessId).map(_.get)

  private def add(db: TestDatabase.Database, role: Role): IO[UserId] = {
    val user = Samples.user(Email("other@example.com")).copy(role = role)
    Users.make[IO](db.pool).create(user).as(user.id)
  }

  private val missing = Uuids.next()

  private val linkBody = io.circe.Json.obj("plaidPublicToken" -> "token".asJson)

  private def applyBody(a: LoanApplication) = io.circe.Json.obj(
    "businessId"      -> a.businessId.value.toString.asJson,
    "requestedAmount" -> 1000L.asJson,
    "currency"        -> "USD".asJson,
    "termMonths"      -> 12.asJson,
    "purpose"         -> "test".asJson
  )

  database.test("only the owner can link a bank account, not even an admin") { db =>
    for {
      http  <- api(db)
      a     <- submitted(db)
      owner <- ownerOf(db, a)
      admin <- add(db, Role.Admin)
      path   = s"/businesses/${a.businessId.value}/link-bank"
      other <- http.as(admin, Method.POST, path, Some(linkBody))
      none  <- http.as(owner, Method.POST, s"/businesses/$missing/link-bank", Some(linkBody))
      count <- db.value("SELECT count(*) FROM linked_accounts")
      own   <- http.as(owner, Method.POST, path, Some(linkBody))
    } yield {
      assertEquals((other, none, own), (Status.NotFound, Status.NotFound, Status.Created))
      assertEquals(count, "1")
    }
  }

  database.test("only the owner can apply for a business") { db =>
    for {
      http  <- api(db)
      a     <- submitted(db)
      owner <- ownerOf(db, a)
      user  <- add(db, Role.Applicant)
      other <- http.as(user, Method.POST, "/applications", Some(applyBody(a)))
      count <- db.value("SELECT count(*) FROM loan_applications")
      own   <- http.as(owner, Method.POST, "/applications", Some(applyBody(a)))
    } yield {
      assertEquals((other, own), (Status.NotFound, Status.Created))
      assertEquals(count, "1")
    }
  }

  database.test("another applicant can't underwrite, and the owner can") { db =>
    for {
      http   <- api(db)
      a      <- submitted(db)
      owner  <- ownerOf(db, a)
      user   <- add(db, Role.Applicant)
      path    = s"/applications/${a.id.value}/underwrite"
      other  <- http.as(user, Method.POST, path)
      status <- db.value("SELECT status FROM loan_applications")
      own    <- http.as(owner, Method.POST, path)
    } yield {
      assertEquals((other, own), (Status.NotFound, Status.Ok))
      assertEquals(status, "submitted")
    }
  }

  database.test("another applicant can't send an agreement, and the back office can") { db =>
    for {
      http   <- api(db)
      a      <- approved(db)
      user   <- add(db, Role.Applicant)
      path    = s"/applications/${a.id.value}/send-agreement"
      other  <- http.as(user, Method.POST, path)
      status <- db.value("SELECT status FROM loan_applications")
      _      <- db.run(s"UPDATE users SET role = 'back_office' WHERE id = '${user.value}'")
      staff  <- http.as(user, Method.POST, path)
    } yield {
      assertEquals((other, staff), (Status.NotFound, Status.Accepted))
      assertEquals(status, "approved")
    }
  }

  database.test("a schedule is for the owner and staff") { db =>
    for {
      http  <- api(db)
      a     <- approved(db)
      owner <- ownerOf(db, a)
      user  <- add(db, Role.Applicant)
      _     <- db.run(
             """INSERT INTO loans (application_id, business_id, principal_minor, currency,
                                   term_months, apr_bps, status)
                SELECT id, business_id, 1000, 'USD', 12, 100, 'active' FROM loan_applications"""
           )
      loan  <- db.value("SELECT id FROM loans")
      path   = s"/loans/$loan/schedule"
      other <- http.as(user, Method.GET, path)
      own   <- http.as(owner, Method.GET, path)
      _     <- db.run(s"UPDATE users SET role = 'admin' WHERE id = '${user.value}'")
      staff <- http.as(user, Method.GET, path)
      none  <- http.as(user, Method.GET, s"/loans/$missing/schedule")
    } yield {
      assertEquals((other, none), (Status.NotFound, Status.NotFound))
      assertEquals((own, staff), (Status.Ok, Status.Ok))
    }
  }

  database.test("without a valid token the answer is 401, whatever X-User-Id says") { db =>
    for {
      http    <- api(db)
      a       <- submitted(db)
      owner   <- ownerOf(db, a)
      attempts = List(
                   Headers.empty,
                   Headers("X-User-Id"     -> owner.value.toString),
                   Headers("Authorization" -> s"Basic ${owner.value}"),
                   bearer(owner.value.toString)
                 )
      paths  = List("/businesses", "/applications", "/loans", s"/loans/$missing/schedule")
      reads <- (paths, attempts).tupled.traverse((path, headers) =>
                 http.send(Method.GET, path, headers = headers)
               )
      admin <- http.send(Method.POST, "/admin/bad-deals/auction")
      kyc   <- http.send(Method.POST, "/kyc")
    } yield (admin :: kyc :: reads).foreach { response =>
      assertEquals(response.status, Status.Unauthorized)
      assert(response.headers.headers.exists(_.name.toString == "WWW-Authenticate"), response)
    }
  }

  database.test("the token from login opens the user's own data") { db =>
    val password = "correct-horse-1"
    val login    = io.circe.Json.obj(
      "email"    -> "new@example.com".asJson,
      "password" -> password.asJson
    )
    val signup = login.deepMerge(
      io.circe.Json.obj("phone" -> "+14155550100".asJson, "fullName" -> "New User".asJson)
    )
    for {
      http    <- api(db)
      created <- http.send(Method.POST, "/auth/signup", Some(signup))
      answer  <- http.send(Method.POST, "/auth/login", Some(login)).flatMap(_.as[io.circe.Json])
      token    = answer.hcursor.get[String]("accessToken").toOption.get
      listed  <- http.send(Method.GET, "/businesses", headers = bearer(token))
      refused <- http.send(
                   Method.POST,
                   "/auth/login",
                   Some(login.deepMerge(io.circe.Json.obj("password" -> "wrong-horse-1".asJson)))
                 )
    } yield {
      assertEquals(created.status, Status.Created)
      assertEquals(answer.hcursor.get[Int]("expiresIn"), Right(300))
      assertEquals(listed.status, Status.Ok)
      assertEquals(refused.status, Status.Forbidden)
    }
  }

  database.test("an applicant's token doesn't open the admin routes") { db =>
    for {
      http      <- api(db)
      user      <- add(db, Role.Applicant)
      applicant <- http.as(user, Method.POST, "/admin/bad-deals/auction")
      _         <- db.run("UPDATE users SET role = 'admin'")
      admin     <- http.as(user, Method.POST, "/admin/bad-deals/auction")
    } yield assertEquals((applicant, admin), (Status.Forbidden, Status.Ok))
  }

  database.test("after 5 wrong passwords the right one is refused too, until the time is over") {
    db =>
      def body(email: String, password: String) =
        Some(io.circe.Json.obj("email" -> email.asJson, "password" -> password.asJson))
      val signup = body("new@example.com", "correct-horse-1").map(
        _.deepMerge(
          io.circe.Json.obj("phone" -> "+14155550100".asJson, "fullName" -> "New User".asJson)
        )
      )
      for {
        http <- api(db)
        _    <- http.send(Method.POST, "/auth/signup", signup)
        login = (email: String, password: String) =>
                  http.send(Method.POST, "/auth/login", body(email, password))
        right    = login("new@example.com", "correct-horse-1")
        wrong    = login("new@example.com", "wrong-horse-1")
        first   <- wrong.replicateA(4)
        reset   <- right
        second  <- wrong.replicateA(5)
        refused <- right
        unknown <- login("nobody@example.com", "wrong-horse-1").replicateA(6)
        _       <- db.run("UPDATE login_attempts SET ends_at = now()")
        later   <- right
      } yield {
        assert((first ++ second).forall(_.status == Status.Forbidden))
        assertEquals((reset.status, later.status), (Status.Ok, Status.Ok))
        assertEquals(refused.status, Status.TooManyRequests)
        val wait = refused.headers.headers.find(_.name.toString == "Retry-After").map(_.value.toInt)
        assert(wait.exists(seconds => seconds > 0 && seconds <= 900), wait)
        // The same answers for an address without an account.
        assertEquals(
          unknown.map(_.status),
          List.fill(5)(Status.Forbidden) :+ Status.TooManyRequests
        )
      }
  }

}
