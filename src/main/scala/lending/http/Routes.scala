package lending.http

import java.time.Instant
import java.util.UUID

import cats.effect.*
import cats.syntax.all.*

import lending.db.*
import lending.domain.*
import lending.service.*
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.dsl.Http4sDsl
import org.http4s.headers.{`WWW-Authenticate`, Authorization}

final class Routes[F[_]: Concurrent](
    auth: Auth[F],
    tokens: AccessTokenService[F],
    onboarding: Onboarding[F],
    underwriting: UnderwritingService[F],
    lifecycle: LoanLifecycle[F],
    badDeals: BadDealService[F],
    users: Users[F],
    businesses: Businesses[F],
    applications: Applications[F],
    loans: Loans[F]
) extends Http4sDsl[F] {

  import Json.given

  // http4s DSL extractors compare Method and Path with ==, which strictEquality rejects without these
  private given CanEqual[Method, Method]     = CanEqual.derived
  private given CanEqual[Uri.Path, Uri.Path] = CanEqual.derived

  private object AppVar {

    def unapply(s: String): Option[ApplicationId] =
      uuidVar(s, ApplicationId.assume)

  }
  private object BizVar {
    def unapply(s: String): Option[BusinessId] = uuidVar(s, BusinessId.assume)
  }
  private object LoanVar {
    def unapply(s: String): Option[LoanId] = uuidVar(s, LoanId.assume)
  }

  private def uuidVar[A](s: String, f: UUID => A): Option[A] =
    scala.util.Try(UUID.fromString(s)).toOption.map(f)

  private def bearerToken(req: Request[F]): Option[String] =
    req.headers.get[Authorization].map(_.credentials).collect {
      case Credentials.Token(scheme, token) if scheme.equals(AuthScheme.Bearer) => token
    }

  /**
    * Only with a valid access token, which also says who the caller is.
    */
  private def authed(
      req: Request[F]
  )(body: UserId => F[Response[F]]): F[Response[F]] =
    bearerToken(req).flatTraverse(tokens.verify).flatMap {
      case Some(uid) => body(uid)
      case None      => Unauthorized(`WWW-Authenticate`(Challenge("Bearer", "lending")))
    }

  private def isStaff(u: User): Boolean =
    u.role == Role.Admin || u.role == Role.BackOffice

  private def adminGate(
      req: Request[F]
  )(body: User => F[Response[F]]): F[Response[F]] =
    authed(req)(uid =>
      users.find(uid).flatMap {
        case Some(u) if isStaff(u) => body(u)
        case _                     => Forbidden()
      }
    )

  /**
    * Only for the owner. Somebody else's row answers like a missing one, so that nobody can find
    * out which ids exist.
    */
  private def ownerOnly(uid: UserId, owner: F[Option[UserId]])(
      body: => F[Response[F]]
  ): F[Response[F]] =
    owner.flatMap {
      case Some(o) if o.value.equals(uid.value) => body
      case _                                    => NotFound()
    }

  /**
    * For the owner, and for admins and the back office.
    */
  private def ownerOrStaff(uid: UserId, owner: F[Option[UserId]])(
      body: => F[Response[F]]
  ): F[Response[F]] =
    owner.flatMap {
      case Some(o) if o.value.equals(uid.value) => body
      case Some(_)                              =>
        users.find(uid).flatMap {
          case Some(u) if isStaff(u) => body
          case _                     => NotFound()
        }
      case None => NotFound()
    }

  val routes: HttpRoutes[F] = HttpRoutes.of[F] {

    case GET -> Root / "health" =>
      Ok(Map("status" -> "ok").asJson)

    // ---- auth ----

    case req @ POST -> Root / "auth" / "signup" =>
      req
        .as[Json.SignupBody]
        .flatMap(b =>
          auth.signup(b.email, b.phone, b.password, b.fullName).flatMap {
            case Right(u) => Created(u)
            case Left(e)  => BadRequest(Map("error" -> e.toString).asJson)
          }
        )

    case req @ POST -> Root / "auth" / "login" =>
      req
        .as[Json.LoginBody]
        .flatMap(b =>
          auth.login(b.email, b.password).flatMap {
            case Right(u)                                  => tokens.issue(u.id).flatMap(token => Ok(Json.login(token, u)))
            case Left(Auth.Error.TooManyAttempts(seconds)) =>
              TooManyRequests(
                Map("error" -> "too_many_attempts").asJson,
                "Retry-After" -> seconds.toString
              )
            case Left(_) => Forbidden(Map("error" -> "invalid").asJson)
          }
        )

    // ---- onboarding ----

    case req @ POST -> Root / "kyc" =>
      authed(req)(uid =>
        req
          .as[Json.KycSubmitBody]
          .flatMap(b =>
            onboarding
              .submitKyc(
                uid,
                b.fullName,
                b.dateOfBirth,
                b.ssn,
                b.documentImageUrl,
                b.selfieUrl
              )
              .flatMap {
                case Some(s) => Accepted(Map("status" -> s.toString.toLowerCase).asJson)
                case None    => Forbidden()
              }
          )
      )

    case req @ POST -> Root / "businesses" =>
      authed(req)(uid =>
        req
          .as[Json.RegisterBusinessBody]
          .flatMap(b =>
            onboarding
              .registerBusiness(
                uid,
                b.name,
                b.ein,
                b.industry,
                b.foundedOn,
                b.annualRevenue,
                b.monthlyRevenue
              )
              .flatMap(Created(_))
          )
      )

    case req @ GET -> Root / "businesses" =>
      authed(req)(uid => businesses.listForOwner(uid).flatMap(Ok(_)))

    case req @ POST -> Root / "businesses" / BizVar(bid) / "link-bank" =>
      authed(req)(uid =>
        ownerOnly(uid, businesses.ownerOf(bid)) {
          req
            .as[Json.LinkBankBody]
            .flatMap(b =>
              onboarding
                .linkBankAccount(bid, b.plaidPublicToken)
                .flatMap(Created(_))
            )
        }
      )

    // ---- applications ----

    case req @ POST -> Root / "applications" =>
      authed(req)(uid =>
        req.as[Json.ApplyBody].flatMap { b =>
          val a = LoanApplication(
            id = ApplicationId.assume(Uuids.next()),
            businessId = b.businessId,
            requestedAmount = b.requestedAmount,
            currency = b.currency,
            requestedTermMonths = b.termMonths,
            purpose = b.purpose,
            status = ApplicationStatus.Submitted,
            scoreId = None,
            pricedAmount = None,
            pricedTermMonths = None,
            pricedAprBps = None,
            declinedReason = None,
            submittedAt = Instant.now(),
            decidedAt = None
          )
          ownerOnly(uid, businesses.ownerOf(b.businessId))(
            applications.submit(a).flatMap(Created(_))
          )
        }
      )

    case req @ POST -> Root / "applications" / AppVar(aid) / "underwrite" =>
      authed(req)(uid =>
        ownerOrStaff(uid, applications.ownerOf(aid)) {
          underwriting.underwrite(aid).flatMap {
            case Right(s) => Ok(s)
            case Left(e)  => BadRequest(Map("error" -> e.toString).asJson)
          }
        }
      )

    case req @ POST -> Root / "applications" / AppVar(aid) / "send-agreement" =>
      authed(req)(uid =>
        ownerOrStaff(uid, applications.ownerOf(aid)) {
          lifecycle.sendAgreement(aid).flatMap {
            case Right(a) => Accepted(a)
            case Left(e)  => BadRequest(Map("error" -> e.toString).asJson)
          }
        }
      )

    // DocuSign webhook (no auth — verify signature in production middleware).
    case req @ POST -> Root / "webhooks" / "docusign" =>
      req.as[String].flatMap { _ =>
        // Real impl: docusign.decodeWebhook -> dispatch handleSigned.
        Accepted()
      }

    case req @ GET -> Root / "applications" =>
      authed(req)(uid => applications.listForOwner(uid).flatMap(Ok(_)))

    // ---- loans ----

    case req @ GET -> Root / "loans" =>
      authed(req)(uid => loans.listForOwner(uid).flatMap(Ok(_)))

    case req @ GET -> Root / "loans" / LoanVar(lid) / "schedule" =>
      authed(req)(uid =>
        ownerOrStaff(uid, loans.ownerOf(lid))(loans.scheduleFor(lid).flatMap(Ok(_)))
      )

    // ---- admin / back-office ----

    case req @ POST -> Root / "admin" / "bad-deals" / "auction" =>
      adminGate(req)(_ =>
        badDeals
          .auctionEligible()
          .flatMap(s =>
            Ok(
              Map[String, Long](
                "listed"        -> s.listed.toLong,
                "sold"          -> s.sold.toLong,
                "proceedsMinor" -> s.totalProceedsMinor
              ).asJson
            )
          )
      )

    case req @ POST -> Root / "admin" / "bad-deals" / "sweep" =>
      adminGate(req)(_ =>
        badDeals
          .flagDelinquentLoans(threshold = 3)
          .flatMap(n => Ok(Map("flagged" -> n).asJson))
      )
  }

}
