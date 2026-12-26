package lending.service

import cats.effect.*
import cats.syntax.all.*

import lending.db.{Applications, Businesses, Users}
import lending.domain.*
import lending.external.{CreditBureau, Plaid, ScoringEngine}

/**
  * The end-to-end underwriting flow.
  *
  *   1. Pull the bureau report (Experian) — requires KYC-validated SSN hash.
  *   2. Pull Plaid cashflow over the linked accounts.
  *   3. Stamp inputs + feed them to the scoring engine.
  *   4. Apply policy guardrails on top of the model's recommendation.
  *   5. Persist the decision and flip the application status.
  *
  * The engine output is the *recommendation*. Policy lives here, separate from the model, so risk
  * officers can tighten without retraining.
  */
trait UnderwritingService[F[_]] {

  def underwrite(
      applicationId: ApplicationId
  ): F[Either[UnderwritingService.Error, ScoringResult]]

}

object UnderwritingService {

  enum Error derives CanEqual {
    case ApplicationNotFound, BusinessNotFound, KycMissing, NoLinkedAccount, AlreadyDecided
  }

  def make[F[_]: Concurrent](
      users: Users[F],
      businesses: Businesses[F],
      applications: Applications[F],
      bureau: CreditBureau[F],
      plaid: Plaid[F],
      engine: ScoringEngine[F]
  ): UnderwritingService[F] = new UnderwritingService[F] {

    def underwrite(
        applicationId: ApplicationId
    ): F[Either[Error, ScoringResult]] =
      applications.find(applicationId).flatMap {
        case None      => Concurrent[F].pure(Left(Error.ApplicationNotFound))
        case Some(app) =>
          businesses.find(app.businessId).flatMap {
            case None      => Concurrent[F].pure(Left(Error.BusinessNotFound))
            case Some(biz) =>
              users.find(biz.ownerUserId).flatMap {
                case None       => Concurrent[F].pure(Left(Error.BusinessNotFound))
                case Some(user) =>
                  user.ssnHash match {
                    case None       => Concurrent[F].pure(Left(Error.KycMissing))
                    case Some(ssnH) =>
                      businesses.linkedAccountsFor(biz.id).flatMap {
                        case Nil =>
                          Concurrent[F].pure(Left(Error.NoLinkedAccount))
                        case linked =>
                          val decision = for {
                            bureauRpt <- bureau.report(ssnH)
                            flow      <- plaid.cashflowSnapshot(
                                      linked.head.plaidItemId,
                                      windowDays = 90
                                    )
                            inputs = ScoringInputs(
                                       bureauScore = Some(bureauRpt.score),
                                       monthsInBusiness = monthsBetween(
                                         biz.foundedOn,
                                         java.time.LocalDate.now()
                                       ),
                                       monthlyRevenueMinor = biz.monthlyRevenueMinor.value,
                                       avgBalanceMinor = flow.avgBalanceMinor,
                                       nsfCount12m = flow.nsfCount,
                                       industry = biz.industry
                                     )
                            scored <- engine.score(applicationId, inputs)
                            priced  = applyPolicy(scored, app)
                            saved  <-
                              if (priced.approve) applications.approve(priced)
                              else
                                applications.decline(
                                  priced,
                                  Body.assume(
                                    s"Declined by ${priced.model} (PD ${priced.pdBps.value}bps)"
                                  )
                                )
                          } yield saved.toRight(Error.AlreadyDecided)

                          applications.startUnderwriting(applicationId).flatMap {
                            case true  => decision
                            case false => Concurrent[F].pure(Left(Error.AlreadyDecided))
                          }
                      }
                  }
              }
          }
      }
  }

  /**
    * Cap the model's recommendation to what the applicant asked for; the applicant can lower the
    * offer later but not the lender.
    */
  private def applyPolicy(
      s: ScoringResult,
      app: LoanApplication
  ): ScoringResult = {
    val cappedAmount =
      math.min(s.recommendedAmount.value, app.requestedAmount.value)
    val cappedTerm =
      math.min(s.recommendedTermMonths.value, app.requestedTermMonths.value)
    // The smaller of two valid values is valid.
    s.copy(
      recommendedAmount = PositiveAmount.assume(cappedAmount),
      recommendedTermMonths = TermMonths.assume(cappedTerm)
    )
  }

  private def monthsBetween(
      a: java.time.LocalDate,
      b: java.time.LocalDate
  ): Int =
    java.time.temporal.ChronoUnit.MONTHS.between(a, b).toInt.max(0)

}
