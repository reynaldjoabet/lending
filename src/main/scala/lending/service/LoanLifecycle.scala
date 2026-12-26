package lending.service

import java.time.{Instant, LocalDate}

import cats.effect.*
import cats.syntax.all.*

import lending.db.{Agreements, Applications, Businesses, Cards, Loans, Users}
import lending.domain.*
import lending.external.{DocuSign, Mbanq}

/**
  * Once an application is `Approved`, the lifecycle is: sendAgreement -> AgreementSent (DocuSign
  * envelope dispatched) handleSigned -> AgreementSigned (DocuSign webhook fires) disburse ->
  * Disbursed (Mbanq pushes funds, loan + schedule created, card issued)
  */
trait LoanLifecycle[F[_]] {

  def sendAgreement(
      applicationId: ApplicationId
  ): F[Either[LoanLifecycle.Error, LoanAgreement]]

  def handleSigned(
      envelopeId: DocuSignEnvelopeId
  ): F[Either[LoanLifecycle.Error, Loan]]

}

object LoanLifecycle {

  enum Error derives CanEqual {

    case ApplicationNotFound, NotApproved, AlreadySigned, AgreementDeclined, NoLinkedAccount,
      UnknownEnvelope

  }

  def make[F[_]: Sync](
      users: Users[F],
      businesses: Businesses[F],
      applications: Applications[F],
      loans: Loans[F],
      agreements: Agreements[F],
      cards: Cards[F],
      docusign: DocuSign[F],
      mbanq: Mbanq[F]
  ): LoanLifecycle[F] = new LoanLifecycle[F] {

    def sendAgreement(
        applicationId: ApplicationId
    ): F[Either[Error, LoanAgreement]] =
      applications.find(applicationId).flatMap {
        case None                                                  => Sync[F].pure(Left(Error.ApplicationNotFound))
        case Some(app) if app.status != ApplicationStatus.Approved =>
          Sync[F].pure(Left(Error.NotApproved))
        case Some(app) =>
          for {
            biz      <- businesses.find(app.businessId).map(_.get)
            owner    <- users.find(biz.ownerUserId).map(_.get)
            envelope <- docusign.sendForSignature(
                          owner.email,
                          owner.fullName,
                          agreementText(biz, app)
                        )
            now <- Sync[F].delay(Instant.now())
            a    = LoanAgreement(
                  id = AgreementId.assume(Uuids.next()),
                  applicationId = applicationId,
                  docusignEnvelopeId = envelope.envelopeId,
                  documentUrl = envelope.viewUrl,
                  sentAt = now,
                  signedAt = None,
                  declinedAt = None
                )
            // None: another request sent an agreement first. Its envelope is the one that counts;
            // ours is unknown to us, so signing it does nothing.
            saved <- agreements.create(a)
          } yield saved.toRight(Error.NotApproved)
      }

    def handleSigned(envelopeId: DocuSignEnvelopeId): F[Either[Error, Loan]] =
      agreements.findByEnvelope(envelopeId).flatMap {
        case None                            => Sync[F].pure(Left(Error.UnknownEnvelope))
        case Some(a) if a.signedAt.isDefined =>
          Sync[F].pure(Left(Error.AlreadySigned))
        case Some(a) if a.declinedAt.isDefined =>
          Sync[F].pure(Left(Error.AgreementDeclined))
        case Some(a) =>
          applications.find(a.applicationId).flatMap {
            case None      => Sync[F].pure(Left(Error.ApplicationNotFound))
            case Some(app) => disburse(a, app)
          }
      }

    /**
      * Money-out step: record the signature, loan and schedule in one transaction, then push funds
      * via Mbanq and issue the virtual card. Only the call that recorded the signature pays out.
      */
    private def disburse(
        agreement: LoanAgreement,
        app: LoanApplication
    ): F[Either[Error, Loan]] =
      businesses.linkedAccountsFor(app.businessId).flatMap {
        case Nil         => Sync[F].pure(Left(Error.NoLinkedAccount))
        case linked :: _ =>
          (app.pricedAmount, app.pricedTermMonths, app.pricedAprBps) match {
            case (Some(amount), Some(term), Some(apr)) =>
              for {
                now <- Sync[F].delay(Instant.now())
                loan = Loan(
                         id = LoanId.assume(Uuids.next()),
                         applicationId = app.id,
                         businessId = app.businessId,
                         principalMinor = amount,
                         currency = app.currency,
                         termMonths = term,
                         aprBps = apr,
                         status = LoanStatus.Active,
                         outstandingMinor = amount.value,
                         disbursedAt = now,
                         consecutiveDelinquent = 0
                       )
                saved <- loans.originate(agreement.id, now, loan, amortise(loan, today = now))
                _     <- saved.traverse_(payOut(_, linked, amount, now))
              } yield saved.toRight(Error.AlreadySigned)
            case _ => Sync[F].pure(Left(Error.NotApproved))
          }
      }

    private def payOut(
        loan: Loan,
        account: LinkedAccount,
        amount: PositiveAmount,
        now: Instant
    ): F[Unit] =
      for {
        _      <- mbanq.disburse(account, amount, s"loan:${loan.id.value}")
        issued <- mbanq.issueVirtualCard(loan.id, amount)
        _      <- cards.insert(
               VirtualCard(
                 id = CardId.assume(Uuids.next()),
                 loanId = loan.id,
                 token = issued.token,
                 last4 = issued.last4,
                 expiry = issued.expiry,
                 status = CardStatus.Issued,
                 spendLimitMinor = amount,
                 issuedAt = now
               )
             )
        _ <- applications.markDisbursed(loan.applicationId)
      } yield ()

    private def agreementText(b: Business, app: LoanApplication): String =
      s"""Loan agreement between ${b.name.value} and the Lender.
         |Amount: ${app.pricedAmount
          .map(_.value)
          .getOrElse(0L)} ${app.currency.value} (minor units).
         |Term: ${app.pricedTermMonths
          .map(_.value)
          .getOrElse(0)} months at ${app.pricedAprBps
          .map(_.value)
          .getOrElse(0)} bps APR.
         |""".stripMargin
  }

  /**
    * Equal-payment amortisation. Returns one [[RepaymentSchedule]] per month.
    */
  def amortise(loan: Loan, today: Instant): List[RepaymentSchedule] = {
    val term      = loan.termMonths.value
    val principal = BigDecimal(loan.principalMinor.value)
    val monthlyR  =
      BigDecimal(loan.aprBps.value) / BigDecimal(10_000) / BigDecimal(12)
    val payment =
      if (monthlyR == 0)
        (principal / term).setScale(0, BigDecimal.RoundingMode.HALF_UP).toLong
      else {
        val factor = (BigDecimal(1) + monthlyR).pow(term)
        ((principal * monthlyR * factor) / (factor - 1))
          .setScale(0, BigDecimal.RoundingMode.HALF_UP)
          .toLong
      }
    var remaining = principal
    (1 to term).toList.map { seq =>
      val interest = (remaining * monthlyR)
        .setScale(0, BigDecimal.RoundingMode.HALF_UP)
        .toLong
        .max(1L)
      val principalPart = (payment - interest).max(1L)
      remaining = remaining - BigDecimal(principalPart)
      val dueOn = LocalDate
        .ofInstant(today, java.time.ZoneOffset.UTC)
        .plusMonths(seq.toLong)
      RepaymentSchedule(
        id = RepaymentId.assume(Uuids.next()),
        loanId = loan.id,
        sequence = seq,
        dueOn = dueOn,
        principalMinor = PositiveAmount.assume(principalPart),
        interestMinor = PositiveAmount.assume(interest),
        totalMinor = PositiveAmount.assume(principalPart + interest),
        status = RepaymentStatus.Scheduled,
        capturedAt = None,
        railRef = None
      )
    }
  }

}
