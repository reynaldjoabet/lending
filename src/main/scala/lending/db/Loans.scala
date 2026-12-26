package lending.db

import java.time.{Instant, OffsetDateTime, ZoneOffset}

import cats.effect.*
import cats.syntax.all.*

import lending.db.RowCounts.*
import lending.domain.*
import skunk.*
import skunk.codec.all.*
import skunk.implicits.*

trait Loans[F[_]] {

  /**
    * Records the signature, the loan and its repayment schedule in one transaction. None when the
    * agreement was already signed or declined, so a webhook that arrives twice makes one loan.
    */
  def originate(
      agreement: AgreementId,
      signedAt: Instant,
      l: Loan,
      schedule: List[RepaymentSchedule]
  ): F[Option[Loan]]

  def find(id: LoanId): F[Option[Loan]]

  /**
    * The user who owns it. None when it doesn't exist.
    */
  def ownerOf(id: LoanId): F[Option[UserId]]

  /**
    * The 500 newest loans of all the owner's businesses, newest first.
    */
  def listForOwner(ownerUserId: UserId): F[List[Loan]]

  def updateStatus(id: LoanId, status: LoanStatus): F[Unit]
  def adjustOutstanding(id: LoanId, deltaMinor: Long): F[Unit]
  def bumpDelinquent(id: LoanId): F[Unit]
  def clearDelinquent(id: LoanId): F[Unit]

  // schedule
  def scheduleFor(loanId: LoanId): F[List[RepaymentSchedule]]
  def nextDue(loanId: LoanId): F[Option[RepaymentSchedule]]

  /**
    * At most `limit` repayments, the longest overdue first.
    */
  def overdueAsOf(today: java.time.LocalDate, limit: Int): F[List[RepaymentSchedule]]

  def updateRepayment(
      id: RepaymentId,
      status: RepaymentStatus,
      railRef: Option[String],
      capturedAt: Option[java.time.Instant]
  ): F[Unit]

}

object Loans {

  import Codecs.{
    agreementId as agreementIdC,
    applicationId as appIdC,
    loan as loanC,
    loanId as loanIdC,
    loanStatus as statusC,
    repayment as repC,
    repaymentId as repIdC,
    repaymentStatus as repStatusC,
    userId as userIdC
  }

  def make[F[_]: Concurrent](pool: Resource[F, Session[F]]): Loans[F] =
    new Loans[F] {

      def originate(
          agreement: AgreementId,
          signedAt: Instant,
          l: Loan,
          schedule: List[RepaymentSchedule]
      ): F[Option[Loan]] =
        pool.use { s =>
          val create =
            for {
              _ <- s
                     .prepare(Q.applicationSigned)
                     .flatMap(_.execute(l.applicationId))
                     .expectOneRow
              saved <- s.prepare(Q.insertLoan).flatMap(_.unique(l))
              _     <- s
                     .prepare(Q.insertRepayments(schedule.size))
                     .flatMap(_.execute(schedule))
                     .whenA(schedule.nonEmpty)
            } yield saved

          s.transaction.use { _ =>
            s.prepare(Q.sign)
              .flatMap(_.execute((signedAt.atOffset(ZoneOffset.UTC), agreement, l.applicationId)))
              .changedOneRow
              .flatMap {
                case true  => create.map(_.some)
                case false => none[Loan].pure[F]
              }
          }
        }

      def find(id: LoanId): F[Option[Loan]] =
        pool.use(_.prepare(Q.byId).flatMap(_.option(id)))

      def ownerOf(id: LoanId): F[Option[UserId]] =
        pool.use(_.prepare(Q.ownerOf).flatMap(_.option(id)))

      def listForOwner(ownerUserId: UserId): F[List[Loan]] =
        pool.use(
          _.prepare(Q.byOwner).flatMap(
            _.stream(ownerUserId, 64).compile.toList
          )
        )

      def updateStatus(id: LoanId, status: LoanStatus): F[Unit] =
        pool.use(_.prepare(Q.setStatus).flatMap(_.execute((status, id)))).expectOneRow

      def adjustOutstanding(id: LoanId, deltaMinor: Long): F[Unit] =
        pool.use(_.prepare(Q.adjust).flatMap(_.execute((deltaMinor, id)))).expectOneRow

      def bumpDelinquent(id: LoanId): F[Unit] =
        pool.use(_.prepare(Q.bumpDelinquent).flatMap(_.execute(id))).expectOneRow

      def clearDelinquent(id: LoanId): F[Unit] =
        pool.use(_.prepare(Q.clearDelinquent).flatMap(_.execute(id))).expectOneRow

      def scheduleFor(loanId: LoanId): F[List[RepaymentSchedule]] =
        pool.use(
          _.prepare(Q.scheduleFor).flatMap(_.stream(loanId, 256).compile.toList)
        )

      def nextDue(loanId: LoanId): F[Option[RepaymentSchedule]] =
        pool.use(_.prepare(Q.nextDue).flatMap(_.option(loanId)))

      def overdueAsOf(today: java.time.LocalDate, limit: Int): F[List[RepaymentSchedule]] =
        pool.use(
          _.prepare(Q.overdue).flatMap(_.stream((today, limit.toLong), 256).compile.toList)
        )

      def updateRepayment(
          id: RepaymentId,
          status: RepaymentStatus,
          railRef: Option[String],
          capturedAt: Option[java.time.Instant]
      ): F[Unit] =
        pool
          .use(
            _.prepare(Q.setRepayment).flatMap(
              _.execute(
                (
                  status,
                  railRef,
                  capturedAt.map(_.atOffset(java.time.ZoneOffset.UTC)),
                  id
                )
              )
            )
          )
          .expectOneRow
    }

  private object Q {

    val insertLoan: Query[Loan, Loan] =
      sql"""INSERT INTO loans (id, application_id, business_id, principal_minor, currency,
                                term_months, apr_bps, status, outstanding_minor,
                                disbursed_at, consecutive_delinquent)
            VALUES ($loanC)
            RETURNING id, application_id, business_id, principal_minor, currency,
                      term_months, apr_bps, status, outstanding_minor,
                      disbursed_at, consecutive_delinquent""".query(loanC)

    val byId: Query[LoanId, Loan] =
      sql"""SELECT id, application_id, business_id, principal_minor, currency,
                   term_months, apr_bps, status, outstanding_minor,
                   disbursed_at, consecutive_delinquent
            FROM loans WHERE id = $loanIdC""".query(loanC)

    val ownerOf: Query[LoanId, UserId] =
      sql"""SELECT b.owner_user_id
            FROM loans l
            JOIN businesses b ON b.id = l.business_id
            WHERE l.id = $loanIdC""".query(userIdC)

    val byOwner: Query[UserId, Loan] =
      sql"""SELECT l.id, l.application_id, l.business_id, l.principal_minor, l.currency,
                   l.term_months, l.apr_bps, l.status, l.outstanding_minor,
                   l.disbursed_at, l.consecutive_delinquent
            FROM loans l
            JOIN businesses b ON b.id = l.business_id
            WHERE b.owner_user_id = $userIdC
            ORDER BY l.disbursed_at DESC, l.id DESC LIMIT 500""".query(loanC)

    val setStatus: Command[(LoanStatus, LoanId)] =
      sql"UPDATE loans SET status = $statusC WHERE id = $loanIdC".command

    val adjust: Command[(Long, LoanId)] =
      sql"UPDATE loans SET outstanding_minor = outstanding_minor + $int8 WHERE id = $loanIdC".command

    val bumpDelinquent: Command[LoanId] =
      sql"UPDATE loans SET consecutive_delinquent = consecutive_delinquent + 1 WHERE id = $loanIdC".command

    val clearDelinquent: Command[LoanId] =
      sql"UPDATE loans SET consecutive_delinquent = 0 WHERE id = $loanIdC".command

    def insertRepayments(count: Int): Command[List[RepaymentSchedule]] =
      sql"""INSERT INTO repayments (id, loan_id, sequence, due_on, principal_minor, interest_minor,
                                     total_minor, status, captured_at, rail_ref)
            VALUES ${repC.values.list(count)}""".command

    val sign: Command[(OffsetDateTime, AgreementId, ApplicationId)] =
      sql"""UPDATE loan_agreements SET signed_at = $timestamptz
            WHERE id = $agreementIdC AND application_id = $appIdC
              AND signed_at IS NULL AND declined_at IS NULL""".command

    val applicationSigned: Command[ApplicationId] =
      sql"""UPDATE loan_applications SET status = 'agreement_signed'
            WHERE id = $appIdC AND status = 'agreement_sent'""".command

    val scheduleFor: Query[LoanId, RepaymentSchedule] =
      sql"""SELECT id, loan_id, sequence, due_on, principal_minor, interest_minor,
                   total_minor, status, captured_at, rail_ref
            FROM repayments WHERE loan_id = $loanIdC ORDER BY sequence""".query(
        repC
      )

    val nextDue: Query[LoanId, RepaymentSchedule] =
      sql"""SELECT id, loan_id, sequence, due_on, principal_minor, interest_minor,
                   total_minor, status, captured_at, rail_ref
            FROM repayments WHERE loan_id = $loanIdC AND status = 'scheduled'
            ORDER BY due_on LIMIT 1""".query(repC)

    val overdue: Query[(java.time.LocalDate, Long), RepaymentSchedule] =
      sql"""SELECT id, loan_id, sequence, due_on, principal_minor, interest_minor,
                   total_minor, status, captured_at, rail_ref
            FROM repayments WHERE status = 'scheduled' AND due_on < $date
            ORDER BY due_on, id LIMIT $int8"""
        .query(repC)

    val setRepayment: Command[
      (
          RepaymentStatus,
          Option[String],
          Option[java.time.OffsetDateTime],
          RepaymentId
      )
    ] =
      sql"""UPDATE repayments SET status = $repStatusC, rail_ref = ${varchar(
          128
        ).opt},
                                   captured_at = ${timestamptz.opt}
            WHERE id = $repIdC""".command

  }

}
