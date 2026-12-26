package lending.db

import java.time.{Instant, OffsetDateTime, ZoneOffset}

import cats.effect.*
import cats.syntax.all.*

import lending.db.RowCounts.*
import lending.domain.*
import skunk.*
import skunk.implicits.*

trait BadDeals[F[_]] {

  /**
    * None when the loan already has a bad deal, which stays as it is.
    */
  def create(d: BadDeal): F[Option[BadDeal]]

  /**
    * At most `limit` eligible deals with their loans, the first flagged first.
    */
  def listEligible(limit: Int): F[List[(BadDeal, Loan)]]

  def findForLoan(loanId: LoanId): F[Option[BadDeal]]

  /**
    * Moves the deal from eligible to listed. False when another run was first: only the caller that
    * gets true may offer the loan for sale.
    */
  def claim(id: BadDealId, at: Instant): F[Boolean]

  /**
    * Undoes [[claim]], for a loan that couldn't be offered.
    */
  def release(id: BadDealId): F[Unit]

  /**
    * Records the sale on the deal and on its loan, together.
    */
  def settle(
      id: BadDealId,
      discountBps: Int,
      proceeds: PositiveAmount,
      buyerRef: String,
      at: Instant
  ): F[Unit]

}

object BadDeals {

  import Codecs.{
    badDeal as bdC,
    badDealId as bdIdC,
    loan as loanC,
    loanId as loanIdC,
    positiveAmount
  }
  import skunk.codec.all.{int4, int8, timestamptz, varchar}

  def make[F[_]: Concurrent](pool: Resource[F, Session[F]]): BadDeals[F] =
    new BadDeals[F] {

      def create(d: BadDeal): F[Option[BadDeal]] =
        pool.use(_.prepare(Q.insert).flatMap(_.option(d)))

      def listEligible(limit: Int): F[List[(BadDeal, Loan)]] =
        pool.use(
          _.prepare(Q.eligible).flatMap(_.stream(limit.toLong, 64).compile.toList)
        )

      def findForLoan(loanId: LoanId): F[Option[BadDeal]] =
        pool.use(_.prepare(Q.byLoan).flatMap(_.option(loanId)))

      def claim(id: BadDealId, at: Instant): F[Boolean] =
        pool
          .use(_.prepare(Q.claim).flatMap(_.execute((at.atOffset(ZoneOffset.UTC), id))))
          .changedOneRow

      def release(id: BadDealId): F[Unit] =
        pool.use(_.prepare(Q.release).flatMap(_.execute(id))).expectOneRow

      def settle(
          id: BadDealId,
          discountBps: Int,
          proceeds: PositiveAmount,
          buyerRef: String,
          at: Instant
      ): F[Unit] =
        pool.use { s =>
          s.transaction.use { _ =>
            for {
              _ <- s
                     .prepare(Q.settle)
                     .flatMap(
                       _.execute(
                         (discountBps, proceeds, buyerRef, at.atOffset(ZoneOffset.UTC), id)
                       )
                     )
                     .expectOneRow
              _ <- s.prepare(Q.loanSold).flatMap(_.execute(id)).expectOneRow
            } yield ()
          }
        }
    }

  private object Q {

    val insert: Query[BadDeal, BadDeal] =
      sql"""INSERT INTO bad_deals (id, loan_id, stage, discount_bps, sale_proceeds_minor,
                                    buyer_ref, flagged_at, listed_at, sold_at)
            VALUES ($bdC)
            ON CONFLICT (loan_id) DO NOTHING
            RETURNING id, loan_id, stage, discount_bps, sale_proceeds_minor,
                      buyer_ref, flagged_at, listed_at, sold_at""".query(bdC)

    val eligible: Query[Long, (BadDeal, Loan)] =
      sql"""SELECT d.id, d.loan_id, d.stage, d.discount_bps, d.sale_proceeds_minor,
                   d.buyer_ref, d.flagged_at, d.listed_at, d.sold_at,
                   l.id, l.application_id, l.business_id, l.principal_minor, l.currency,
                   l.term_months, l.apr_bps, l.status, l.outstanding_minor,
                   l.disbursed_at, l.consecutive_delinquent
            FROM bad_deals d
            JOIN loans l ON l.id = d.loan_id
            WHERE d.stage = 'eligible'
            ORDER BY d.flagged_at, d.id LIMIT $int8""".query(bdC *: loanC)

    val byLoan: Query[LoanId, BadDeal] =
      sql"""SELECT id, loan_id, stage, discount_bps, sale_proceeds_minor,
                   buyer_ref, flagged_at, listed_at, sold_at
            FROM bad_deals WHERE loan_id = $loanIdC""".query(bdC)

    val claim: Command[(OffsetDateTime, BadDealId)] =
      sql"""UPDATE bad_deals SET stage = 'listed', listed_at = $timestamptz
            WHERE id = $bdIdC AND stage = 'eligible'""".command

    val release: Command[BadDealId] =
      sql"""UPDATE bad_deals SET stage = 'eligible', listed_at = NULL
            WHERE id = $bdIdC AND stage = 'listed'""".command

    val settle: Command[(Int, PositiveAmount, String, OffsetDateTime, BadDealId)] =
      sql"""UPDATE bad_deals
            SET stage = 'sold',
                discount_bps = $int4,
                sale_proceeds_minor = $positiveAmount,
                buyer_ref = ${varchar(128)},
                sold_at = $timestamptz
            WHERE id = $bdIdC AND stage = 'listed'""".command

    val loanSold: Command[BadDealId] =
      sql"""UPDATE loans SET status = 'sold'
            WHERE id = (SELECT loan_id FROM bad_deals WHERE id = $bdIdC)""".command

  }

}
