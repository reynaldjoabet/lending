package lending.db

import cats.effect.*
import cats.syntax.all.*

import lending.db.RowCounts.*
import lending.domain.*
import skunk.*
import skunk.implicits.*

trait Applications[F[_]] {

  def submit(a: LoanApplication): F[LoanApplication]
  def find(id: ApplicationId): F[Option[LoanApplication]]

  /**
    * The user who owns it. None when it doesn't exist.
    */
  def ownerOf(id: ApplicationId): F[Option[UserId]]

  /**
    * The 500 newest applications of all the owner's businesses, newest first.
    */
  def listForOwner(ownerUserId: UserId): F[List[LoanApplication]]

  /**
    * False when the application already has a decision, or doesn't exist.
    */
  def startUnderwriting(id: ApplicationId): F[Boolean]

  /**
    * Saves the score and approves the application on the score's terms, together. None when the
    * application isn't being underwritten: somebody else decided first.
    */
  def approve(r: ScoringResult): F[Option[ScoringResult]]

  /**
    * Like [[approve]], for a refusal.
    */
  def decline(r: ScoringResult, reason: Body): F[Option[ScoringResult]]

  def markDisbursed(id: ApplicationId): F[Unit]

  def findScore(id: ScoreId): F[Option[ScoringResult]]

}

object Applications {

  import Codecs.{
    applicationId as appIdC,
    aprBps,
    body,
    loanApplication as appC,
    positiveAmount,
    scoreId as scoreIdC,
    scoringResult as scoreC,
    termMonths,
    userId as userIdC
  }

  def make[F[_]: Concurrent](pool: Resource[F, Session[F]]): Applications[F] =
    new Applications[F] {

      def submit(a: LoanApplication): F[LoanApplication] =
        pool.use(_.prepare(Q.insert).flatMap(_.unique(a)))
      def find(id: ApplicationId): F[Option[LoanApplication]] =
        pool.use(_.prepare(Q.byId).flatMap(_.option(id)))
      def ownerOf(id: ApplicationId): F[Option[UserId]] =
        pool.use(_.prepare(Q.ownerOf).flatMap(_.option(id)))

      def listForOwner(ownerUserId: UserId): F[List[LoanApplication]] =
        pool.use(
          _.prepare(Q.listForOwner).flatMap(
            _.stream(ownerUserId, 64).compile.toList
          )
        )
      def startUnderwriting(id: ApplicationId): F[Boolean] =
        pool.use(_.prepare(Q.startUnderwriting).flatMap(_.execute(id))).changedOneRow

      def approve(r: ScoringResult): F[Option[ScoringResult]] =
        pool.use { s =>
          val approved = s
            .prepare(Q.approve)
            .flatMap(
              _.execute(
                (
                  r.id,
                  r.recommendedAmount,
                  r.recommendedTermMonths,
                  r.recommendedAprBps,
                  r.applicationId
                )
              )
            )
          decide(s, r, approved.changedOneRow)
        }
      def decline(r: ScoringResult, reason: Body): F[Option[ScoringResult]] =
        pool.use(s =>
          decide(
            s,
            r,
            s.prepare(Q.decline).flatMap(_.execute((reason, r.applicationId))).changedOneRow
          )
        )

      private def decide(
          s: Session[F],
          r: ScoringResult,
          decision: F[Boolean]
      ): F[Option[ScoringResult]] =
        s.transaction.use { _ =>
          decision.flatMap {
            case true  => s.prepare(Q.insertScore).flatMap(_.unique(r)).map(_.some)
            case false => none[ScoringResult].pure[F]
          }
        }

      def markDisbursed(id: ApplicationId): F[Unit] =
        pool.use(_.prepare(Q.disbursed).flatMap(_.execute(id))).expectOneRow

      def findScore(id: ScoreId): F[Option[ScoringResult]] =
        pool.use(_.prepare(Q.scoreById).flatMap(_.option(id)))
    }

  private object Q {

    val insert: Query[LoanApplication, LoanApplication] =
      sql"""INSERT INTO loan_applications (id, business_id, requested_amount_minor, currency, requested_term_months,
                                            purpose, status, score_id, priced_amount_minor, priced_term_months,
                                            priced_apr_bps, declined_reason, submitted_at, decided_at)
            VALUES ($appC)
            RETURNING id, business_id, requested_amount_minor, currency, requested_term_months,
                      purpose, status, score_id, priced_amount_minor, priced_term_months,
                      priced_apr_bps, declined_reason, submitted_at, decided_at"""
        .query(appC)

    val byId: Query[ApplicationId, LoanApplication] =
      sql"""SELECT id, business_id, requested_amount_minor, currency, requested_term_months,
                   purpose, status, score_id, priced_amount_minor, priced_term_months,
                   priced_apr_bps, declined_reason, submitted_at, decided_at
            FROM loan_applications WHERE id = $appIdC""".query(appC)

    val ownerOf: Query[ApplicationId, UserId] =
      sql"""SELECT b.owner_user_id
            FROM loan_applications a
            JOIN businesses b ON b.id = a.business_id
            WHERE a.id = $appIdC""".query(userIdC)

    val listForOwner: Query[UserId, LoanApplication] =
      sql"""SELECT a.id, a.business_id, a.requested_amount_minor, a.currency,
                   a.requested_term_months, a.purpose, a.status, a.score_id,
                   a.priced_amount_minor, a.priced_term_months, a.priced_apr_bps,
                   a.declined_reason, a.submitted_at, a.decided_at
            FROM loan_applications a
            JOIN businesses b ON b.id = a.business_id
            WHERE b.owner_user_id = $userIdC
            ORDER BY a.submitted_at DESC, a.id DESC LIMIT 500""".query(appC)

    // 'underwriting' too, so that a run that was cut off can be repeated. When two runs
    // overlap, the condition in `approve` and `decline` lets only the first one decide.
    val startUnderwriting: Command[ApplicationId] =
      sql"""UPDATE loan_applications SET status = 'underwriting'
            WHERE id = $appIdC AND status IN ('submitted', 'underwriting')""".command

    val approve: Command[(ScoreId, PositiveAmount, TermMonths, AprBps, ApplicationId)] =
      sql"""UPDATE loan_applications
            SET status = 'approved',
                score_id = $scoreIdC,
                priced_amount_minor = $positiveAmount,
                priced_term_months = $termMonths,
                priced_apr_bps = $aprBps,
                decided_at = now()
            WHERE id = $appIdC AND status = 'underwriting'""".command

    val decline: Command[(Body, ApplicationId)] =
      sql"""UPDATE loan_applications
            SET status = 'declined', declined_reason = $body, decided_at = now()
            WHERE id = $appIdC AND status = 'underwriting'""".command

    val disbursed: Command[ApplicationId] =
      sql"""UPDATE loan_applications SET status = 'disbursed'
            WHERE id = $appIdC AND status = 'agreement_signed'""".command

    val insertScore: Query[ScoringResult, ScoringResult] =
      sql"""INSERT INTO scoring_results (id, application_id, model, score, pd_bps, approve,
                                          recommended_amount, recommended_term_months, recommended_apr_bps,
                                          inputs, scored_at)
            VALUES ($scoreC)
            RETURNING id, application_id, model, score, pd_bps, approve,
                      recommended_amount, recommended_term_months, recommended_apr_bps,
                      inputs, scored_at""".query(scoreC)

    val scoreById: Query[ScoreId, ScoringResult] =
      sql"""SELECT id, application_id, model, score, pd_bps, approve,
                   recommended_amount, recommended_term_months, recommended_apr_bps,
                   inputs, scored_at
            FROM scoring_results WHERE id = $scoreIdC""".query(scoreC)

  }

}
