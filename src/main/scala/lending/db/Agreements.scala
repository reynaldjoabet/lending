package lending.db

import java.time.{Instant, ZoneOffset}

import cats.effect.*
import cats.syntax.all.*

import lending.db.RowCounts.*
import lending.domain.*
import skunk.*
import skunk.codec.all.timestamptz
import skunk.implicits.*

trait Agreements[F[_]] {

  /**
    * Saves the agreement and moves its application from approved to agreement_sent, together. None
    * when the application isn't approved (any more).
    */
  def create(a: LoanAgreement): F[Option[LoanAgreement]]

  def findByApplication(id: ApplicationId): F[Option[LoanAgreement]]
  def findByEnvelope(envelope: DocuSignEnvelopeId): F[Option[LoanAgreement]]

  /**
    * False when it was already signed or declined. Signing is part of [[Loans.originate]].
    */
  def markDeclined(id: AgreementId, at: Instant): F[Boolean]

}

object Agreements {

  import Codecs.{
    agreementId as agreementIdC,
    applicationId as appIdC,
    docusignEnvId,
    loanAgreement as agreementC
  }

  def make[F[_]: Concurrent](pool: Resource[F, Session[F]]): Agreements[F] =
    new Agreements[F] {

      def create(a: LoanAgreement): F[Option[LoanAgreement]] =
        pool.use { s =>
          s.transaction.use { _ =>
            s.prepare(Q.applicationSent).flatMap(_.execute(a.applicationId)).changedOneRow.flatMap {
              case true  => s.prepare(Q.insert).flatMap(_.unique(a)).map(_.some)
              case false => none[LoanAgreement].pure[F]
            }
          }
        }
      def findByApplication(id: ApplicationId): F[Option[LoanAgreement]] =
        pool.use(_.prepare(Q.byApp).flatMap(_.option(id)))
      def findByEnvelope(
          envelope: DocuSignEnvelopeId
      ): F[Option[LoanAgreement]] =
        pool.use(_.prepare(Q.byEnvelope).flatMap(_.option(envelope)))
      def markDeclined(id: AgreementId, at: Instant): F[Boolean] =
        pool
          .use(
            _.prepare(Q.declined)
              .flatMap(_.execute((at.atOffset(ZoneOffset.UTC), id)))
          )
          .changedOneRow
    }

  private object Q {

    val insert: Query[LoanAgreement, LoanAgreement] =
      sql"""INSERT INTO loan_agreements (id, application_id, docusign_envelope_id, document_url,
                                          sent_at, signed_at, declined_at)
            VALUES ($agreementC)
            RETURNING id, application_id, docusign_envelope_id, document_url,
                      sent_at, signed_at, declined_at""".query(agreementC)

    val byApp: Query[ApplicationId, LoanAgreement] =
      sql"""SELECT id, application_id, docusign_envelope_id, document_url,
                   sent_at, signed_at, declined_at
            FROM loan_agreements WHERE application_id = $appIdC""".query(
        agreementC
      )

    val byEnvelope: Query[DocuSignEnvelopeId, LoanAgreement] =
      sql"""SELECT id, application_id, docusign_envelope_id, document_url,
                   sent_at, signed_at, declined_at
            FROM loan_agreements WHERE docusign_envelope_id = $docusignEnvId"""
        .query(agreementC)

    val declined: Command[(java.time.OffsetDateTime, AgreementId)] =
      sql"""UPDATE loan_agreements SET declined_at = $timestamptz
            WHERE id = $agreementIdC AND signed_at IS NULL AND declined_at IS NULL""".command

    val applicationSent: Command[ApplicationId] =
      sql"""UPDATE loan_applications SET status = 'agreement_sent'
            WHERE id = $appIdC AND status = 'approved'""".command

  }

}
