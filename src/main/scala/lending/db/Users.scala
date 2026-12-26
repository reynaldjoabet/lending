package lending.db

import cats.effect.*
import cats.syntax.all.*

import lending.db.RowCounts.*
import lending.domain.*
import skunk.*
import skunk.implicits.*

trait Users[F[_]] {

  /**
    * None when the email is already in use.
    */
  def create(u: User): F[Option[User]]

  def find(id: UserId): F[Option[User]]
  def findByEmail(e: Email): F[Option[User]]

  /**
    * False when there is no such user.
    */
  def updateKyc(
      id: UserId,
      status: KycStatus,
      ssnHash: Option[SsnHash],
      ssnLast4: Option[SsnLast4],
      dob: Option[java.time.LocalDate]
  ): F[Boolean]

}

object Users {

  import Codecs.{email as emailC, kycStatus, ssnHash, ssnLast4, user as userC, userId as userIdC}
  import skunk.codec.all.date

  def make[F[_]: Concurrent](pool: Resource[F, Session[F]]): Users[F] =
    new Users[F] {
      def create(u: User): F[Option[User]] =
        pool.use(_.prepare(Q.insert).flatMap(_.option(u)))
      def find(id: UserId): F[Option[User]] =
        pool.use(_.prepare(Q.byId).flatMap(_.option(id)))
      def findByEmail(e: Email): F[Option[User]] =
        pool.use(_.prepare(Q.byEmail).flatMap(_.option(e)))
      def updateKyc(
          id: UserId,
          status: KycStatus,
          h: Option[SsnHash],
          l: Option[SsnLast4],
          dob: Option[java.time.LocalDate]
      ): F[Boolean] =
        pool
          .use(_.prepare(Q.setKyc).flatMap(_.execute((status, h, l, dob, id))))
          .changedOneRow
    }

  private object Q {

    val insert: Query[User, User] =
      sql"""INSERT INTO users (id, email, phone, password_hash, full_name, role, ssn_hash, ssn_last4,
                                date_of_birth, kyc_status, created_at)
            VALUES ($userC)
            ON CONFLICT (email) DO NOTHING
            RETURNING id, email, phone, password_hash, full_name, role, ssn_hash, ssn_last4,
                      date_of_birth, kyc_status, created_at""".query(userC)

    val byId: Query[UserId, User] =
      sql"""SELECT id, email, phone, password_hash, full_name, role, ssn_hash, ssn_last4,
                   date_of_birth, kyc_status, created_at FROM users WHERE id = $userIdC"""
        .query(userC)

    val byEmail: Query[Email, User] =
      sql"""SELECT id, email, phone, password_hash, full_name, role, ssn_hash, ssn_last4,
                   date_of_birth, kyc_status, created_at FROM users WHERE email = $emailC"""
        .query(userC)

    val setKyc: Command[
      (
          KycStatus,
          Option[SsnHash],
          Option[SsnLast4],
          Option[java.time.LocalDate],
          UserId
      )
    ] =
      sql"""UPDATE users
            SET kyc_status = $kycStatus, ssn_hash = ${ssnHash.opt}, ssn_last4 = ${ssnLast4.opt},
                date_of_birth = ${date.opt}
            WHERE id = $userIdC""".command

  }

}
