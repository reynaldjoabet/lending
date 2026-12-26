package lending.service

import cats.effect.{IO, Ref}
import cats.syntax.all.*

import lending.db.*
import lending.domain.*
import lending.external.{DocuSign, Mbanq}

class LoanLifecycleSpec extends DatabaseSuite {

  /**
    * The sandbox bank, counting the payments.
    */
  private def countingBank(payments: Ref[IO, Int]): IO[Mbanq[IO]] =
    Mbanq.sandbox[IO].map { bank =>
      new Mbanq[IO] {
        def issueVirtualCard(loanId: LoanId, spendLimit: PositiveAmount): IO[Mbanq.Issued] =
          bank.issueVirtualCard(loanId, spendLimit)
        def disburse(to: LinkedAccount, amount: PositiveAmount, reference: String): IO[String] =
          payments.update(_ + 1) *> bank.disburse(to, amount, reference)
        def collect(from: LinkedAccount, amount: PositiveAmount, reference: String): IO[String] =
          bank.collect(from, amount, reference)
      }
    }

  private def lifecycle(db: TestDatabase.Database, payments: Ref[IO, Int]): IO[LoanLifecycle[IO]] =
    (DocuSign.sandbox[IO], countingBank(payments)).mapN((docusign, bank) =>
      LoanLifecycle.make[IO](
        Users.make(db.pool),
        Businesses.make(db.pool),
        Applications.make(db.pool),
        Loans.make(db.pool),
        Agreements.make(db.pool),
        Cards.make(db.pool),
        docusign,
        bank
      )
    )

  database.test("a signature that is reported many times at once pays out once") { db =>
    for {
      payments  <- IO.ref(0)
      service   <- lifecycle(db, payments)
      a         <- approved(db)
      agreement <- service.sendAgreement(a.id).map(_.toOption.get)
      results   <- atOnce(8)(service.handleSigned(agreement.docusignEnvelopeId))
      paid      <- payments.get
      loans     <- db.value("SELECT count(*) FROM loans")
      cards     <- db.value("SELECT count(*) FROM virtual_cards")
      schedule  <- db.value("SELECT count(*) FROM repayments")
      status    <- db.value("SELECT status FROM loan_applications")
    } yield {
      assertEquals(results.count(_.isRight), 1)
      assert(
        results.flatMap(_.left.toOption).forall(_ == LoanLifecycle.Error.AlreadySigned),
        results
      )
      assertEquals(paid, 1)
      assertEquals((loans, cards, schedule, status), ("1", "1", "12", "disbursed"))
    }
  }

  database.test("an application gets one agreement, however many are asked for at once") { db =>
    for {
      payments <- IO.ref(0)
      service  <- lifecycle(db, payments)
      a        <- approved(db)
      results  <- atOnce(8)(service.sendAgreement(a.id))
      saved    <- db.value("SELECT count(*) FROM loan_agreements")
    } yield {
      assertEquals(results.count(_.isRight), 1)
      assertEquals(saved, "1")
    }
  }

  database.test("without a bank account nothing is signed, so signing can be repeated") { db =>
    for {
      payments  <- IO.ref(0)
      service   <- lifecycle(db, payments)
      a         <- approved(db)
      agreement <- service.sendAgreement(a.id).map(_.toOption.get)
      _         <- db.run("DELETE FROM linked_accounts")
      refused   <- service.handleSigned(agreement.docusignEnvelopeId)
      _         <- Businesses.make[IO](db.pool).addLinkedAccount(Samples.linkedAccount(a.businessId))
      signed    <- service.handleSigned(agreement.docusignEnvelopeId)
    } yield {
      assertEquals(refused, Left(LoanLifecycle.Error.NoLinkedAccount))
      assert(signed.isRight, signed)
    }
  }

  database.test("a declined agreement pays nothing") { db =>
    for {
      payments  <- IO.ref(0)
      service   <- lifecycle(db, payments)
      a         <- approved(db)
      agreement <- service.sendAgreement(a.id).map(_.toOption.get)
      _         <- Agreements.make[IO](db.pool).markDeclined(agreement.id, Samples.at)
      result    <- service.handleSigned(agreement.docusignEnvelopeId)
      paid      <- payments.get
    } yield {
      assertEquals(result, Left(LoanLifecycle.Error.AgreementDeclined))
      assertEquals(paid, 0)
    }
  }

}
