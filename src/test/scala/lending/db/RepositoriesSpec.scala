package lending.db

import java.time.LocalDate

import cats.effect.IO
import cats.syntax.all.*

import lending.domain.*
import lending.service.LoanLifecycle
import skunk.codec.all.text
import skunk.implicits.*

/**
  * Runs every statement on PostgreSQL, which also checks the codecs against the column types.
  */
class RepositoriesSpec extends DatabaseSuite {

  private def loanFor(a: LoanApplication): Loan = Loan(
    id = LoanId.assume(Uuids.next()),
    applicationId = a.id,
    businessId = a.businessId,
    principalMinor = PositiveAmount(2_000_000L),
    currency = a.currency,
    termMonths = TermMonths(12),
    aprBps = AprBps(1499),
    status = LoanStatus.Active,
    outstandingMinor = 2_000_000L,
    disbursedAt = Samples.at,
    consecutiveDelinquent = 0
  )

  private def agreementFor(a: LoanApplication): LoanAgreement = LoanAgreement(
    id = AgreementId.assume(Uuids.next()),
    applicationId = a.id,
    docusignEnvelopeId = DocuSignEnvelopeId.assume(Uuids.next().toString),
    documentUrl = "https://example.com/agreement",
    sentAt = Samples.at,
    signedAt = None,
    declinedAt = None
  )

  private def originated(db: TestDatabase.Database): IO[(Loan, List[RepaymentSchedule])] =
    for {
      a        <- approved(db)
      agreement = agreementFor(a)
      loan      = loanFor(a)
      schedule  = LoanLifecycle.amortise(loan, Samples.at)
      _        <- Agreements.make[IO](db.pool).create(agreement)
      saved    <- Loans.make[IO](db.pool).originate(agreement.id, Samples.at, loan, schedule)
    } yield (saved.get, schedule)

  database.test("a user comes back as it was saved, and an email is used only once") { db =>
    val users = Users.make[IO](db.pool)
    val user  = Samples.user()
    for {
      saved  <- users.create(user)
      again  <- users.create(Samples.user())
      byId   <- users.find(user.id)
      byMail <- users.findByEmail(user.email)
    } yield {
      assertEquals(saved, Some(user))
      assertEquals(again, None)
      assertEquals(byId, Some(user))
      assertEquals(byMail, Some(user))
    }
  }

  database.test("the KYC result of an unknown user is not saved") { db =>
    Users
      .make[IO](db.pool)
      .updateKyc(UserId.assume(Uuids.next()), KycStatus.Approved, None, None, None)
      .assertEquals(false)
  }

  database.test("linked accounts come back oldest first") { db =>
    val businesses = Businesses.make[IO](db.pool)
    for {
      a       <- submitted(db)
      earlier  = Samples.linkedAccount(a.businessId, Samples.at.minusSeconds(60))
      _       <- businesses.addLinkedAccount(earlier)
      linked  <- businesses.linkedAccountsFor(a.businessId)
      found   <- businesses.find(a.businessId)
      byOwner <- businesses.listForOwner(found.get.ownerUserId)
    } yield {
      assertEquals(linked.size, 2)
      assertEquals(linked.head, earlier)
      assertEquals(byOwner, found.toList)
    }
  }

  database.test("an owner's list has the applications of all their businesses, and no others") {
    db =>
      val applications = Applications.make[IO](db.pool)
      val stranger     = Samples.user(Email("stranger@example.com"))
      for {
        first    <- submitted(db)
        business <- Businesses.make[IO](db.pool).find(first.businessId)
        owner     = business.get.ownerUserId
        other     = Samples.business(owner, Ein("223456789"))
        theirs    = Samples.business(stranger.id, Ein("323456789"))
        _        <- Users.make[IO](db.pool).create(stranger)
        _        <- List(other, theirs).traverse_(Businesses.make[IO](db.pool).create(_).void)
        newer    <- applications.submit(Samples.application(other.id, Samples.at.plusSeconds(1)))
        _        <- applications.submit(Samples.application(theirs.id))
        listed   <- applications.listForOwner(owner)
      } yield assertEquals(listed, List(newer, first))
  }

  database.test("a score comes back with its inputs") { db =>
    val applications = Applications.make[IO](db.pool)
    for {
      a     <- submitted(db)
      score  = Samples.score(a.id)
      _     <- applications.startUnderwriting(a.id)
      saved <- applications.approve(score)
      found <- applications.findScore(score.id)
    } yield {
      assertEquals(saved, Some(score))
      assertEquals(found, Some(score))
    }
  }

  database.test("an agreement is found by application and by envelope, and is declined once") {
    db =>
      val agreements = Agreements.make[IO](db.pool)
      for {
        a          <- approved(db)
        agreement   = agreementFor(a)
        saved      <- agreements.create(agreement)
        byApp      <- agreements.findByApplication(a.id)
        byEnvelope <- agreements.findByEnvelope(agreement.docusignEnvelopeId)
        declined   <- agreements.markDeclined(agreement.id, Samples.at)
        again      <- agreements.markDeclined(agreement.id, Samples.at)
        signed     <- Loans.make[IO](db.pool).originate(agreement.id, Samples.at, loanFor(a), Nil)
      } yield {
        assertEquals(saved, Some(agreement))
        assertEquals(byApp, Some(agreement))
        assertEquals(byEnvelope, Some(agreement))
        assertEquals((declined, again), (true, false))
        assertEquals(signed, None)
      }
  }

  database.test("a loan comes back with its schedule, and its repayments can be changed") { db =>
    val loans = Loans.make[IO](db.pool)
    for {
      (loan, schedule) <- originated(db)
      found            <- loans.find(loan.id)
      saved            <- loans.scheduleFor(loan.id)
      overdue          <- loans.overdueAsOf(LocalDate.of(2027, 4, 2), 2)
      first             = schedule.head
      _                <- loans.updateRepayment(first.id, RepaymentStatus.Paid, Some("ref"), Some(Samples.at))
      next             <- loans.nextDue(loan.id)
      business         <- Businesses.make[IO](db.pool).find(loan.businessId)
      listed           <- loans.listForOwner(business.get.ownerUserId)
    } yield {
      assertEquals(found, Some(loan))
      assertEquals(saved, schedule)
      assertEquals(overdue, schedule.take(2))
      assertEquals(next, Some(schedule(1)))
      assertEquals(listed, List(loan))
    }
  }

  database.test("changes to a loan add up, and a missing loan is an error") { db =>
    val loans = Loans.make[IO](db.pool)
    for {
      (loan, _) <- originated(db)
      _         <- atOnce(10)(loans.adjustOutstanding(loan.id, -1_000L))
      _         <- atOnce(3)(loans.bumpDelinquent(loan.id))
      _         <- loans.updateStatus(loan.id, LoanStatus.Delinquent)
      late      <- loans.find(loan.id)
      _         <- loans.clearDelinquent(loan.id)
      cleared   <- loans.find(loan.id)
      missing   <- loans.adjustOutstanding(LoanId.assume(Uuids.next()), 1L).attempt
    } yield {
      assertEquals(late.map(_.outstandingMinor), Some(1_990_000L))
      assertEquals(late.map(_.consecutiveDelinquent), Some(3))
      assertEquals(late.map(_.status), Some(LoanStatus.Delinquent))
      assertEquals(cleared.map(_.consecutiveDelinquent), Some(0))
      assert(missing.left.exists(_.isInstanceOf[UnexpectedRowCount]), missing)
    }
  }

  database.test("a card is found for its loan") { db =>
    val cards = Cards.make[IO](db.pool)
    for {
      (loan, _) <- originated(db)
      card       = VirtualCard(
               CardId.assume(Uuids.next()),
               loan.id,
               CardToken("mbq_test"),
               Last4("4242"),
               CardExpiry("12/30"),
               CardStatus.Issued,
               loan.principalMinor,
               Samples.at
             )
      _     <- cards.insert(card)
      _     <- cards.setStatus(card.id, CardStatus.Active)
      found <- cards.findForLoan(loan.id)
    } yield assertEquals(found, Some(card.copy(status = CardStatus.Active)))
  }

  database.test("schema.sql can be run again") { db =>
    db.run(TestDatabase.schema)
  }

  database.test("the connection has limits on waiting") { db =>
    db.pool
      .use(_.unique(sql"SHOW lock_timeout".query(text)))
      .assertEquals("5s")
  }

}
