package lending.service

import cats.effect.{IO, Ref}
import cats.syntax.all.*

import lending.db.*
import lending.domain.*
import lending.external.CollectionsMarketplace

class BadDealServiceSpec extends DatabaseSuite {

  private def market(
      offers: Ref[IO, Int],
      listing: IO[String]
  ): IO[CollectionsMarketplace[IO]] =
    CollectionsMarketplace.sandbox[IO].map { sandbox =>
      new CollectionsMarketplace[IO] {
        def list(loan: Loan): IO[String]                                   = offers.update(_ + 1) *> listing
        def settleBest(ref: String): IO[CollectionsMarketplace.Settlement] = sandbox.settleBest(ref)
      }
    }

  private def service(
      db: TestDatabase.Database,
      offers: Ref[IO, Int],
      listing: IO[String] = IO.pure("listing_test")
  ): IO[BadDealService[IO]] =
    market(offers, listing).map(
      BadDealService.make[IO](Loans.make(db.pool), BadDeals.make(db.pool), _)
    )

  /**
    * Three loans that are up for sale.
    */
  private def eligible(db: TestDatabase.Database): IO[Unit] =
    for {
      a <- approved(db)
      _ <- db.run(
             s"""INSERT INTO loan_applications (business_id, requested_amount_minor, currency,
                                                requested_term_months, purpose, status)
                 SELECT '${a.businessId.value}', 1000, 'USD', 12, 'test', 'disbursed'
                 FROM generate_series(1, 2);
                 INSERT INTO loans (application_id, business_id, principal_minor, currency,
                                    term_months, apr_bps, status, consecutive_delinquent)
                 SELECT id, business_id, 1000, 'USD', 12, 100, 'delinquent', 3
                 FROM loan_applications"""
           )
      ids <- db.value("SELECT string_agg(id::text, ',') FROM loans")
      _   <- ids.split(",").toList.traverse_ { id =>
             for {
               loan <- Loans.make[IO](db.pool).find(LoanId.assume(java.util.UUID.fromString(id)))
               _    <- BadDealService.markEligible[IO](BadDeals.make(db.pool))(loan.get)
             } yield ()
           }
    } yield ()

  database.test("auctions that run at the same time sell every loan once") { db =>
    for {
      _       <- eligible(db)
      offers  <- IO.ref(0)
      auction <- service(db, offers)
      results <- atOnce(6)(auction.auctionEligible())
      offered <- offers.get
      sold    <- db.value("SELECT count(*) FROM loans WHERE status = 'sold'")
      deals   <- db.value(
                 """SELECT count(*) FROM bad_deals
                    WHERE stage = 'sold' AND listed_at IS NOT NULL AND sold_at IS NOT NULL"""
               )
    } yield {
      assertEquals(results.map(_.sold).sum, 3)
      assertEquals(results.map(_.totalProceedsMinor).sum, 900_000L)
      assertEquals((offered, sold, deals), (3, "3", "3"))
    }
  }

  database.test("a loan that couldn't be offered is offered again in the next run") { db =>
    for {
      _       <- eligible(db)
      offers  <- IO.ref(0)
      broken  <- service(db, offers, IO.raiseError(RuntimeException("market closed")))
      failed  <- broken.auctionEligible().attempt
      waiting <- db.value(
                   "SELECT count(*) FROM bad_deals WHERE stage = 'eligible' AND listed_at IS NULL"
                 )
      working <- service(db, offers)
      result  <- working.auctionEligible()
    } yield {
      assert(failed.isLeft, failed)
      assertEquals(waiting, "3")
      assertEquals(result.sold, 3)
    }
  }

  database.test("a sold loan can't be put up for sale again") { db =>
    val deals = BadDeals.make[IO](db.pool)
    for {
      _       <- eligible(db)
      offers  <- IO.ref(0)
      auction <- service(db, offers)
      _       <- auction.auctionEligible()
      id      <- db.value("SELECT id FROM loans LIMIT 1")
      loan    <- Loans.make[IO](db.pool).find(LoanId.assume(java.util.UUID.fromString(id)))
      again   <- BadDealService.markEligible[IO](deals)(loan.get)
      deal    <- deals.findForLoan(loan.get.id)
      left    <- deals.listEligible(10)
    } yield {
      assertEquals(again, None)
      assertEquals(deal.map(_.stage), Some(BadDealStage.Sold))
      assertEquals(left, Nil)
    }
  }

}
