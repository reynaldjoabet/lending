package lending.service

import cats.effect.IO

import lending.db.*
import lending.external.{CreditBureau, Plaid, ScoringEngine}

class UnderwritingServiceSpec extends DatabaseSuite {

  private def underwriting(db: TestDatabase.Database): IO[UnderwritingService[IO]] =
    for {
      bureau <- CreditBureau.sandbox[IO]
      plaid  <- Plaid.sandbox[IO]
      engine <- ScoringEngine.sandbox[IO]
    } yield UnderwritingService.make[IO](
      Users.make(db.pool),
      Businesses.make(db.pool),
      Applications.make(db.pool),
      bureau,
      plaid,
      engine
    )

  database.test("an application is decided once, however many times it is asked at once") { db =>
    for {
      service <- underwriting(db)
      a       <- submitted(db)
      results <- atOnce(8)(service.underwrite(a.id))
      scores  <- db.value("SELECT count(*) FROM scoring_results")
      matches <- db.value("SELECT s.id = a.score_id FROM scoring_results s, loan_applications a")
    } yield {
      assertEquals(results.count(_.isRight), 1)
      assertEquals((scores, matches), ("1", "t"))
    }
  }

  database.test("an application that was paid out can't be approved again") { db =>
    for {
      service <- underwriting(db)
      a       <- approved(db)
      _       <- db.run("UPDATE loan_applications SET status = 'disbursed'")
      result  <- service.underwrite(a.id)
      status  <- db.value("SELECT status FROM loan_applications")
    } yield {
      assertEquals(result, Left(UnderwritingService.Error.AlreadyDecided))
      assertEquals(status, "disbursed")
    }
  }

  database.test("a run that was cut off can be repeated") { db =>
    for {
      service <- underwriting(db)
      a       <- submitted(db)
      _       <- Applications.make[IO](db.pool).startUnderwriting(a.id)
      result  <- service.underwrite(a.id)
    } yield assert(result.isRight, result)
  }

}
