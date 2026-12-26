package lending.db

import scala.concurrent.duration.*

import cats.effect.IO
import cats.syntax.all.*

import lending.domain.*
import munit.CatsEffectSuite

/**
  * Gives every test a database of its own.
  */
abstract class DatabaseSuite extends CatsEffectSuite {

  override def munitIOTimeout: Duration = 60.seconds

  // Here, so that starting the container doesn't count towards the first test's timeout.
  override def beforeAll(): Unit = TestDatabase.start()

  protected val database = ResourceFunFixture(TestDatabase.database)

  /**
    * Saves an owner whose identity was checked, a business with a bank account, and an application.
    */
  protected def submitted(db: TestDatabase.Database): IO[LoanApplication] = {
    val owner       = Samples.user()
    val business    = Samples.business(owner.id)
    val application = Samples.application(business.id)
    val users       = Users.make[IO](db.pool)
    val businesses  = Businesses.make[IO](db.pool)
    for {
      _ <- users.create(owner)
      _ <- users.updateKyc(
             owner.id,
             KycStatus.Approved,
             SsnHash.option("a" * 64),
             Some(SsnLast4("6789")),
             None
           )
      _     <- businesses.create(business)
      _     <- businesses.addLinkedAccount(Samples.linkedAccount(business.id))
      saved <- Applications.make[IO](db.pool).submit(application)
    } yield saved
  }

  protected def approved(db: TestDatabase.Database): IO[LoanApplication] = {
    val applications = Applications.make[IO](db.pool)
    for {
      application <- submitted(db)
      _           <- applications.startUnderwriting(application.id)
      _           <- applications.approve(Samples.score(application.id))
      saved       <- applications.find(application.id)
    } yield saved.get
  }

  /**
    * Runs it many times at once.
    */
  protected def atOnce[A](times: Int)(io: IO[A]): IO[List[A]] =
    List.fill(times)(io).parSequence

}
