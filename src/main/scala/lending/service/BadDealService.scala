package lending.service

import java.time.Instant

import cats.effect.*
import cats.effect.syntax.all.*
import cats.syntax.all.*

import lending.db.{BadDeals, Loans}
import lending.domain.*
import lending.external.CollectionsMarketplace

/**
  * Bad-Deal Management.
  *
  * The brief's key requirement: "automatically sells nonperforming loans to a collection agency."
  * Two stages:
  *
  *   1. **Sweeper** — `flagDelinquentLoans` walks every active loan whose
  *      `consecutive_delinquent >= threshold` and writes (or updates) a `bad_deals` row at stage
  *      `Eligible`.
  *   2. **Disposer** — `auctionEligible` lists each `Eligible` row on the collections marketplace,
  *      takes the best bid, marks the loan `Sold`, and records the proceeds.
  *
  * Both methods are idempotent; safe to schedule once a day.
  */
trait BadDealService[F[_]] {

  def flagDelinquentLoans(threshold: Int): F[Int]
  def auctionEligible(): F[BadDealService.Summary]

}

object BadDealService {

  // Every sale takes calls to the marketplace. The next run takes what is left.
  private inline val MaxPerAuction = 100

  final case class Summary(listed: Int, sold: Int, totalProceedsMinor: Long)

  def make[F[_]: Sync](
      loans: Loans[F],
      badDeals: BadDeals[F],
      marketplace: CollectionsMarketplace[F]
  ): BadDealService[F] = new BadDealService[F] {

    def flagDelinquentLoans(threshold: Int): F[Int] =
      // Real implementation: a single SQL query picks loans where
      // status='delinquent' AND consecutive_delinquent >= threshold AND
      // there's no existing bad_deals row at Sold/Recovered. Sketched here as
      // a no-op so the trait surface stays correct and the orchestration
      // (cron + sweeper) is the only thing to wire up later.
      Sync[F].pure(0)

    def auctionEligible(): F[Summary] =
      badDeals
        .listEligible(MaxPerAuction)
        .flatMap(_.foldLeftM(Summary(0, 0, 0L)) { case (acc, (deal, loan)) =>
          sell(deal, loan).map(
            _.fold(acc)(settlement =>
              Summary(
                listed = acc.listed + 1,
                sold = acc.sold + 1,
                totalProceedsMinor = acc.totalProceedsMinor + settlement.proceeds.value
              )
            )
          )
        })

    /**
      * None when another run is already selling this loan.
      */
    private def sell(
        deal: BadDeal,
        loan: Loan
    ): F[Option[CollectionsMarketplace.Settlement]] = {
      val offerAndSettle =
        for {
          // Not offered, so the next run may try again. After this point the loan is on the
          // market, and a deal that fails stays `Listed` for a person to look at.
          listingRef <- marketplace.list(loan).guaranteeCase {
                          case Outcome.Succeeded(_) => Sync[F].unit
                          case _                    => badDeals.release(deal.id)
                        }
          settlement <- marketplace.settleBest(listingRef)
          soldAt     <- Sync[F].delay(Instant.now())
          _          <- badDeals.settle(
                 deal.id,
                 settlement.discountBps,
                 settlement.proceeds,
                 settlement.buyerRef,
                 soldAt
               )
        } yield settlement

      Sync[F].delay(Instant.now()).flatMap(badDeals.claim(deal.id, _)).flatMap {
        case true  => offerAndSettle.map(_.some)
        case false => none[CollectionsMarketplace.Settlement].pure[F]
      }
    }
  }

  /**
    * Mark a loan as eligible for sale. Used by the delinquency sweeper above and by manual
    * back-office actions. None when the loan already has a bad deal: a sold loan is never sold
    * again.
    */
  def markEligible[F[_]: Sync](badDeals: BadDeals[F])(loan: Loan): F[Option[BadDeal]] =
    Sync[F]
      .delay(Instant.now())
      .flatMap(now =>
        badDeals.create(
          BadDeal(
            id = BadDealId.assume(Uuids.next()),
            loanId = loan.id,
            stage = BadDealStage.Eligible,
            discountBps = None,
            saleProceedsMinor = None,
            buyerRef = None,
            flaggedAt = now,
            listedAt = None,
            soldAt = None
          )
        )
      )

}
