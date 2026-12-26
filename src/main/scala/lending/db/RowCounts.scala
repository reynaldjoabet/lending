package lending.db

import cats.syntax.all.*
import cats.MonadThrow

import skunk.data.Completion

/**
  * An UPDATE by key changed another number of rows than the code allows for: a bug, or a row that
  * disappeared. Raised inside a transaction, it rolls the transaction back.
  */
final case class UnexpectedRowCount(completion: Completion)
    extends RuntimeException(s"Expected to change one row, but got $completion")

object RowCounts {

  extension [F[_]: MonadThrow](result: F[Completion]) {

    def expectOneRow: F[Unit] =
      result.flatMap {
        case Completion.Update(1) => ().pure[F]
        case other                => UnexpectedRowCount(other).raiseError[F, Unit]
      }

    /**
      * False when the row is missing, or its condition no longer holds.
      */
    def changedOneRow: F[Boolean] =
      result.flatMap {
        case Completion.Update(1) => true.pure[F]
        case Completion.Update(0) => false.pure[F]
        case other                => UnexpectedRowCount(other).raiseError[F, Boolean]
      }

  }

}
