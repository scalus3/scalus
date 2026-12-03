package scalus.verify

/** What checking a statement is expected to give (docs/design/verification-overview.md §5.2). */
enum ExpectedOutcome {

    /** The statement holds: the result is a proof. A statement declared with
      * [[Verifier.statement]], or as a contract, a guarantee or an obligation, expects it.
      */
    case Valid

    /** The statement does not hold: the result is a refutation, whose counterexample is replayed in
      * the semantics of the code. A negative control, declared with [[Verifier.refute]], expects
      * it.
      */
    case Falsified
}

/** A statement, the tactic to check it with, and the result the check is expected to give
  * (docs/design/verification-overview.md §4.5). It is data: making it runs nothing. A runner passes
  * its statement and tactic to [[Verifier.verify]], and compares the result with `expected`.
  *
  * @param premises
  *   statements the check assumes, of the statement's own variables ([[assuming]])
  */
final case class VerificationRequest(
    statement: Statement,
    tactic: Tactic,
    expected: ExpectedOutcome,
    premises: List[Statement] = Nil
) {

    /** The same request, with `statements` as premises of its statement: facts no contract of the
      * code states, as a ledger's rule of a valid context. Each is of as many variables as the
      * statement, of the same types in the same order, and of every value (not with limits); it is
      * said of the statement's variables, and the statement is checked where it holds. With calls
      * as unknowns, a walk of a premise is the statement's unknown of its key, so a rule that the
      * own input is among the inputs makes the lookup's unknown a value. The proof rests on each
      * ([[Assumption.Stated]]); [[Verifier.prove]] cites a theorem of the statement in its place.
      */
    def assuming(statements: Statement*): VerificationRequest =
        copy(premises = premises ++ statements)
}

object VerificationRequest {

    /** A request that expects what its statement was declared to be: [[ExpectedOutcome.Valid]] for
      * a statement, [[ExpectedOutcome.Falsified]] for a negative control.
      */
    def apply(statement: Statement, tactic: Tactic): VerificationRequest =
        VerificationRequest(statement, tactic, statement.expected)
}
