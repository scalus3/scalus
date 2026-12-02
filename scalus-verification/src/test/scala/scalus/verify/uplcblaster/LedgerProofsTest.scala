package scalus.verify.uplcblaster

import org.scalatest.funsuite.AnyFunSuite
import scalus.*
import scalus.cardano.onchain.plutus.prelude.===
import scalus.cardano.onchain.plutus.v3.{ScriptContext, ScriptInfo}
import scalus.verify.*
import scalus.verify.Props.*

/** What the ledger gives a script, stated of the library's functions that read a script context:
  * statements any contract can rest on, proved by hand in Scalus's Lean library
  * (`ScalusProofs/Proofs`), from CardanoLedgerApi's rules of a valid context and the equivalence of
  * its encoding with Scalus's (`ScalusProofs.Proofs.Encoding`).
  */
class LedgerProofsTest extends AnyFunSuite with LeanProofsSuite {
    import proofs.*
    import LedgerProofsTest.*

    /** These are proofs about the library's code, and their results are kept beside this file. */
    override protected def keptResultsFile: scala.Option[java.nio.file.Path] = scala.Some(
      LeanProofs
          .inSources(
            "scalus-verification",
            "src",
            "test",
            "scala",
            "scalus",
            "verify",
            "uplcblaster"
          )
          .resolve("LedgerProofsTest.proofs.json")
    )

    // The own input of a spending script

    private val ownInputIsFound = verifier.statement(
      "ledger.spending.own_input_is_found",
      forAllData[ScriptContext](ctx => isValid(ctx) ==>: ownInputIsFoundIn(ctx))
    )

    /** The negative control: of a context the ledger does not give, the own input may be none. */
    private val ownInputIsFoundOfAnyContext = verifier.refute(
      "ledger.spending.own_input_is_found_of_any_context",
      forAllData[ScriptContext](ctx => ownInputIsFoundIn(ctx))
    )

    /** The steps of the run of the lookup on the sample of the control. */
    private val controlBudget = 1000

    test("on a valid spending context, the lookup of the own input returns it") {
        // Of contexts with any number of inputs, so of runs of any number of steps: proved by
        // hand, on Lean's own axioms (`ProofKind.LeanKernel`), in `ScalusProofs/Proofs/OwnInput.lean`.
        val result = verifyByHand(
          ownInputIsFound,
          "ScalusProofs.Proofs.OwnInput",
          "ScalusProofs.Proofs.OwnInput.own_input_is_found"
        )
        assert(result.meets(ownInputIsFound), explain(ownInputIsFound, result))
        assert(proofOf(result).kinds == Set(ProofKind.LeanKernel), explain(result))
        // negative control: without the ledger's rules, a context need not have its own input
        val ofAny = verify(ownInputIsFoundOfAnyContext, controlBudget)
        assert(
          ofAny.meets(ownInputIsFoundOfAnyContext),
          explain(ownInputIsFoundOfAnyContext, ofAny)
        )
    }

    private def proofOf(result: VerificationResult): Proof = result match
        case VerificationResult.Proven(proof) => proof
        case other                            => fail(s"no proof: $other")
}

/** The values the statements of [[LedgerProofsTest]] are about. They are `inline`, so that each is
  * part of the expression it is used in, which the Scalus plugin compiles.
  */
object LedgerProofsTest {

    /** Of a spending script's context: `TxInfo.findInputOrFail` of the spent reference returns the
      * input that spends it, compared by its fields, as the lookup's contract compares it. Of
      * another purpose, there is no own input, and it says nothing.
      */
    inline def ownInputIsFoundIn(inline ctx: ScriptContext): Boolean = ctx.scriptInfo match
        case ScriptInfo.SpendingScript(ref, _) =>
            val input = ctx.txInfo.findInputOrFail(ref)
            input.outRef.id.hash === ref.id.hash && input.outRef.idx === ref.idx
        case _ => true
}
