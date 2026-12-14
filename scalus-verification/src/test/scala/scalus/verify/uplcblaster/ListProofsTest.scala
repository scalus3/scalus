package scalus.verify.uplcblaster

import org.scalatest.funsuite.AnyFunSuite
import scalus.*
import scalus.cardano.onchain.plutus.prelude
import scalus.cardano.onchain.plutus.prelude.===
import scalus.cardano.onchain.plutus.prelude.Spec
import scalus.cardano.onchain.plutus.prelude.Spec.ensuring
import scalus.compiler.Compile
import scalus.uplc.builtin.Data
import scalus.verify.*
import scalus.verify.Props.*

/** The library's lookups in a list, stated of every list and every predicate, and proved by hand in
  * Scalus's Lean library (`ScalusProofs/Proofs`): a list of any length needs an induction, which
  * Blaster does not do, and the predicate is any closure, whose code it does not know.
  */
class ListProofsTest extends AnyFunSuite with LeanProofsSuite {
    import proofs.*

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
          .resolve("ListProofsTest.proofs.json")
    )

    // The one element of which a predicate holds

    /** `List.findUniqueOrFail`, of a list of `Data`, with the contract [[ListContracts]] states
      * around it.
      */
    private val findUniqueOrFail = FunctionDef.named(
      "find_unique_or_fail",
      (xs: prelude.List[Data], predicate: Data => Boolean) =>
          ListContracts.findUniqueOrFail(xs, predicate)
    )

    verifier.addFunction(findUniqueOrFail)

    private val findUniqueContractHolds = FunctionContract
        .inSource(findUniqueOrFail)
        .map(stated => verifier.statement("list.find_unique_or_fail.stated_contract_holds", stated))

    /** The steps of the runs of the lookup in the control and the sample. */
    private val findUniqueControlBudget = 2000

    /** The negative control: the contract without its condition, of every list, which a list the
      * predicate holds of none or several elements of refutes. So the condition is what the
      * contract rests on.
      */
    private val findUniqueReturnsOfAnyList = verifier.refute(
      "list.find_unique_or_fail.returns_of_any_list",
      forAll[prelude.List[Data]](xs =>
          succeeds(xs.findUniqueOrFail(_ => true, "not exactly one element"))
      )
    )

    /** A sample of the contract's premises, of the statement's own function: of a list the
      * predicate holds of one element of, past one it does not hold of, `findUniqueOrFail` as the
      * verifier has it, whose program the statement's lookup runs, returns that element; and
      * `count`, which the statement's condition calls, counts one element. So the premises of the
      * statement's two parts are met by runs of the functions they call, and the statement is not
      * of premises no run meets.
      */
    private val findUniqueReturnsOfOne = verifier.statement(
      "list.find_unique_or_fail.returns_of_one_match",
      call(
        findUniqueOrFail,
        (
          prelude.List
              .Cons(Data.I(BigInt(1)), prelude.List.Cons(Data.I(BigInt(2)), prelude.List.Nil)),
          (element: Data) => element === Data.I(BigInt(2))
        )
      )(found =>
          found === Data.I(BigInt(2)) && prelude.List
              .Cons(Data.I(BigInt(1)), prelude.List.Cons(Data.I(BigInt(2)), prelude.List.Nil))
              .count(_ === Data.I(BigInt(2))) == BigInt(1)
      )
    )

    test("List.findUniqueOrFail's contract holds of every list of Data and every closure") {
        // Of lists of any length and of every closure `Term.Lam body`, so of runs of any number of
        // steps: proved by hand, on Lean's own axioms (`ProofKind.LeanKernel`), in
        // `ScalusProofs/Proofs/FindUnique.lean`.
        val stated =
            findUniqueContractHolds.getOrElse(fail("findUniqueOrFail states no contract"))
        val result = verifyByHand(
          stated,
          "ScalusProofs.Proofs.FindUnique",
          "ScalusProofs.Proofs.FindUnique.find_unique_contract"
        )
        assert(result.meets(stated), result.show)
        assert(proofOf(result).kinds == Set(ProofKind.LeanKernel), result.show)
        // negative control: without its condition, the lookup need not return
        val ofAny = verify(findUniqueReturnsOfAnyList, findUniqueControlBudget)
        assert(ofAny.meets(findUniqueReturnsOfAnyList), ofAny.show)
        // sample: where the predicate holds of one element, the lookup returns
        val ofOne = verify(findUniqueReturnsOfOne, findUniqueControlBudget)
        assert(ofOne.meets(findUniqueReturnsOfOne), ofOne.show)
    }

    private def proofOf(result: VerificationResult): Proof = result match
        case VerificationResult.Proven(proof) => proof
        case other                            => fail(s"no proof: $other")
}

/** The contract that `List.findUniqueOrFail` is to state in its code (verification plan, M2 item
  * 3), stated here around its call, of a list of `Data`: the library's `findUniqueOrElse` is
  * compiled once, and an element of a list is `Data` whatever its type.
  */
@Compile
object ListContracts {

    /** The one element of which `predicate` holds: it returns where the predicate holds of exactly
      * one element, and what it returns is that element.
      */
    inline def findUniqueOrFail(xs: prelude.List[Data], predicate: Data => Boolean): Data = {
        Spec.returnsWhen(xs.count(predicate) == BigInt(1))
        xs.findUniqueOrFail(predicate, "not exactly one element")
    }.ensuring(found => predicate(found) && xs.count(predicate) == BigInt(1))
}
