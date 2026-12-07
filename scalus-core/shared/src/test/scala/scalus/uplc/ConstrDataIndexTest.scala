package scalus.uplc

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.ledger.MajorProtocolVersion
import scalus.cardano.onchain.plutus.prelude.List as PList
import scalus.uplc.builtin.{Builtins, ByteString, Data}
import scalus.uplc.eval.{PlutusVM, Result}

/** The index of `constrData` in each builtin semantics variant (issue #421).
  *
  * Plutus takes the index as an `Integer` in variants A, B and C (protocol versions up to 10) and
  * as a `Word64` in D and E (protocol version 11): `toBuiltinMeaning semvar ConstrData` in
  * `PlutusCore/Default/Builtins.hs`, plutus 1.70.0.0. F and G (protocol version 12, plutus 1.71 to
  * 1.73) take it as D and E do, under `ensurableByteString`. The expected bytes below are the
  * output of `uplc evaluate -S <variant>` of plutus 1.70.0.0 on
  * `(program 1.0.0 [ (builtin serialiseData) [ (builtin constrData) (con integer i) (con (list data) [I 1]) ] ])`,
  * and `None` is an evaluation failure.
  */
class ConstrDataIndexTest extends AnyFunSuite {

    private val twoTo64 = BigInt(1) << 64
    private val twoTo600 = BigInt(1) << 600
    private val ff75 = "ff" * 75

    private val wordIndexed = "d866821bffffffffffffffff9f01ff"

    /** The index, its `serialiseData` bytes in variants A to C, and in D to G */
    private val cases: Seq[(BigInt, String, Option[String])] = Seq(
      (BigInt(-1), "d86682209f01ff", None),
      (BigInt(0), "d8799f01ff", Some("d8799f01ff")),
      (twoTo64 - 1, wordIndexed, Some(wordIndexed)),
      (twoTo64, "d86682c2490100000000000000009f01ff", None),
      (-twoTo64, "d866823bffffffffffffffff9f01ff", None),
      (-twoTo64 - 1, "d86682c3490100000000000000009f01ff", None),
      (twoTo600 - 1, s"d86682c2584b${ff75}9f01ff", None),
      (-twoTo600, s"d86682c3584b${ff75}9f01ff", None)
    )

    private val vms: Seq[(BuiltinSemanticsVariant, PlutusVM)] = Seq(
      BuiltinSemanticsVariant.A -> PlutusVM.makePlutusV2VM(MajorProtocolVersion.vasilPV),
      BuiltinSemanticsVariant.B -> PlutusVM.makePlutusV2VM(MajorProtocolVersion.changPV),
      BuiltinSemanticsVariant.C -> PlutusVM.makePlutusV3VM(MajorProtocolVersion.changPV),
      BuiltinSemanticsVariant.D -> PlutusVM.makePlutusV2VM(MajorProtocolVersion.vanRossemPV),
      BuiltinSemanticsVariant.E -> PlutusVM.makePlutusV3VM(MajorProtocolVersion.vanRossemPV),
      BuiltinSemanticsVariant.F -> PlutusVM.makePlutusV2VM(MajorProtocolVersion.dijkstraPV),
      BuiltinSemanticsVariant.G -> PlutusVM.makePlutusV3VM(MajorProtocolVersion.dijkstraPV)
    )

    private def word64Indexed(variant: BuiltinSemanticsVariant): Boolean =
        variant == BuiltinSemanticsVariant.D || variant == BuiltinSemanticsVariant.E ||
            variant == BuiltinSemanticsVariant.F || variant == BuiltinSemanticsVariant.G

    private def serialiseConstr(index: BigInt): Term = {
        Program
            .parseUplc(
              s"(program 1.0.0 [ (builtin serialiseData) [ (builtin constrData) (con integer $index) (con (list data) [I 1]) ] ])"
            )
            .fold(e => fail(e), _.term)
    }

    /** The messages of `e` and of its causes */
    private def messages(e: Throwable): List[String] =
        Iterator
            .iterate(e)(_.getCause)
            .takeWhile(_ != null)
            .map(t => String.valueOf(t.getMessage))
            .toList

    test("each VM has the variant the test names") {
        for (variant, vm) <- vms do assert(vm.semanticVariant == variant)
    }

    for (variant, vm) <- vms; (index, before11, from11) <- cases do
        test(s"constrData with index $index in variant $variant") {
            val expected = if word64Indexed(variant) then from11 else Some(before11)
            serialiseConstr(index).evaluateDebug(using vm) match
                case Result.Success(term, _, _, _) =>
                    assert(
                      expected.contains(term match
                          case Term.Const(Constant.ByteString(bs), _) => bs.toHex
                          case other                                  => other.show),
                      s"got $term"
                    )
                case Result.Failure(e, _, _, _) =>
                    assert(expected.isEmpty, s"failed: $e")
                    assert(
                      messages(e).exists(_.contains("constrData: index out of Word64 range")),
                      s"failed for another reason: $e"
                    )
        }

    test("a Constr with a negative index is data, as in Plutus") {
        val constr = Data.Constr(-1, PList.Nil)
        assert(Builtins.unConstrData(constr).fst == BigInt(-1))
        assert(Builtins.serialiseData(constr) == ByteString.fromHex("d866822080"))
        assert(Builtins.constrData(-1, Builtins.mkNilData()) == constr)
        assert(constr != Data.Constr(0, PList.Nil))
    }
}
