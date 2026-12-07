package scalus.uplc

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.ledger.MajorProtocolVersion
import scalus.uplc.DefaultFun.*
import scalus.uplc.builtin.ByteString
import scalus.uplc.eval.{PlutusVM, Result}

/** The argument bounds of the builtin semantics variants D to G (protocol version 11 and later):
  * Plutus unlifts some integer arguments as `CInteger` in D and E, and some bytestring arguments as
  * `CByteString` in D to G (`PlutusCore.Default.Universe.Cardano`), so an integer outside -2^262143
  * to 2^262143 - 1, or a bytestring longer than 65536 bytes, fails the builtin. `writeBits` also
  * fails on an input of more than 4096 bytes (`Bitwise.maximumInputLength`) in D to G, before it
  * looks at the indexes. Variants A to C take any.
  *
  * Each case has one argument just over its bound and valid other arguments. For A to E the
  * expected outcome is that of `uplc evaluate -S <variant>` of plutus 1.70.0.0, the version of the
  * production node. For F and G, which plutus 1.71 added, it follows the source of plutus 1.73.0.0,
  * where the integer bounds are `ensurableInteger` (D and E) and the others `ensurableByteString`
  * (D to G). Every integer case fails in D and E, every bytestring and `writeBits` case in D to G,
  * and the cases marked unbounded, and the values at the bounds, succeed in every variant.
  */
class VariantArgumentBoundsTest extends AnyFunSuite {

    private val overInteger = BigInt(2).pow(262143) // 2^262143: one over the bound
    private val lowestInteger = -BigInt(2).pow(262143) // the lowest value inside the bound
    private val overBytes = ByteString.unsafeFromArray(new Array[Byte](65537))
    private val boundBytes = ByteString.unsafeFromArray(new Array[Byte](65536))
    private val empty = ByteString.empty
    private val pk = ByteString.fromHex(
      "79be667ef9dcbbac55a06295ce870b07029bfcdb2dce28d959f2815b16f81798"
    )
    private val sig = ByteString.unsafeFromArray(new Array[Byte](64))
    private val overWriteBitsInput = ByteString.unsafeFromArray(new Array[Byte](4097))
    private val writeBitsBoundInput = ByteString.unsafeFromArray(new Array[Byte](4096))

    private def i(value: BigInt): Term = Term.Const(Constant.Integer(value))
    private def b(value: ByteString): Term = Term.Const(Constant.ByteString(value))
    private def bool(value: Boolean): Term = Term.Const(Constant.Bool(value))
    private def apply(fun: DefaultFun, args: Term*): Term =
        args.foldLeft(Term.Builtin(fun): Term)(Term.Apply(_, _))
    private def writeBits(input: ByteString, indexes: BigInt*): Term =
        apply(
          WriteBits,
          b(input),
          Term.Const(Constant.List(DefaultUni.Integer, indexes.map(Constant.Integer(_)).toList)),
          bool(true)
        )

    /** Cases that fail in D and E: one integer argument over its bound */
    private val integerBounded: Seq[(String, Term)] = Seq(
      "addInteger" -> apply(AddInteger, i(overInteger), i(1)),
      "subtractInteger" -> apply(SubtractInteger, i(1), i(overInteger)),
      "multiplyInteger" -> apply(MultiplyInteger, i(overInteger), i(1)),
      "divideInteger" -> apply(DivideInteger, i(overInteger), i(1)),
      "quotientInteger" -> apply(QuotientInteger, i(overInteger), i(1)),
      "remainderInteger" -> apply(RemainderInteger, i(overInteger), i(1)),
      "modInteger" -> apply(ModInteger, i(1), i(overInteger)),
      "lessThanInteger" -> apply(LessThanInteger, i(overInteger), i(1)),
      "lessThanEqualsInteger" -> apply(LessThanEqualsInteger, i(1), i(overInteger))
    )

    /** Cases that fail in D to G: one bytestring argument over its bound */
    private val byteStringBounded: Seq[(String, Term)] = Seq(
      "appendByteString" -> apply(AppendByteString, b(overBytes), b(empty)),
      "consByteString" -> apply(ConsByteString, i(1), b(overBytes)),
      "sliceByteString" -> apply(SliceByteString, i(0), i(1), b(overBytes)),
      "indexByteString" -> apply(IndexByteString, b(overBytes), i(0)),
      "equalsByteString" -> apply(EqualsByteString, b(overBytes), b(empty)),
      "lessThanByteString" -> apply(LessThanByteString, b(empty), b(overBytes)),
      "lessThanEqualsByteString" -> apply(LessThanEqualsByteString, b(overBytes), b(empty)),
      "sha2_256" -> apply(Sha2_256, b(overBytes)),
      "sha3_256" -> apply(Sha3_256, b(overBytes)),
      "blake2b_256" -> apply(Blake2b_256, b(overBytes)),
      "blake2b_224" -> apply(Blake2b_224, b(overBytes)),
      "keccak_256" -> apply(Keccak_256, b(overBytes)),
      "ripemd_160" -> apply(Ripemd_160, b(overBytes)),
      "verifyEd25519Signature" -> apply(VerifyEd25519Signature, b(pk), b(overBytes), b(sig)),
      "verifySchnorrSecp256k1Signature" ->
          apply(VerifySchnorrSecp256k1Signature, b(pk), b(overBytes), b(sig)),
      "decodeUtf8" -> apply(DecodeUtf8, b(overBytes)),
      "bls12_381_G1_hashToGroup" ->
          apply(Bls12_381_G1_hashToGroup, b(overBytes), b(ByteString.fromHex("01"))),
      "bls12_381_G2_hashToGroup" ->
          apply(Bls12_381_G2_hashToGroup, b(overBytes), b(ByteString.fromHex("01"))),
      "byteStringToInteger" -> apply(ByteStringToInteger, bool(true), b(overBytes)),
      "andByteString" -> apply(AndByteString, bool(false), b(overBytes), b(empty)),
      "orByteString" -> apply(OrByteString, bool(false), b(empty), b(overBytes)),
      "xorByteString" -> apply(XorByteString, bool(false), b(overBytes), b(empty)),
      "complementByteString" -> apply(ComplementByteString, b(overBytes)),
      "readBit" -> apply(ReadBit, b(overBytes), i(0)),
      "countSetBits" -> apply(CountSetBits, b(overBytes)),
      "findFirstSetBit" -> apply(FindFirstSetBit, b(overBytes))
    )

    /** Cases that succeed in every variant: values at the bounds, and unbounded arguments */
    private val unbounded: Seq[(String, Term)] = Seq(
      "addInteger at the lowest bound" -> apply(AddInteger, i(lowestInteger), i(1)),
      "appendByteString at the bound" -> apply(AppendByteString, b(boundBytes), b(empty)),
      "equalsInteger" -> apply(EqualsInteger, i(overInteger), i(1)),
      "lengthOfByteString" -> apply(LengthOfByteString, b(overBytes)),
      "writeBits at 4096 bytes" -> writeBits(writeBitsBoundInput, 0)
    )

    /** `writeBits` cases that fail in D to G: an input over 4096 bytes, with no index too */
    private val writeBitsOverInput: Seq[(String, Term)] = Seq(
      "with no index" -> writeBits(overWriteBitsInput),
      "with an index" -> writeBits(overWriteBitsInput, 0)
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

    /** Whether `variant` bounds integer arguments: D and E */
    private def boundsIntegers(variant: BuiltinSemanticsVariant): Boolean =
        variant == BuiltinSemanticsVariant.D || variant == BuiltinSemanticsVariant.E

    /** Whether `variant` bounds bytestring arguments and `writeBits` inputs: D to G */
    private def boundsByteStrings(variant: BuiltinSemanticsVariant): Boolean =
        boundsIntegers(variant) || variant == BuiltinSemanticsVariant.F ||
            variant == BuiltinSemanticsVariant.G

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

    /** The builtin a case applies */
    private def builtinOf(term: Term): DefaultFun = term match
        case Term.Apply(f, _, _)  => builtinOf(f)
        case Term.Force(t, _)     => builtinOf(t)
        case Term.Builtin(fun, _) => fun
        case other                => fail(s"not a builtin application: $other")

    test("each bounded builtin is not total in the variants that bound it, for the optimizer") {
        // `BuiltinSemanticsVariant.isTotal` lets the optimizer drop an unused application of a total
        // builtin, so it must not call a builtin total where an argument over its bound fails it
        for (variant, _) <- vms do
            for (name, term) <- integerBounded if boundsIntegers(variant) do
                assert(!variant.isTotal(builtinOf(term)), s"$name in $variant")
            for (name, term) <- byteStringBounded if boundsByteStrings(variant) do
                assert(!variant.isTotal(builtinOf(term)), s"$name in $variant")
            for (name, term) <- writeBitsOverInput if boundsByteStrings(variant) do
                assert(!variant.isTotal(builtinOf(term)), s"writeBits $name in $variant")
    }

    for
        (variant, vm) <- vms
        (cases, bounds) <- List(
          integerBounded -> boundsIntegers(variant),
          byteStringBounded -> boundsByteStrings(variant)
        )
        (name, term) <- cases
    do
        test(s"$name with an argument over its bound in variant $variant") {
            term.evaluateDebug(using vm) match
                case _: Result.Success => assert(!bounds, "expected the bound to fail it")
                case Result.Failure(e, _, _, _) =>
                    assert(bounds, s"failed: $e")
                    assert(
                      messages(e).exists(m =>
                          m.contains("outside -2^262143 to 2^262143 - 1") ||
                              m.contains("more than 65536")
                      ),
                      s"failed for another reason: $e"
                    )
        }

    for (variant, vm) <- vms; (name, term) <- writeBitsOverInput do
        test(s"writeBits over 4096 bytes $name in variant $variant") {
            term.evaluateDebug(using vm) match
                case _: Result.Success =>
                    assert(!boundsByteStrings(variant), "expected the bound to fail it")
                case Result.Failure(e, _, _, _) =>
                    assert(boundsByteStrings(variant), s"failed: $e")
                    assert(
                      messages(e).exists(_.contains("writeBits: input too long")),
                      s"failed for another reason: $e"
                    )
        }

    for (variant, vm) <- vms; (name, term) <- unbounded do
        test(s"$name succeeds in variant $variant") {
            val result = term.evaluateDebug(using vm)
            assert(result.isSuccess, result)
        }
}
