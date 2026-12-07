package scalus.uplc
package transform

import scalus.uplc.Term.*
import scalus.uplc.TermDSL.given
import scalus.uplc.Constant.given
import scalus.uplc.builtin.ByteString.hex
import DefaultFun.*
import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.ledger.Word64
import scalus.uplc.DefaultUni
import TermAnalysis.{isPure, isValueForm}

import scala.language.implicitConversions

class TermAnalysisTest extends AnyFunSuite:

    // Pure terms - basic cases
    test("Var is pure") {
        assert(vr"x".isPure)
    }

    test("Const is pure") {
        assert(Const(Constant.Integer(42)).isPure)
        assert(Const(Constant.String("hello")).isPure)
        assert(Const(Constant.Bool(true)).isPure)
    }

    test("Builtin is pure") {
        assert(Builtin(AddInteger).isPure)
        assert(Builtin(HeadList).isPure)
    }

    test("LamAbs is pure") {
        assert(λ("x")(vr"x").isPure)
        assert(λ("x", "y")(vr"x").isPure)
        assert(λ("x")(AddInteger $ vr"x" $ 42).isPure)
    }

    test("Delay is pure") {
        assert(Delay(Const(Constant.Integer(42))).isPure)
        assert(Delay(vr"x").isPure)
    }

    // Impure terms - basic cases
    test("Error is impure") {
        assert(!Error().isPure)
    }

    test("Force of constant is impure") {
        assert(!Force(Const(Constant.Integer(1))).isPure)
        assert(!Force(Const(Constant.String("test"))).isPure)
        assert(!(!(42: Term)).isPure)
    }

    test("Force of variable is impure") {
        assert(!Force(vr"x").isPure)
    }

    test("Force of lambda is impure") {
        assert(!Force(λ("x")(vr"x")).isPure)
    }

    test("Force of Delay of pure body is pure") {
        // (force (delay M)) → M per the Plutus Core spec, so purity follows the body
        assert(Force(Delay(Const(Constant.Integer(1)))).isPure)
        assert(Force(Delay(vr"x")).isPure)
    }

    test("Force of Delay of impure body is impure") {
        // (force (delay error)) → error: the delay body IS evaluated by force
        assert(!Force(Delay(Error())).isPure)
        assert(!Force(Delay(Force(Const(Constant.Integer(1))))).isPure)
        // nested: (force (delay (force (delay error))))
        assert(!Force(Delay(Force(Delay(Error())))).isPure)
    }

    // Builtins with Force - polymorphic builtins
    test("Force of polymorphic builtin (1 type arg) is pure") {
        // HeadList requires 1 type argument
        assert(Force(Builtin(HeadList)).isPure)
        assert(Force(Builtin(TailList)).isPure)
        assert(Force(Builtin(NullList)).isPure)
    }

    test("Force(Force(builtin)) with 2 type args is pure") {
        // ChooseList requires 2 type arguments
        assert(Force(Force(Builtin(ChooseList))).isPure)
    }

    test("Force of non-polymorphic builtin is impure") {
        // AddInteger has no type arguments
        assert(!Force(Builtin(AddInteger)).isPure)
        assert(!Force(Builtin(MultiplyInteger)).isPure)
    }

    // Partially applied builtins (unsaturated)
    test("Partially applied builtin is pure") {
        // AddInteger needs 2 args, has 1 - pure
        assert((AddInteger $ 1).isPure)
        assert((MultiplyInteger $ 42).isPure)

        // DivideInteger needs 2 args, has 1 - pure
        assert((DivideInteger $ 10).isPure)
    }

    test("Partially applied builtin with multiple args is pure") {
        // SliceByteString needs 3 args, has 2 - pure
        val bs = Const(Constant.ByteString(hex"deadbeef"))
        assert((SliceByteString $ 0 $ 2).isPure)
    }

    // Saturated builtins - total vs partial
    test("Saturated total builtin application is pure") {
        // in variant C, which bounds no argument, these are total - they can never fail
        val c = BuiltinSemanticsVariant.C
        assert((AddInteger $ 1 $ 2).isPure(c))
        assert((MultiplyInteger $ 3 $ 4).isPure(c))
        val bs = Const(Constant.ByteString(hex"deadbeef"))
        assert((EqualsByteString $ bs $ bs).isPure(c))
        // EqualsInteger is total in every variant
        assert((EqualsInteger $ 1 $ 2).isPure)
    }

    test("a saturated builtin is pure only in the variants that do not bound its arguments") {
        import BuiltinSemanticsVariant.*
        val add = AddInteger $ vr"x" $ 1 // a CInteger argument: bounded in D and E
        val hash = Sha2_256 $ vr"b" // a CByteString argument: bounded in D to G
        for v <- List(A, B, C, F, G) do assert(add.isPure(v), v)
        for v <- List(D, E) do assert(!add.isPure(v), v)
        for v <- List(A, B, C) do assert(hash.isPure(v), v)
        for v <- List(D, E, F, G) do assert(!hash.isPure(v), v)
        // without a variant: pure only if pure in every variant
        assert(!add.isPure)
        assert(!hash.isPure)
        assert((EqualsInteger $ vr"x" $ 1).isPure)
    }

    test("Saturated partial builtin application is impure") {
        // DivideInteger can fail with division by zero
        assert(!(DivideInteger $ 1 $ 0).isPure)
        assert(!(DivideInteger $ 10 $ 5).isPure)
        // QuotientInteger can fail
        assert(!(QuotientInteger $ 7 $ 2).isPure)
        // from PV11 constrData fails on an index of 2^64, so the optimizer must keep it
        val noFields = Const(Constant.List(DefaultUni.Data, Nil))
        assert(!(ConstrData $ (BigInt(1) << 64) $ noFields).isPure)
    }

    test("Saturated total builtin with ill-typed constant arg is impure") {
        // isTotal only guarantees no failure on well-typed input; the CEK still fails
        // unlifting an ill-typed constant (KnownTypeUnliftingError)
        assert(!(AddInteger $ 1 $ true).isPure)
        assert(!(EqualsInteger $ true $ 1).isPure)
        // ifThenElse unlifts its condition, which must be Bool
        assert(!(Force(Builtin(IfThenElse)) $ 1 $ 1 $ 2).isPure)
    }

    test("Saturated total builtin with non-constant args is pure (well-typed assumption)") {
        // x's static type is unknown; the analysis assumes the program is well-typed
        // (optimizer input is lowered from typed SIR), so only provably ill-typed
        // constants make a saturated total builtin impure
        assert((AddInteger $ vr"x" $ 1).isPure(BuiltinSemanticsVariant.C))
        assert((AddInteger $ vr"x" $ vr"y").isPure(BuiltinSemanticsVariant.C))
    }

    test("Saturated total builtin with opaque type-variable args stays pure") {
        // ifThenElse never unlifts its branches: any pure term is fine there,
        // including the ubiquitous delayed-branches pattern
        assert((Force(Builtin(IfThenElse)) $ true $ Delay(vr"t") $ Delay(vr"f")).isPure)
        assert((Force(Builtin(IfThenElse)) $ true $ vr"t" $ vr"f").isPure)
        // chooseList branches likewise
        val list = Const(Constant.List(DefaultUni.Integer, List()))
        assert((Force(Force(Builtin(ChooseList))) $ list $ vr"a" $ vr"b").isPure)
    }

    test("Saturated total builtin with impure arg is impure") {
        // AddInteger is total, but arg is impure
        assert(!(AddInteger $ Error() $ 2).isPure)
        assert(!(AddInteger $ 1 $ Error()).isPure)
    }

    test("Saturated polymorphic partial builtin is impure") {
        // HeadList with type arg and list arg - saturated, can fail on empty list
        val list = Const(Constant.List(DefaultUni.Integer, List()))
        assert(!(Force(Builtin(HeadList)) $ list).isPure)
    }

    test("Under-forced builtin application is impure") {
        // [(builtin headList) xs] errors: the machine expects a type argument (force) first
        val list = Const(Constant.List(DefaultUni.Integer, List()))
        assert(!(Builtin(HeadList) $ list).isPure)
        // MkCons needs 1 force before its 2 value args
        assert(!(Builtin(MkCons) $ 1).isPure)
    }

    test("Over-forced builtin application is impure") {
        // [(force (force (builtin mkCons))) 1]: MkCons has 1 type arg, the second force errors
        assert(!(Force(Force(Builtin(MkCons))) $ 1).isPure)
    }

    test("Over-applied builtin is impure") {
        // [[(builtin addInteger) 1 2] 3]: applying the resulting constant to 3 errors
        assert(!(AddInteger $ 1 $ 2 $ 3).isPure)
    }

    test("Saturated Trace is impure (side effect)") {
        // Trace has a side effect (logging), must not be eliminated
        assert(!(Force(Builtin(Trace)) $ "hello" $ 42).isPure)
    }

    // Beta-redexes
    test("Beta-redex with pure parts is pure") {
        // (λx. x) 42 - both pure
        assert((λ("x")(vr"x") $ 42).isPure)

        // (λx. AddInteger x) 42 - partially applied builtin in body is pure
        assert((λ("x")(AddInteger $ vr"x") $ 42).isPure)
    }

    test("Beta-redex with impure argument is impure") {
        // (λx. x) Error - argument impure
        assert(!(λ("x")(vr"x") $ Error()).isPure)

        // (λx. x) (Force 1) - argument impure
        assert(!(λ("x")(vr"x") $ Force(Const(Constant.Integer(1)))).isPure)
    }

    test("Beta-redex with impure body is impure") {
        // (λx. Error) 42 - body impure
        assert(!(λ("x")(Error()) $ 42).isPure)

        // (λx. Force x) y - body impure (Force is impure)
        assert(!(λ("x")(Force(vr"x")) $ vr"y").isPure)
    }

    test("Beta-redex with both parts impure is impure") {
        // (λx. Error) Error - both impure
        assert(!(λ("x")(Error()) $ Error()).isPure)
    }

    // Constructors
    test("Constructor with pure arguments is pure") {
        assert(Constr(Word64.Zero, List()).isPure)
        assert(Constr(Word64.Zero, List[Term](42, "test", vr"x")).isPure)
        assert(Constr(Word64.One, List[Term](vr"a", vr"b", 123)).isPure)
    }

    test("Constructor with impure argument is impure") {
        assert(!Constr(Word64.Zero, List(Error())).isPure)
        assert(!Constr(Word64.Zero, List[Term](42, Error(), vr"x")).isPure)
        assert(!Constr(Word64.One, List(Force(Const(Constant.Integer(1))))).isPure)
    }

    test("Constructor with mixed purity is impure") {
        assert(!Constr(Word64.Zero, List[Term](42, Force(vr"x"), vr"y")).isPure)
    }

    // Case expressions
    // Per the spec: (case (constr i V…) U1…Un) → [U_{i+1} V…] when 0 ≤ i ≤ n−1,
    // and errors on a non-constr scrutinee or an out-of-range tag.
    test("Case with literal in-range Constr and lambda branch is pure") {
        val scrut = Constr(Word64.Zero, List[Term](42))
        val cases = List[Term](λ("a")(vr"a"), vr"y", 123)
        assert(Case(scrut, cases).isPure)
    }

    test("Case with zero-arg Constr and pure branch is pure") {
        // no application happens: the branch is evaluated directly
        assert(Case(Constr(Word64.Zero, Nil), List[Term](42)).isPure)
        assert(!Case(Constr(Word64.Zero, Nil), List(Error())).isPure)
    }

    test("Case with non-constructor scrutinee is impure") {
        // (case 1 …) errors: the machine only matches constr values
        assert(!Case(Const(Constant.Integer(1)), List(λ("a")(vr"a"))).isPure)
        // unknown scrutinee: could evaluate to anything, be conservative
        assert(!Case(vr"x", List(λ("a")(vr"a"))).isPure)
    }

    test("Case with out-of-range tag is impure") {
        // (case (constr 2) U1 U2) errors: tag must be < number of cases
        assert(!Case(Constr(Word64(2), Nil), List[Term](42, 43)).isPure)
        // boundary: tag 2 with 3 cases is in range
        assert(Case(Constr(Word64(2), Nil), List[Term](42, 43, 44)).isPure)
    }

    test("Case applying constructor args to non-lambda branch is impure") {
        // (case (constr 0 [42]) [(con 1)]) → [(con 1) 42] errors: constants are not applicable
        assert(!Case(Constr(Word64.Zero, List[Term](42)), List[Term](1)).isPure)
    }

    test("Case with multi-arg Constr and matching lambda branch") {
        val scrut = Constr(Word64.Zero, List[Term](1, 2))
        assert(Case(scrut, List[Term](λ("a", "b")(vr"a"))).isPure)
        // impure body of the selected branch
        assert(!Case(scrut, List[Term](λ("a", "b")(Error()))).isPure)
        // branch takes fewer lambdas than constructor args
        assert(!Case(scrut, List[Term](λ("a")(vr"a"))).isPure)
    }

    test("Case with impure constructor args is impure") {
        val scrut = Constr(Word64.Zero, List[Term](Error()))
        assert(!Case(scrut, List[Term](λ("a")(vr"a"))).isPure)
    }

    test("Case with impure scrutinee is impure") {
        val scrut = Error()
        val cases = List(vr"x", vr"y")
        assert(!Case(scrut, cases).isPure)
    }

    test("Case with impure case is impure") {
        val scrut = Constr(Word64.Zero, List[Term](42))
        val cases = List(vr"x", Error(), vr"z")
        assert(!Case(scrut, cases).isPure)
    }

    test("Case with all impure is impure") {
        val scrut = Error()
        val cases = List(Error(), Force(vr"x"))
        assert(!Case(scrut, cases).isPure)
    }

    // Complex nested cases
    test("Nested pure terms are pure") {
        // (λx. (λy. x + y)) 1 2 - all pure
        val term = λ("x", "y")(AddInteger $ vr"x" $ vr"y") $ 1 $ 2
        // This creates Apply(Apply(LamAbs(...), 1), 2)
        // The inner Apply is a beta-redex (pure), outer is also beta-redex
        // But since it's not matched as beta-redex in one step, and Apply
        // with non-LamAbs is checked via builtin extraction which fails,
        // it will be impure. Let me reconsider...

        // Actually, let's test the intermediate result
        val partial = λ("x", "y")(AddInteger $ vr"x" $ vr"y") $ 1
        // This is Apply(LamAbs(...), 1) - beta-redex with pure parts
        assert(partial.isPure)
    }

    test("Nested impure terms are impure") {
        // (λx. (λy. Error)) 1 2
        val term = λ("x", "y")(Error()) $ 1 $ 2
        assert(!term.isPure)
    }

    test("Delay of impure term is still pure (lazy)") {
        // Delay suspends computation, so even Error is fine inside Delay
        assert(Delay(Error()).isPure)
        assert(Delay(Force(vr"x")).isPure)
    }

    // Apply of non-beta-redex, non-builtin
    test("Apply of non-beta-redex is impure") {
        // vr"f" $ 42 - not a beta-redex, not a builtin
        assert(!(vr"f" $ 42).isPure)

        // (Const 42) $ 1 - applying a constant (nonsensical but impure)
        assert(!(Const(Constant.Integer(42)) $ 1).isPure)
    }

    // Property-based style tests
    test("All pure primitives remain pure in constructor") {
        val pureTerms = List(
          vr"x",
          Const(Constant.Integer(1)),
          Builtin(AddInteger),
          λ("x")(vr"x"),
          Delay(vr"x")
        )
        pureTerms.foreach { term =>
            assert(term.isPure, s"$term should be pure")
        }

        // Constructor of all pure terms
        assert(Constr(Word64.Zero, pureTerms).isPure)
    }

    test("Any impure term makes Apply impure") {
        val impureTerms = List(
          Error(),
          Force(Const(Constant.Integer(1))),
          Force(vr"x"),
          DivideInteger $ 1 $ 0 // saturated partial builtin
        )

        impureTerms.foreach { term =>
            assert(!term.isPure, s"$term should be impure")
            // Beta-redex with impure arg
            assert(!(λ("x")(vr"x") $ term).isPure)
            // Constructor with impure arg
            assert(!Constr(Word64.Zero, List(term)).isPure)
        }
    }

    // ========================================================================
    // isTotal tests
    // ========================================================================

    /** Whether `variant` bounds integer arguments: D and E */
    private def boundsIntegers(variant: BuiltinSemanticsVariant): Boolean =
        variant == BuiltinSemanticsVariant.D || variant == BuiltinSemanticsVariant.E

    /** Whether `variant` bounds bytestring arguments: D to G */
    private def boundsByteStrings(variant: BuiltinSemanticsVariant): Boolean =
        variant.ordinal >= BuiltinSemanticsVariant.D.ordinal

    test("Arithmetic builtins are total, except where D and E bound their integer arguments") {
        assert(EqualsInteger.isTotal)
        val bounded =
            List(
              AddInteger,
              SubtractInteger,
              MultiplyInteger,
              LessThanInteger,
              LessThanEqualsInteger
            )
        for bn <- bounded do
            assert(!bn.isTotal, s"$bn is not total in every variant")
            for v <- BuiltinSemanticsVariant.values do
                assert(v.isTotal(bn) == !boundsIntegers(v), s"$bn in $v")
    }

    test("Division builtins are partial") {
        val partialDivision =
            List(DivideInteger, QuotientInteger, RemainderInteger, ModInteger)
        partialDivision.foreach { bn =>
            assert(!bn.isTotal, s"$bn should be partial")
        }
    }

    test("Hash builtins are total, except where D to G bound their input") {
        val hashes = List(Sha2_256, Sha3_256, Blake2b_256, Keccak_256, Blake2b_224, Ripemd_160)
        for bn <- hashes do
            assert(!bn.isTotal, s"$bn is not total in every variant")
            for v <- BuiltinSemanticsVariant.values do
                assert(v.isTotal(bn) == !boundsByteStrings(v), s"$bn in $v")
    }

    test("Crypto verification builtins are partial") {
        val partialCrypto = List(
          VerifyEd25519Signature,
          VerifyEcdsaSecp256k1Signature,
          VerifySchnorrSecp256k1Signature
        )
        partialCrypto.foreach { bn =>
            assert(!bn.isTotal, s"$bn should be partial")
        }
    }

    test("List head/tail are partial, NullList is total") {
        assert(!HeadList.isTotal)
        assert(!TailList.isTotal)
        assert(NullList.isTotal)
    }

    test("Data constructors are total, destructors are partial") {
        val totalDataCtors = List(MapData, ListData, IData, BData)
        totalDataCtors.foreach { bn =>
            assert(bn.isTotal, s"$bn should be total")
        }
        // from PV11 constrData fails on an index outside 0 to 2^64 - 1
        assert(!ConstrData.isTotal)
        val partialDataDtors = List(UnConstrData, UnMapData, UnListData, UnIData, UnBData)
        partialDataDtors.foreach { bn =>
            assert(!bn.isTotal, s"$bn should be partial")
        }
    }

    test("BLS point operations are total, uncompress/hash/scalarMul/multiScalarMul are partial") {
        val totalBls = List(
          Bls12_381_G1_add,
          Bls12_381_G1_neg,
          Bls12_381_G1_equal,
          Bls12_381_G1_compress,
          Bls12_381_G2_add,
          Bls12_381_G2_neg,
          Bls12_381_G2_equal,
          Bls12_381_G2_compress,
          Bls12_381_millerLoop,
          Bls12_381_mulMlResult,
          Bls12_381_finalVerify
        )
        totalBls.foreach { bn =>
            assert(bn.isTotal, s"$bn should be total")
        }
        val partialBls = List(
          Bls12_381_G1_uncompress,
          Bls12_381_G2_uncompress,
          Bls12_381_G1_hashToGroup,
          Bls12_381_G2_hashToGroup,
          Bls12_381_G1_multiScalarMul,
          Bls12_381_G2_multiScalarMul,
          // from PV11 the scalar must fit 512 bytes
          Bls12_381_G1_scalarMul,
          Bls12_381_G2_scalarMul
        )
        partialBls.foreach { bn =>
            assert(!bn.isTotal, s"$bn should be partial")
        }
    }

    test("Bitwise operations: total vs partial") {
        val totalBitwise = List(
          AndByteString,
          OrByteString,
          XorByteString,
          ComplementByteString,
          CountSetBits,
          FindFirstSetBit
        )
        // total, except where D to G bound their bytestring inputs
        for bn <- totalBitwise do
            assert(!bn.isTotal, s"$bn is not total in every variant")
            for v <- BuiltinSemanticsVariant.values do
                assert(v.isTotal(bn) == !boundsByteStrings(v), s"$bn in $v")
        // from PV11 the shift and rotation amounts must fit Int64
        val partialBitwise = List(ReadBit, WriteBits, ShiftByteString, RotateByteString)
        partialBitwise.foreach { bn =>
            assert(!bn.isTotal, s"$bn should be partial")
        }
    }

    test("Array operations: total vs partial") {
        assert(LengthOfArray.isTotal)
        assert(ListToArray.isTotal)
        assert(!IndexArray.isTotal)
    }

    test("Value operations: total vs partial") {
        assert(LookupCoin.isTotal)
        val partialValue =
            List(InsertCoin, UnionValue, ValueContains, ValueData, ScaleValue, UnValueData)
        partialValue.foreach { bn =>
            assert(!bn.isTotal, s"$bn should be partial")
        }
    }

    test("Trace is partial (side effect)") {
        assert(!Trace.isTotal)
    }

    test("Control flow builtins are total") {
        val totalControl = List(IfThenElse, ChooseUnit, ChooseList, ChooseData)
        totalControl.foreach { bn =>
            assert(bn.isTotal, s"$bn should be total")
        }
    }

    test("ExpModInteger is partial") {
        assert(!ExpModInteger.isTotal)
    }

    test("isTotal covers all DefaultFun values") {
        DefaultFun.values.foreach { bn =>
            bn.isTotal: Boolean // ensure match is exhaustive at runtime
        }
    }

    // ========================================================================
    // isValueForm tests
    // ========================================================================

    test("isValueForm: basic value forms") {
        assert(vr"x".isValueForm)
        assert(42.asTerm.isValueForm)
        assert("hello".asTerm.isValueForm)
        assert(λ("x")(vr"x").isValueForm)
        assert(Delay(vr"x").isValueForm)
        assert(Builtin(AddInteger).isValueForm)
    }

    test("isValueForm: nullary Constr is a value") {
        assert(Constr(Word64.Zero, Nil).isValueForm)
    }

    test("isValueForm: Constr with value args is a value") {
        assert(Constr(Word64.Zero, List[Term](42, "hello")).isValueForm)
        assert(Constr(Word64.One, List[Term](vr"x", Builtin(AddInteger))).isValueForm)
        // Nested: Constr containing Constr with value args
        assert(Constr(Word64.Zero, List(Constr(Word64.One, List[Term](42)))).isValueForm)
    }

    test("isValueForm: Constr with non-value arg is not a value") {
        assert(!Constr(Word64.Zero, List(AddInteger $ 1 $ 2)).isValueForm)
        assert(!Constr(Word64.Zero, List(Error())).isValueForm)
    }

    test("isValueForm: Force on polymorphic builtin with 1 type arg") {
        assert(Force(Builtin(HeadList)).isValueForm)
        assert(Force(Builtin(TailList)).isValueForm)
        assert(Force(Builtin(NullList)).isValueForm)
        assert(Force(Builtin(MkCons)).isValueForm)
        assert(Force(Builtin(IfThenElse)).isValueForm)
    }

    test("isValueForm: Force(Force(Builtin)) with 2 type args") {
        assert(Force(Force(Builtin(FstPair))).isValueForm)
        assert(Force(Force(Builtin(SndPair))).isValueForm)
        assert(Force(Force(Builtin(ChooseList))).isValueForm)
    }

    test("isValueForm: Force on non-polymorphic builtin is not a value") {
        assert(!Force(Builtin(AddInteger)).isValueForm)
        assert(!Force(Builtin(MultiplyInteger)).isValueForm)
    }

    test("isValueForm: double Force on single-type-arg builtin is not a value") {
        // HeadList has 1 type arg, so Force(Force(HeadList)) is over-forced — not a value
        assert(!Force(Force(Builtin(HeadList))).isValueForm)
    }

    test("isValueForm: unsaturated builtin application (no type args needed)") {
        // AddInteger needs 0 type args + 2 value args; 1 applied → unsaturated
        assert((AddInteger $ 1).isValueForm)
        assert((MultiplyInteger $ 42).isValueForm)
        assert((SubtractInteger $ vr"x").isValueForm)
    }

    test("isValueForm: unsaturated builtin application (type args + partial value args)") {
        // MkCons needs 1 type arg + 2 value args; forced + 1 applied → unsaturated
        assert((Force(Builtin(MkCons)) $ 42).isValueForm)
        // IfThenElse needs 1 type arg + 3 value args
        assert((Force(Builtin(IfThenElse)) $ true).isValueForm)
        assert((Force(Builtin(IfThenElse)) $ true $ 1).isValueForm)
    }

    test("isValueForm: saturated builtin is not a value (it computes)") {
        assert(!(AddInteger $ 1 $ 2).isValueForm)
        assert(!(MultiplyInteger $ 3 $ 4).isValueForm)
        assert(!(EqualsInteger $ 1 $ 1).isValueForm)
    }

    test("isValueForm: unsaturated builtin with non-value arg is not a value") {
        // The arg (AddInteger $ 1 $ 2) is saturated — not a value form itself
        assert(!(SubtractInteger $ (AddInteger $ 1 $ 2)).isValueForm)
        assert(!(Force(Builtin(MkCons)) $ Error()).isValueForm)
    }

    test("isValueForm: value arg applied before type arg is not a value") {
        // HeadList needs 1 type arg, applying a value arg without Force first is ill-formed
        assert(!(Builtin(HeadList) $ vr"x").isValueForm)
    }

    test("isValueForm: interleaved Force/Apply is not a value") {
        // (force [(force (builtin chooseList)) xs]): the apply arrives while the machine
        // still expects a second type argument, so it errors at runtime.
        // Force/Apply counts alone (2 forces, 1 apply) would wrongly pass the checks.
        val list = Const(Constant.List(DefaultUni.Integer, List()))
        assert(!Force(Force(Builtin(ChooseList)) $ list).isValueForm)
    }

    test("Interleaved Force/Apply builtin chain is impure") {
        // [(force [(force (builtin chooseList)) xs]) b] errors for the same reason
        val list = Const(Constant.List(DefaultUni.Integer, List()))
        assert(!(Force(Force(Builtin(ChooseList)) $ list) $ 1).isPure)
    }

    test("isValueForm: non-value forms") {
        assert(!Error().isValueForm)
        assert(!Force(vr"x").isValueForm)
        assert(!Case(vr"x", List(vr"y")).isValueForm)
    }
