package scalus.verify.uplcblaster

import org.scalatest.funsuite.AnyFunSuite
import scalus.*
import scalus.cardano.onchain.plutus.prelude
import scalus.cardano.onchain.plutus.prelude.{require, Math}
import scalus.cardano.onchain.plutus.v1.{PubKeyHash, Value}
import scalus.compiler.{Compile, UplcRepr, UplcRepresentation}
import scalus.compiler.sir.{AnnotationsDecl, SIR, SIRBuiltins, SIRType, TargetLoweringBackend}
import scalus.compiler.sir.lowering.{PrimitiveRepresentation, ProductCaseClassRepresentation, SumCaseClassRepresentation}
import scalus.uplc.{Constant, DefaultUni, PlutusV3, Term}
import scalus.uplc.Term.asTerm
import scalus.uplc.builtin.{BuiltinPair, Builtins, ByteString, Data, FromData, ToData}
import scalus.uplc.builtin.Data.toData
import scalus.uplc.eval.{PlutusVM, Result}
import scalus.verify.*
import scalus.verify.Props.*
import scalus.verify.lean.{Directories, LeanServer}
import scalus.verify.lean.LeanServer.{Progress, Reached, Started}

import java.nio.file.Files
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

case class BlasterPair(a: BigInt, b: BigInt) derives FromData, ToData

@Compile
object BlasterPair

case class BlasterOwner(key: ByteString) derives FromData, ToData

@Compile
object BlasterOwner

case class BlasterOwned(owner: BlasterOwner, amount: BigInt) derives FromData, ToData

@Compile
object BlasterOwned

enum BlasterShape derives FromData, ToData:
    case Circle(r: BigInt)
    case Rect(w: BigInt, h: BigInt)

@Compile
object BlasterShape

case class BlasterPairs(entries: prelude.List[(ByteString, BigInt)]) derives FromData, ToData

@Compile
object BlasterPairs

/** A FromData of its own, which would read other Data than the compiler's representation. */
@Compile
object BlasterPairReader {
    val firstOnly: FromData[BlasterPair] = (d: Data) => BlasterPair(Builtins.unIData(d), BigInt(0))
    val noneOf: FromData[BlasterPairs] = (d: Data) => BlasterPairs(prelude.List.Nil)
}

/** A variable over the Data encodings of BlasterPair, as an alias. */
type BlasterPairData = BlasterPair @UplcRepr(UplcRepresentation.Data)

enum BlasterTree derives FromData, ToData:
    case Leaf
    case Node(left: BlasterTree, right: BlasterTree)

@Compile
object BlasterTree

class UplcBlasterTest extends AnyFunSuite with LeanProofsSuite {
    import proofs.*

    private given PlutusVM = PlutusVM.makePlutusV3VM()

    private val div10 = FunctionDef.named("div10", (x: BigInt) => BigInt(10) / x)

    private val makePair =
        FunctionDef.named("makePair", (a: BigInt, b: BigInt) => BlasterPair(a, b))
    private val sum = FunctionDef.named("sum", (p: BlasterPair) => p.a + p.b)
    private val shift = FunctionDef.named("shift", (p: BlasterPair, n: BigInt) => p.a + n)
    private val area = FunctionDef.named(
      "area",
      (s: BlasterShape) =>
          s match
              case BlasterShape.Circle(r)  => r
              case BlasterShape.Rect(w, h) => w * h
    )

    private def lowered(prop: Prop, functions: FunctionTable): UplcBlaster.Lowered =
        UplcBlaster.lower(prop, functions) match
            case Right(lowered) => lowered
            case Left(reason)   => fail(reason)

    /** The two binders of a two-value `forAll` and its body. */
    private def split2(prop: Prop): (PropExpr.Ident[?], PropExpr.Ident[?], Prop) = prop match
        case Prop.Forall(x, Prop.Forall(y, body)) => (x, y, body)
        case other => fail(s"expected two universal quantifiers, got $other")

    test("proves an addition identity through compiled UPLC and Lean Blaster") {
        proven(forAll[BigInt](x => x + BigInt(0) == x), budget = 40)
    }

    test("proves that addition is commutative and associative") {
        proven(forAll[BigInt, BigInt]((x, y) => x + y == y + x), budget = 40)
        proven(
          forAll[BigInt, BigInt, BigInt]((x, y, z) => (x + y) + z == x + (y + z)),
          budget = 60
        )
    }

    test("proves that min is a lower bound and min + max is the sum") {
        proven(
          forAll[BigInt, BigInt]((x, y) => Math.min(x, y) <= x && Math.min(x, y) <= y),
          budget = 100
        )
        proven(
          forAll[BigInt, BigInt]((x, y) => Math.min(x, y) + Math.max(x, y) == x + y),
          budget = 100
        )
    }

    test("quantifies over Boolean values") {
        proven(
          forAll[Boolean, BigInt]((flag, x) =>
              if flag then Math.max(x, BigInt(0)) >= BigInt(0)
              else Math.min(x, BigInt(0)) <= BigInt(0)
          ),
          budget = 60
        )
    }

    test("proves existential statements and explicit witnesses") {
        val searched = forAll[BigInt](x => exists[BigInt](y => y == x + BigInt(1)))
        val loweredSearch = lowered(searched, FunctionTable.empty)
        loweredSearch.body match
            case UplcBlaster.LeafFormula.Forall(
                  List(0),
                  UplcBlaster.LeafFormula.Exists(
                    List(1),
                    UplcBlaster.LeafFormula.Test(0)
                  )
                ) =>
            case other => fail(s"expected ∀ x. ∃ y. test, got $other")
        assert(loweredSearch.leafBinders == Vector(List(0, 1)))
        val rendered = Files.createTempDirectory("scalus-exists-check-")
        try
            val source = Files.readString(UplcBlaster.writeCheck(loweredSearch, 60, rendered))
            assert(source.contains("¬ (∀"), source)
            assert(!source.contains("∃"), source)
        finally Directories.remove(rendered)
        proven(searched, budget = 60)

        val supplied = forAll[BigInt](x => existsLet(x + BigInt(1))(y => y > x))
        val loweredWitness = lowered(supplied, FunctionTable.empty)
        assert(loweredWitness.binders.size == 1)
        assert(loweredWitness.leafBinders == Vector(List(0)))
        proven(supplied, budget = 60)

        // A witness is applied strictly, even when the body does not use it.
        refuted(existsLet(BigInt(1) / BigInt(0))(_ => true), budget = 20)

        // A leaf outside an existential's scope takes no value for its binder.
        val splitScope = Prop(true) || exists[BigInt](_ => false)
        val loweredScope = lowered(splitScope, FunctionTable.empty)
        assert(loweredScope.leafBinders == Vector(Nil, List(0)))
        proven(splitScope, budget = 20)

        // There is no finite counterexample that CEK replay can use to check every witness.
        verify(exists[BigInt](x => x != x), 20, Nil) match
            case (_, _, VerificationResult.Inconclusive(reason)) =>
                assert(reason.contains("establish that no witness exists"), reason)
            case (_, _, other) =>
                fail(s"expected an inconclusive existential refutation, got $other")
    }

    test("a statement that asks for a witness is not refuted by one assignment") {
        def searches(prop: Prop): Boolean = lowered(prop, FunctionTable.empty).hasExistential
        // A quantifier asks for a witness by its position: an `exists` where the statement is
        // read as stated, a `forAll` under a negation or in a premise.
        assert(!searches(forAll[BigInt](n => n == n)))
        assert(searches(exists[BigInt](n => n == n)))
        assert(searches(!forAll[BigInt](n => n != BigInt(2))))
        assert(searches(forAll[BigInt](n => n != BigInt(2)) ==>: Prop(false)))
        assert(!searches(!exists[BigInt](n => n != n)))
        assert(!searches(exists[BigInt](n => n != n) ==>: Prop(false)))
        assert(searches(forAll[BigInt](n => n == n) <=> Prop(true)))
        assert(!searches(!(!forAll[BigInt](n => n == n))))

        // True, with the witness 2, which Lean does not find at a budget no run finishes in.
        // The value a replay would take for `n` shows nothing about the others.
        val squareRoot = !forAll[BigInt](n => n * n != BigInt(4))
        verify(squareRoot, 3, Nil) match
            case (_, _, VerificationResult.Inconclusive(reason)) =>
                assert(reason.contains("establish that no witness exists"), reason)
            case (_, _, other) => fail(s"expected an inconclusive result, got $other")
        proven(squareRoot, budget = 60)

        // A negated `exists` ranges over every value, so one of them refutes it.
        val counterexample = refuted(!exists[BigInt](n => n * n == BigInt(4)), budget = 60)
        assert(counterexample.size == 1, counterexample)
        assert(
          counterexample.values.map(integer).forall(n => n * n == BigInt(4)),
          counterexample
        )
    }

    test("a false property of min is refuted with a replayed counterexample") {
        val prop = forAll[BigInt, BigInt]((x, y) => Math.min(x, y) == x)
        val (x, y, _) = split2(prop)
        val counterexample = refuted(prop, budget = 60)
        assert(counterexample.keySet == Set(x.name, y.name))
        assert(integer(counterexample(x.name)) > integer(counterexample(y.name)), counterexample)
    }

    test("proves connectives over separately compiled tests, with each test read by polarity") {
        val implication =
            forAll[BigInt, BigInt]((x, y) => (x <= y) ==>: (Math.min(x, y) == x))
        assert(lowered(implication, FunctionTable.empty).leaves.size == 2)
        proven(implication, budget = 60)
        proven(
          forAll[BigInt, BigInt]((x, y) => (x <= y) <=> (Math.min(x, y) == x)),
          budget = 60
        )
        proven(
          forAll[BigInt, BigInt]((x, y) => !Prop(x <= y) ==>: (Math.min(x, y) == y)),
          budget = 60
        )
        proven(
          forAll[BigInt, BigInt]((x, y) => Prop(x <= y) || Prop(Math.min(x, y) == y)),
          budget = 60
        )

        val wrong = forAll[BigInt, BigInt]((x, y) => (x <= y) ==>: (Math.min(x, y) == y))
        // println(s"wrong: $wrong")
        val (x, y, _) = split2(wrong)
        val counterexample = refuted(wrong, budget = 60)
        // println(s"counterexample: $counterexample")
        assert(integer(counterexample(x.name)) < integer(counterexample(y.name)), counterexample)
    }

    test("a falsification caused by too small a budget is reported as spurious") {
        verify(forAll[BigInt, BigInt]((x, y) => Math.min(x, y) <= x), 3, Nil) match
            case (_, _, VerificationResult.Inconclusive(reason)) =>
                assert(reason.contains("spurious"), reason)
                // Lean's machine counted the steps of the counterexample: the budget is at fault.
                assert(reason.contains("a test needs more than 3 steps"), reason)
                assert(reason.contains("On Lean's machine it holds there from"), reason)
            case (_, _, other) => fail(s"expected an inconclusive result, got $other")
    }

    test("a counterexample that takes a hash for what it is not is not laid to the budget") {
        // The statement is false: some bytes hash to some image. But Lean's library declares the
        // hash opaque, so the solver's counterexample has an image it takes for the hash of its
        // bytes, which the real hash is not. On those values the statement holds, on the Scalus
        // CEK and on Lean's machine alike, within the budget: more steps would change nothing.
        val reason = inconclusive(
          forAll[ByteString, ByteString]((bytes, image) =>
              !Prop(Builtins.sha3_256(bytes) == image)
          ),
          100,
          2.minutes
        )
        assert(reason.contains("is spurious"), reason)
        assert(reason.contains("they do not show what Lean found"), reason)
        assert(reason.contains("The programs apply sha3_256"), reason)
        assert(!reason.contains("needs more than"), reason)
    }

    test("closed statements, equality and denotes") {
        proven(equal(BigInt(2) + BigInt(3), BigInt(5)), budget = 40)
        proven(denotes(BigInt(7) / BigInt(2)), budget = 40)
        refuted(denotes(BigInt(7) / BigInt(0)), budget = 40)
    }

    test("a closed statement is decided by evaluation, one with variables by Blaster") {
        assert(proven(denotes(BigInt(7) / BigInt(2)), budget = 40) == ProofKind.LeanNative)
        assert(
          proven(forAll[BigInt](x => denotes(x + BigInt(1))), budget = 40) == ProofKind.Blaster
        )
    }

    test("proves that a program fails, apart from a budget that runs out") {
        proven(!denotes(BigInt(7) / BigInt(0)), budget = 40)
        refuted(!denotes(BigInt(7) / BigInt(2)), budget = 40)
        verify(!denotes(BigInt(7) / BigInt(0)), 2, Nil) match
            case (_, _, VerificationResult.Inconclusive(reason)) =>
                assert(reason.contains("spurious"), reason)
            case (_, _, other) => fail(s"expected an inconclusive result, got $other")
    }

    test("a runtime check in an expression is part of its program") {
        // `require(...)` is a statement whose value nothing uses. It must not be dropped as an
        // unused definition: the expression fails where the check does.
        val checked = forAll[BigInt](x => denotes { require(x >= BigInt(0)); x * BigInt(2) })
        val program = lowered(checked, FunctionTable.empty).leaves.head
        assert((program $ BigInt(3).asTerm).term.evaluateDebug.isSuccess)
        assert((program $ BigInt(-1).asTerm).term.evaluateDebug.isFailure)

        val x = checked match
            case Prop.Forall(x, _) => x
            case other             => fail(s"expected a universal proposition, got $other")
        assert(integer(refuted(checked, budget = 80)(x.name)) < 0)
        proven(
          forAll[BigInt](x =>
              (x < BigInt(0)) ==>: !denotes { require(x >= BigInt(0)); x * BigInt(2) }
          ),
          budget = 80
        )
        proven(
          forAll[BigInt](x =>
              (x >= BigInt(0)) ==>: denotes { require(x >= BigInt(0)); x * BigInt(2) }
          ),
          budget = 80
        )
    }

    test("a failing test does not hold, so its negation does") {
        proven(!Prop(BigInt(7) / BigInt(0) > BigInt(0)), budget = 40)
    }

    test("denotes in a premise restricts a statement to the inputs where a program returns") {
        proven(forAll[BigInt](x => denotes(BigInt(10) / x) ==>: (x != BigInt(0))), budget = 40)

        val positive = forAll[BigInt](x => denotes(BigInt(10) / x) ==>: (x > BigInt(0)))
        val x = positive match
            case Prop.Forall(x, _) => x
            case other             => fail(s"expected a universal proposition, got $other")
        val counterexample = refuted(positive, budget = 40)
        assert(integer(counterexample(x.name)) < 0, counterexample)
    }

    test("requires a positive symbolic execution budget") {
        // No Lean is asked for: a tactic takes its server when it runs a check.
        assertThrows[IllegalArgumentException](UplcBlaster(Budget.LeanSteps(0), lean))
        assert(UplcBlaster(Budget.Auto, lean).budget == Budget.Auto)
    }

    test("lowers a universal prefix and a Boolean body to one n-argument UPLC predicate") {
        val annotations = AnnotationsDecl.empty
        val xName = "x"
        val yName = "y"
        val xVar = SIR.Var(xName, SIRType.Integer, annotations)
        val yVar = SIR.Var(yName, SIRType.Integer, annotations)
        val lessThanX = SIR.Apply(
          SIRBuiltins.lessThanInteger,
          xVar,
          SIRType.Fun(SIRType.Integer, SIRType.Boolean),
          annotations
        )
        val body = SIR.Apply(lessThanX, yVar, SIRType.Boolean, annotations)
        val prop = Prop.Forall(
          PropExpr.Ident[BigInt](xName, 1, SIRType.Integer),
          Prop.Forall(
            PropExpr.Ident[BigInt](yName, 2, SIRType.Integer),
            Prop.Bool(PropExpr.SIRExpr(body))
          )
        )

        val lower = lowered(prop, FunctionTable.empty)
        assert(
          lower.body == UplcBlaster.LeafFormula.Forall(
            List(0),
            UplcBlaster.LeafFormula.Forall(List(1), UplcBlaster.LeafFormula.Test(0))
          )
        )
        val applied = lower.leaves.head $ BigInt(1).asTerm $ BigInt(2).asTerm
        applied.term.evaluateDebug match
            case success: Result.Success => assert(success.term == Term.Const(Constant.Bool(true)))
            case failure: Result.Failure => fail(failure.exception)
    }

    test("links a registered function into the UPLC predicate and proves it") {
        val clamp = FunctionDef(Math.clamp)
        val prop = forAll[BigInt](x => Math.clamp(x, x, x) == x)

        val applied = lowered(prop, FunctionTable(clamp)).leaves.head $ BigInt(7).asTerm
        applied.term.evaluateDebug match
            case success: Result.Success => assert(success.term == Term.Const(Constant.Bool(true)))
            case failure: Result.Failure => fail(failure.exception)

        proven(prop, 80, clamp)
    }

    test("compiles an unregistered @Compile function together with the test") {
        proven(forAll[BigInt](x => Math.clamp(x, x, x) == x), budget = 80)
    }

    test("proves a total call of a registered function") {
        val increment = FunctionDef.named("increment", (x: BigInt) => x + BigInt(1))
        proven(callRef(increment.ref, BigInt(41))(r => r == BigInt(42)), 40, increment)
    }

    test("a partial call claims its continuation only when the function returns") {
        val partial = forAll[BigInt](x => whenReturns(div10, x)(r => x != BigInt(0)))
        lowered(partial, FunctionTable(div10)).body match
            case UplcBlaster.LeafFormula.Forall(
                  List(0),
                  UplcBlaster.LeafFormula.Implies(
                    UplcBlaster.LeafFormula.Denotes(0),
                    UplcBlaster.LeafFormula.Test(1)
                  )
                ) =>
            case other => fail(s"expected denotes(div10(x)) ==>: call(div10, x), got $other")
        proven(partial, 60, div10)

        // The total call also claims that div10 returns, which it does not at 0.
        val total = forAll[BigInt](x => call(div10, x)(r => x != BigInt(0)))
        val x = total match
            case Prop.Forall(x, _) => x
            case other             => fail(s"expected a universal proposition, got $other")
        val counterexample = refuted(total, 60, div10)
        assert(integer(counterexample(x.name)) == 0, counterexample)

        // negative control: where div10 returns, its result is checked
        refuted(forAll[BigInt](x => whenReturns(div10, x)(r => r > BigInt(0))), 60, div10)

        // A call that fails satisfies any continuation.
        assert(
          proven(whenReturns(div10, BigInt(0))(r => r == BigInt(42)), 60, div10) ==
              ProofKind.LeanNative
        )
        refuted(call(div10, BigInt(0))(r => r == BigInt(42)), 60, div10)
    }

    test("quantifies over Data, and reads a Data counterexample back") {
        proven(forAll[Data](d => equal(d, d)), budget = 40)
        proven(forAll[BigInt](x => equal(Builtins.unIData(Builtins.iData(x)), x)), budget = 40)
        proven(
          forAll[Data](d =>
              denotes(Builtins.unIData(d)) ==>: equal(Builtins.iData(Builtins.unIData(d)), d)
          ),
          budget = 60
        )

        // negative control: an I value can hold a negative integer
        val nonNegative =
            forAll[Data](d => denotes(Builtins.unIData(d)) ==>: (Builtins.unIData(d) >= BigInt(0)))
        val d = nonNegative match
            case Prop.Forall(d, _) => d
            case other             => fail(s"expected a universal proposition, got $other")
        refuted(nonNegative, budget = 60)(d.name) match
            case Constant.Data(Data.I(value)) => assert(value < 0, value)
            case other                        => fail(s"expected an I value, got $other")

        // A counterexample that nests: a list with an element.
        val empty = forAll[Data](d =>
            denotes(Builtins.nullList(Builtins.unListData(d))) ==>:
                Builtins.nullList(Builtins.unListData(d))
        )
        val list = empty match
            case Prop.Forall(list, _) => list
            case other                => fail(s"expected a universal proposition, got $other")
        refuted(empty, budget = 60)(list.name) match
            case Constant.Data(Data.List(values)) => assert(!values.isEmpty, values)
            case other                            => fail(s"expected a List value, got $other")
    }

    test("calls take and return Data") {
        val wrap = FunctionDef.named("wrap", (x: BigInt) => Builtins.iData(x))
        val unwrap = FunctionDef.named("unwrap", (d: Data) => Builtins.unIData(d))
        proven(forAll[BigInt](x => callRef(wrap.ref, x)(r => r == Builtins.iData(x))), 60, wrap)
        proven(forAll[Data](d => whenReturns(unwrap, d)(r => Builtins.iData(r) == d)), 60, unwrap)
        // negative control: unwrap does not return on every Data value
        refuted(forAll[Data](d => call(unwrap, d)(r => Builtins.iData(r) == d)), 60, unwrap)
        assert(
          proven(callRef(wrap.ref, BigInt(3))(r => r == Data.I(BigInt(3))), 60, wrap) ==
              ProofKind.LeanNative
        )
    }

    test("a compiled function records how its program takes its arguments and returns") {
        import PrimitiveRepresentation.Constant
        import ProductCaseClassRepresentation.ProdDataList
        import SumCaseClassRepresentation.DataConstr
        def signature(function: FunctionDef[?, ?]) = function.get(Representation.UplcSignature)
        // A plain case class travels as a builtin list of its fields, an enum as Data.
        assert(signature(sum) == Some(UplcSignature.Represented(List(ProdDataList), Constant)))
        assert(
          signature(makePair) ==
              Some(UplcSignature.Represented(List(Constant, Constant), ProdDataList))
        )
        assert(signature(area) == Some(UplcSignature.Represented(List(DataConstr), Constant)))
    }

    test("a function compiled with another lowering backend is not linked into the tests") {
        val options =
            UplcBlaster.options.copy(targetLoweringBackend =
                TargetLoweringBackend.SumOfProductsLowering
            )
        val increment = FunctionDef.fromCompiled(
          FunctionDef.synthetic[BigInt, BigInt]("increment"),
          PlutusV3.compile((x: BigInt) => x + BigInt(1))(using options)
        )
        val lowered = UplcBlaster.lower(
          forAll[BigInt](x => callRef(increment.ref, x)(r => r > x)),
          FunctionTable(increment)
        )
        assert(lowered.left.exists(_.contains("SumOfProductsLowering")), lowered)
    }

    test("the SIR of a compiled function is the SIR after the passes of its options") {
        val negated = scalus.compiler.compile((x: BigInt) => -x)
        val pass = scalus.compiler.sir.SirPass("negate")(_ => negated)
        val function = FunctionDef.fromCompiled(
          FunctionDef.synthetic[BigInt, BigInt]("passed"),
          PlutusV3.compile((x: BigInt) => x + BigInt(1))(using
            UplcBlaster.options.copy(sirPasses = Seq(pass))
          )
        )
        assert(function(Representation.Sir) == negated)
    }

    test("a function with only a UPLC program is called with values of one form only") {
        // Without SIR there is no declared type, so the tests cannot know how its program takes a
        // case class: `Circle(r)` alone would be passed as a list of fields, not as the enum.
        val areaProgram = FunctionDef
            .synthetic[BlasterShape, BigInt]("areaProgram")
            .withRepresentation(Representation.Uplc, area(Representation.Uplc))
        val shaped = UplcBlaster.lower(
          forAll[BigInt](r => callRef(areaProgram.ref, BlasterShape.Circle(r))(x => x == r)),
          FunctionTable(areaProgram)
        )
        assert(shaped.left.exists(_.contains("has no SIR")), shaped)
        assert(shaped.left.exists(_.contains("BigInt, Boolean, ByteString, String and Data")))

        // A string has one form, whatever its static type.
        val exclaimProgram = FunctionDef
            .synthetic[String, String]("exclaimProgram")
            .withRepresentation(
              Representation.Uplc,
              PlutusV3
                  .compile((s: String) => Builtins.appendString(s, "!"))(using
                    UplcBlaster.options
                  )
                  .program
            )
        val exclaimed = UplcBlaster.lower(
          forAll[String](s => callRef(exclaimProgram.ref, s)(r => r != s)),
          FunctionTable(exclaimProgram)
        )
        assert(exclaimed.isRight, exclaimed)

        val incrementProgram = FunctionDef
            .synthetic[BigInt, BigInt]("incrementProgram")
            .withRepresentation(
              Representation.Uplc,
              PlutusV3.compile((x: BigInt) => x + BigInt(1))(using UplcBlaster.options).program
            )
        val lowered = UplcBlaster.lower(
          forAll[BigInt](x => callRef(incrementProgram.ref, x)(r => r > x)),
          FunctionTable(incrementProgram)
        )
        assert(lowered.isRight, lowered)
    }

    test("calls take and return case classes, each in its own representation") {
        proven(
          forAll[BigInt, BigInt]((a, b) =>
              callRef(makePair.ref, (a, b))(p => p.a == a && p.b == b)
          ),
          240,
          makePair
        )
        proven(
          forAll[BigInt, BigInt]((a, b) => callRef(sum.ref, BlasterPair(a, b))(r => r == a + b)),
          240,
          sum
        )
        // An enum's constructor is passed as the enum.
        proven(
          forAll[BigInt](r => callRef(area.ref, BlasterShape.Circle(r))(x => x == r)),
          240,
          area
        )
        // One function's result is another's argument.
        proven(
          forAll[BigInt, BigInt]((a, b) =>
              callRef(makePair.ref, (a, b))(p => callRef(sum.ref, p)(r => r == a + b))
          ),
          400,
          makePair,
          sum
        )
        // negative control
        refuted(
          forAll[BigInt, BigInt]((a, b) => callRef(sum.ref, BlasterPair(a, b))(r => r == a)),
          240,
          sum
        )
        // A function of one parameter whose type is a pair takes the whole pair.
        val first = FunctionDef.named("first", (pair: (BigInt, BigInt)) => pair._1)
        proven(callRef(first.ref, (BigInt(1), BigInt(2)))(r => r == BigInt(1)), 240, first)
    }

    test("denotes of a case class, and decoding one from Data") {
        proven(forAll[BigInt](x => denotes(BlasterPair(x, x))), budget = 40)
        refuted(forAll[Data](d => denotes(d.to[BlasterPair])), budget = 160)
    }

    test("quantifies over byte strings, and reads a byte string counterexample back") {
        proven(
          forAll[ByteString](b => Builtins.lengthOfByteString(b) >= BigInt(0)),
          budget = 40
        )
        proven(
          forAll[ByteString, ByteString]((a, b) =>
              Builtins.lengthOfByteString(Builtins.appendByteString(a, b)) ==
                  Builtins.lengthOfByteString(a) + Builtins.lengthOfByteString(b)
          ),
          budget = 60
        )
        // negative control: a byte string need not be empty
        val empty = forAll[ByteString](b => Builtins.lengthOfByteString(b) == BigInt(0))
        val b = empty match
            case Prop.Forall(b, _) => b
            case other             => fail(s"expected a universal proposition, got $other")
        refuted(empty, budget = 40)(b.name) match
            case Constant.ByteString(bytes) => assert(bytes.size > 0, bytes)
            case other                      => fail(s"expected a byte string, got $other")
    }

    test("quantifies over strings, and reads a string counterexample back") {
        proven(forAll[String](s => Builtins.appendString(s, "") == s), budget = 40)
        proven(
          forAll[String, String, String]((a, b, c) =>
              Builtins.appendString(Builtins.appendString(a, b), c) ==
                  Builtins.appendString(a, Builtins.appendString(b, c))
          ),
          budget = 60
        )
        // negative control: appending strings does not commute
        val commutes = forAll[String, String]((a, b) =>
            Builtins.appendString(a, b) == Builtins.appendString(b, a)
        )
        val (a, b, _) = split2(commutes)
        val counterexample = refuted(commutes, budget = 40)
        (counterexample(a.name), counterexample(b.name)) match
            case (Constant.String(x), Constant.String(y)) => assert(x + y != y + x, counterexample)
            case other => fail(s"expected two strings, got $other")
    }

    test("a statement that applies the UTF-8 builtins to values of variables is refused") {
        // No Lean here. Blaster cannot translate them today (`BitVec`), and where it can, the
        // solver's characters would decide the statement (input-output-hk/Lean-blaster#389).
        UplcBlaster.lower(
          forAll[String](s => Builtins.decodeUtf8(Builtins.encodeUtf8(s)) == s),
          FunctionTable.empty
        ) match
            case Left(reason) =>
                assert(reason.contains("encodeUtf8 and decodeUtf8"), reason)
                assert(reason.contains("Lean-blaster#389"), reason)
            case Right(goal) => fail(s"expected the statement to be refused, got $goal")
        // A closed statement is evaluated by Lean, and may apply them.
        assert(
          UplcBlaster
              .lower(
                Prop(Builtins.lengthOfByteString(Builtins.encodeUtf8("\u00e9")) == BigInt(2)),
                FunctionTable.empty
              )
              .isRight
        )
    }

    test("equal compares byte strings and strings") {
        proven(
          forAll[ByteString](b => equal(Builtins.appendByteString(b, ByteString.empty), b)),
          budget = 40
        )
        proven(forAll[String](s => equal(Builtins.appendString("", s), s)), budget = 40)
        // negative control: two strings need not be equal
        refuted(forAll[String, String]((a, b) => equal(a, b)), budget = 40)
    }

    test("quantifies over pairs, and reads a pair counterexample back") {
        // A pair, a Scala tuple or the builtin pair of UPLC, is a case class of two fields: one
        // Lean variable for each component, of the component's type.
        def binders(prop: Prop) = lowered(prop, FunctionTable.empty).binders
        val tuple = forAll[(BigInt, ByteString)](p =>
            Builtins.lengthOfByteString(Builtins.appendByteString(p._2, p._2)) ==
                Builtins.lengthOfByteString(p._2) * BigInt(2)
        )
        assert(binders(tuple).map(_.tp) == List(SIRType.Integer, SIRType.ByteString))
        // Building the tuple from its components and taking them apart costs steps: this one
        // needs 106.
        proven(tuple, budget = 160)
        proven(
          forAll[(BigInt, BigInt)](p => Math.min(p._1, p._2) <= Math.max(p._1, p._2)),
          budget = 240
        )
        // negative control: the first component need not be the smaller
        val ordered = forAll[(BigInt, BigInt)](p => p._1 <= p._2)
        val counterexample = refuted(ordered, budget = 160)
        binders(ordered).map(b => counterexample.get(b.name)) match
            case List(Some(first), Some(second)) =>
                assert(integer(first) > integer(second), counterexample)
            case _ => fail(s"expected the two components, got $counterexample")

        // The builtin pair of two Data, which a Data.Map's entries are.
        val builtin = forAll[BuiltinPair[Data, Data]](p =>
            equal(Builtins.fstPair(Builtins.mkPairData(p.fst, p.snd)), p.fst)
        )
        assert(binders(builtin).size == 2, binders(builtin))
        proven(builtin, budget = 200)
        // negative control: the two components need not be equal
        val same = forAll[BuiltinPair[Data, Data]](p => equal(p.fst, p.snd))
        val pair = refuted(same, budget = 200)
        binders(same).map(b => pair.get(b.name)) match
            case List(Some(Constant.Data(first)), Some(Constant.Data(second))) =>
                assert(first != second, pair)
            case _ => fail(s"expected two Data components, got $pair")
    }

    test("Blaster's valid verdict in a document with an error is no proof") {
        // No Lean here. Lean's server goes on after a failed command, so the document can hold
        // an error next to Blaster's verdict on a goal the failed command left wrong.
        val goal = lowered(
          forAll[ByteString](b => Builtins.lengthOfByteString(b) >= BigInt(0)),
          FunctionTable.empty
        )
        val valid = "✅ Valid"
        assert(
          UplcBlaster
              .verdict(goal, 40, errors = false, valid)
              .isInstanceOf[VerificationResult.Proven]
        )
        UplcBlaster.verdict(goal, 40, errors = true, s"unknown identifier 'program'\n$valid") match
            case VerificationResult.Failed(reason) =>
                assert(reason.contains("Lean reported an error"), reason)
            case other => fail(s"expected a failed result, got $other")
    }

    /** The values of a refutation's counterexample, in binder order. */
    private def refutedWith(result: VerificationResult): List[Constant] = result match
        case VerificationResult.Refuted(proof) =>
            proof.artifact.asInstanceOf[UplcBlaster.Artifact].counterexample.map(_._2)
        case other => fail(s"expected a refutation, got $other")

    test("a byte string's characters above 255 in a counterexample are read as unused bytes") {
        // No Lean here: what the tactic makes of Lean's output, on the Scalus CEK.
        val goal = lowered(
          forAll[ByteString](b => Builtins.lengthOfByteString(b) == BigInt(0)),
          FunctionTable.empty
        )
        def falsified(value: String): VerificationResult =
            UplcBlaster.verdict(
              goal,
              40,
              errors = true,
              s"❌ Falsified\nCounterexample:\n - x0: $value"
            )
        val bytes = "PlutusCore.ByteString.ByteString.mk"
        // a byte string, replayed
        assert(
          refutedWith(falsified(s"""($bytes "A")""")) ==
              List(Constant.ByteString(ByteString.fromString("A")))
        )
        // Lean's model stores a byte string as a string, so the solver's byte strings have
        // characters above 255. Each is read as one of the highest bytes the counterexample does
        // not use, in the order of the characters, the same one wherever it is, and the replay
        // decides.
        assert(
          refutedWith(falsified(s"""($bytes "A\\u{100}\\u{100}\\u{101}")""")) ==
              List(Constant.ByteString(ByteString.fromArray(Array[Byte](0x41, -2, -2, -1))))
        )
        // So a byte read so stays above the bytes in use, as the solver's character is, and
        // ordering byte strings sees what the solver saw: here `a` is above `b`.
        val ordered = lowered(
          forAll[ByteString, ByteString]((a, b) =>
              b == ByteString.empty || Builtins.lessThanByteString(a, b)
          ),
          FunctionTable.empty
        )
        val pair = UplcBlaster.verdict(
          ordered,
          40,
          errors = true,
          s"❌ Falsified\nCounterexample:\n - x0: ($bytes \"\\u{100}\")\n - x1: ($bytes \"A\")"
        )
        assert(
          refutedWith(pair) == List(
            Constant.ByteString(ByteString.fromArray(Array[Byte](-1))),
            Constant.ByteString(ByteString.fromString("A"))
          )
        )
        // With more of them than there are unused bytes, none is renamed: the value is one of the
        // model only, and shows nothing about byte strings.
        val crowded = (0x100 to 0x200).map(codePoint => f"\\u{$codePoint%x}").mkString
        falsified(s"""($bytes "$crowded")""") match
            case VerificationResult.Inconclusive(reason) =>
                assert(reason.contains("no value of its variable's type"), reason)
                assert(reason.contains("U+100"), reason)
            case other => fail(s"expected an inconclusive result, got $other")
        // output that is not understood is a failure of the tool, not a result about the statement
        falsified("42") match
            case VerificationResult.Failed(reason) =>
                assert(reason.contains("cannot read Lean's counterexample"), reason)
            case other => fail(s"expected a failed result, got $other")
    }

    test("a string counterexample's surrogates are read as unused characters, and it is kept") {
        // No Lean here. The solver's strings have the code points of surrogates, which are no
        // characters of a Plutus string: two of them are two such characters, not one pair.
        val goal = lowered(forAll[String](s => s == "" || s == "\uE000"), FunctionTable.empty)
        def falsified(value: String): VerificationResult =
            UplcBlaster.verdict(
              goal,
              40,
              errors = true,
              s"❌ Falsified\nCounterexample:\n - x0: $value"
            )
        val text = "A\u00e9\"\uD83D\uDE00"
        val refutation = falsified("\"A\\u{e9}\"\"\\u{1f600}\"") match
            case refuted @ VerificationResult.Refuted(proof) =>
                val artifact = proof.artifact.asInstanceOf[UplcBlaster.Artifact]
                assert(artifact.counterexample.map(_._2) == List(Constant.String(text)), artifact)
                refuted
            case other => fail(s"expected a refutation, got $other")
        // What is kept of the refutation is the string, and is a refutation again when taken.
        val kept = UplcBlaster.kept(goal, refutation).getOrElse(fail("nothing is kept"))
        assert(kept.counterexample.values.toList == List("\"A\u00e9\\\"\uD83D\uDE00\""), kept)
        UplcBlaster.restored(goal, kept) match
            case Right(VerificationResult.Refuted(_)) =>
            case other                                => fail(s"expected a refutation, got $other")
        // A kept value that is no string, as `null`, is no kept result: the entry no longer
        // stands, the statement is asked again, and the reason says what is wrong.
        val damaged =
            kept.copy(counterexample = kept.counterexample.map((name, _) => name -> "null"))
        UplcBlaster.restored(goal, damaged) match
            case Left(reason) => assert(reason.contains(", null, is no string"), reason)
            case other        => fail(s"expected a reason, got $other")
        // So is a note of a kind that is none, as after an edit.
        UplcBlaster.restored(goal, kept.copy(notes = kept.notes.updated("kind", "blaster"))) match
            case Left(reason) => assert(reason.contains("is no kind of proof"), reason)
            case other        => fail(s"expected a reason, got $other")
        // A surrogate is read as a character used nowhere, from U+E000 on: not U+E000 itself,
        // which the program compares with, so the value stays different from it, as in the
        // solver's model. Two surrogates are two characters.
        def characters(codePoints: Int*): Constant =
            Constant.String(codePoints.map(Character.toString).mkString)
        assert(refutedWith(falsified("\"\\u{d800}\"")) == List(characters(0xe001)))
        falsified("\"\\u{d800}\"") match
            case VerificationResult.Refuted(proof) =>
                val read = proof.artifact.asInstanceOf[UplcBlaster.Artifact].read
                assert(
                  read == "reading the solver's U+D800 as U+E001, which no value of the type has",
                  read
                )
            case other => fail(s"expected a refutation, got $other")
        // What is kept says so too, and the refutation it is taken for.
        val renamed = UplcBlaster
            .kept(goal, falsified("\"\\u{d800}\"").asInstanceOf[VerificationResult.Refuted])
            .getOrElse(fail("nothing is kept"))
        UplcBlaster.restored(goal, renamed) match
            case Right(VerificationResult.Refuted(proof)) =>
                val read = proof.artifact.asInstanceOf[UplcBlaster.Artifact].read
                assert(read.startsWith("reading the solver's U+D800 as U+E001"), read)
            case other => fail(s"expected a refutation, got $other")
        assert(
          refutedWith(falsified("\"\\u{d83d}\\u{de00}\"")) == List(characters(0xe001, 0xe002))
        )
        // The replay decides what renamed values refute. On these the statement holds, and the
        // reason says how they were read.
        val always = lowered(forAll[String](s => s == s), FunctionTable.empty)
        UplcBlaster.verdict(
          always,
          40,
          errors = true,
          "❌ Falsified\nCounterexample:\n - x0: \"\\u{d800}\""
        ) match
            case VerificationResult.Inconclusive(reason) =>
                assert(reason.contains("reading the solver's U+D800 as U+E000"), reason)
                assert(reason.contains("is spurious"), reason)
                assert(reason.contains("values that are not Lean's say nothing of the budget"))
            case other => fail(s"expected an inconclusive result, got $other")
    }

    test("a kept value that is no value of its variable's type is no kept result") {
        // No Lean here. In a file that was edited, the entry no longer stands, and the statement
        // is asked again.
        def restoredWith(prop: Prop, json: String): Either[String, ExecutionResult] = {
            val goal = lowered(prop, FunctionTable.empty)
            val name = UplcBlaster.keptNames(goal.binders).head
            val notes = Map(UplcBlaster.budgetNote -> "40", "kind" -> "Blaster")
            UplcBlaster.restored(goal, Kept(Kept.Result.Refuted, notes, Map(name -> json)))
        }
        def refutes(result: Either[String, ExecutionResult]): Boolean =
            result.exists(_.isInstanceOf[VerificationResult.Refuted])
        val negative = forAll[BigInt](x => x < BigInt(0))
        assert(refutes(restoredWith(negative, "5")))
        for damaged <- List("\"5\"", "5.0", "null", "{}") do
            assert(restoredWith(negative, damaged).isLeft, damaged)
        val empty = forAll[ByteString](b => Builtins.lengthOfByteString(b) == BigInt(0))
        assert(refutes(restoredWith(empty, "\"41\"")))
        for damaged <- List("\"4\"", "\"zz\"", "41", "null") do
            assert(restoredWith(empty, damaged).isLeft, damaged)
        val zero = forAll[Data](d => Builtins.equalsData(d, Builtins.iData(BigInt(0))))
        assert(refutes(restoredWith(zero, """{"int":1}""")))
        for damaged <- List("""{"bytes":"zz"}""", """{"nope":1}""", "1", "null") do
            assert(restoredWith(zero, damaged).isLeft, damaged)
        assert(restoredWith(negative, "5.0") == Left("its value of x, 5.0, is no integer"))
        // One counterexample refutes no statement that asks for a witness.
        assert(
          restoredWith(exists[BigInt](x => x < BigInt(0)), "5") ==
              Left("one counterexample refutes no statement that asks for a witness")
        )
    }

    test("a string constant above U+2FFFF is not translated, so it proves nothing") {
        // The solver's strings have no character above U+2FFFF, and Blaster refuses such a
        // literal (input-output-hk/Lean-blaster#389): the check fails, and is no proof.
        verify(forAll[String](s => s != "\uD880\uDC00"), 40, Seq.empty) match
            case (verifier, _, VerificationResult.Failed(reason)) =>
                assert(reason.contains("above the Smt string alphabet bound"), reason)
                assert(verifier.theorems.isEmpty)
            case (_, _, other) => fail(s"expected a failed result, got $other")
    }

    test("a variable of a case class is one variable per field, and built in each test") {
        val sumOfPair = forAll[BlasterPair](p => callRef(sum.ref, p)(r => r == p.a + p.b))
        // Lean quantifies over the two fields, in order, named after the variable.
        val fields = lowered(sumOfPair, FunctionTable(sum)).binders
        assert(fields.map(_.tp) == List(SIRType.Integer, SIRType.Integer))
        assert(fields.head.name.endsWith(".a") && fields.last.name.endsWith(".b"), fields)
        proven(sumOfPair, 240, sum)
        // The built value is the compiler's: it agrees with one the test constructs.
        proven(forAll[BlasterPair](p => equal(p.toData, BlasterPair(p.a, p.b).toData)), 240)
        // negative control, with the counterexample's value per field
        val wrong = forAll[BlasterPair](p => callRef(sum.ref, p)(r => r == p.a))
        val counterexample = refuted(wrong, 240, sum)
        val names = lowered(wrong, FunctionTable(sum)).binders.map(_.name)
        assert(counterexample.keySet == names.toSet, counterexample)
        assert(integer(counterexample(names.last)) != 0, counterexample)
    }

    test("a variable of an enum is a choice of constructor, and the fields of each") {
        val areaOfShape = forAll[BlasterShape](s =>
            callRef(area.ref, s)(a =>
                s match
                    case BlasterShape.Circle(r)  => a == r
                    case BlasterShape.Rect(w, h) => a == w * h
            )
        )
        // Lean quantifies over the number of the constructor, then over the fields of each
        // constructor, named after it.
        val variables = lowered(areaOfShape, FunctionTable(area)).binders
        assert(variables.map(_.tp) == List.fill(4)(SIRType.Integer), variables)
        assert(
          variables
              .map(_.name.dropWhile(_ != '.')) == List(".case", ".Circle.r", ".Rect.w", ".Rect.h"),
          variables
        )
        proven(areaOfShape, 400, area)
        // Both constructors are among the values: each of these is refuted by the other one. The
        // number 0 is the first constructor, and every other number the last.
        val notCircle = refuted(
          forAll[BlasterShape](s =>
              s match
                  case BlasterShape.Circle(_) => true
                  case _                      => false
          ),
          400
        )
        val choice = notCircle.collectFirst {
            case (name, value) if name.endsWith(".case") => value
        }
        assert(choice.exists(integer(_) != 0), notCircle)
        val notRect = refuted(
          forAll[BlasterShape](s =>
              s match
                  case BlasterShape.Rect(_, _) => true
                  case _                       => false
          ),
          400
        )
        val first = notRect.collectFirst { case (name, value) if name.endsWith(".case") => value }
        assert(first.exists(integer(_) == 0), notRect)
    }

    test("an enum with a type argument, as Option, has the fields of its argument") {
        val definedOrEmpty =
            forAll[prelude.Option[BigInt]](o => o.isDefined == !o.isEmpty)
        val variables = lowered(definedOrEmpty, FunctionTable.empty).binders
        assert(variables.map(_.tp) == List(SIRType.Integer, SIRType.Integer), variables)
        proven(definedOrEmpty, 160)
        // negative control: None is a value too
        refuted(forAll[prelude.Option[BigInt]](o => o.isDefined), 160)
    }

    test("a list is one variable, a builtin list of Data, as it is passed") {
        val emptyOrNot = forAll[prelude.List[BigInt]](xs => xs.isEmpty || !xs.isEmpty)
        val variables = lowered(emptyOrNot, FunctionTable.empty).binders
        assert(variables.size == 1, variables)
        proven(emptyOrNot, 100)
        // negative control: a list whose first item is 5 is among the values
        val notFive = refuted(
          forAll[prelude.List[BigInt]](xs => xs.isEmpty || xs.head != BigInt(5)),
          200
        )
        assert(
          notFive.values.exists {
              case Constant.List(_, Constant.Data(Data.I(five)) :: _) => five == 5
              case _                                                  => false
          },
          notFive
        )
        // Its items are any Data to Lean, as they are where the list is passed. The quantifier
        // restricts them to integers with a predicate derived from the type, so the head of a list
        // that is not empty is an integer.
        proven(forAll[prelude.List[BigInt]](xs => xs.isEmpty || xs.head == xs.head), 200)
    }

    test("a list is restricted to its type's values, so that an exists over it is sound") {
        // The predicate on its items is exact for a List[BigInt], so an exists over it is a
        // statement Lean is given: a witness is a list of integers. Z3 does not find one through
        // the recursive predicate (it answers unknown), so a witness is given here.
        assert(
          UplcBlaster
              .lower(exists[prelude.List[BigInt]](xs => !xs.isEmpty), FunctionTable.empty)
              .isRight
        )
        proven(
          existsLet(prelude.List.Cons(BigInt(5), prelude.List.Nil))(xs =>
              !xs.isEmpty && xs.head == BigInt(5)
          ),
          200
        )
        // For items whose predicate is not exact, as strings, whose UTF-8 it does not check, the
        // variable keeps more values than its type: a statement that claims some value is refused.
        def refused(prop: Prop) = UplcBlaster.lower(prop, FunctionTable.empty) match
            case Left(reason) =>
                assert(reason.contains("has more values as a variable than its type"), reason)
            case Right(_) => fail("expected the statement to be refused")
        refused(exists[prelude.List[String]](names => names.isEmpty))
        refused(!forAll[prelude.List[String]](names => names.isEmpty))
        refused(forAll[prelude.List[String]](names => names.isEmpty) ==>: Prop(true))
        refused(forAll[prelude.List[String]](names => names.isEmpty) <=> Prop(true))
        // Where it stands for every value it is a variable.
        assert(
          UplcBlaster
              .lower(
                forAll[prelude.List[String]](names => names.isEmpty || !names.isEmpty),
                FunctionTable.empty
              )
              .isRight
        )
        // Items of a type that contains itself have a recursive predicate, which is exact: the
        // variable is one also where it asks for a witness.
        assert(
          UplcBlaster
              .lower(exists[prelude.List[BlasterTree]](trees => trees.isEmpty), FunctionTable.empty)
              .isRight
        )
    }

    test("the predicate on a list's items follows their Data representation, nested") {
        // The Lean predicate and the check of a counterexample are derived from one description
        // of a type's encoding, so a value Scala encodes passes both. Checked here on the JVM: a
        // nested recursive predicate is one Z3 answers unknown about.
        def typeOf(prop: Prop) = lowered(prop, FunctionTable.empty).binders.head.tp
        def list(items: Data*) = Constant.List(DefaultUni.Data, items.map(Constant.Data(_)).toList)
        val lists = typeOf(forAll[prelude.List[prelude.List[BigInt]]](_ => true))
        val inner = prelude.List.Cons(BigInt(1), prelude.List.Cons(BigInt(2), prelude.List.Nil))
        assert(
          UplcBlaster
              .outsideType(list(inner.toData, prelude.List.empty[BigInt].toData), lists)
              .isEmpty
        )
        assert(UplcBlaster.outsideType(list(Data.I(1)), lists).nonEmpty)
        // A case class with a list of pairs, whose encoding is the lowering's.
        val pairs = typeOf(forAll[prelude.List[BlasterPairs]](_ => true))
        val entries =
            BlasterPairs(prelude.List.Cons((ByteString.fromHex("aa"), BigInt(1)), prelude.List.Nil))
        assert(
          UplcBlaster
              .outsideType(list(entries.toData, BlasterPairs(prelude.List.Nil).toData), pairs)
              .isEmpty
        )
        assert(UplcBlaster.outsideType(list(Data.Constr(0, prelude.List.Nil)), pairs).nonEmpty)
        // A map's keys ascend, and a Value is the map of its policies.
        val map = typeOf(forAll[prelude.SortedMap[ByteString, BigInt]](_ => true))
        val sorted = prelude.SortedMap.fromList(
          prelude.List.Cons(
            (ByteString.fromHex("bb"), BigInt(2)),
            prelude.List.Cons((ByteString.fromHex("aa"), BigInt(1)), prelude.List.Nil)
          )
        )
        assert(UplcBlaster.outsideType(Constant.Data(sorted.toData), map).isEmpty)
        val unsorted = Data.Map(
          prelude.List.Cons(
            Data.B(ByteString.fromHex("bb")) -> Data.I(2),
            prelude.List.Cons(Data.B(ByteString.fromHex("aa")) -> Data.I(1), prelude.List.Nil)
          )
        )
        assert(UplcBlaster.outsideType(Constant.Data(unsorted), map).nonEmpty)
        val value = typeOf(forAll[Value](_ => true))
        val tokens = Value(ByteString.fromHex("cc"), ByteString.fromHex("01"), BigInt(5))
        assert(UplcBlaster.outsideType(Constant.Data(tokens.toData), value).isEmpty)
        // A list of Data needs no premise: every item is a value.
        val anyData = lowered(
          forAll[prelude.List[Data]](xs => xs.isEmpty || !xs.isEmpty),
          FunctionTable.empty
        )
        assert(anyData.predicates == Vector(None), anyData.predicates)
        // A function has no Data encoding: lowering a map of functions does not throw.
        UplcBlaster.lower(
          forAll[prelude.SortedMap[BigInt, BigInt => BigInt]](_ => true),
          FunctionTable.empty
        )
    }

    test("forAllData states what forAll does, and is checked as forAll is") {
        // The statement forAll builds, whatever FromData it is given, which is not read: a
        // BlasterPair is two integers by fields.
        val commutes = forAllData[BlasterPair](p => p.a + p.b == p.b + p.a)
        val plain = forAll[BlasterPair](p => p.a + p.b == p.b + p.a)
        assert(PropIdentity.of(commutes) == PropIdentity.of(plain))
        val firstOnly =
            forAllData[BlasterPair](p => p.a + p.b == p.b + p.a)(using BlasterPairReader.firstOnly)
        assert(PropIdentity.of(firstOnly) == PropIdentity.of(plain))
        // So is a variable marked as over the encodings without limits, as no macro builds one: it
        // is the statement of its values, as the tactic checks it.
        plain match
            case Prop.Forall(variable, body) =>
                val decoder = SIR.Const(Constant.Unit, SIRType.Unit, AnnotationsDecl.empty)
                val marked = Prop.Forall(DataEncoding.encodedVariable(variable, decoder), body)
                assert(PropIdentity.of(marked) == PropIdentity.of(plain))
            case other => fail(s"expected a forAll, got $other")
        val lowering = lowered(commutes, FunctionTable.empty)
        assert(lowering.binders.size == 2, lowering.binders)
        assert(lowering.programHashes == lowered(plain, FunctionTable.empty).programHashes)
        proven(commutes, 300)
        // negative control: the counterexample is the pair's fields, by their names
        val values = refuted(forAllData[BlasterPair](p => p.a == p.b), 300)
        assert(values.keySet.map(PropIdentity.written) == Set("p.a", "p.b"), values)
    }

    test("a variable as one Data at its root is decoded in each test, under its premise") {
        // Under a fixed plan, a BlasterPair is one Lean Data, restricted to the encodings of a
        // BlasterPair, as a large class is (rule 3): the programs decode it.
        val commutes = forAll[BlasterPair](p => p.a + p.b == p.b + p.a)
        val asData = UplcBlaster
            .lower(commutes, FunctionTable.empty, MappingPlan.Fixed.asData("p"))
            .fold(reason => fail(reason), identity)
        assert(asData.binders.size == 1, asData.binders)
        assert(asData.predicates.head.exists(_.contains("Data.Constr")), asData.predicates)
        // The decoder is the compiler's own reading of the type's representation, the one the
        // premise is derived from.
        assert(
          DataEncoding
              .encoded(asData.binders.head.tp)
              .exists(_._2.pretty.render(100).contains("UniversalDataConversion$.fromData")),
          asData.binders.head.tp.show
        )
        checkedAsData(verifier.statement(commutes), Budget.LeanSteps(300), "p") match
            case VerificationResult.Proven(_) => ()
            case other                        => fail(s"expected a proof, got $other")
        // negative control: a counterexample is the encoding of a BlasterPair
        refutedWith(
          checkedAsData(
            verifier.refute(forAll[BlasterPair](p => p.a == p.b)),
            Budget.LeanSteps(300),
            "p"
          )
        ) match
            case List(Constant.Data(data)) =>
                assert(DataEncoding.of[BlasterPair].outside(data).isEmpty, data)
            case other => fail(s"expected one Data value, got $other")
        // A variable the statement does not read: whatever value Lean gives, or leaves out, the
        // counterexample is one of the type.
        refutedWith(
          checkedAsData(
            verifier.refute(forAll[BlasterPair](p => false)),
            Budget.LeanSteps(100),
            "p"
          )
        ) match
            case List(Constant.Data(data)) =>
                assert(DataEncoding.of[BlasterPair].outside(data).isEmpty, data)
            case other => fail(s"expected one Data value, got $other")
        // A type that contains itself, whose premise is a recursive predicate: exact, so the
        // variable is one also where it asks for a witness.
        val isATree = forAll[BlasterTree](tree =>
            tree match
                case BlasterTree.Leaf       => true
                case BlasterTree.Node(_, _) => true
        )
        checkedAsData(verifier.statement(isATree), Budget.LeanSteps(300), "tree") match
            case VerificationResult.Proven(_) => ()
            case other                        => fail(s"expected a proof, got $other")
        assert(
          UplcBlaster
              .lower(
                !forAll[BlasterTree](tree => true),
                FunctionTable.empty,
                MappingPlan.Fixed.asData("tree")
              )
              .isRight
        )
        // A variable with limits is one Data too, read by `d.to[A]`, which the compiler compiles
        // to its own reading of the type's representation, the one the premise is derived from,
        // whatever FromData is given.
        val limited = lowered(
          forAllDataLimited[BlasterPairs](ps => ps.entries.length <= 1)(ps =>
              ps.entries.isEmpty || !ps.entries.isEmpty
          )(using BlasterPairReader.noneOf),
          FunctionTable.empty
        )
        assert(limited.binders.size == 1, limited.binders)
        assert(
          DataEncoding
              .encoded(limited.binders.head.tp)
              .exists(_._2.pretty.render(100).contains("UniversalDataConversion$.fromData")),
          limited.binders.head.tp.show
        )
    }

    test("a parameter of a type annotated @UplcRepr(Data) is a variable of forAllData") {
        // In a forAll of several variables, the annotated one is mapped as forAll maps it, by
        // fields here, and the other as before.
        val annotated = forAll((p: BlasterPair @UplcRepr(UplcRepresentation.Data), n: BigInt) =>
            p.a + n == n + p.a
        )
        val lowering = lowered(annotated, FunctionTable.empty)
        val plain = lowered(
          forAll[BlasterPair, BigInt]((p, n) => p.a + n == n + p.a),
          FunctionTable.empty
        )
        assert(lowering.binders.size == 3, lowering.binders)
        assert(lowering.predicates == plain.predicates, lowering.predicates)
        assert(lowering.programHashes == plain.programHashes)
        proven(annotated, 300)
        // In an exists, by fields too: Lean finds the witness over its integers.
        proven(
          exists((p: BlasterPair @UplcRepr(UplcRepresentation.Data)) => p.a == BigInt(1)),
          300
        )
        proven(
          existsLet(BlasterPair(1, 2))((p: BlasterPair @UplcRepr(UplcRepresentation.Data)) =>
              p.a == BigInt(1)
          ),
          300
        )
        // A type whose encoding is not exact, as one with a string, is by fields where they are
        // exact: so it is a variable also where it asks for a witness, which as Data it could not
        // be.
        val named = lowered(
          exists((n: PlanNamed @UplcRepr(UplcRepresentation.Data)) => true),
          FunctionTable.empty
        )
        assert(named.plan.nodes.map(_.mapping) == List(MappingPlan.Mapping.ByFields))
        assert(named.binders.map(_.tp) == List(SIRType.String, SIRType.Integer), named.binders)
        // Through an alias, as written.
        val aliased = lowered(forAll((p: BlasterPairData) => p.a == p.a), FunctionTable.empty)
        assert(
          aliased.programHashes ==
              lowered(forAll[BlasterPair](p => p.a == p.a), FunctionTable.empty).programHashes
        )
        // In returnsWhen of several parameters, whose call passes them as a tuple.
        proven(
          returnsWhen(shift)((p: BlasterPair @UplcRepr(UplcRepresentation.Data), n: BigInt) =>
              true
          ),
          300,
          shift
        )
        // The variable ranges over the quantifier's type: a parameter of a wider type is refused,
        // and so is the annotation on forAllData's own variable, which is one already.
        assertDoesNotCompile(
          "forAll[prelude.Option.Some[BigInt]]((x: prelude.Option[BigInt] " +
              "@UplcRepr(UplcRepresentation.Data)) => true)"
        )
        assertDoesNotCompile(
          "forAllData[BlasterPair]((p: BlasterPair @UplcRepr(UplcRepresentation.Data)) => true)"
        )
        // A call's result and a contract's variable are given, not quantified over.
        assertDoesNotCompile(
          "call(sum, BlasterPair(1, 2))((r: BigInt @UplcRepr(UplcRepresentation.Data)) => r > 0)"
        )
        assertDoesNotCompile(
          "contract(sum)(expects = (p: BlasterPair @UplcRepr(UplcRepresentation.Data)) => " +
              "true, ensures = p => r => true)"
        )
        // Another representation is the compiler's, as it was.
        assertCompiles(
          "forAll((p: BlasterPair @UplcRepr(UplcRepresentation.UplcConstr)) => p.a == p.a)"
        )
    }

    test("a map and a Value are one variable, the entries of a Data.Map") {
        val emptyOrNot = forAll[prelude.SortedMap[ByteString, BigInt]](m => m.isEmpty || !m.isEmpty)
        assert(lowered(emptyOrNot, FunctionTable.empty).binders.size == 1)
        proven(emptyOrNot, 100)
        // negative control: a map whose first entry is 0xaa -> 7 is among the values
        val notThat = refuted(
          forAll[prelude.SortedMap[ByteString, BigInt]](m =>
              m.isEmpty || m.toList.head._1 != ByteString.fromHex("aa") ||
                  m.toList.head._2 != BigInt(7)
          ),
          600
        )
        assert(
          notThat.values.exists {
              case Constant.Data(Data.Map(entries)) => !entries.isEmpty
              case _                                => false
          },
          notThat
        )
        // A Value is passed as its one field, the map of its policies.
        val value = forAll[Value](v => v.toSortedMap.isEmpty || !v.toSortedMap.isEmpty)
        assert(lowered(value, FunctionTable.empty).binders.size == 1)
        proven(value, 100)
    }

    test("a type is told by its arguments: an Option of an Option does not contain itself") {
        val nested =
            lowered(forAll[prelude.Option[prelude.Option[BigInt]]](_ => true), FunctionTable.empty)
        assert(nested.binders.map(_.tp) == List.fill(3)(SIRType.Integer), nested.binders)
    }

    test("a case class in a case class is expanded down to its fields") {
        val keyLength = forAll[BlasterOwned](o =>
            Builtins.lengthOfByteString(o.owner.key) >= BigInt(0) && o.amount == o.amount
        )
        val fields = lowered(keyLength, FunctionTable.empty).binders
        assert(fields.map(_.tp) == List(SIRType.ByteString, SIRType.Integer), fields)
        assert(fields.head.name.endsWith(".owner.key"), fields)
        proven(keyLength, budget = 160)
        refuted(forAll[BlasterOwned](o => o.amount >= BigInt(0)), budget = 160)
    }

    /** `statement` checked at `budget` with the nodes at `paths` mapped as Data
      * ([[MappingPlan.Fixed]]): the test says what it expects of the result. Each check here takes
      * seconds; one that takes minutes is given up.
      */
    private def checkedAsData(
        statement: Statement,
        budget: Budget,
        paths: String*
    ): VerificationResult =
        verify(
          VerificationRequest(
            statement,
            UplcBlaster(budget, lean, 3.minutes).withFixedPlan(MappingPlan.Fixed.asData(paths*))
          )
        )

    test("a node below the root mapped as Data is decoded in each test, under its premise") {
        // The owner is one Data variable. The test reads its key through `fromData`, which fails
        // on a Data that encodes no BlasterOwner: only the premise makes the statement true.
        val keyLength = forAll[BlasterOwned](o =>
            Builtins.lengthOfByteString(o.owner.key) >= BigInt(0) && o.amount != o.amount + 1
        )
        val plan = MappingPlan.Fixed.asData("o.owner")
        val asData = UplcBlaster
            .lower(keyLength, FunctionTable.empty, plan)
            .fold(reason => fail(reason), identity)
        assert(asData.binders.map(b => PropIdentity.written(b.name)) == List("o.owner", "o.amount"))
        val byFields = lowered(keyLength, FunctionTable.empty)
        assert(asData.programHashes != byFields.programHashes)
        // The proof is of the programs the plan makes, which the statement by fields has not.
        checkedAsData(verifier.statement(keyLength), Budget.LeanSteps(300), "o.owner") match
            case VerificationResult.Proven(proof) =>
                val artifact = proof.artifact.asInstanceOf[UplcBlaster.Artifact]
                assert(artifact.programHashes == asData.programHashes, artifact)
            case other => fail(s"expected a proof, got $other")
        // negative control: the key need not be empty. The counterexample is the encoding of a
        // BlasterOwner, replayed on the Scalus CEK.
        val emptyKey = forAll[BlasterOwned](o => o.owner.key == ByteString.empty)
        refutedWith(
          checkedAsData(verifier.refute(emptyKey), Budget.LeanSteps(300), "o.owner")
        ) match
            case List(Constant.Data(owner), Constant.Integer(_)) =>
                assert(DataEncoding.of[BlasterOwner].outside(owner).isEmpty, owner)
                assert(owner != BlasterOwner(ByteString.empty).toData, owner)
            case other => fail(s"expected the owner's Data and an integer, got $other")
    }

    test("rule 3: a variable of more Lean variables by fields than the most is one Data") {
        // A PlanWide is 21 integers by fields, more than the most: the tactic's own plan maps it
        // as one Data variable, under the premise of its encoding, which the test decodes.
        val commutes = forAll[PlanWide](w => w.a0 + w.a20 == w.a20 + w.a0)
        assert(lowered(commutes, FunctionTable.empty).binders.size == 1)
        provenAt(commutes)
        // negative control: the counterexample is the encoding of a PlanWide, replayed on the
        // Scalus CEK.
        refuted(forAll[PlanWide](w => w.a0 <= w.a20), Budget.Auto).values.toList match
            case List(Constant.Data(wide)) =>
                assert(DataEncoding.of[PlanWide].outside(wide).isEmpty, wide)
            case other => fail(s"expected the Data of a PlanWide, got $other")
    }

    test("a type that contains itself is a forAll variable, Data where it repeats") {
        // The root by fields, an integer for its constructor, and the subtrees of a Node as Data
        // (rule 1). The test decodes the left one and matches on it, which fails on a Data that
        // is no constructor of a tree: the premise of its encoding leaves those out.
        val leftIsATree = forAll[BlasterTree](t =>
            t match
                case BlasterTree.Leaf => true
                case BlasterTree.Node(left, _) =>
                    left match
                        case BlasterTree.Leaf       => true
                        case BlasterTree.Node(_, _) => true
        )
        proven(leftIsATree, 300)
        // negative control: the left subtree need not be a Node
        val leftIsANode = forAll[BlasterTree](t =>
            t match
                case BlasterTree.Leaf => true
                case BlasterTree.Node(left, _) =>
                    left match
                        case BlasterTree.Leaf       => false
                        case BlasterTree.Node(_, _) => true
        )
        // A Node, whose left subtree is a Leaf: the encoding of one, replayed. The integer of the
        // constructor is 0 for a Leaf, and every other integer is a Node, the last constructor.
        val counterexample = refuted(leftIsANode, 300)
        def valueOf(suffix: String): Option[Constant] =
            counterexample.collectFirst { case (name, value) if name.endsWith(suffix) => value }
        assert(valueOf(".case").exists(_ != Constant.Integer(0)), counterexample)
        assert(
          valueOf(".Node.left").contains(Constant.Data(BlasterTree.Leaf.toData)),
          counterexample
        )
    }

    test("a recursive premise is exact: a test may read a tree at any depth below a Data node") {
        // The left subtree of the left subtree, two levels below the Data node `t.Node.left`:
        // its premise, a recursive predicate, says it is a tree as well.
        val deepIsATree = forAll[BlasterTree](t =>
            t match
                case BlasterTree.Leaf => true
                case BlasterTree.Node(left, _) =>
                    left match
                        case BlasterTree.Leaf => true
                        case BlasterTree.Node(leftLeft, _) =>
                            leftLeft match
                                case BlasterTree.Leaf       => true
                                case BlasterTree.Node(_, _) => true
        )
        provenAt(deepIsATree)
        // No tree makes the reading fail: an exists in a negative position, which an inexact
        // premise would have Lean refute with a value that is no tree.
        val noneFails = !exists[BlasterTree](t =>
            !denotes(t match
                case BlasterTree.Leaf => BigInt(0)
                case BlasterTree.Node(left, _) =>
                    left match
                        case BlasterTree.Leaf => BigInt(0)
                        case BlasterTree.Node(leftLeft, _) =>
                            leftLeft match
                                case BlasterTree.Leaf       => BigInt(0)
                                case BlasterTree.Node(_, _) => BigInt(1))
        )
        provenAt(noneFails)
        // negative control: the left subtree of the left subtree need not be a Leaf. The
        // counterexample is a tree, replayed.
        val deepIsALeaf = forAll[BlasterTree](t =>
            t match
                case BlasterTree.Leaf => true
                case BlasterTree.Node(left, _) =>
                    left match
                        case BlasterTree.Leaf => true
                        case BlasterTree.Node(leftLeft, _) =>
                            leftLeft match
                                case BlasterTree.Leaf       => true
                                case BlasterTree.Node(_, _) => false
        )
        // A list of a type that contains itself through it: no rose has a child whose label fails.
        provenAt(
          !exists[EncodingRose](r => r.children.nonEmpty && !denotes(r.children.head.label))
        )
        val counterexample = refuted(deepIsALeaf, Budget.Auto)
        val tree = DataEncoding.of[BlasterTree]
        counterexample.foreach {
            case (name, Constant.Data(data)) =>
                assert(tree.outside(data).isEmpty, s"$name is no tree: $data")
            case _ => ()
        }
    }

    test("a check under a fixed plan keeps no result, and the tactic keeps its name") {
        // No Lean here. A statement keeps one result, which its check under the tactic's own plan
        // would have.
        val goal = lowered(forAll[BlasterOwned](o => o.amount == o.amount), FunctionTable.empty)
        val own = UplcBlaster(Budget.LeanSteps(100), lean)
        val fixed = own.withFixedPlan(MappingPlan.Fixed.asData("o.owner"))
        assert(own.fingerprint(goal).isDefined)
        assert(fixed.fingerprint(goal).isEmpty)
        assert(fixed.name == own.name)
    }

    test("states that an expression fails, whatever its type") {
        // A builtin that fails: unBData of an I value, for every x.
        proven(forAll[BigInt](x => fails(Builtins.unBData(Builtins.iData(x)))), budget = 60)
        proven(forAll[BigInt](x => (x == BigInt(0)) ==>: fails(BigInt(10) / x)), budget = 40)
        proven(
          forAll[BigInt](x =>
              (x < BigInt(0)) ==>: fails { require(x >= BigInt(0)); x * BigInt(2) }
          ),
          budget = 80
        )
        proven(forAll[BigInt](x => (x != BigInt(0)) ==>: succeeds(BigInt(10) / x)), budget = 40)
        // A comparison returns a Boolean on every input: it never fails.
        refuted(forAll[BigInt](x => fails(x > BigInt(0))), budget = 40)
    }

    test("states when a function returns and when it fails") {
        proven(returnsWhen(div10)(x => x != BigInt(0)), 60, div10)
        proven(failsWhen(div10)(x => x == BigInt(0)), 60, div10)
        // negative controls: div10 fails at 0, and returns elsewhere
        val everywhere = returnsWhen(div10)(x => true)
        val x = everywhere match
            case Prop.Forall(x, _) => x
            case other             => fail(s"expected a universal proposition, got $other")
        assert(integer(refuted(everywhere, 60, div10)(x.name)) == 0)
        refuted(failsWhen(div10)(x => x >= BigInt(0)), 60, div10)
        // Closed forms are decided by evaluation.
        assert(proven(fails(div10, BigInt(0)), 60, div10) == ProofKind.LeanNative)
        assert(proven(succeeds(div10, BigInt(2)), 60, div10) == ProofKind.LeanNative)
        refuted(fails(div10, BigInt(2)), 60, div10)
    }

    test("a contract is proved about its function's compiled program") {
        val clamp = FunctionDef(Math.clamp)
        proven(
          contract(clamp)(
            expects = (x, lo, hi) => lo <= hi,
            ensures = (x, lo, hi) => r => lo <= r && r <= hi
          ).prop,
          120,
          clamp
        )
        proven(
          totalContract(clamp)(
            expects = (x, lo, hi) => lo <= hi,
            ensures = (x, lo, hi) => r => lo <= r && r <= hi
          ).prop,
          120,
          clamp
        )
        // negative control: without its precondition the range can be empty
        refuted(
          contract(clamp)(
            expects = (x, lo, hi) => true,
            ensures = (x, lo, hi) => r => lo <= r && r <= hi
          ).prop,
          120,
          clamp
        )
        // A partial contract holds where the function fails; a total one does not.
        proven(
          contract(div10)(expects = x => true, ensures = x => r => x != BigInt(0)).prop,
          60,
          div10
        )
        refuted(
          totalContract(div10)(expects = x => true, ensures = x => r => x != BigInt(0)).prop,
          60,
          div10
        )
    }

    test("a contract states when its function returns and when it fails") {
        def base = contract(div10)(expects = x => true, ensures = x => r => r <= BigInt(10))
        val specified = base.returnsWhen(x => x != BigInt(0)).failsWhen(x => x == BigInt(0))
        // The two clauses call div10 with the same program, which is one leaf: the precondition,
        // each clause's condition, that call, and the two leaves of the partial postcondition.
        assert(lowered(specified.prop, FunctionTable(div10)).leaves.size == 6)
        proven(specified.prop, 80, div10)

        // negative controls, one per clause, each next to a clause that holds: a contract keeps
        // every clause it was given
        refuted(
          base.returnsWhen(x => x != BigInt(0)).failsWhen(x => x >= BigInt(0)).prop,
          80,
          div10
        )
        refuted(base.returnsWhen(x => true).failsWhen(x => x == BigInt(0)).prop, 80, div10)

        // returnsWhen(_ => true) is the total contract
        val clamp = FunctionDef(Math.clamp)
        proven(
          contract(clamp)(
            expects = (x, lo, hi) => lo <= hi,
            ensures = (x, lo, hi) => r => lo <= r && r <= hi
          ).returnsWhen((x, lo, hi) => true).prop,
          120,
          clamp
        )
    }

    test("calls a function of several parameters through its own compiled program") {
        val clamp = FunctionDef(Math.clamp)
        assert(clamp.arity == 3)
        proven(
          callRef(clamp.ref, (BigInt(9), BigInt(1), BigInt(5)))(r => r == BigInt(5)),
          80,
          clamp
        )
        proven(
          forAll[BigInt, BigInt, BigInt]((x, lo, hi) =>
              (lo <= hi) ==>: callRef(clamp.ref, (x, lo, hi))(r => lo <= r && r <= hi)
          ),
          120,
          clamp
        )

        val unguarded = forAll[BigInt, BigInt, BigInt]((x, lo, hi) =>
            callRef(clamp.ref, (x, lo, hi))(r => lo <= r && r <= hi)
        )
        val (lo, hi) = unguarded match
            case Prop.Forall(_, Prop.Forall(lo, Prop.Forall(hi, _))) => (lo, hi)
            case other => fail(s"expected three universal quantifiers, got $other")
        val counterexample = refuted(unguarded, 120, clamp)
        assert(integer(counterexample(lo.name)) > integer(counterexample(hi.name)), counterexample)
    }

    test("a call under an explicit witness passes its arguments written out") {
        val clamp = FunctionDef(Math.clamp)
        val bounded = forAll[BigInt](x =>
            existsLet(x + BigInt(1))(y =>
                callRef(clamp.ref, (y, BigInt(0), BigInt(9)))(r => r >= BigInt(0))
            )
        )
        assert(lowered(bounded, FunctionTable(clamp)).leaves.size == 1)
        proven(bounded, 80, clamp)
        // a partial call, whose arguments are also those of the `denotes` that guards it
        proven(
          forAll[BigInt](x =>
              existsLet(x + BigInt(1))(y =>
                  whenReturns(clamp, (y, BigInt(0), BigInt(9)))(r => r <= BigInt(9))
              )
          ),
          80,
          clamp
        )
    }

    test("a function under an explicit witness is called through its own compiled program") {
        // A program that is not the one `Math.clamp` compiles to, registered under its name: a
        // test that calls the function gets this program, and not a copy made from the source.
        val standIn = FunctionDef(Math.clamp).withRepresentation(
          Representation.Uplc,
          PlutusV3
              .compile((x: BigInt, lo: BigInt, hi: BigInt) => BigInt(-1))(using
                UplcBlaster.options
              )
              .program
        )
        def holds(prop: Prop): Boolean =
            lowered(prop, FunctionTable(standIn)).leaves.head.term.evaluateDebug match
                case success: Result.Success => success.term == Term.Const(Constant.Bool(true))
                case failure: Result.Failure => fail(failure.exception)
        assert(holds(Prop(Math.clamp(BigInt(5), BigInt(0), BigInt(9)) == BigInt(-1))))
        // in the body of an `existsLet`, and in its witness
        assert(
          holds(existsLet(BigInt(5))(y => Math.clamp(y, BigInt(0), BigInt(9)) == BigInt(-1)))
        )
        assert(
          holds(existsLet(Math.clamp(BigInt(5), BigInt(0), BigInt(9)))(y => y == BigInt(-1)))
        )
    }

    test("a call's continuation can call another function") {
        val min = FunctionDef.named("min", (x: BigInt, y: BigInt) => Math.min(x, y))
        val max = FunctionDef.named("max", (x: BigInt, y: BigInt) => Math.max(x, y))
        proven(
          forAll[BigInt, BigInt]((x, y) =>
              callRef(min.ref, (x, y))(a => callRef(max.ref, (x, y))(b => a + b == x + y))
          ),
          120,
          min,
          max
        )
    }

    test("Blaster's error comes back in the failed result") {
        // For `e >= 0`, `exp2` reaches the bitwise builtins (README, Limitations), and Blaster
        // stops at the recursor of `Nat.log2` in them: the Lean-blaster pinned before (6c27ff9)
        // stopped at their `BitVec`. When it translates them, this test needs another statement
        // Blaster rejects.
        val exp2 = FunctionDef(Math.exp2)
        verify(forAll[BigInt](e => callRef(exp2.ref, e)(r => r >= BigInt(0))), 120, Seq(exp2)) match
            case (verifier, _, VerificationResult.Failed(reason)) =>
                assert(reason.startsWith("Lean reported an error: "), reason)
                assert(reason.contains("translateApp: unexpected application"), reason)
                assert(reason.contains("Nat.rec"), reason)
                assert(!reason.contains("Successfully decoded"), reason)
                assert(verifier.theorems.isEmpty)
            case (_, _, other) => fail(s"expected a failed result, got $other")
    }

    test("a workspace without the ScalusProofs library is reported as failed") {
        requireLean()
        // The workspace's own toolchain, so elan does not look for a default one.
        val empty = Files.createTempDirectory("scalus-empty-lean-workspace-")
        Files.copy(leanWorkspace.resolve("lean-toolchain"), empty.resolve("lean-toolchain"))
        try
            val server = startLean(empty)
            val verifier = Verifier.empty
            val statement = verifier.statement(forAll[BigInt](x => x + BigInt(0) == x))
            try
                verifier.verify(
                  statement,
                  UplcBlaster(Budget.LeanSteps(40), () => Right(server))
                ) match
                    case VerificationResult.Failed(reason) =>
                        assert(reason.startsWith("Lean reported an error: "), reason)
                        assert(reason.contains("ScalusProofs"), reason)
                    case other => fail(s"expected a failed result, got $other")
            finally server.close()
            // A server that is closed takes no check, and the tactic says so.
            assert(
              verifier.verify(statement, UplcBlaster(Budget.LeanSteps(40), () => Right(server))) ==
                  VerificationResult.Failed("the Lean server is closed")
            )
            // So it does where its provider has no server to give.
            assert(
              verifier.verify(
                statement,
                UplcBlaster(Budget.LeanSteps(40), () => Left("no Lean here"))
              ) ==
                  VerificationResult.Failed("no Lean here")
            )
        finally Directories.remove(empty)
    }

    test("a check sets Lean's limit of work, twice Lean's own unless told otherwise") {
        assert(UplcBlaster.defaultMaxHeartbeats == 400000)
        val goal = lowered(forAll[BigInt](x => x + BigInt(0) == x), FunctionTable.empty)
        val directory = Files.createTempDirectory("scalus-heartbeats-")
        try
            def written(check: java.nio.file.Path): String = Files.readString(check)
            assert(
              written(UplcBlaster.writeCheck(goal, 40, directory))
                  .contains("\nset_option maxHeartbeats 400000\n")
            )
            // none at all
            assert(
              written(UplcBlaster.writeCheck(goal, 40, 0, directory))
                  .contains("\nset_option maxHeartbeats 0\n")
            )
        finally Directories.remove(directory)

        // A limit no check keeps to. Lean gives the check up, and nothing is decided about the
        // statement, which the same tactic proves at its own limit.
        val verifier = Verifier.empty
        val statement = verifier.statement(forAll[BigInt](x => x + BigInt(0) == x))
        verifier.verify(
          statement,
          UplcBlaster(Budget.LeanSteps(40), lean).withMaxHeartbeats(1)
        ) match
            case VerificationResult.Inconclusive(reason) =>
                assert(reason.startsWith("Lean gave up at its own limit"), reason)
                assert(reason.contains("maximum number of heartbeats"), reason)
            case other => fail(s"expected an inconclusive result, got $other")
        assert(verifier.theorems.isEmpty)
        assert(
          verifier
              .verify(statement, UplcBlaster(Budget.LeanSteps(40), lean))
              .isInstanceOf[VerificationResult.Proven]
        )
        assertThrows[IllegalArgumentException](
          UplcBlaster(Budget.LeanSteps(40), lean).withMaxHeartbeats(-1)
        )
    }

    test("a check has a time limit, of ten minutes unless told otherwise") {
        // No Lean is asked for: these are the tactic's own settings.
        assert(UplcBlaster.defaultTimeout == 10.minutes)
        assert(UplcBlaster(Budget.LeanSteps(40), lean).timeout.contains(10.minutes))
        assert(UplcBlaster(Budget.LeanSteps(40), lean, 30.seconds).timeout.contains(30.seconds))
        assert(UplcBlaster(Budget.LeanSteps(40), lean).withoutTimeout.timeout.isEmpty)
        // One limit is set without the other being lost.
        assert(
          UplcBlaster(Budget.LeanSteps(40), lean)
              .withMaxHeartbeats(7)
              .withoutTimeout
              .maxHeartbeats == 7
        )
        assert(
          UplcBlaster(Budget.LeanSteps(40), lean, 30.seconds)
              .withMaxHeartbeats(7)
              .timeout
              .contains(30.seconds)
        )
        assertThrows[IllegalArgumentException](UplcBlaster(Budget.LeanSteps(40), lean, 0.seconds))

        // The time of one attempt is none unless it is set, and is kept by the other settings.
        val search = UplcBlaster(Budget.Auto, lean, 5.minutes)
        assert(search.attemptTimeout.isEmpty)
        val bounded = search.withAttemptTimeout(20.seconds)
        assert(bounded.attemptTimeout.contains(20.seconds) && bounded.timeout.contains(5.minutes))
        assert(bounded.withMaxHeartbeats(7).attemptTimeout.contains(20.seconds))
        // No time limit is neither of the two.
        assert(
          bounded.withoutTimeout.attemptTimeout.isEmpty && bounded.withoutTimeout.timeout.isEmpty
        )
        assertThrows[IllegalArgumentException](search.withAttemptTimeout(0.seconds))
    }

    test(
      "the budget a spurious counterexample asks for is the statement's, not the longest run's"
    ) {
        import UplcBlaster.{End, LeafFormula, Run}
        // No Lean is asked for. A statement that a program fails where a premise holds, as
        // "an early withdrawal is rejected": test 0 is the premise, test 1 the program.
        val rejects =
            LeafFormula.Implies(LeafFormula.Test(0), LeafFormula.Not(LeafFormula.Test(1)))

        // Values the premise is false of. It is seen to be false after 300 steps, and that is
        // enough, though the program runs for 12000: its budget is the oversized one.
        val accepted = Vector(Run(300, End.Returned(Some(false))), Run(12000, End.Returned(None)))
        assert(
          UplcBlaster.needed(rejects, accepted, above = 100, verdicts = Map.empty).contains(300)
        )

        // Values the premise is true of: the statement holds once the program has failed.
        val rejected = Vector(Run(300, End.Returned(Some(true))), Run(1610, End.Failed))
        assert(
          UplcBlaster.needed(rejects, rejected, above = 300, verdicts = Map.empty).contains(1610)
        )
        assert(
          !UplcBlaster.holdsWithin(rejects, rejected, 1609, positive = true, verdicts = Map.empty)
        )
        assert(
          UplcBlaster.holdsWithin(rejects, rejected, 1610, positive = true, verdicts = Map.empty)
        )
        // Under a smaller budget the premise, not ended, counts as holding, and the program, not
        // ended, as not having failed.
        assert(
          !UplcBlaster.holdsWithin(rejects, rejected, 100, positive = true, verdicts = Map.empty)
        )

        // A program that has not ended within what is counted gives no budget.
        val endless = Vector(Run(300, End.Returned(Some(true))), Run(100000, End.Running))
        assert(UplcBlaster.needed(rejects, endless, above = 300, verdicts = Map.empty).isEmpty)

        // A test that is claimed has to return `true` within the budget.
        val returns = LeafFormula.Test(0)
        def one(end: End): Vector[Run] = Vector(Run(57, end))
        assert(
          UplcBlaster
              .needed(returns, one(End.Returned(Some(true))), above = 10, verdicts = Map.empty)
              .contains(57)
        )
        assert(
          UplcBlaster
              .needed(returns, one(End.Returned(Some(false))), above = 10, verdicts = Map.empty)
              .isEmpty
        )
        assert(
          UplcBlaster
              .needed(returns, one(End.Returned(Some(true))), above = 57, verdicts = Map.empty)
              .isEmpty
        )
        // `denotes` asks only that the program returns.
        val denoted = LeafFormula.Denotes(0)
        assert(
          UplcBlaster
              .needed(denoted, one(End.Returned(None)), above = 10, verdicts = Map.empty)
              .contains(57)
        )
        assert(
          UplcBlaster.needed(denoted, one(End.Failed), above = 10, verdicts = Map.empty).isEmpty
        )
    }

    test("a counterexample goes back to Lean as the terms it is made of") {
        // No Lean is asked for. A value of Lean's model need not be one that an encoded program
        // carries to Lean: a constructor of `Data` with a tag of more than 64 bits is not.
        assert(UplcBlaster.leanValue(Constant.Integer(BigInt(-5))) == "Const.Integer (-5)")
        assert(UplcBlaster.leanValue(Constant.Integer(BigInt(7))) == "Const.Integer 7")
        assert(UplcBlaster.leanValue(Constant.Bool(true)) == "Const.Bool true")
        assert(
          UplcBlaster.leanValue(Constant.ByteString(ByteString.fromArray(Array[Byte](0x11, -1)))) ==
              """Const.ByteString (ByteString.mk "\x11\xff")"""
        )
        // A character above 0xFFFF has no escape in Lean, and is written as it is.
        assert(
          UplcBlaster.leanValue(Constant.String("a\"\\\n\u00e9\u20ac\uD83D\uDE00")) ==
              "Const.String \"a\\\"\\\\\\x0a\\xe9\\u20ac\uD83D\uDE00\""
        )
        // A surrogate is no character, and Lean would read its escape as another one.
        val surrogate = intercept[IllegalArgumentException](
          UplcBlaster.leanValue(Constant.String("a\uD800"))
        )
        assert(surrogate.getMessage.contains("U+d800"), surrogate.getMessage)
        val tree = Data.Constr(
          BigInt(2).pow(70),
          scalus.cardano.onchain.plutus.prelude.List(
            Data.I(BigInt(-2)),
            Data.B(ByteString.empty),
            Data.List(scalus.cardano.onchain.plutus.prelude.List(Data.I(BigInt(3)))),
            Data.Map(
              scalus.cardano.onchain.plutus.prelude.List((Data.I(BigInt(1)), Data.I(BigInt(2))))
            )
          )
        )
        assert(
          UplcBlaster.leanValue(Constant.Data(tree)) ==
              "Const.Data (Data.Constr 1180591620717411303424 [(Data.I (-2)), " +
              "(Data.B (ByteString.mk \"\")), " +
              "(Data.List [(Data.I 3)]), (Data.Map [((Data.I 1), (Data.I 2))])])"
        )
        // Values read with a renaming of the solver's characters are written as Lean's own, each
        // renamed byte the character again, in a byte string and in a Data's.
        val renaming = SmtValues.Renaming(Map(0x100 -> 0xfe, 0x10000 -> 0xff), Map.empty)
        val renamed = ByteString.fromArray(Array[Byte](0x41, -2, -1))
        val above = Character.toString(0x10000)
        assert(
          UplcBlaster.leanValue(Constant.ByteString(renamed), renaming) ==
              "Const.ByteString (ByteString.mk \"\\x41\\u0100" + above + "\")"
        )
        assert(
          UplcBlaster.leanValue(Constant.Data(Data.B(renamed)), renaming) ==
              "Const.Data (Data.B (ByteString.mk \"\\x41\\u0100" + above + "\"))"
        )

        // The count of a test's program takes the values of the variables in its scope.
        val goal = lowered(forAll[BigInt, Data]((x, d) => x == x), FunctionTable.empty)
        val values = List[Constant](Constant.Integer(BigInt(-5)), Constant.Data(Data.I(BigInt(0))))
        val text = UplcBlaster.measureSource(goal, Vector.empty, values, 400000)
        val count = "#eval measureRun leaf0.script " +
            "[Term.Const (Const.Integer (-5)), Term.Const (Const.Data (Data.I 0))] 100000"
        assert(text.linesIterator.contains(count), text)
    }

    test("Lean reads the values of a counterexample as the tactic writes them") {
        // The program says whether its byte string has four bytes, so Lean's answer shows that
        // the bytes came through: a quote, a backslash and a byte above 127 are among them.
        val sized = forAll[ByteString, Data]((b, d) => Builtins.lengthOfByteString(b) == BigInt(4))
        val goal = lowered(sized, FunctionTable.empty)
        val bytes = ByteString.fromArray(Array[Byte]('"', '\\', 0x11, -1))
        val tree = Data.Constr(
          BigInt(2).pow(70),
          scalus.cardano.onchain.plutus.prelude.List(
            Data.I(BigInt(-2)),
            Data.B(bytes),
            Data.List(scalus.cardano.onchain.plutus.prelude.List(Data.I(BigInt(3)))),
            Data.Map(scalus.cardano.onchain.plutus.prelude.List((Data.I(BigInt(1)), Data.B(bytes))))
          )
        )
        val server = leanServer
        val directory = Files.createTempDirectory("scalus-count-")
        try
            UplcBlaster.writeCheck(goal, 40, directory)
            val flats = goal.leaves.indices.map(index => directory.resolve(s"Leaf$index.flat"))
            val text = UplcBlaster.measureSource(
              goal,
              flats.toVector,
              List(Constant.ByteString(bytes), Constant.Data(tree)),
              UplcBlaster.defaultMaxHeartbeats
            )
            server.check(text, Some(2.minutes)) match
                case LeanServer.Result.Finished(messages) =>
                    assert(!messages.exists(_.severity == LeanServer.Severity.Error), messages)
                    assert(messages.exists(_.text.trim.matches("\"?\\d+ true\"?")), messages)
                case other => fail(s"expected Lean's count, got $other")
        finally Directories.remove(directory)
    }

    test("Lean reads a string as the tactic writes it, and as the program carries it") {
        // The program compares its string with a constant, so Lean's answer shows that both came
        // through: a quote, a backslash, a control character, and characters of two, three and
        // four bytes in UTF-8.
        val goal = lowered(
          forAll[String](s => s == "a\"\\\n\u00e9\u20ac\uD83D\uDE00"),
          FunctionTable.empty
        )
        val server = leanServer
        val directory = Files.createTempDirectory("scalus-count-")
        try
            UplcBlaster.writeCheck(goal, 40, directory)
            val flats = goal.leaves.indices.map(index => directory.resolve(s"Leaf$index.flat"))
            val text = UplcBlaster.measureSource(
              goal,
              flats.toVector,
              List(Constant.String("a\"\\\n\u00e9\u20ac\uD83D\uDE00")),
              UplcBlaster.defaultMaxHeartbeats
            )
            server.check(text, Some(2.minutes)) match
                case LeanServer.Result.Finished(messages) =>
                    assert(!messages.exists(_.severity == LeanServer.Severity.Error), messages)
                    assert(messages.exists(_.text.trim.matches("\"?\\d+ true\"?")), messages)
                case other => fail(s"expected Lean's count, got $other")
        finally Directories.remove(directory)
    }

    test("a case split as Blaster writes it is taken by the kernel, and so is it repaired") {
        // Blaster's optimizer rewrote a branch's binder apart from the condition: `¬ true = b` to
        // `false = b`, and `¬ (¬ p ∧ ¬ q)` to `p ∨ q`, where `dite'` asks for `¬ c`
        // (Lean-blaster#154). The kernel rejected such a run, which `#prep_uplc_run` would then
        // keep as written, for `#blaster` to expand again; `repairedDite` gives it the binders
        // `dite'` asks for. The two terms are Blaster's own tests', as the issue gives them. The
        // Lean-blaster pinned before (6c27ff9) wrote both ill-typed. The one pinned now (a069197)
        // writes them well typed, though the issue is open: the repair changes nothing the kernel
        // rejects, and is kept for a case split Blaster still writes so.
        val text =
            """import ScalusProofs.Run
              |
              |open Lean Elab Command Term Meta
              |
              |elab "#scalus_dite " name:str t:term : command => liftTermElabM do
              |  let e ← elabTermAndSynthesize t none
              |  let (written, _) ← Blaster.Optimize.command ({} : Blaster.Options.BlasterOptions) e
              |  let kernel (value : Expr) : TermElabM String := do
              |    let decl := Declaration.defnDecl {
              |      name := Name.mkSimple ("scalus_dite_" ++ name.getString), levelParams := [],
              |      type := mkSort levelZero, value := value, hints := .abbrev, safety := .safe }
              |    match (← getEnv).toKernelEnv.addDecl (← getOptions) decl with
              |    | .ok _ => pure "accepted"
              |    | .error _ => pure "rejected"
              |  let repaired := ScalusProofs.Run.repairedDite written
              |  logInfo m!"{name.getString}: written {← kernel written}, repaired {← kernel repaired}, \
              |    mismatched {ScalusProofs.Run.hasMismatchedDite repaired}"
              |
              |#scalus_dite "bool"
              |  ∀ (a b : Bool) (x y z : Nat) (f : b && (a || !a) → Nat → Nat),
              |    (if h : b && (a || !a) then (f h x + 40) - 40 else y) < z
              |
              |#scalus_dite "deMorgan"
              |  ∀ (p q : Prop) (x y z : Nat) [Decidable p] [Decidable q] (f : ¬ p ∧ ¬ q → Nat → Nat),
              |    (if h : ¬ p ∧ ¬ q then f h x else y) < z
              |""".stripMargin
        leanServer.check(text, Some(2.minutes)) match
            case LeanServer.Result.Finished(messages) =>
                assert(!messages.exists(_.severity == LeanServer.Severity.Error), messages)
                val said = messages.map(_.text.trim)
                for name <- List("bool", "deMorgan") do
                    assert(
                      said.contains(
                        s"$name: written accepted, repaired accepted, mismatched false"
                      ),
                      said
                    )
            case other => fail(s"expected Lean's verdicts, got $other")
    }

    test("an attempt of a search is given up at its own time limit") {
        // No check is answered within a millisecond, so the first attempt is given up, and the
        // search with it: a larger budget would only take longer.
        val statement = forAll[BigInt](x => x + BigInt(0) == x)
        val hurried = UplcBlaster(Budget.Auto, lean, 5.minutes).withAttemptTimeout(1.milli)
        val sought = inconclusive(statement, hurried)
        assert(
          sought.startsWith("Lean did not finish within 1 millisecond, the time of one attempt")
        )
        assert(sought.contains("The tactic sought the budget, and tried 100 steps"), sought)
        // The suite's server takes the next statement.
        assert(provenAt(statement) == 100)
    }

    test("the tactic finds a budget, from the counterexamples that smaller ones give") {
        // A closed statement, whose program needs more steps than the search starts with: a few
        // rounds of `gcd`.
        val gcd = FunctionDef(Math.gcd)
        val coprime = callRef(gcd.ref, (BigInt(-19), BigInt(14)))(r => r == BigInt(1))
        val closed = provenAt(coprime, gcd)
        assert(closed > 100, closed)
        // It is the least: one step fewer leaves the program unfinished.
        assert(inconclusive(coprime, closed - 1, 2.minutes, gcd).contains("spurious"))
        assert(proof(coprime, Budget.LeanSteps(closed), gcd).budget == closed)

        // A statement with quantified variables.
        val keyLength = forAll[BlasterOwned](o =>
            Builtins.lengthOfByteString(o.owner.key) >= BigInt(0) && o.amount == o.amount
        )
        val quantified = provenAt(keyLength)
        assert(proof(keyLength, Budget.LeanSteps(quantified)).budget == quantified)

        // A false statement is refuted, at whatever budget shows it.
        val negative = refuted(forAll[BlasterOwned](o => o.amount >= BigInt(0)), Budget.Auto)
        assert(negative.exists((name, value) => name.endsWith(".amount") && integer(value) < 0))
    }

    test("a counterexample outside its variable's type is counted, and can need every budget") {
        // Lean does not check the order of the keys of a map keyed by a case class, nor does the
        // tactic, so Lean's variable has maps whose keys are out of order, which no SortedMap is.
        // `get` stops at a greater key: on such a map it misses the second key, and the statement,
        // true of every SortedMap, is false there on the Scalus CEK. That refutes it only if the
        // map is a SortedMap, which the tactic cannot tell, and no budget proves it. The search
        // counts the counterexamples before it, which may be no SortedMap either, instead of
        // doubling the budget, and stops there.
        val secondIsFound = forAll[prelude.SortedMap[PubKeyHash, BigInt]](m =>
            m.toList match
                case prelude.List.Cons(_, prelude.List.Cons(second, _)) =>
                    m.get(second._1).isDefined
                case _ => true
        )
        val searched = inconclusive(secondIsFound, UplcBlaster(Budget.Auto, lean, 3.minutes))
        assert(searched.contains("no value of its variable's type"), searched)
        assert(searched.contains("no budget proves it"), searched)
        assert(searched.contains("only if it is a value of the type"), searched)
        assert(!searched.contains(UplcBlaster.maxDoubledBudget.toString), searched)
        // At a given budget, the count says so too.
        val atGiven = inconclusive(secondIsFound, 400, 2.minutes)
        assert(atGiven.contains("no budget proves it"), atGiven)
    }

    test("what a result rests on is hashed part by part, without Lean and without the budget") {
        val goal = lowered(forAll[BigInt](x => x + BigInt(0) == x), FunctionTable.empty)
        val fingerprint = UplcBlaster.fingerprint(goal, leanWorkspace)
        assert(fingerprint == UplcBlaster.fingerprint(goal, leanWorkspace))
        // Lean's side: its toolchain, the packages the workspace clones, CardanoLedgerApi among
        // them for the ledger's rules, and Scalus's library.
        assert(
          fingerprint.environment.keySet == Set(
            "toolchain",
            "Blaster",
            "PlutusCore",
            "CardanoLedgerApi",
            "ScalusProofs"
          )
        )
        assert(fingerprint.environment("toolchain") == LeanProofs.toolchain(leanWorkspace))
        assert(fingerprint.programs.sizeIs == goal.leaves.size)
        // Another statement over the same variable is another statement, and another program.
        val other = UplcBlaster.fingerprint(
          lowered(forAll[BigInt](x => x + BigInt(1) > x), FunctionTable.empty),
          leanWorkspace
        )
        assert(other.statement == fingerprint.statement)
        assert(other.programs != fingerprint.programs)
        val shaped = UplcBlaster.fingerprint(
          lowered(forAll[BigInt](x => !Prop(x + BigInt(0) != x)), FunctionTable.empty),
          leanWorkspace
        )
        assert(shaped.statement != fingerprint.statement)
        // The tactic gives it for its servers' workspace, whatever its budget, and none where
        // its provider does not say which workspace that is.
        def of(tactic: UplcBlaster): Option[Fingerprint] = tactic.fingerprint(goal)
        assert(of(UplcBlaster(Budget.LeanSteps(40), lean)).contains(fingerprint))
        assert(of(UplcBlaster(Budget.Auto, lean)).contains(fingerprint))
        assert(of(UplcBlaster(Budget.Auto, () => Left("no Lean here"))).isEmpty)
    }

    test("a kept proof is taken without Lean, and a kept refutation is replayed") {
        // A provider that says its workspace and has no server: whatever asks Lean fails.
        val silent = new scalus.verify.lean.LeanServerProvider {
            override def server(): Either[String, LeanServer] = Left("Lean was asked")
            override def workspace: Option[java.nio.file.Path] = Some(leanWorkspace)
        }
        val holds = forAll[BigInt](x => x + BigInt(0) == x)
        val fails = forAll[BlasterOwned](o => o.amount >= BigInt(0))
        val broken = forAll[Data](d => denotes(d.to[BlasterPair]))
        val directory = Files.createTempDirectory("scalus-kept-")
        val file = directory.resolve("Kept.proofs.json")
        def verified(
            name: String,
            prop: Prop,
            mode: KeptResults.Mode,
            servers: scalus.verify.lean.LeanServerProvider
        ): VerificationResult = {
            val verifier = Verifier.keeping(KeptResults.in(file, mode))
            verifier.verify(
              verifier.statement(name, prop),
              UplcBlaster(Budget.LeanSteps(160), servers)
            )
        }
        try
            // With Lean, once.
            assert(
              verified("holds", holds, KeptResults.Mode.Use, lean)
                  .isInstanceOf[VerificationResult.Proven]
            )
            assert(
              verified("fails", fails, KeptResults.Mode.Use, lean)
                  .isInstanceOf[VerificationResult.Refuted]
            )
            assert(
              verified("broken", broken, KeptResults.Mode.Use, lean)
                  .isInstanceOf[VerificationResult.Refuted]
            )
            val text = Files.readString(file)
            assert(
              text.contains("\"budget\": \"160\"") && text.contains("\"kind\": \"Blaster\""),
              text
            )

            // Without Lean: the proof is the kept one, and says so.
            verified("holds", holds, KeptResults.Mode.Frozen, silent) match
                case VerificationResult.Proven(proof) =>
                    val artifact = proof.artifact.asInstanceOf[UplcBlaster.Artifact]
                    assert(
                      artifact.kept && artifact.budget == 160 && artifact.kind == ProofKind.Blaster
                    )
                case other => fail(s"expected the kept proof, got $other")
            // The refutations are replayed, with the values that were kept: a number, bytes, Data.
            verified("fails", fails, KeptResults.Mode.Frozen, silent) match
                case VerificationResult.Refuted(proof) =>
                    val values =
                        proof.artifact.asInstanceOf[UplcBlaster.Artifact].counterexample.toMap
                    assert(
                      values.exists((name, value) => name.endsWith(".amount") && integer(value) < 0)
                    )
                    assert(values.exists((name, _) => name.endsWith(".owner.key")), values)
                case other => fail(s"expected the kept refutation, got $other")
            assert(
              verified("broken", broken, KeptResults.Mode.Frozen, silent)
                  .isInstanceOf[VerificationResult.Refuted]
            )

            // A statement that is another one now is stale, where no Lean is asked.
            verified(
              "holds",
              forAll[BigInt](x => x + BigInt(1) > x),
              KeptResults.Mode.Frozen,
              silent
            ) match
                case VerificationResult.Inconclusive(reason) =>
                    assert(reason.startsWith(KeptResults.stale), reason)
                    assert(reason.contains("program of test 1"), reason)
                case other => fail(s"expected a stale statement, got $other")

            // A run that recalculates asks Lean, and comes to the same.
            verified("holds", holds, KeptResults.Mode.Recalculate, lean) match
                case VerificationResult.Proven(proof) =>
                    assert(!proof.artifact.asInstanceOf[UplcBlaster.Artifact].kept)
                case other => fail(s"expected a proof, got $other")
        finally Directories.remove(directory)
    }

    test("a check that is given up says how far it had come") {
        // No Lean is asked for: these are the tactic's readings of what the server reports. The
        // commands are those of checks the tactic writes, so a change of their text shows here.
        val directory = Files.createTempDirectory("scalus-progress-")
        def commands(goal: UplcBlaster.Lowered): List[String] =
            Files.readAllLines(UplcBlaster.writeCheck(goal, 40, directory)).asScala.toList
        def command(of: List[String], start: String): String =
            of.find(_.startsWith(start)).getOrElse(fail(s"no command $start in $of"))
        val (quantified, closed) =
            try
                (
                  commands(lowered(forAll[BigInt](x => x + BigInt(0) == x), FunctionTable.empty)),
                  commands(lowered(Prop(BigInt(1) + BigInt(1) == BigInt(2)), FunctionTable.empty))
                )
            finally Directories.remove(directory)

        val worker = Started("lean", 40.seconds, Some(38.seconds))
        def at(command: String, started: Started*): Progress =
            Progress(Reached.Command(command), 27.seconds, worker :: started.toList)

        // A symbolic run that goes on: the budget lets the program run through a loop.
        val running = UplcBlaster.unfinished(2, 12000, at(command(quantified, "#prep_uplc_run")))
        assert(running.startsWith("after 27 s it was still running the program of test 1 of 2"))
        assert(running.contains("symbolically, for 12000 steps"), running)
        assert(running.contains("had not come to the solver"), running)

        // The statement had come to Blaster, which simplifies it, and then starts the solver,
        // translates the statement for it and asks it.
        val statement = command(quantified, "#blaster")
        assert(
          UplcBlaster.unfinished(2, 400, at(statement)) ==
              "Blaster had been simplifying the statement for 27 s, and had not started the solver"
        )
        assert(
          UplcBlaster.unfinished(
            2,
            400,
            at(statement, Started("z3", 9.seconds, Some(8.seconds)))
          ) ==
              "Blaster had started the solver 9 s before, and the solver had worked for 8 s of them"
        )
        assert(
          UplcBlaster.unfinished(2, 400, at(statement, Started("z3", 9.seconds, None))) ==
              "Blaster had started the solver 9 s before"
        )

        // A closed statement is evaluated.
        assert(
          UplcBlaster.unfinished(1, 400, at(command(closed, "example"))) ==
              "Lean had been evaluating the statement for 27 s"
        )
        assert(
          UplcBlaster.unfinished(2, 400, at(command(quantified, "import"))) ==
              "it was still loading the libraries and the programs"
        )

        // What is no command of the check.
        def reached(where: Reached): String =
            UplcBlaster.unfinished(2, 400, Progress(where, Duration.Zero, Nil))
        assert(reached(Reached.NotStarted).startsWith("the check had not started"))
        assert(reached(Reached.Unreported) == "Lean had not said how far the check had come")
        assert(reached(Reached.End).startsWith("Lean had run every command of the check"))
    }

    test("a check is also written where it is asked to be kept") {
        val kept = Files.createTempDirectory("scalus-kept-checks-")
        try
            val goal = lowered(forAll[BigInt](x => x + BigInt(0) == x), FunctionTable.empty)
            val result =
                UplcBlaster.check(
                  goal,
                  40,
                  UplcBlaster.defaultMaxHeartbeats,
                  leanServer,
                  None,
                  Some(kept)
                )
            assert(result.isInstanceOf[VerificationResult.Proven], result)
            // one directory for the check, with the text and the program it refers to
            val List(directory) = Files.list(kept).iterator().asScala.toList
            val leaf = directory.resolve("Leaf0.flat")
            assert(Files.isRegularFile(leaf))
            assert(Files.readString(directory.resolve("Check.lean")).contains(leaf.toString))
        finally Directories.remove(kept)
    }

    test("a tactic told where to keep its checks writes them there") {
        val kept = Files.createTempDirectory("scalus-kept-checks-")
        try
            val tactic = UplcBlaster(Budget.LeanSteps(40), lean).withChecksKeptIn(kept)
            // The other options leave it, as they leave each other.
            assert(
              tactic.withMaxHeartbeats(5).withoutTimeout.withAttemptTimeout(1.minute).keptChecks ==
                  Some(kept)
            )
            val verifier = Verifier.empty
            val statement = verifier.statement(forAll[BigInt](x => x + BigInt(0) == x))
            val result = verifier.verify(statement, tactic)
            assert(result.isInstanceOf[VerificationResult.Proven], result)
            val List(directory) = Files.list(kept).iterator().asScala.toList
            assert(Files.isRegularFile(directory.resolve("Check.lean")))
        finally Directories.remove(kept)
    }

    test("statements outside the fragment are unsupported") {
        // The tactic reports these without running Lean. A variable whose encoding is not exact,
        // as of a tree of strings, has more values than its type: where it asks for a witness it
        // is refused.
        // One constructor of a type, as List.Cons, would be a variable of the whole type.
        val cons =
            UplcBlaster.lower(forAll[prelude.List.Cons[BigInt]](_ => true), FunctionTable.empty)
        assert(cons.left.exists(_.contains("one constructor")), cons)

        val tree = exists[PlanNamedTree](_ => true)
        val trees = UplcBlaster.lower(tree, FunctionTable.empty)
        assert(trees.left.exists(_.contains("has more values as a variable than its type")), trees)

        // One constructor of `Data` is no type of Lean's: its variable would be any `Data`, and
        // the statement would be about values the Scala type does not have.
        val integers = UplcBlaster.lower(
          forAll[Data.I](i => i.value >= BigInt(0) || i.value < BigInt(0)),
          FunctionTable.empty
        )
        assert(integers.left.exists(_.contains("binder is not supported")), integers)

        // A partial call is split into two leaves, which a call's continuation cannot hold.
        val nested = UplcBlaster.lower(
          callRef(div10.ref, BigInt(1))(r => whenReturnsRef(div10.ref, r)(s => s == BigInt(1))),
          FunctionTable(div10)
        )
        assert(nested.left.exists(_.contains("whenReturns inside a call's continuation")), nested)

        // The verifier gives the reason as an unsupported result, and Lean is not asked.
        val verifier = Verifier.empty
        verifier.verify(verifier.statement(tree), UplcBlaster(Budget.LeanSteps(10), lean)) match
            case VerificationResult.Unsupported(report) =>
                val reasons = report.issues.collect {
                    case CompatibilityIssue.UnsupportedFeature(_, reason) => reason
                }
                assert(reasons.exists(_.contains("has more values as a variable")), report)
            case other => fail(s"expected an unsupported result, got $other")
    }
}
