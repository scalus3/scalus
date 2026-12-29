package scalus.compiler.sir.lowering

import org.scalatest.funsuite.AnyFunSuite
import scalus.*
import scalus.cardano.ledger.{Language, MajorProtocolVersion}
import scalus.cardano.onchain.plutus.prelude.{log, require, Spec}
import scalus.compiler.sir.SirDSL.*
import scalus.compiler.sir.transform.EraseSpecifications
import scalus.compiler.sir.{AnnotatedSIR, AnnotationsDecl, Binding, RemovedByPass, SIR, SIRBuiltins, SIRType, SirPass, TargetLoweringBackend}
import scalus.compiler.{compile, Compile, Options}
import scalus.uplc.eval.{PlutusVM, Result}
import scalus.uplc.transform.V3Optimizer
import scalus.uplc.{Constant, PlutusV3, Term}
import scalus.uplc.builtin.Data

/** A library with a function that a pass gives a meaning, `doubled`. */
@Compile
object LibraryWithPass {
    def doubled(x: BigInt): BigInt = RemovedByPass.removedBy("Doubled")
}

class UplcPipelineTest extends AnyFunSuite {

    private given PlutusVM = PlutusVM.makePlutusV3VM(MajorProtocolVersion.vanRossemPV)

    private val releaseNoTag = Options(
      generateErrorTraces = false,
      removeTraces = true,
      optimizeUplc = true
    )

    // CompiledPlutus.toUplc now delegates to UplcPipeline.run, so this no
    // longer guards the extraction itself (there is nothing left to extract
    // from). It still pins the wiring between CompiledPlutus and the
    // pipeline: same optimizer instance semantics, same language/options
    // threading, ScalusTag off so `program.term` is directly comparable.
    test("CompiledPlutus.program and UplcPipeline.run produce the same term") {
        given Options = releaseNoTag
        val compiled = PlutusV3.compile { (d: Data) =>
            val x = d.to[BigInt]
            require(x > BigInt(0))
        }
        val direct = UplcPipeline.run(
          compiled.sir,
          compiled.options,
          Language.PlutusV3,
          new V3Optimizer(compiled.options.cseIterations, compiled.options.cceEnabled)
        )
        assert(compiled.program.term == direct)
    }

    private def fixtureSir = compile { (x: BigInt) => if x > BigInt(0) then x else -x }

    test("bug 1: the backend parameter switches the backend") {
        val v3 =
            fixtureSir.toUplc(using Options())(backend = TargetLoweringBackend.SirToUplcV3Lowering)
        val scott = fixtureSir.toUplc(using Options())(backend =
            TargetLoweringBackend.ScottEncodingLowering
        )
        assert(v3 != scott, "backend parameter must not be ignored")
    }

    test("bug 2: generateErrorTraces parameter reaches the V3 backend") {
        val sirWithReq = compile { (x: BigInt) => require(x > BigInt(0), "positive") }
        val traced = sirWithReq.toUplc(using Options())(generateErrorTraces = true)
        val untraced = sirWithReq.toUplc(using Options())(generateErrorTraces = false)
        assert(traced != untraced, "generateErrorTraces must not be ignored on V3 backend")
    }

    test("bug 3: V1-targeted optimization uses V1V2Optimizer (no Case/Constr terms)") {
        val opts = Options(
          targetLoweringBackend = TargetLoweringBackend.ScottEncodingLowering,
          targetLanguage = Language.PlutusV1,
          targetProtocolVersion = MajorProtocolVersion.plominPV
        )
        val term = fixtureSir.toUplc(using opts)(optimizeUplc = true)
        assert(!term.usesConstrOrCase, "V1 scripts must not contain Case/Constr")
    }

    test("bug 4: given Options.release strips traces on the toUplc path") {
        val sirWithLog = compile { (x: BigInt) =>
            log("marker-string")
            x
        }
        val plain = sirWithLog.toUplc(using Options())()
        val release = sirWithLog.toUplc(using Options.release)()
        assert(plain.show.contains("marker-string"))
        assert(!release.show.contains("marker-string"), "removeTraces must be honored")
    }

    // --- hand-built even/odd fixture, copied from
    // scalus-core/shared/src/test/scala/scalus/compiler/sir/MutualRecursionEliminationTest.scala
    private val ann = AnnotationsDecl.empty
    private val intTp = SIRType.Integer
    private val boolTp = SIRType.Boolean
    private val intToBool = SIRType.Fun(intTp, boolTp)

    private def nVar = SIR.Var("n", intTp, ann)
    private def mVar = SIR.Var("m", intTp, ann)
    private def intConst(v: Int) = SIR.Const(Constant.Integer(v), intTp, ann)
    private def boolConst(v: Boolean) = SIR.Const(Constant.Bool(v), boolTp, ann)

    /** λn. if n == 0 then base else callee(n - 1) */
    private def stepBool(callee: String, base: Boolean): SIR =
        SIR.LamAbs(
          nVar,
          SIR.IfThenElse(
            extractAnnotated(SIRBuiltins.equalsInteger $ nVar $ intConst(0)),
            boolConst(base),
            SIR.Var(callee, intToBool, ann) $
                (SIRBuiltins.subtractInteger $ nVar $ intConst(1)),
            boolTp,
            ann
          ),
          List.empty,
          ann
        )

    /** λn. if n == 0 then base else if n == 1 then cross(n - 1) else self(n - 2).
      *
      * Both self- and cross-recursive, which is what makes the group's `$mutrec` peer itself
      * recursive - and therefore a static-argument candidate (it re-passes the peer parameters
      * unchanged on every self-call).
      */
    private def stepBoolSelfAndCross(self: String, cross: String, base: Boolean): SIR =
        SIR.LamAbs(
          nVar,
          SIR.IfThenElse(
            extractAnnotated(SIRBuiltins.equalsInteger $ nVar $ intConst(0)),
            boolConst(base),
            SIR.IfThenElse(
              extractAnnotated(SIRBuiltins.equalsInteger $ nVar $ intConst(1)),
              extractAnnotated(
                SIR.Var(cross, intToBool, ann) $
                    (SIRBuiltins.subtractInteger $ nVar $ intConst(1))
              ),
              extractAnnotated(
                SIR.Var(self, intToBool, ann) $
                    (SIRBuiltins.subtractInteger $ nVar $ intConst(2))
              ),
              boolTp,
              ann
            ),
            boolTp,
            ann
          ),
          List.empty,
          ann
        )

    private def evenOddGroup(body: AnnotatedSIR): AnnotatedSIR =
        SIR.Let(
          List(
            Binding("isEven", intToBool, stepBool("isOdd", base = true)),
            Binding("isOdd", intToBool, stepBoolSelfAndCross("isOdd", "isEven", base = false))
          ),
          body,
          SIR.LetFlags.Recursivity,
          ann
        )

    /** λm. let rec isEven, isOdd in isEven(m) - open in `m`, so the optimizer cannot constant-fold
      * the whole recursion away before we can inspect it.
      */
    private def evenOddOpen: SIR =
        SIR.LamAbs(
          mVar,
          evenOddGroup(extractAnnotated(SIR.Var("isEven", intToBool, ann) $ mVar)),
          List.empty,
          ann
        )

    test("optimized mutual recursion gets its peer parameters lifted") {
        val optimized = evenOddOpen.toUplc(using Options())(optimizeUplc = true)
        val plain = evenOddOpen.toUplc(using Options())(optimizeUplc = false)
        // MRE peer binding survives in both; the SAT fixpoint only in the optimized one
        assert(optimized.show.contains("_sat") || optimized.show.contains("$sat"))
        assert(!(plain.show.contains("_sat") || plain.show.contains("$sat")))
        // isEven(4) -> isOdd(3) -> isOdd(1) -> isEven(0) -> true
        Term.Apply(optimized, Term.Const(Constant.Integer(4))).evaluateDebug match
            case s: Result.Success => assert(s.term == Term.Const(Constant.Bool(true)))
            case f                 => fail(s"optimized mutual recursion failed: $f")
    }

    private def negated = compile { (x: BigInt) => -x }

    private def specified = compile { (x: BigInt) =>
        Spec.expects(x > BigInt(0))
        x
    }

    /** Whether `sir` has a variable of this name: a call of the function is one. */
    private def mentions(sir: SIR, name: String): Boolean =
        SIR.accumulate[Boolean](
          sir,
          false,
          Set.empty,
          (node, _, found) =>
              found || (node match
                  case SIR.Var(n, _, _)            => n == name
                  case SIR.ExternalVar(_, n, _, _) => n == name
                  case _                           => false)
        )

    test("a pass of Options.sirPasses gives the SIR that is lowered") {
        val pass = SirPass("negate")(_ => negated)
        val withPass = fixtureSir.toUplc(using Options(sirPasses = Seq(pass)))()
        assert(withPass == negated.toUplc(using Options())())
        assert(withPass != fixtureSir.toUplc(using Options())())
    }

    test("a CompiledPlutus runs the passes of its options") {
        val pass = SirPass("negate")(_ => negated)
        given Options = releaseNoTag.copy(sirPasses = Seq(pass))
        val compiled = PlutusV3.compile { (x: BigInt) => if x > BigInt(0) then x else -x }
        // the same SIR lowered with no pass: the terms have their source positions in them
        val expected = UplcPipeline.run(
          negated,
          releaseNoTag,
          Language.PlutusV3,
          new V3Optimizer(releaseNoTag.cseIterations, releaseNoTag.cceEnabled)
        )
        assert(compiled.program.term == expected)
    }

    test("code that a pass removes is refused where the pass is not given") {
        val program = compile { (x: BigInt) => LibraryWithPass.doubled(x) + BigInt(1) }
        for
            backend <- Seq(
              TargetLoweringBackend.SirToUplcV3Lowering,
              TargetLoweringBackend.SumOfProductsLowering,
              TargetLoweringBackend.ScottEncodingLowering
            )
            options <- Seq(Options.release, Options.debug)
        do
            val error = intercept[LoweringException](
              program.toUplc(using options.copy(targetLoweringBackend = backend))()
            )
            assert(error.getMessage.contains("add Doubled to Options.sirPasses"))
    }

    test("a program with the code that a pass removes is lowered after the pass") {
        // the meaning of the function in the place of its definition
        def withMeaning(sir: SIR): SIR = sir match
            case SIR.Let(bindings, body, flags, anns) =>
                val meaning = bindings.map { b =>
                    if b.name.endsWith("LibraryWithPass$.doubled") then
                        val compiled = compile { (x: BigInt) => x + x }
                        Binding(b.name, b.tp, compiled)
                    else b
                }
                SIR.Let(meaning, withMeaning(body), flags, anns)
            case other => other
        given Options = releaseNoTag.copy(sirPasses = Seq(SirPass("Doubled")(withMeaning)))
        val compiled = PlutusV3.compile { (x: BigInt) =>
            require(LibraryWithPass.doubled(x) == BigInt(6))
        }
        def run(x: BigInt) =
            (compiled.program $ Term.Const(Constant.Integer(x))).evaluateDebug.isSuccess
        assert(run(3))
        assert(!run(4))
    }

    test("a pass is given a program with the parameter that was applied to it") {
        var roots = List.empty[Boolean]
        val pass = SirPass("root") { sir =>
            roots = roots :+ sir.isInstanceOf[SIR.Apply]
            sir
        }
        given Options = releaseNoTag.copy(sirPasses = Seq(pass))
        val compiled = PlutusV3.compile { (x: BigInt) => (y: BigInt) => x + y }
        val applied = compiled(BigInt(2))
        applied.program
        assert(roots == List(true))
    }

    test("the passes run in the order given, before the compiler's own") {
        var seen = List.empty[(String, Boolean)]
        def recording(name: String) = SirPass(name) { sir =>
            seen = seen :+ (name -> mentions(sir, EraseSpecifications.Expects))
            sir
        }
        val options = Options(sirPasses = Seq(recording("first"), recording("second")))
        val term = specified.toUplc(using options)()
        // each pass is given the clause, which `EraseSpecifications` removes after them
        assert(seen == List("first" -> true, "second" -> true))
        // a pass that changes nothing leaves the script as it is
        assert(term == specified.toUplc(using Options())())
        assert(
          UplcPipeline.sirPasses(options, optimizeBooleans = false).map(_._1).take(3) ==
              List("first", "second", "EraseSpecifications")
        )
    }
}
