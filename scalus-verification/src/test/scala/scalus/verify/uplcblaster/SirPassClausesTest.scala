package scalus.verify.uplcblaster

import org.scalatest.funsuite.AnyFunSuite
import scalus.*
import scalus.cardano.onchain.plutus.prelude.Spec
import scalus.compiler.Compile
import scalus.compiler.sir.{AnnotatedSIR, AnnotationsDecl, Binding, SIR, SIRType, SirPass}
import scalus.compiler.sir.transform.EraseSpecifications
import scalus.uplc.{Constant, PlutusV3}
import scalus.verify.*

@Compile
object SirPassExamples {

    /** States a clause where it is inlined, also in a condition. */
    inline def positive(x: BigInt): Boolean = {
        Spec.expects(x > BigInt(-1000))
        x > BigInt(0)
    }

    def stated(x: BigInt): BigInt = {
        Spec.ensures(positive(x))
        x
    }
}

/** The passes of `Options.sirPasses` and the clauses of a specification, which the verifier reads
  * after them. The functions are those of `SpecificationsTest`.
  */
class SirPassClausesTest extends AnyFunSuite {

    private def passed(name: String)(change: Binding => Option[Binding]): SirPass = {
        def definitions(sir: SIR): SIR = sir match
            case SIR.Decl(data, inner) => SIR.Decl(data, definitions(inner))
            case SIR.Let(bindings, body, flags, anns) if bindings.forall(_.name.contains('.')) =>
                bindings.flatMap(change) match
                    case Nil  => definitions(body)
                    case kept => SIR.Let(kept, definitions(body), flags, anns)
            case program => program
        SirPass(name)(definitions)
    }

    private inline def afterPass(name: String, inline f: (BigInt, BigInt, BigInt) => BigInt)(
        pass: SirPass
    ): FunctionDef[(BigInt, BigInt, BigInt), BigInt] =
        FunctionDef.fromCompiled(
          FunctionDef.qualified[(BigInt, BigInt, BigInt), BigInt](
            s"scalus.verify.uplcblaster.SpecifiedExamples$$.$name",
            3
          ),
          PlutusV3.compile(f)(using UplcBlaster.options.copy(sirPasses = Seq(pass)))
        )

    test("a pass that loses a clause is refused, of the function or of one it calls") {
        val erasing = SirPass("erasing")(EraseSpecifications(_))
        val own = intercept[IllegalArgumentException](
          afterPass("clamp", SpecifiedExamples.clamp)(erasing)
        ).getMessage
        assert(own.contains("(erasing) lose clauses of clamp"), own)
        assert(own.contains("Spec.expects at SpecificationsTest.scala:"), own)
        assert(own.contains(" ensuring at SpecificationsTest.scala:"), own)

        val ofHelper = passed("helper") { b =>
            Some(
              if b.name.endsWith(".clamp") then b.copy(value = EraseSpecifications(b.value)) else b
            )
        }
        val called = intercept[IllegalArgumentException](
          afterPass("guarded", SpecifiedExamples.guarded)(ofHelper)
        ).getMessage
        assert(called.contains("Spec.expects at SpecificationsTest.scala:"), called)
    }

    test("a pass that writes a condition in another way keeps the clause") {
        def rewritten(sir: SIR): SIR = sir match
            case lam: SIR.LamAbs => lam.copy(term = rewritten(lam.term))
            case let: SIR.Let =>
                let.copy(
                  bindings = let.bindings.map(b => b.copy(value = rewritten(b.value))),
                  body = rewritten(let.body)
                )
            case SIR.Apply(
                  spec @ SIR.ExternalVar(_, EraseSpecifications.Expects, _, _),
                  condition,
                  tp,
                  anns
                ) =>
                SIR.Apply(spec, SIR.Not(SIR.Not(condition, anns), anns), tp, anns)
            case SIR.Apply(f, arg, tp, anns) =>
                (rewritten(f), rewritten(arg)) match
                    case (f: AnnotatedSIR, arg: AnnotatedSIR) => SIR.Apply(f, arg, tp, anns)
                    case _                                    => sir
            case _ => sir
        val pass = passed("rewriting")(b => Some(b.copy(value = rewritten(b.value))))
        val before = FunctionDef(SpecifiedExamples.clamp)
        val after = afterPass("clamp", SpecifiedExamples.clamp)(pass)
        assert(after(Representation.Sir) != before(Representation.Sir))
        assert(Specifications.read(after).nonEmpty)
    }

    test("a pass can drop a function that nothing calls any more, with its clauses") {
        val first = scalus.compiler.compile((x: BigInt, lo: BigInt, hi: BigInt) => lo)
        val pass = passed("inlining") { b =>
            if b.name.endsWith(".clamp") then None
            else if b.name.endsWith(".guarded") then Some(b.copy(value = first))
            else Some(b)
        }
        val guarded = afterPass("guarded", SpecifiedExamples.guarded)(pass)
        assert(!guarded(Representation.Sir).toString.contains("clamp"))
    }

    test("a pass that moves a function and loses its clauses is refused") {
        val anns = AnnotationsDecl.empty
        val erased = passed("moving") { b =>
            Some(
              if b.name.endsWith(".clamp") then b.copy(value = EraseSpecifications(b.value)) else b
            )
        }
        // a value of the pass's own around the definitions: they are not at the head any more
        def around(sir: SIR): SIR = sir match
            case SIR.Decl(data, inner) => SIR.Decl(data, around(inner))
            case program =>
                val one = SIR.Const(Constant.Integer(1), SIRType.Integer, anns)
                val value = Binding("value", SIRType.Integer, one)
                SIR.Let(List(value), program, SIR.LetFlags.None, anns)
        val error = intercept[IllegalArgumentException](
          afterPass("guarded", SpecifiedExamples.guarded)(
            SirPass("moving")(sir => around(erased(sir)))
          )
        ).getMessage
        assert(error.contains("Spec.expects at SpecificationsTest.scala:"), error)
        // moved with its clauses, it is as it was
        afterPass("guarded", SpecifiedExamples.guarded)(SirPass("moving")(around))
    }

    test("a pass can drop an unused function of a script applied to its parameter") {
        val first = scalus.compiler.compile((x: BigInt, lo: BigInt, hi: BigInt) => lo)
        val inlining = passed("inlining") { b =>
            if b.name.endsWith(".clamp") then None
            else if b.name.endsWith(".guarded") then Some(b.copy(value = first))
            else Some(b)
        }
        val pass = SirPass("inlining") {
            case SIR.Apply(f, arg, tp, anns) =>
                inlining(f) match
                    case f: AnnotatedSIR => SIR.Apply(f, arg, tp, anns)
                    case other           => fail(s"a declaration in an application: $other")
            case sir => inlining(sir)
        }
        val script = PlutusV3.compile((x: BigInt) =>
            (lo: BigInt) => (hi: BigInt) => SpecifiedExamples.guarded(x, lo, hi)
        )(using UplcBlaster.options.copy(sirPasses = Seq(pass)))
        val applied = FunctionDef.fromCompiled(
          FunctionDef.synthetic[(BigInt, BigInt), BigInt]("applied", 2),
          script(BigInt(1))
        )
        assert(!applied(Representation.Sir).toString.contains("clamp"))
    }

    test("a condition written in another way need not keep the clauses inlined into it") {
        def rewritten(sir: SIR): SIR = sir match
            case lam: SIR.LamAbs => lam.copy(term = rewritten(lam.term))
            case let: SIR.Let =>
                let.copy(
                  bindings = let.bindings.map(b => b.copy(value = rewritten(b.value))),
                  body = rewritten(let.body)
                )
            case apply @ SIR.Apply(
                  SIR.ExternalVar(_, EraseSpecifications.Ensures, _, _),
                  condition: SIR.LamAbs,
                  _,
                  anns
                ) =>
                val holds = SIR.Const(Constant.Bool(true), SIRType.Boolean, anns)
                apply.copy(arg = condition.copy(term = holds))
            case _ => sir
        def compiled(passes: SirPass*) = FunctionDef.fromCompiled(
          FunctionDef.qualified[BigInt, BigInt](
            "scalus.verify.uplcblaster.SirPassExamples$.stated"
          ),
          PlutusV3.compile(SirPassExamples.stated)(using
            UplcBlaster.options.copy(sirPasses = passes)
          )
        )
        def expects(function: FunctionDef[BigInt, BigInt]): Boolean =
            Obligations
                .sites(function(Representation.Sir), Map(EraseSpecifications.Expects -> 1))
                .nonEmpty
        assert(expects(compiled()), "the condition has a clause in it")
        val pass = passed("rewriting")(b => Some(b.copy(value = rewritten(b.value))))
        val after = compiled(pass)
        assert(!expects(after))
        assert(Specifications.read(after).nonEmpty)
    }
}
