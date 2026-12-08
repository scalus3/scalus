package scalus.compiler.sir.typing

import org.scalatest.funsuite.AnyFunSuite
import scalus.*
import scalus.cardano.onchain.plutus.prelude
import scalus.cardano.onchain.plutus.prelude.log
import scalus.compiler.{compile, SpecExamples}
import scalus.compiler.sir.lowering.MutualRecursionTestDefs
import scalus.compiler.sir.SIR

/** The SIR type checker after each SIR pass, on three linked programs. Each test checks that one
  * pass has work in its program: `MutualRecursionElimination`, in the pipeline and in `lower`, and
  * `EraseSpecifications`, which change no program of `TypeCheckerPassTest` of scalus-examples, and
  * `RemoveTraces`.
  *
  * spec [sir-types.test.after-pass] [sir-types.test.pass-has-work]
  */
class LinkedPassTest extends AnyFunSuite {

    /** spec [sir-types.test.linked-modules] */
    private lazy val core = CompiledModules.near(prelude.List.getClass)

    /** The modules that the linker links a program of these tests from. */
    private lazy val modules = core ++ CompiledModules.near(getClass)

    private lazy val fromModules = Passes.moduleReport(modules)

    /** The findings that the linker and each pass add, and the violations, the depth flows and the
      * partial flows of the body: these small programs have none.
      */
    private def added(name: String, linked: SIR): Seq[String] =
        Passes.describeAdded(name, linked, modules, fromModules, core, _ => true)

    private def hasWork(pass: String, linked: SIR): Unit =
        assert(Passes.withWork(linked).contains(pass), s"$pass has no work")

    test(
      "no SIR pass adds a violation to two functions that call each other [sir-types.test.pass-adds-none]"
    ) {
        val linked = compile { MutualRecursionTestDefs.isEven(BigInt(10)) }
        hasWork("MutualRecursionElimination", linked)
        // `lower` alone, as a backend that a caller constructs directly runs it.
        hasWork("lower: MutualRecursionElimination", linked)
        assert(added("isEven", linked) == Nil)
    }

    test("no SIR pass adds a violation to a program with a trace [sir-types.test.pass-adds-none]") {
        val linked = compile { (x: BigInt) =>
            log("marker-string")
            x
        }
        hasWork("RemoveTraces", linked)
        assert(added("traced", linked) == Nil)
    }

    test(
      "no SIR pass adds a violation to a program with specification clauses [sir-types.test.pass-adds-none]"
    ) {
        val linked = compile { SpecExamples.clampSpecified(BigInt(5), BigInt(0), BigInt(3)) }
        hasWork("EraseSpecifications", linked)
        assert(added("specified", linked) == Nil)
    }
}
