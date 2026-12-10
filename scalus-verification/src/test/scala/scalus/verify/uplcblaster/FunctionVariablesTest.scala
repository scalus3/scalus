package scalus.verify.uplcblaster

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.onchain.plutus.prelude
import scalus.uplc.builtin.Data
import scalus.verify.*
import scalus.verify.Props.*
import scalus.verify.lean.{LeanServer, LeanServerProvider}

import java.nio.file.Path
import scala.concurrent.duration.*

/** Statements of every function ([[Quantifiable.function]]): what `blaster-uplc` takes of them
  * ([[FunctionVariables]]), and how a proof by hand is given one. Without Lean.
  */
class FunctionVariablesTest extends AnyFunSuite {

    private val noLean = new LeanServerProvider {
        def server(): Either[String, LeanServer] = Left("no Lean here")
        override def workspace: Option[Path] = None
    }

    private val blaster = UplcBlaster(Budget.Auto, noLean, 1.minute)

    private def goalOf(name: String, prop: Prop): Goal = {
        val verifier = Verifier.empty
        verifier.goalOf(verifier.statement(name, prop))
    }

    /** A test that applies the function: no tactic knows its code. */
    private val applied =
        forAll[Data => Boolean, Data]((p, d) => p(d) || !p(d))

    test("Blaster takes no statement that applies a function, and says why") {
        val refused = blaster.prepare(goalOf("applied", applied))
        assert(refused.isLeft)
        assert(refused.left.exists(_.toString.contains("p is a function")), refused)
        assert(refused.left.exists(_.toString.contains("lean-manual")), refused)
    }

    test("a proof by hand is given a function as a lambda of any body") {
        val prepared = LeanManual
            .ofAnyRun("Vault.Proofs.Applied", "Vault.Proofs.Applied.p", noLean)
            .prepare(goalOf("applied", applied))
            .fold(report => fail(report.toString), identity)
        val written =
            UplcBlaster.anyRunStatementModule(prepared.lowered, 400000, "Vault.Generated.p", "p")
        // Every function is a lambda, and only a lambda: a term that fails is no function.
        assert(written.text.contains("(x0 : Term)"), written.text)
        assert(written.text.contains("Term.Lam x0"), written.text)
    }

    test("a function that no expression uses is left out of Blaster's statement") {
        val unused = forAll[Data => Boolean, BigInt]((p, x) => x + BigInt(0) == x)
        val lowered = blaster
            .prepare(goalOf("unused", unused))
            .fold(report => fail(report.toString), identity)
        assert(lowered.binders.map(binder => PropIdentity.written(binder.name)) == List("x"))
    }

    test("a function passed only to a walk is used by no expression once the walk is an unknown") {
        val passed = forAll[BigInt => Boolean, prelude.List[BigInt]]((p, xs) =>
            xs.exists(p) || !xs.exists(p)
        )
        assert(blaster.prepare(goalOf("passed", passed)).isLeft)
        val prepared = new CallsAsUnknowns(blaster)
            .prepare(goalOf("passed", passed))
            .fold(report => fail(report.toString), identity)
        assert(!prepared.lowered.binders.exists(binder => SirTypes.isFunction(binder.tp)))
    }

    test("a statement of every function is not exported to the Universal Annotation Language") {
        val lowered = UplcBlaster.lower(applied, FunctionTable()).fold(fail(_), identity)
        val exported = UplcBlaster.ualStatement(lowered, 100, "applied")
        assert(exported.left.exists(_.contains("no value of a function")), exported)
    }
}
