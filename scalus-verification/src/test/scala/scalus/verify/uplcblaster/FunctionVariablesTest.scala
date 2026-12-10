package scalus.verify.uplcblaster

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.onchain.plutus.prelude
import scalus.compiler.sir.SIRType
import scalus.uplc.builtin.Data
import scalus.verify.*
import scalus.verify.Props.*
import scalus.verify.lean.{LeanServer, LeanServerProvider}
import scalus.verify.lean.LeanServer.{Message, Result, Severity}

import java.nio.file.{Files, Path}
import scala.compiletime.testing.typeCheckErrors
import scala.concurrent.duration.*

/** Statements of every function ([[Quantifiable.function]]): what `blaster-uplc` takes of them
  * ([[FunctionVariables]]), how a proof by hand is given one, and that Lean reads the module such a
  * proof is of.
  */
class FunctionVariablesTest extends AnyFunSuite with LeanProofsSuite {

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
        // Where the statement uses it: `applied`'s test, above.
        assert(
          refused.left.exists(
            _.toString.contains(
              "p is a function, and the statement uses it at " +
                  "FunctionVariablesTest.scala:36"
            )
          ),
          refused
        )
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
        assert(
          blaster
              .prepare(goalOf("passed", passed))
              .left
              .exists(_.toString.contains("p is a function"))
        )
        val prepared = new CallsAsUnknowns(blaster)
            .prepare(goalOf("passed", passed))
            .fold(report => fail(report.toString), identity)
        assert(!prepared.lowered.binders.exists(binder => SIRType.isPolyFunOrFun(binder.tp)))
    }

    test("a proof by hand takes a function only where it stands for every value") {
        val manual = LeanManual.ofAnyRun("Vault.Proofs.Some", "Vault.Proofs.Some.p", noLean)
        // False of every function: where `f 0` returns an integer, `f 0 + 1` does. Of a lambda
        // that returns a Bool it holds, and that lambda is no function of the type.
        val witnessed = exists[BigInt => BigInt](f =>
            denotes(f(BigInt(0))) && !denotes(f(BigInt(0)) + BigInt(1))
        )
        val refused = manual.prepare(goalOf("witnessed", witnessed))
        assert(refused.left.exists(_.toString.contains("a function, which is any lambda")), refused)
        // A forAll in a premise asks for a witness as well.
        val premised = forAll[BigInt => Boolean](p => p(BigInt(0))) ==>: Prop(true)
        val refusedPremise = manual.prepare(goalOf("premised", premised))
        assert(
          refusedPremise.left.exists(_.toString.contains("a function, which is any lambda")),
          refusedPremise
        )
        assert(manual.prepare(goalOf("applied", applied)).isRight)
    }

    test("a function that no expression uses is left out wherever it stands, by every tactic") {
        // Where a witness is asked: as a variable it would stand for some value only.
        val idle = forAll[BigInt](x => (x + BigInt(0) == x) && exists[BigInt => Boolean](p => true))
        val goal = goalOf("idle", idle)
        def binders(lowered: UplcBlaster.Lowered) =
            lowered.binders.map(binder => PropIdentity.written(binder.name))
        val byBlaster = blaster.prepare(goal).fold(report => fail(report.toString), identity)
        assert(binders(byBlaster) == List("x"))
        val byHand = LeanManual
            .ofAnyRun("Vault.Proofs.Idle", "Vault.Proofs.Idle.p", noLean)
            .prepare(goal)
            .fold(report => fail(report.toString), identity)
        assert(binders(byHand.asWritten) == List("x"))
        // At a budget too: no program applies it.
        val atBudget = LeanManual("Vault.Proofs.Idle", "Vault.Proofs.Idle.p", 120, noLean)
            .prepare(goal)
            .fold(report => fail(report.toString), identity)
        assert(binders(atBudget.asWritten) == List("x"))
    }

    test("a function given as a witness is one whose code Blaster has") {
        val supplied =
            forAll[BigInt](x => existsLet[BigInt => BigInt](y => y + BigInt(1))(f => f(x) > x))
        val lowered = blaster
            .prepare(goalOf("supplied", supplied))
            .fold(report => fail(report.toString), identity)
        assert(lowered.binders.map(binder => PropIdentity.written(binder.name)) == List("x"))
    }

    test("a class with a field of a function type is not quantified over") {
        val errors = typeCheckErrors("forAll[(BigInt, BigInt => Boolean)](t => t._1 == t._1)")
        assert(errors.exists(_.message.contains("a field of a function type")), errors)
        assertCompiles("forAll[(BigInt, Boolean)](t => t._1 == t._1)")
    }

    /** Lean reads `written`, whose programs are written in a directory of the test. */
    private def readByLean(written: UplcBlaster.StatementModule): Unit = {
        written.programs.foreach((path, program) =>
            Files.writeString(Path.of(path), UplcBlaster.programHex(program))
        )
        proofs.requireLean()
        proofs.leanServer.check(written.text, Some(5.minutes)) match
            case Result.Finished(messages) =>
                val errors = messages.filter(_.severity == Severity.Error)
                assert(errors.isEmpty, errors.map((m: Message) => s"${m.line}: ${m.text}"))
            case other => fail(s"Lean did not read the module: $other")
    }

    test("Lean reads the module of a proof by hand of every function, of runs of any length") {
        val goal = goalOf("applied", applied)
        val ofAnyRun = LeanManual
            .ofAnyRun("Vault.Proofs.Applied", "Vault.Proofs.Applied.p", noLean)
            .prepare(goal)
            .fold(report => fail(report.toString), identity)
        readByLean(
          UplcBlaster.anyRunStatementModule(
            ofAnyRun.asWritten,
            400000,
            "Scalus.FunctionVariablesTest.applied_any_run",
            Files.createTempDirectory("scalus-function-any").toString
          )
        )
        // At a budget the module runs the programs ahead, and Lean's run of a lambda whose body
        // it does not know does not end.
        val atBudget = LeanManual("Vault.Proofs.Applied", "Vault.Proofs.Applied.p", 120, noLean)
            .prepare(goal)
        assert(atBudget.left.exists(_.toString.contains("LeanManual.ofAnyRun")), atBudget)
    }

    test("a statement of every function is not exported to the Universal Annotation Language") {
        val lowered = UplcBlaster.lower(applied, FunctionTable()).fold(fail(_), identity)
        val exported = UplcBlaster.ualStatement(lowered, 100, "applied")
        assert(exported.left.exists(_.contains("no value of a function")), exported)
    }
}
