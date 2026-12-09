package scalus.verify.uplcblaster

import org.scalatest.funsuite.AnyFunSuite
import scalus.verify.*
import scalus.verify.Props.clause

/** A clause found by its condition as a test writes it ([[Props.clause]]), on the functions of
  * [[SpecificationsTest]].
  */
class ClauseExpressionTest extends AnyFunSuite {

    private val entry = FunctionDef.named("entry", (x: BigInt) => SpecifiedHandler.entry(x))

    test("an inline handler's clause, found by its condition, is a guarantee of its entry") {
        val found = clause(SpecifiedHandler.handle)(x => x >= BigInt(5))
        assert(found.kind == Clause.Kind.Ensures)
        assert(found.where == "Spec.ensures at SpecificationsTest.scala:226", found)
        // The statement of it is the one the verifier declares of the clause in the entry's code.
        val verifier = Verifier.empty
        verifier.addFunction(entry)
        val guarantees = verifier.guarantees(entry.ref)
        assert(guarantees.statements.size == 1)
        assert(verifier.guaranteeOf(found) == guarantees.statements.head)
    }

    test("the names of the parameters are not part of the condition") {
        // Found outside `assert`: inside a macro's argument, inlined code has the position of the
        // macro's call, and the clause would be placed there.
        val renamed = clause(SpecifiedHandler.handle)(limit => limit >= BigInt(5))
        val asInTheCode = clause(SpecifiedHandler.handle)(x => x >= BigInt(5))
        assert(renamed == asInTheCode)
    }

    test("of two clauses of a method, the one with the condition") {
        // `bounded` states `Spec.ensures(x <= limit)` and an `ensuring` of its result.
        val found = clause(SpecifiedExamples.bounded)((x, limit) => x <= limit)
        assert(found.where == "Spec.ensures at SpecificationsTest.scala:96", found)
    }

    test("a condition that calls a function") {
        val found = clause(SpecifiedExamples.mentions)(x =>
            SpecifiedExamples.clamp(x, BigInt(10), BigInt(0)) == BigInt(10)
        )
        assert(found.where == "Spec.ensures at SpecificationsTest.scala:57", found)
    }

    test("a condition no clause has: the clauses, and where the nearest differs") {
        val error = intercept[IllegalArgumentException](
          clause(SpecifiedHandler.handle)(x => x > BigInt(5))
        )
        assert(error.getMessage.contains("no Spec.ensures of the function"), error.getMessage)
        assert(
          error.getMessage.contains("the nearest, Spec.ensures at SpecificationsTest.scala:226"),
          error.getMessage
        )
    }

    test("a function that states no Spec.ensures") {
        val error = intercept[IllegalArgumentException](
          clause(SpecifiedExamples.plain)(x => x > BigInt(0))
        )
        assert(error.getMessage.contains("states no Spec.ensures"), error.getMessage)
    }

    test("a clause of no statement among the guarantees is named") {
        val verifier = Verifier.empty
        verifier.addFunction(entry)
        verifier.guarantees(entry.ref)
        val other = clause(SpecifiedExamples.bounded)((x, limit) => x <= limit)
        val error = intercept[NoSuchElementException](verifier.guaranteeOf(other))
        assert(error.getMessage.contains("SpecificationsTest.scala:96"), error.getMessage)
    }
}
