package scalus.uplc.jit

import scalus.uplc.eval.PlutusConformanceTest

/** The Plutus conformance corpus, evaluated with the JIT instead of the CEK machine.
  *
  * The corpus is generated under builtin semantics variant E (PlutusV3 at PV11); the cases that
  * case on `Data` run at PV12, under variant G, which differs from E only in integer bounds these
  * cases do not reach. Both are the scope of the JIT, and [[PlutusConformanceTest]] builds its
  * machine parameters from the variant-E reference cost models. [[JitConformanceChecks]] replaces
  * its check of each case.
  */
class JitConformanceTest extends PlutusConformanceTest, JitConformanceChecks {

    test("count of cases whose expected result is compared only as a function") {
        val functionLike = discoveredCases.count { name =>
            expectationOf(name) == CaseExpectation.TermAndBudget &&
            JitCekDiff.isFunctionLike(expectedTerm(name))
        }
        info(s"$functionLike of ${discoveredCases.size} cases expect a function result")
    }
}
