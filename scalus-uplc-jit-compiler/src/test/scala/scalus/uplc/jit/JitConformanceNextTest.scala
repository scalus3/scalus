package scalus.uplc.jit

import scalus.uplc.eval.PlutusConformanceNextJvmTest

/** The cases of the batch 7 builtins (CIP-168) of the plutus 1.73 corpus, evaluated with the JIT at
  * protocol version 12 (variant G): the corpus, machine and reference cost models of
  * [[PlutusConformanceNextJvmTest]], the checks of [[JitConformanceChecks]]. `multiIndexArray` has
  * a hand-written method in [[BuiltinImpls]]; the other four run through [[CekBridge]].
  */
class JitConformanceNextTest extends PlutusConformanceNextJvmTest, JitConformanceChecks {

    private def batch7 =
        List("multiIndexArray", "policies", "assetCount", "keepPolicies", "dropPolicies")

    override protected def discoveredCases: List[String] =
        super.discoveredCases.filter(name =>
            batch7.exists(b => name.startsWith(s"builtin/semantics/$b/"))
        )
}
