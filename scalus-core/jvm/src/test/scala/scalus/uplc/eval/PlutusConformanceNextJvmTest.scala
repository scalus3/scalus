package scalus
package uplc
package eval

/** The conformance corpus of a later plutus than the production node's, run at protocol version 12
  * (Dijkstra): `plutus-next`, which `flake.nix` links to the sources of plutus 1.73.0.0.
  *
  * The pinned corpus ([[PlutusConformanceJvmTest]], plutus 1.70) follows the production node at
  * protocol version 11. This one checks what plutus changed for protocol version 12 since: builtin
  * semantics variant G, the programs of Plutus Core 1.2.0, the batch 7 builtins. Every case runs on
  * the machine of protocol version 12, as a program of the version it declares, with the reference
  * cost models of that plutus, from which its budgets come.
  */
class PlutusConformanceNextJvmTest extends PlutusConformanceTest {

    private inline def casesIn(inline corpus: String): List[String] =
        ${ scalus.utils.Macros.conformanceEvaluationCasesInImpl('corpus) }

    private inline def flatCasesIn(inline corpus: String): List[String] =
        ${ scalus.utils.Macros.conformanceFlatCasesInImpl('corpus) }

    override protected def discoveredCases: List[String] = casesIn("plutus-next/plutus-conformance")

    override protected def discoveredFlatCases: List[String] =
        flatCasesIn("plutus-next/plutus-conformance")

    override protected def path: String =
        "plutus-next/plutus-conformance/test-cases/uplc/evaluation"

    override protected def referenceCostModels: String = "plutus-next/plutus-core/cost-model/data"

    override protected def checksPinnedCorpus: Boolean = false

    override protected def vmFor(name: String): PlutusVM = dijkstraVM

    override protected def evaluatedVersion(
        name: String,
        declared: (Int, Int, Int)
    ): (Int, Int, Int) =
        declared

    /** The builtins of batch 7 (CIP-168), which Scalus does not have yet. A `def`: the constructor
      * of [[PlutusConformanceTest]] reads [[ignoredCases]] before the fields of this class are set.
      */
    private def batch7 =
        List("multiIndexArray", "policies", "assetCount", "keepPolicies", "dropPolicies")

    /** The cases of [[batch7]], as text and as flat. Every other case of the corpus passes. */
    private lazy val batch7Cases: Map[String, String] =
        discoveredCases
            .filter(name => batch7.exists(b => name.startsWith(s"builtin/semantics/$b/")))
            .map(_ -> "batch 7 builtin, not in Scalus yet (step 0c of docs/design/plutus4/plan.md)")
            .toMap

    override protected def ignoredCases: Map[String, String] = batch7Cases
}
