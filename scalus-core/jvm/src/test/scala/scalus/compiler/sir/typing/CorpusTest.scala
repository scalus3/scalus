package scalus.compiler.sir.typing

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.onchain.plutus.prelude
import scalus.compiler.compile
import scalus.compiler.sir.SIR
import scalus.testing.regression.cosmex20251107.minimized.CosmexContract

/** The corpus test of scalus-core: the type checker on each module that the plugin made in the main
  * sources and in the test sources of scalus-core, and on the code of each validator that has no
  * module.
  *
  * spec [sir-types.test.corpus] [sir-types.test.corpus-validators]
  *
  * The known violations are in `sir-types-baseline.txt`, and the depth flows, the partial flows and
  * the forall moves in `sir-types-flows.txt`, beside this test in the test resources. To accept a
  * new finding, check it, then add the line that the failure message prints, with a reason.
  */
class CorpusTest extends AnyFunSuite {

    private val baselineFile = "scalus/compiler/sir/typing/sir-types-baseline.txt"

    /** spec [sir-types.test.flows-pinned] */
    private val flowsFile = "scalus/compiler/sir/typing/sir-types-flows.txt"

    private lazy val main = CompiledModules.near(prelude.List.getClass)
    private lazy val tests = CompiledModules.near(getClass)
    private lazy val report = TypeChecker.checkModules(main ++ tests, Nil)

    /** Each validator of the test sources that has no module, by class name, with its program. The
      * plugin writes no module for it: each of its members is `inline`, so its code is only in the
      * body of a program that compiles it.
      */
    private val validators: List[(String, () => SIR)] = List(
      CosmexContract.getClass.getName -> (() => compile(CosmexContract.validate))
    )

    /** The objects of the test sources that have an empty module and no code of their own: they
      * hold declarations and `inline` members, whose code is in the programs that use them.
      */
    private val holders: List[String] = List(
      "scalus.cardano.onchain.plutus.prelude.LogTestDefs$",
      "scalus.cardano.onchain.plutus.prelude.VarargsHolder$",
      "scalus.compiler.FieldAnnotationTestDefs$",
      "scalus.testing.regression.hydrozoa20250804.ByteStringExtensions$"
    )

    /** The findings of the modules, and of the body of each program of `validators`, under the
      * class name of its validator.
      */
    private lazy val findings = report.findings ++ validators.flatMap((name, program) =>
        Passes.body(name, program(), main ++ tests, report)
    )

    test(
      "the modules of scalus-core have the violations of the baseline only [sir-types.baseline.new] [sir-types.baseline.stale]"
    ) {
        assert(main.exists(_.name == "scalus.cardano.onchain.plutus.prelude.List$"))
        assert(tests.nonEmpty)
        val definitions = (main ++ tests).map(_.defs.length).sum
        info(s"modules: ${main.length} in the main sources, ${tests.length} in the test sources")
        info(s"definitions: $definitions")
        // spec [sir-types.measure.by-rule]
        Measures.lines(report).foreach(line => info(line))
        // spec [sir-types.baseline.file]
        info(s"validators with no module: ${validators.length}")
        CompiledModules.baselineDifference(getClass, baselineFile, findings).foreach(fail(_))
    }

    test(
      "each object of scalus-core with a module has a definition [sir-types.test.corpus-validators]"
    ) {
        // An object with no definition that is not `inline`, such as a validator, has no module.
        // The main sources have none. Each object of the test sources with no module is in one
        // of the two lists, so that a new one fails here.
        assert(CompiledModules.withNoDefinition(prelude.List.getClass) == Nil)
        val withNoModule = CompiledModules.withNoDefinition(getClass)
        assert(withNoModule.sorted == (validators.map(_._1) ++ holders).sorted)
    }

    test(
      "the modules of scalus-core have the flows of their file only [sir-types.test.flows-pinned]"
    ) {
        CompiledModules
            .baselineDifference(getClass, flowsFile, findings, Baseline.flowKey)
            .foreach(fail(_))
    }
}
