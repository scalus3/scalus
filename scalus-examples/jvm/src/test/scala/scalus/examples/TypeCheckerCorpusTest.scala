package scalus.examples

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.onchain.plutus.prelude
import scalus.compiler.Options
import scalus.compiler.sir.SIR
import scalus.compiler.sir.typing.{Baseline, CompiledModules, Measures, Passes, TypeChecker}
import scalus.examples.auction.{AuctionValidator, UnfixedAuctionValidator}
import scalus.examples.betting.BettingValidator
import scalus.examples.bilinearAccumulator.AllowlistValidator
import scalus.examples.decentralizedidentity.DecentralizedIdentityValidator
import scalus.examples.escrow.EscrowValidator
import scalus.examples.factory.FactoryExample
import scalus.examples.htlc.HtlcValidator
import scalus.examples.linkedlist.LinkedListValidator
import scalus.examples.paymentsplitter.NaivePaymentSplitterValidator
import scalus.examples.setbench.*
import scalus.examples.simpletransfer.SimpleTransferValidator
import scalus.uplc.PlutusV3

/** The corpus test of scalus-examples: the SIR type checker on each module that the plugin made in
  * the main sources of scalus-examples, and on the code of each validator that has no module. An
  * external variable can name each definition of the main sources of scalus-core.
  *
  * spec [sir-types.test.corpus] [sir-types.test.corpus-validators]
  *
  * The known violations are in `sir-types-baseline.txt`, and the depth flows, the partial flows and
  * the forall moves in `sir-types-flows.txt`, beside this test in the test resources. To accept a
  * new finding, check it, then add the line that the failure message prints, with a reason.
  */
class TypeCheckerCorpusTest extends AnyFunSuite {

    given Options = Options.release

    private val baselineFile = "scalus/examples/sir-types-baseline.txt"

    /** spec [sir-types.test.flows-pinned] */
    private val flowsFile = "scalus/examples/sir-types-flows.txt"

    private lazy val core = CompiledModules.near(prelude.List.getClass)
    private lazy val examples = CompiledModules.near(HtlcValidator.getClass)

    /** The modules that a validator of scalus-examples is linked from. */
    private lazy val linkable =
        core ++ CompiledModules.near(scalus.patterns.LinkedList.getClass) ++ examples

    private lazy val fromLinkable = Passes.moduleReport(linkable)

    private lazy val report = TypeChecker.checkModules(examples, core)

    /** Each object of scalus-examples that has no module, by class name, with its program.
      *
      * The plugin writes no module for these validators: each of their members is `inline`, so
      * their code is only in the body of a program that compiles them. The test of
      * `[sir-types.test.corpus-validators]` fails when this list misses one.
      */
    private val validators: List[(String, () => SIR)] = List(
      named(HelloCardano)(PlutusV3.compile(HelloCardano.validate).sir),
      named(MembershipTokenValidator)(PlutusV3.compile(MembershipTokenValidator.validate).sir),
      named(PreimageValidatorV3)(PlutusV3.compile(PreimageValidatorV3.validate).sir),
      named(AuctionValidator)(PlutusV3.compile(AuctionValidator.validate).sir),
      named(UnfixedAuctionValidator)(PlutusV3.compile(UnfixedAuctionValidator.validate).sir),
      named(BettingValidator)(PlutusV3.compile(BettingValidator.validate).sir),
      named(AllowlistValidator)(PlutusV3.compile(AllowlistValidator.validate).sir),
      named(DecentralizedIdentityValidator)(
        PlutusV3.compile(DecentralizedIdentityValidator.validate).sir
      ),
      named(EscrowValidator)(PlutusV3.compile(EscrowValidator.validate).sir),
      named(FactoryExample)(PlutusV3.compile(FactoryExample.validate).sir),
      named(LinkedListValidator)(PlutusV3.compile(LinkedListValidator.validate).sir),
      named(NaivePaymentSplitterValidator)(
        PlutusV3.compile(NaivePaymentSplitterValidator.validate).sir
      ),
      named(SetBenchAccValidator)(PlutusV3.compile(SetBenchAccValidator.validate).sir),
      named(SetBenchImtValidator)(PlutusV3.compile(SetBenchImtValidator.validate).sir),
      named(SetBenchMpf16bLightValidator)(
        PlutusV3.compile(SetBenchMpf16bLightValidator.validate).sir
      ),
      named(SetBenchMpf16bValidator)(PlutusV3.compile(SetBenchMpf16bValidator.validate).sir),
      named(SetBenchMpf16oLightValidator)(
        PlutusV3.compile(SetBenchMpf16oLightValidator.validate).sir
      ),
      named(SetBenchMpf16oValidator)(PlutusV3.compile(SetBenchMpf16oValidator.validate).sir),
      named(SimpleTransferValidator)(PlutusV3.compile(SimpleTransferValidator.validate).sir)
    )

    private def named(validator: AnyRef)(program: => SIR): (String, () => SIR) =
        validator.getClass.getName -> (() => program)

    /** The findings of the modules, and of the body of each program of `validators`, under the
      * class name of its validator, with each violation of a declaration that no module has.
      */
    private lazy val findings =
        report.findings ++ validators.flatMap((name, program) =>
            Passes.body(name, program(), linkable, fromLinkable)
        )

    test(
      "the modules of scalus-examples have the violations of the baseline only [sir-types.baseline.new] [sir-types.baseline.stale]"
    ) {
        assert(core.exists(_.name == "scalus.cardano.onchain.plutus.prelude.List$"))
        assert(examples.exists(_.name == "scalus.examples.htlc.HtlcValidator$"))
        info(s"modules: ${examples.length}, definitions: ${examples.map(_.defs.length).sum}")
        info(s"validators with no module: ${validators.length}")
        // spec [sir-types.measure.by-rule]
        Measures.lines(report).foreach(line => info(line))
        // spec [sir-types.baseline.file]
        CompiledModules.baselineDifference(getClass, baselineFile, findings).foreach(fail(_))
    }

    test(
      "the modules of scalus-examples have the flows of their file only [sir-types.test.flows-pinned]"
    ) {
        CompiledModules
            .baselineDifference(getClass, flowsFile, findings, Baseline.flowKey)
            .foreach(fail(_))
    }

    test(
      "the test compiles each object of scalus-examples that has no module [sir-types.test.corpus-validators]"
    ) {
        val withNoModule = CompiledModules.withNoDefinition(HtlcValidator.getClass)
        assert(withNoModule.sorted == validators.map(_._1).sorted)
    }
}
