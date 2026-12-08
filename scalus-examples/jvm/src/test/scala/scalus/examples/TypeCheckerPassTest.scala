package scalus.examples

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.onchain.plutus.prelude
import scalus.compiler.Options
import scalus.compiler.sir.linking.SIRLinker
import scalus.compiler.sir.SIR
import scalus.compiler.sir.typing.{Baseline, CompiledModules, Finding, Passes, Verdict}
import scalus.examples.htlc.HtlcValidator
import scalus.uplc.PlutusV3

/** The SIR type checker on linked programs of scalus-examples: after the linker, and after each SIR
  * pass. The linker and a pass must not add a violation, a depth flow, a partial flow or a forall
  * move.
  *
  * spec [sir-types.test.after-pass]
  *
  * The body of a program, outside its linked definitions, comes from no module: the plugin makes it
  * where the program is compiled. It must have no violation, and its depth flows, partial flows and
  * forall moves are in `sir-types-program-flows.txt`, beside this test in the test resources.
  *
  * `MutualRecursionElimination` and `EraseSpecifications` change none of these programs: none has
  * two functions that call each other or a specification clause. `LinkedPassTest` of scalus-core
  * has a program for each of these passes, with a check that the pass has work.
  *
  * spec [sir-types.test.pass-has-work]
  */
class TypeCheckerPassTest extends AnyFunSuite {

    given Options = Options.release

    /** An external variable of a linked term can name a definition of scalus-core: the linker links
      * no definition for the conversions of `PairList`.
      *
      * spec [sir-types.test.linked-modules]
      */
    private lazy val core = CompiledModules.near(prelude.List.getClass)

    /** The modules that the linker links a program of scalus-examples from: scalus-core,
      * scalus-design-patterns and scalus-examples.
      */
    private lazy val modules = core ++
        CompiledModules.near(scalus.patterns.LinkedList.getClass) ++
        CompiledModules.near(HtlcValidator.getClass)

    private lazy val fromModules = Passes.moduleReport(modules)

    /** spec [sir-types.test.program-body] */
    private val flowsFile = "scalus/examples/sir-types-program-flows.txt"

    /** The number of definitions that the linker put around a program. */
    private def linkedDefinitions(sir: SIR): Int = sir match
        case SIR.Decl(_, term) => linkedDefinitions(term)
        case SIR.Let(bindings, body, _, _) if bindings.forall(SIRLinker.isDefinition) =>
            bindings.length + linkedDefinitions(body)
        case _ => 0

    /** The programs of these tests, by name, in the order of their tests. */
    private val programs = Vector.newBuilder[(String, () => SIR)]

    /** spec [sir-types.test.pass-adds-none] [sir-types.test.program-body] */
    private def program(name: String)(linked: => SIR): Unit = {
        programs += name -> (() => linked)
        test(s"no SIR pass adds a violation to $name [sir-types.test.pass-adds-none]") {
            val term = linked
            assert(linkedDefinitions(term) > 0, "the term is not a linked program")
            // The flows of the body are in the file of flows: only its violations fail here.
            val isViolation = (finding: Finding) => finding.verdict == Verdict.Violation
            val added = Passes.describeAdded(name, term, modules, fromModules, core, isViolation)
            if added.nonEmpty then fail(added.mkString("\n"))
        }
    }

    /** The passes that `LinkedPassTest` of scalus-core gives work. */
    private val workInCore = Set(
      "MutualRecursionElimination",
      "lower: MutualRecursionElimination",
      "EraseSpecifications"
    )

    program("HelloCardano")(PlutusV3.compile(HelloCardano.validate).sir)
    program("Htlc")(PlutusV3.compile(scalus.examples.htlc.HtlcValidator.validate).sir)
    program("Vesting")(PlutusV3.compile(scalus.examples.vesting.VestingValidator.validate).sir)
    program("Auction")(PlutusV3.compile(scalus.examples.auction.AuctionValidator.validate).sir)
    program("Amm")(PlutusV3.compile(scalus.examples.amm.AmmValidator.validate).sir)
    program("Escrow")(PlutusV3.compile(scalus.examples.escrow.EscrowValidator.validate).sir)
    program("Betting")(PlutusV3.compile(scalus.examples.betting.BettingValidator.validate).sir)
    program("LinkedList")(
      PlutusV3.compile(scalus.examples.linkedlist.LinkedListValidator.validate).sir
    )
    program("Crowdfunding")(
      PlutusV3.compile(scalus.examples.crowdfunding.CrowdfundingValidator.validate).sir
    )
    program("Lottery")(PlutusV3.compile(scalus.examples.lottery.LotteryValidator.validate).sir)
    program("Usdcx")(PlutusV3.compile(scalus.examples.usdcx.UsdcxMintingPolicy.validate).sir)
    program("OptimizedPreimage")(
      PlutusV3.compile(OptimizedPreimageValidator.preimageValidator).sir
    )

    test("each other SIR pass has work in one of these programs [sir-types.test.pass-has-work]") {
        val withWork =
            programs.result().flatMap((_, linked) => Passes.withWork(linked()))
        val noWork = Passes.pipeline.map(_._1).distinct.filterNot(withWork.contains).toSet
        assert(noWork.subsetOf(workInCore), s"passes with no work: ${noWork -- workInCore}")
    }

    test(
      "the bodies of these programs have the flows of their file only [sir-types.test.program-body]"
    ) {
        val flows =
            programs
                .result()
                .flatMap((name, linked) => Passes.body(name, linked(), modules, fromModules))
        CompiledModules
            .baselineDifference(getClass, flowsFile, flows, Baseline.flowKey)
            .foreach(fail(_))
    }
}
