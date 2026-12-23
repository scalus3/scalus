package scalus.statemachine

import org.scalatest.funsuite.AnyFunSuite
import scalus.compiler.{Compile, Options}
import scalus.cardano.onchain.plutus.prelude.*
import scalus.uplc.PlutusV3
import scalus.verify.{FunctionContract, FunctionDef, FunctionMacro}
import scalus.verify.Props.contract
import scalus.verify.uplcblaster.{LeanProofs, LeanProofsSuite, UplcBlaster}

import java.nio.file.Path

/** The step of [[CounterStateMachine]] without the check before the count goes down. */
@Compile
object UncheckedCounterStateMachine {

    def step(s: CounterState, a: CounterAction, env: Env): Option[Step[CounterState]] =
        machine(env) {
            a match
                case CounterAction.Increment =>
                    continue(CounterState(s.owner, s.count + BigInt(1)))
                case CounterAction.Decrement =>
                    continue(CounterState(s.owner, s.count - BigInt(1)))
                case CounterAction.Reset =>
                    requireAuthorizedBy(s.owner)
                    finish
        }
}

/** The contract of a machine's step, proved about its compiled UPLC with the `UplcBlaster` tactic
  * (see `docs/design/verification-details/uplc-blaster.md`).
  *
  * The step states its contract as any function does: `Spec.expects` at the start of its body, and
  * `ensuring` of its result, around `machine`. Both are outside the lines of the step, so the
  * verifier reads them whatever [[ThreadStepContext]] makes of the lines. A clause among the lines
  * is no part of the contract.
  *
  * A step that is rejected fails on chain, so the guarantee is of the steps that are accepted.
  *
  * Without Lean, that is without `lake` and a built workspace, the tests pass on the results kept
  * beside this file (see [[LeanProofs]]).
  */
class CounterVerificationTest extends AnyFunSuite with LeanProofsSuite {
    import proofs.*

    override protected def keptResultsFile: scala.Option[Path] = scala.Some(
      LeanProofs
          .inSources(
            "scalus-state-machine",
            "jvm",
            "src",
            "test",
            "scala",
            "scalus",
            "statemachine"
          )
          .resolve("CounterVerificationTest.proofs.json")
    )

    /** The tactic's options, with the pass that removes the context of a step. */
    private given Options = UplcBlaster.options.copy(sirPasses = Seq(ThreadStepContext))

    private type StepOf =
        FunctionDef[(CounterState, CounterAction, Env), Option[Step[CounterState]]]

    private val step: StepOf = FunctionDef.fromCompiled(
      FunctionDef.qualified(FunctionMacro.qualifiedName(CounterStateMachine.step), 3),
      PlutusV3.compile(CounterStateMachine.step)
    )
    private val uncheckedStep: StepOf = FunctionDef.fromCompiled(
      FunctionDef.qualified(FunctionMacro.qualifiedName(UncheckedCounterStateMachine.step), 3),
      PlutusV3.compile(UncheckedCounterStateMachine.step)
    )
    verifier.addFunction(step)
    verifier.addFunction(uncheckedStep)

    /** The contract the step states in its body. */
    private val contractHolds = FunctionContract
        .inSource(step)
        .map(stated => verifier.statement("counter.step.stated_contract_holds", stated))

    /** The negative control: the contract needs the check before the count goes down. */
    private val contractWithoutTheCheck = verifier.refute(
      "counter.step.contract_without_the_check",
      contract(uncheckedStep)(
        expects = (s, a, env) => s.count >= BigInt(0),
        ensures = (s, a, env) => result => CounterStateMachine.keepsOwnerAndSign(s, result)
      ).prop
    )

    test("an accepted step keeps the owner, and the count is not negative") {
        val stated = contractHolds.getOrElse(fail("the step states no contract"))
        val result = verify(stated)
        assert(result.meets(stated), result.show)
        val withoutTheCheck = verify(contractWithoutTheCheck)
        assert(withoutTheCheck.meets(contractWithoutTheCheck), withoutTheCheck.show)
    }
}
