package scalus.statemachine

import org.scalatest.funsuite.AnyFunSuite
import scalus.compiler.{compile, Compile, Options}
import scalus.cardano.onchain.plutus.prelude.*
import scalus.cardano.onchain.plutus.prelude.Spec.ensuring
import scalus.cardano.onchain.plutus.v1.PubKeyHash
import scalus.uplc.builtin.{ByteString, Data, FromData, ToData}
import scalus.uplc.builtin.Data.toData
import scalus.uplc.PlutusV3

case class CounterState(owner: PubKeyHash, count: BigInt) derives FromData, ToData

@Compile
object CounterState

enum CounterAction:
    case Increment
    case Decrement
    case Reset

@Compile
object CounterAction {
    given FromData[CounterAction] = FromData.derived
    given ToData[CounterAction] = ToData.derived
}

@Compile
object CounterStateMachine {

    /** The next state, where there is one, has the owner of `s` and a count that is not negative.
      */
    def keepsOwnerAndSign(s: CounterState, result: Option[Step[CounterState]]): Boolean =
        result match
            case Option.None => true
            case Option.Some(step) =>
                step.next match
                    case Option.None       => true
                    case Option.Some(next) => next.count >= BigInt(0) && next.owner === s.owner

    def step(s: CounterState, a: CounterAction, env: Env): Option[Step[CounterState]] = {
        Spec.expects(s.count >= BigInt(0))
        machine(env) {
            a match
                case CounterAction.Increment =>
                    continue(CounterState(s.owner, s.count + BigInt(1)))
                case CounterAction.Decrement =>
                    requireThat(s.count > BigInt(0))
                    continue(CounterState(s.owner, s.count - BigInt(1)))
                case CounterAction.Reset =>
                    requireAuthorizedBy(s.owner)
                    finish
        }
    }.ensuring(result => keepsOwnerAndSign(s, result))
}

/** The step of [[CounterStateMachine]] as a script, for the tests to run. */
@Compile
object CounterStateMachineScript {

    /** Succeeds where the step's result, as data, is `expected`. */
    def checkStep(s: Data, a: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          CounterStateMachine
              .step(s.to[CounterState], a.to[CounterAction], env.to[Env])
              .toData == expected
        )
}

class CounterStateMachineSpec extends AnyFunSuite {

    private val owner = PubKeyHash(ByteString.fromHex("aa" * 28))
    private val env = Env(List.Nil)

    test("the counter's steps on the JVM") {
        val s = CounterState(owner, BigInt(1))
        assert(
          CounterStateMachine.step(s, CounterAction.Increment, env) ==
              Option.Some(Step(Option.Some(CounterState(owner, BigInt(2))), List.Nil, List.Nil))
        )
        assert(
          CounterStateMachine.step(CounterState(owner, BigInt(0)), CounterAction.Decrement, env) ==
              Option.None
        )
        assert(
          CounterStateMachine.step(s, CounterAction.Reset, env) ==
              Option.Some(
                Step(Option.None, List.Cons(Requirement.AuthorizedBy(owner), List.Nil), List.Nil)
              )
        )
    }

    test("the SIR after the pass has no context") {
        val sir = ThreadStepContext(compile(CounterStateMachine.step))
        if sys.env.contains("SCALUS_MACHINE_SHOW") then
            println(
              scalus.compiler.sir.PrettyPrinter.pretty(sir, scalus.utils.Style.Normal).render(100)
            )
        val text =
            scalus.compiler.sir.PrettyPrinter.pretty(sir, scalus.utils.Style.Normal).render(100)
        assert(!text.contains("StepContextOps"))
    }

    test("the script agrees with the JVM") {
        given Options = Options.release.copy(sirPasses = Seq(ThreadStepContext))
        given scalus.uplc.eval.PlutusVM = scalus.uplc.eval.PlutusVM.makePlutusV3VM()
        val compiled = PlutusV3.compile(CounterStateMachineScript.checkStep)
        def run(s: CounterState, a: CounterAction, expected: Data) =
            (compiled.program $ s.toData $ a.toData $ env.toData $ expected).evaluateDebug
        val other: Option[Step[CounterState]] =
            Option.Some(Step(Option.Some(CounterState(owner, BigInt(77))), List.Nil, List.Nil))
        for
            count <- Seq(BigInt(0), BigInt(1), BigInt(5))
            a <- Seq(CounterAction.Increment, CounterAction.Decrement, CounterAction.Reset)
        do
            val s = CounterState(owner, count)
            CounterStateMachine.step(s, a, env) match
                case Option.Some(step) =>
                    val result = run(s, a, Option.Some(step).toData)
                    assert(result.isSuccess, s"at $s, $a: $result")
                    assert(!run(s, a, other.toData).isSuccess, s"at $s, $a")
                case Option.None =>
                    // a step that is rejected is an error on chain, whatever is expected
                    assert(!run(s, a, other.toData).isSuccess, s"at $s, $a")
                    assert(!run(s, a, (Option.None: Option[Step[CounterState]]).toData).isSuccess)
    }
}
