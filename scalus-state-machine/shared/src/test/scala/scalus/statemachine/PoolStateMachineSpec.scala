package scalus.statemachine

import org.scalatest.funsuite.AnyFunSuite
import scalus.compiler.{Compile, Options}
import scalus.cardano.onchain.plutus.prelude.*
import scalus.cardano.onchain.plutus.v1.{PosixTime, PubKeyHash}
import scalus.uplc.builtin.{ByteString, Data, FromData, ToData}
import scalus.uplc.builtin.Data.toData
import scalus.uplc.PlutusV3

case class PoolState(owner: PubKeyHash, deadline: PosixTime, pending: List[Transfer], total: BigInt)
    derives FromData,
      ToData

@Compile
object PoolState

enum PoolAction:
    case Deposit(who: PubKeyHash, amount: BigInt)
    case PayAll
    case Adjust(observation: BigInt)

@Compile
object PoolAction {
    given FromData[PoolAction] = FromData.derived
    given ToData[PoolAction] = ToData.derived
}

/** A machine made to have each form a step can have: a branch in the middle of a step with and
  * without a value, a read, and an operation in a loop.
  */
@Compile
object PoolStateMachine {

    def step(s: PoolState, a: PoolAction, env: Env): Option[Step[PoolState]] =
        machine(env) {
            a match
                case PoolAction.Deposit(who, amount) =>
                    requireAuthorizedBy(who)
                    requireBefore(s.deadline)
                    requireThat(amount > BigInt(0))
                    if amount > BigInt(100) then transfer(s.owner, BigInt(1))
                    continue(
                      PoolState(
                        s.owner,
                        s.deadline,
                        List.Cons(Transfer(who, amount), s.pending),
                        s.total + amount
                      )
                    )
                case PoolAction.PayAll =>
                    requireAfter(s.deadline)
                    s.pending.foreach(t => transfer(t.to, t.amount))
                    finish
                case PoolAction.Adjust(observation) =>
                    val limit = observe(observation).to[BigInt]
                    val fee =
                        if limit > s.total then
                            requireAuthorizedBy(s.owner)
                            BigInt(1)
                        else BigInt(0)
                    continue(PoolState(s.owner, s.deadline, s.pending, s.total + fee))
        }
}

/** The step of [[PoolStateMachine]] as a script, for the tests to run. */
@Compile
object PoolStateMachineScript {

    /** Succeeds where the step's result, as data, is `expected`. */
    def checkStep(s: Data, a: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          PoolStateMachine
              .step(s.to[PoolState], a.to[PoolAction], env.to[Env])
              .toData == expected
        )
}

class PoolStateMachineSpec extends AnyFunSuite {

    given Options = Options.release.copy(sirPasses = Seq(ThreadStepContext))
    private given scalus.uplc.eval.PlutusVM = scalus.uplc.eval.PlutusVM.makePlutusV3VM()

    private def key(b: String) = PubKeyHash(ByteString.fromHex(b * 28))
    private val owner = key("aa")
    private val alice = key("bb")
    private val bob = key("cc")
    private val env = Env(List(BigInt(50).toData))
    private val empty = PoolState(owner, 1000, List.Nil, 0)
    private val two = PoolState(owner, 1000, List(Transfer(alice, 30), Transfer(bob, 200)), 230)

    test("a branch in the middle of a step, with no value") {
        assert(
          PoolStateMachine.step(empty, PoolAction.Deposit(alice, 30), env) == Option.Some(
            Step(
              Option.Some(PoolState(owner, 1000, List(Transfer(alice, 30)), 30)),
              List(Requirement.Before(1000), Requirement.AuthorizedBy(alice)),
              List.Nil
            )
          )
        )
        assert(
          PoolStateMachine.step(empty, PoolAction.Deposit(bob, 200), env) == Option.Some(
            Step(
              Option.Some(PoolState(owner, 1000, List(Transfer(bob, 200)), 200)),
              List(Requirement.Before(1000), Requirement.AuthorizedBy(bob)),
              List(Transfer(owner, 1))
            )
          )
        )
        assert(PoolStateMachine.step(empty, PoolAction.Deposit(bob, 0), env) == Option.None)
    }

    test("an operation in a loop") {
        assert(
          PoolStateMachine.step(two, PoolAction.PayAll, env) == Option.Some(
            Step(
              Option.None,
              List(Requirement.After(1000)),
              List(Transfer(bob, 200), Transfer(alice, 30))
            )
          )
        )
        assert(
          PoolStateMachine.step(empty, PoolAction.PayAll, env) ==
              Option.Some(Step(Option.None, List(Requirement.After(1000)), List.Nil))
        )
    }

    test("a read, and a branch in the middle of a step with a value") {
        assert(
          PoolStateMachine.step(empty, PoolAction.Adjust(0), env) == Option.Some(
            Step(
              Option.Some(PoolState(owner, 1000, List.Nil, 1)),
              List(Requirement.AuthorizedBy(owner)),
              List.Nil
            )
          )
        )
        assert(
          PoolStateMachine.step(two, PoolAction.Adjust(0), env) ==
              Option.Some(Step(Option.Some(two), List.Nil, List.Nil))
        )
        // no observation there: the step is rejected
        assert(PoolStateMachine.step(two, PoolAction.Adjust(3), env) == Option.None)
    }

    test("the step compiles, and the script agrees with the JVM") {
        val compiled = PlutusV3.compile(PoolStateMachineScript.checkStep)
        def run(s: PoolState, a: PoolAction, expected: Data) =
            (compiled.program $ s.toData $ a.toData $ env.toData $ expected).evaluateDebug
        val actions = Seq(
          PoolAction.Deposit(alice, 30),
          PoolAction.Deposit(bob, 200),
          PoolAction.Deposit(bob, 0),
          PoolAction.PayAll,
          PoolAction.Adjust(0),
          PoolAction.Adjust(3)
        )
        val other: Option[Step[PoolState]] =
            Option.Some(Step(Option.Some(PoolState(owner, 7, List.Nil, 7)), List.Nil, List.Nil))
        for s <- Seq(empty, two); a <- actions do
            PoolStateMachine.step(s, a, env) match
                case Option.Some(step) =>
                    val result = run(s, a, Option.Some(step).toData)
                    assert(result.isSuccess, s"at $s, $a: $result")
                    assert(!run(s, a, other.toData).isSuccess, s"at $s, $a")
                case Option.None =>
                    // a step that is rejected is an error on chain, whatever is expected
                    assert(!run(s, a, other.toData).isSuccess, s"at $s, $a")
                    assert(!run(s, a, (Option.None: Option[Step[PoolState]]).toData).isSuccess)
    }
}
