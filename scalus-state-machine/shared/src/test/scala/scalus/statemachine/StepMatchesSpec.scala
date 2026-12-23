package scalus.statemachine

import org.scalatest.funsuite.AnyFunSuite
import scalus.compiler.{Compile, Options}
import scalus.cardano.onchain.plutus.prelude.*
import scalus.cardano.onchain.plutus.v1.PubKeyHash
import scalus.uplc.builtin.{ByteString, Data}
import scalus.uplc.builtin.Data.toData
import scalus.uplc.PlutusV3

/** Steps whose `match` has an arm that is reached from several places: the compiler plugin makes it
  * a function, which each place calls.
  */
@Compile
object MatchesMachine {

    def plainShared(
        s: CounterState,
        a: CounterAction,
        b: CounterAction,
        env: Env
    ): Option[Step[CounterState]] =
        machine(env) {
            (a, b) match
                case (CounterAction.Increment, CounterAction.Increment) =>
                    requireThat(s.count > BigInt(0))
                    continue(s)
                case (CounterAction.Reset, CounterAction.Reset) =>
                    requireAuthorizedBy(s.owner)
                    finish
                case _ => continue(CounterState(s.owner, s.count + BigInt(1) + s.count))
        }

    def sharedWithOperation(
        s: CounterState,
        a: CounterAction,
        b: CounterAction,
        env: Env
    ): Option[Step[CounterState]] =
        machine(env) {
            (a, b) match
                case (CounterAction.Increment, CounterAction.Increment) =>
                    requireThat(s.count > BigInt(0))
                    continue(s)
                case (CounterAction.Reset, CounterAction.Reset) => finish
                case _ =>
                    requireAuthorizedBy(s.owner)
                    requireThat(s.count > BigInt(1))
                    transfer(s.owner, s.count)
                    continue(CounterState(s.owner, s.count + BigInt(1)))
        }

    /** The arms give no value, and there are lines after them. */
    def sharedInTheMiddle(
        s: CounterState,
        a: CounterAction,
        b: CounterAction,
        env: Env
    ): Option[Step[CounterState]] =
        machine(env) {
            requireAuthorizedBy(s.owner)
            (a, b) match
                case (CounterAction.Increment, CounterAction.Increment) =>
                    transfer(s.owner, s.count)
                case (CounterAction.Reset, CounterAction.Reset) =>
                    scalus.cardano.onchain.plutus.prelude.require(s.count > BigInt(0))
                case _ =>
                    transfer(s.owner, BigInt(1))
                    transfer(s.owner, BigInt(2))
                    scalus.cardano.onchain.plutus.prelude.require(s.count > BigInt(1))
            transfer(s.owner, BigInt(3))
            continue(s)
        }

    /** The arms give a value to the lines after them. */
    def sharedWithValue(
        s: CounterState,
        a: CounterAction,
        b: CounterAction,
        env: Env
    ): Option[Step[CounterState]] =
        machine(env) {
            val fee = (a, b) match
                case (CounterAction.Increment, CounterAction.Increment) => BigInt(0)
                case (CounterAction.Reset, CounterAction.Reset) =>
                    observe(BigInt(0)).to[BigInt]
                case _ =>
                    requireAuthorizedBy(s.owner)
                    transfer(s.owner, BigInt(1))
                    s.count + BigInt(7)
            transfer(s.owner, fee)
            continue(CounterState(s.owner, s.count + fee))
        }

    /** The shared arm uses a value that the pattern binds. */
    def sharedWithBinding(
        s: CounterState,
        a: CounterAction,
        b: CounterAction,
        env: Env
    ): Option[Step[CounterState]] =
        machine(env) {
            (a, b, s) match
                case (CounterAction.Increment, CounterAction.Increment, _) => continue(s)
                case (CounterAction.Reset, CounterAction.Reset, _)         => finish
                case (_, _, CounterState(who, amount)) =>
                    requireAuthorizedBy(who)
                    transfer(who, amount)
                    transfer(who, amount + BigInt(1))
                    continue(s)
        }

    def plainSharedIs(s: Data, a: Data, b: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          plainShared(
            s.to[CounterState],
            a.to[CounterAction],
            b.to[CounterAction],
            env.to[Env]
          ).toData == expected
        )

    def sharedWithOperationIs(s: Data, a: Data, b: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          sharedWithOperation(
            s.to[CounterState],
            a.to[CounterAction],
            b.to[CounterAction],
            env.to[Env]
          ).toData == expected
        )

    def sharedInTheMiddleIs(s: Data, a: Data, b: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          sharedInTheMiddle(
            s.to[CounterState],
            a.to[CounterAction],
            b.to[CounterAction],
            env.to[Env]
          ).toData == expected
        )

    def sharedWithValueIs(s: Data, a: Data, b: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          sharedWithValue(
            s.to[CounterState],
            a.to[CounterAction],
            b.to[CounterAction],
            env.to[Env]
          ).toData == expected
        )

    def sharedWithBindingIs(s: Data, a: Data, b: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          sharedWithBinding(
            s.to[CounterState],
            a.to[CounterAction],
            b.to[CounterAction],
            env.to[Env]
          ).toData == expected
        )
}

class StepMatchesSpec extends AnyFunSuite {

    given Options = Options.release.copy(sirPasses = Seq(ThreadStepContext))
    private given scalus.uplc.eval.PlutusVM = scalus.uplc.eval.PlutusVM.makePlutusV3VM()

    private val owner = PubKeyHash(ByteString.fromHex("aa" * 28))
    private val env = Env(List(BigInt(5).toData))
    private val actions =
        Seq(CounterAction.Increment, CounterAction.Decrement, CounterAction.Reset)
    private val other: Option[Step[CounterState]] =
        Option.Some(Step(Option.Some(CounterState(owner, BigInt(77))), List.Nil, List.Nil))

    /** The script gives what the JVM gives, and fails where the JVM rejects or throws. */
    private def agrees(
        compiled: PlutusV3[(Data, Data, Data, Data, Data) => Unit],
        jvm: (CounterState, CounterAction, CounterAction, Env) => Option[Step[CounterState]]
    ): Unit =
        for
            count <- Seq(0, 1, 4)
            a <- actions
            b <- actions
        do
            val s = CounterState(owner, BigInt(count))
            def run(expected: Option[Step[CounterState]]) =
                (compiled.program $ s.toData $ a.toData $ b.toData $ env.toData $ expected.toData).evaluateDebug
            scala.util.Try(jvm(s, a, b, env)).toOption match
                case Some(expected @ Option.Some(_)) =>
                    val result = run(expected)
                    assert(result.isSuccess, s"at $s, $a, $b: $result")
                case _ => assert(!run(Option.None).isSuccess, s"at $s, $a, $b")
            assert(!run(other).isSuccess, s"at $s, $a, $b")

    test("a shared arm with no operation, beside arms that have one") {
        agrees(PlutusV3.compile(MatchesMachine.plainSharedIs), MatchesMachine.plainShared)
    }

    test("a shared arm with operations") {
        agrees(
          PlutusV3.compile(MatchesMachine.sharedWithOperationIs),
          MatchesMachine.sharedWithOperation
        )
    }

    test("a shared arm with operations and no value, with lines after it") {
        agrees(
          PlutusV3.compile(MatchesMachine.sharedInTheMiddleIs),
          MatchesMachine.sharedInTheMiddle
        )
    }

    test("a shared arm with operations and a value, with lines after it") {
        agrees(PlutusV3.compile(MatchesMachine.sharedWithValueIs), MatchesMachine.sharedWithValue)
    }

    test("a shared arm with operations and a bound value") {
        agrees(
          PlutusV3.compile(MatchesMachine.sharedWithBindingIs),
          MatchesMachine.sharedWithBinding
        )
    }
}
