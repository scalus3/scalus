package scalus.statemachine

import org.scalatest.funsuite.AnyFunSuite
import scalus.compiler.{compile, Compile, Options}
import scalus.cardano.onchain.plutus.prelude.*
import scalus.cardano.onchain.plutus.v1.PubKeyHash
import scalus.uplc.builtin.{ByteString, Data}
import scalus.uplc.builtin.Data.toData
import scalus.uplc.PlutusV3

/** Steps in forms that the counter and the pool do not have. */
@Compile
object FormsMachine {

    /** A function of the developer's with operations in it: it is given the context. */
    def payOwner(s: CounterState, amount: BigInt)(using StepContext): Unit = {
        requireAuthorizedBy(s.owner)
        transfer(s.owner, amount)
    }

    def withHelper(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            payOwner(s, BigInt(1))
            payOwner(s, BigInt(2))
            continue(s)
        }

    /** A local function with an operation in it. */
    def withLocal(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            def pay(amount: BigInt): Unit = transfer(s.owner, amount)
            pay(BigInt(3))
            if s.count > BigInt(0) then pay(s.count)
            continue(s)
        }

    /** A function with an operation that returns a value. */
    def checked(amount: BigInt)(using StepContext): BigInt = {
        requireThat(amount > BigInt(0))
        amount
    }

    def withValue(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            continue(CounterState(s.owner, checked(s.count)))
        }

    def underAnd(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            val positive = s.count > BigInt(0) && observe(BigInt(0)).to[BigInt] > BigInt(0)
            if positive then continue(s) else end
        }

    def helperIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          withHelper(s.to[CounterState], env.to[Env]).toData == expected
        )

    def localIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          withLocal(s.to[CounterState], env.to[Env]).toData == expected
        )
}

class StepFormsSpec extends AnyFunSuite {

    given Options = Options.release.copy(sirPasses = Seq(ThreadStepContext))
    private given scalus.uplc.eval.PlutusVM = scalus.uplc.eval.PlutusVM.makePlutusV3VM()

    private val owner = PubKeyHash(ByteString.fromHex("aa" * 28))
    private val env = Env(List.Nil)
    private val states = Seq(CounterState(owner, BigInt(0)), CounterState(owner, BigInt(4)))
    private val other: Option[Step[CounterState]] =
        Option.Some(Step(Option.Some(CounterState(owner, BigInt(77))), List.Nil, List.Nil))

    test("a function that is given the context is threaded") {
        val s = states.head
        assert(
          FormsMachine.withHelper(s, env) == Option.Some(
            Step(
              Option.Some(s),
              List(Requirement.AuthorizedBy(owner), Requirement.AuthorizedBy(owner)),
              List(Transfer(owner, BigInt(2)), Transfer(owner, BigInt(1)))
            )
          )
        )
        val compiled = PlutusV3.compile(FormsMachine.helperIs)
        for s <- states do
            val expected = FormsMachine.withHelper(s, env).toData
            val result = (compiled.program $ s.toData $ env.toData $ expected).evaluateDebug
            assert(result.isSuccess, s"at $s: $result")
            assert(
              !(compiled.program $ s.toData $ env.toData $ other.toData).evaluateDebug.isSuccess
            )
    }

    test("a local function with an operation is threaded") {
        val compiled = PlutusV3.compile(FormsMachine.localIs)
        for s <- states do
            val expected = FormsMachine.withLocal(s, env).toData
            val result = (compiled.program $ s.toData $ env.toData $ expected).evaluateDebug
            assert(result.isSuccess, s"at $s: $result")
            assert(
              !(compiled.program $ s.toData $ env.toData $ other.toData).evaluateDebug.isSuccess
            )
    }

    test("a function with an operation that returns a value is refused") {
        val error = intercept[StepFormNotSupported](
          ThreadStepContext(compile(FormsMachine.withValue))
        )
        assert(error.getMessage.contains("returns a value"))
    }

    test("an operation under && is refused") {
        val error = intercept[StepFormNotSupported](
          ThreadStepContext(compile(FormsMachine.underAnd))
        )
        assert(error.getMessage.contains("&&"))
    }

    test("a program with no step is left as it is") {
        val sir = compile((x: BigInt) => x + BigInt(1))
        assert(ThreadStepContext(sir) eq sir)
    }
}
