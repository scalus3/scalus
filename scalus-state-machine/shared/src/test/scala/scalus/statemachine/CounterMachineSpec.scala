package scalus.statemachine

import org.scalatest.funsuite.AnyFunSuite
import scalus.compiler.{Compile, Options}
import scalus.cardano.onchain.plutus.prelude.*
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
object CounterMachine {

    def step(s: CounterState, a: CounterAction, env: Env): Option[Step[CounterState]] =
        machine(env) {
            a match
                case CounterAction.Increment =>
                    continue(CounterState(s.owner, s.count + BigInt(1)))
                case CounterAction.Decrement =>
                    requireThat(s.count > BigInt(0))
                    continue(CounterState(s.owner, s.count - BigInt(1)))
                case CounterAction.Reset =>
                    requireAuthorizedBy(s.owner)
                    end
        }

    /** Succeeds where the step's result, as data, is `expected`. */
    def stepIs(s: Data, a: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          step(s.to[CounterState], a.to[CounterAction], env.to[Env]).toData == expected
        )
}

/** A method with an argument passed by name, for the test of an operation in one. */
object Later {
    def orNot(value: => Data): Data = value
}

class CounterMachineSpec extends AnyFunSuite {

    given Options = Options.release
    private given scalus.uplc.eval.PlutusVM = scalus.uplc.eval.PlutusVM.makePlutusV3VM()

    private val owner = PubKeyHash(ByteString.fromHex("aa" * 28))
    private val env = Env(List.Nil)

    /** The same step written with the monad by hand: the meaning the macro's result must have. */
    private def reference(
        s: CounterState,
        a: CounterAction,
        env: Env
    ): Option[Step[CounterState]] = {
        val m = StepM.stepMonad
        StepM.run(env)(a match
            case CounterAction.Increment =>
                m.pure(Option.Some(CounterState(s.owner, s.count + BigInt(1))))
            case CounterAction.Decrement =>
                m.map(StepM.line(StepOps.requireL(s.count > BigInt(0))))(_ =>
                    Option.Some(CounterState(s.owner, s.count - BigInt(1)))
                )
            case CounterAction.Reset =>
                m.map(StepM.line(StepOps.requireAuthorizedByL(s.owner)))(_ => Option.None))
    }

    private val states = Seq(CounterState(owner, 0), CounterState(owner, 1), CounterState(owner, 7))
    private val actions = CounterAction.values.toSeq

    test("the macro's result is what the lines mean") {
        assert(
          CounterMachine.step(CounterState(owner, 3), CounterAction.Increment, env) ==
              Option.Some(Step(Option.Some(CounterState(owner, 4)), List.Nil, List.Nil))
        )
        assert(
          CounterMachine.step(CounterState(owner, 0), CounterAction.Decrement, env) == Option.None
        )
        assert(
          CounterMachine.step(CounterState(owner, 3), CounterAction.Reset, env) ==
              Option.Some(
                Step(Option.None, List(Requirement.AuthorizedBy(owner)), List.Nil)
              )
        )
    }

    test("the macro's result agrees with the monad") {
        for s <- states; a <- actions do
            assert(CounterMachine.step(s, a, env) == reference(s, a, env), s"at $s, $a")
    }

    test("a function inside the step with an operation in it is refused") {
        val errors = scala.compiletime.testing.typeCheckErrors("""
            def step(s: CounterState, env: Env): Option[Step[CounterState]] = machine(env) {
                def check(n: BigInt): Unit = requireAuthorizedBy(s.owner)
                check(s.count)
                continue(s)
            }
        """)
        assert(errors.nonEmpty)
        assert(errors.head.message.contains("the function `check` is defined inside the step"))
    }

    private def refused(errors: scala.List[scala.compiletime.testing.Error], what: String): Unit = {
        assert(errors.nonEmpty)
        assert(errors.head.message.contains(what), errors.head.message)
    }

    test("a function bound to a name with an operation in it is refused") {
        refused(
          scala.compiletime.testing.typeCheckErrors("""
            def step(s: CounterState, l: List[BigInt], env: Env): Option[Step[CounterState]] = machine(env) {
                val check = (n: BigInt) => requireAuthorizedBy(s.owner)
                l.foreach(check)
                continue(s)
            }
          """),
          "an operation of the step inside a function is supported only"
        )
    }

    test("a value of the monad that is not a line is refused") {
        refused(
          scala.compiletime.testing.typeCheckErrors("""
            def step(s: CounterState, env: Env): Option[Step[CounterState]] = machine(env) {
                StepM.line(StepOps.requireAuthorizedByL(s.owner))
                continue(s)
            }
          """),
          "this value of the monad is not a line of the step"
        )
    }

    test("a require that throws is refused") {
        refused(
          scala.compiletime.testing.typeCheckErrors("""
            def step(s: CounterState, env: Env): Option[Step[CounterState]] = machine(env) {
                scala.Predef.require(s.count > BigInt(0))
                continue(s)
            }
          """),
          "Write `requireThat(condition)`"
        )
        refused(
          scala.compiletime.testing.typeCheckErrors("""
            def step(s: CounterState, env: Env): Option[Step[CounterState]] = machine(env) {
                scalus.cardano.onchain.plutus.prelude.require(s.count > BigInt(0))
                continue(s)
            }
          """),
          "Write `requireThat(condition)`"
        )
    }

    test("an operation that would run later, or not at all, is refused") {
        refused(
          scala.compiletime.testing.typeCheckErrors("""
            def step(s: CounterState, env: Env): Option[Step[CounterState]] = machine(env) {
                lazy val seen = observe(BigInt(0))
                continue(s)
            }
          """),
          "inside the lazy value `seen` is not supported"
        )
        refused(
          scala.compiletime.testing.typeCheckErrors("""
            def step(s: CounterState, env: Env): Option[Step[CounterState]] = machine(env) {
                val seen = Later.orNot(observe(BigInt(0)))
                continue(s)
            }
          """),
          "inside an argument passed by name is not supported"
        )
        refused(
          scala.compiletime.testing.typeCheckErrors("""
            def step(s: CounterState, env: Env): Option[Step[CounterState]] = machine(env) {
                object Later { val seen = observe(BigInt(0)) }
                continue(s)
            }
          """),
          "inside the class or object `Later` is not supported"
        )
    }

    private def closed(): Nothing = throw new IllegalStateException("closed")

    test("a value of type Nothing after an operation is kept") {
        def step(s: CounterState, env: Env): Option[Step[CounterState]] = machine(env) {
            requireAuthorizedBy(s.owner)
            val stop = closed()
            continue(s)
        }
        assertThrows[IllegalStateException](step(CounterState(owner, 1), env))
    }

    test("the step compiles, and the script agrees with the JVM") {
        val compiled = PlutusV3.compile(CounterMachine.stepIs)
        def run(s: CounterState, a: CounterAction, expected: Data) =
            (compiled.program $ s.toData $ a.toData $ env.toData $ expected).evaluateDebug
        for s <- states; a <- actions do
            val onJvm = CounterMachine.step(s, a, env)
            val result = run(s, a, onJvm.toData)
            assert(result.isSuccess, s"at $s, $a: $result")
            // the control: the script does not accept another result
            val other: Option[Step[CounterState]] =
                Option.Some(
                  Step(Option.Some(CounterState(owner, s.count + 100)), List.Nil, List.Nil)
                )
            assert(!run(s, a, other.toData).isSuccess, s"at $s, $a")
    }
}
