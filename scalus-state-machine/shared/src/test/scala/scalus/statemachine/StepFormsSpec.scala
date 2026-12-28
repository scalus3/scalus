package scalus.statemachine

import org.scalatest.funsuite.AnyFunSuite
import scalus.compiler.{compile, Compile, Options}
import scalus.compiler.sir.{AnnotatedSIR, Binding, SIR, SIRType}
import scalus.cardano.onchain.plutus.prelude.*
import scalus.cardano.onchain.plutus.v1.PubKeyHash
import scalus.uplc.builtin.{ByteString, Data}
import scalus.uplc.builtin.Data.toData
import scalus.uplc.PlutusV3

/** Steps with a check that is not an operation, at the end of a branch or of a function. */
@Compile
object ChecksMachine {

    def failInBranch(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            if s.count > BigInt(0) then requireAuthorizedBy(s.owner)
            else fail("no count")
            continue(s)
        }

    def requireInBranch(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            if s.count > BigInt(100) then requireAuthorizedBy(s.owner)
            else scalus.cardano.onchain.plutus.prelude.require(s.count > BigInt(0))
            continue(s)
        }

    def requireInLoop(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            List(s.count).foreach { n =>
                transfer(s.owner, n)
                scalus.cardano.onchain.plutus.prelude.require(n > BigInt(0))
            }
            continue(s)
        }

    def payChecked(s: CounterState)(using StepContext): Unit = {
        transfer(s.owner, s.count)
        scalus.cardano.onchain.plutus.prelude.require(s.count > BigInt(0))
    }

    def requireInHelper(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            payChecked(s)
            continue(s)
        }

    def checkInBranch(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            def check(): Unit = scalus.cardano.onchain.plutus.prelude.require(s.count > BigInt(0))
            if s.count > BigInt(100) then requireAuthorizedBy(s.owner)
            else check()
            continue(s)
        }

    def checkInLoop(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            def check(): Unit = scalus.cardano.onchain.plutus.prelude.require(s.count > BigInt(0))
            List(s.count).foreach { n =>
                transfer(s.owner, n)
                check()
            }
            continue(s)
        }

    def failInBranchIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          failInBranch(s.to[CounterState], env.to[Env]).toData == expected
        )
    def requireInBranchIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          requireInBranch(s.to[CounterState], env.to[Env]).toData == expected
        )
    def requireInLoopIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          requireInLoop(s.to[CounterState], env.to[Env]).toData == expected
        )
    def checkInBranchIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          checkInBranch(s.to[CounterState], env.to[Env]).toData == expected
        )
    def checkInLoopIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          checkInLoop(s.to[CounterState], env.to[Env]).toData == expected
        )
    def requireInHelperIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          requireInHelper(s.to[CounterState], env.to[Env]).toData == expected
        )
}

/** Steps with an operation that is not the step's own, in a statement whose value is not used. */
@Compile
object StatementsMachine {

    def guarded(condition: Boolean)(body: StepContext ?=> Unit): Unit =
        scalus.cardano.onchain.plutus.prelude.require(condition)

    def contextFunction(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            guarded(s.count > BigInt(0))(transfer(s.owner, BigInt(1)))
            continue(s)
        }

    def closure(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            def pay(amount: BigInt)(using StepContext): Unit = transfer(s.owner, amount)
            guarded(s.count > BigInt(0))(pay(BigInt(1)))
            continue(s)
        }
}

/** Steps with functions that call other functions with operations, and with a clause. */
@Compile
object FunctionsMachine {

    def payOne(s: CounterState, amount: BigInt)(using StepContext): Unit =
        transfer(s.owner, amount)

    /** Its operations are all in a local function. */
    def payLocal(s: CounterState)(using StepContext): Unit = {
        def pay(amount: BigInt)(using StepContext): Unit = transfer(s.owner, amount)
        def twice(amount: BigInt): Unit = {
            pay(amount)
            pay(amount)
        }
        twice(BigInt(1))
        pay(BigInt(2))
    }

    def withLocalInHelper(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            payLocal(s)
            continue(s)
        }

    /** Its operations are all in the function it calls. */
    def payBoth(s: CounterState)(using StepContext): Unit = {
        payOne(s, BigInt(1))
        payOne(s, BigInt(2))
    }

    def withNestedHelpers(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            payBoth(s)
            continue(s)
        }

    def withLocalHigherOrder(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            def twice(f: BigInt => Unit): Unit = {
                f(BigInt(1))
                f(BigInt(2))
            }
            twice(x => transfer(s.owner, x))
            continue(s)
        }

    def withLocalContext(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            def pay(amount: BigInt)(using StepContext): Unit = transfer(s.owner, amount)
            pay(BigInt(1))
            pay(BigInt(2))
            continue(s)
        }

    def withLocalRecursive(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            def times(n: BigInt, f: BigInt => Unit): Unit =
                if n > BigInt(0) then
                    f(n)
                    times(n - BigInt(1), f)
            times(BigInt(2), x => transfer(s.owner, x))
            continue(s)
        }

    /** Threaded once for each way it is called, with a function of its own that is too. */
    def around(f: BigInt => Unit)(using StepContext): Unit = {
        def twice(g: BigInt => Unit): Unit = {
            g(BigInt(1))
            g(BigInt(2))
        }
        twice(f)
        twice(x => requireThat(x > BigInt(0)))
    }

    def withTwoSecondDefinitions(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            around(x => transfer(s.owner, x))
            around(x => ())
            continue(s)
        }

    def withClause(s: CounterState, env: Env): Option[Step[CounterState]] = {
        Spec.expects(s.count >= BigInt(0))
        machine(env) {
            payBoth(s)
            List(s.count).foreach(n => transfer(s.owner, n))
            continue(s)
        }
    }

    def withoutClause(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            payBoth(s)
            List(s.count).foreach(n => transfer(s.owner, n))
            continue(s)
        }

    def localInHelperIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          withLocalInHelper(s.to[CounterState], env.to[Env]).toData == expected
        )
    def nestedHelpersIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          withNestedHelpers(s.to[CounterState], env.to[Env]).toData == expected
        )
    def localHigherOrderIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          withLocalHigherOrder(s.to[CounterState], env.to[Env]).toData == expected
        )
    def localContextIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          withLocalContext(s.to[CounterState], env.to[Env]).toData == expected
        )
    def localRecursiveIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          withLocalRecursive(s.to[CounterState], env.to[Env]).toData == expected
        )
    def twoSecondDefinitionsIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          withTwoSecondDefinitions(s.to[CounterState], env.to[Env]).toData == expected
        )
    def clauseIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          withClause(s.to[CounterState], env.to[Env]).toData == expected
        )
    def noClauseIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          withoutClause(s.to[CounterState], env.to[Env]).toData == expected
        )
}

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
            if positive then continue(s) else finish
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

    /** The script gives what the JVM gives, and fails where the JVM throws. */
    private def agrees(
        compiled: PlutusV3[(Data, Data, Data) => Unit],
        jvm: (CounterState, Env) => Option[Step[CounterState]],
        whereItThrows: CounterState => Option[Step[CounterState]] = _ => other
    ): Unit =
        for s <- states do
            def run(expected: Option[Step[CounterState]]) =
                (compiled.program $ s.toData $ env.toData $ expected.toData).evaluateDebug
            scala.util.Try(jvm(s, env)) match
                case scala.util.Success(expected) =>
                    val result = run(expected)
                    assert(result.isSuccess, s"at $s: $result")
                case scala.util.Failure(_) =>
                    // what the step would give without its check
                    assert(!run(whereItThrows(s)).isSuccess, s"at $s")
            assert(!run(other).isSuccess, s"at $s")

    private def accepted(s: CounterState, transfers: List[Transfer]): Option[Step[CounterState]] =
        Option.Some(Step(Option.Some(s), List.Nil, transfers))

    test("a check at the end of a branch is kept") {
        assertThrows[Exception](ChecksMachine.failInBranch(states.head, env))
        agrees(
          PlutusV3.compile(ChecksMachine.failInBranchIs),
          ChecksMachine.failInBranch,
          accepted(_, List.Nil)
        )
        assertThrows[Exception](ChecksMachine.requireInBranch(states.head, env))
        agrees(
          PlutusV3.compile(ChecksMachine.requireInBranchIs),
          ChecksMachine.requireInBranch,
          accepted(_, List.Nil)
        )
    }

    test("a check at the end of a function with an operation is kept") {
        assertThrows[Exception](ChecksMachine.requireInLoop(states.head, env))
        agrees(
          PlutusV3.compile(ChecksMachine.requireInLoopIs),
          ChecksMachine.requireInLoop,
          s => accepted(s, List(Transfer(s.owner, s.count)))
        )
        assertThrows[Exception](ChecksMachine.requireInHelper(states.head, env))
        agrees(
          PlutusV3.compile(ChecksMachine.requireInHelperIs),
          ChecksMachine.requireInHelper,
          s => accepted(s, List(Transfer(s.owner, s.count)))
        )
    }

    /** `sir` with each call of the local function `check` replaced by `uncalled` of the function.
      */
    private def withoutCallsOfCheck(sir: SIR)(uncalled: SIR.Var => AnnotatedSIR): SIR = {
        def any(sir: SIR): SIR = sir match
            case SIR.Decl(data, body)    => SIR.Decl(data, any(body))
            case annotated: AnnotatedSIR => term(annotated)
        def term(sir: AnnotatedSIR): AnnotatedSIR = sir match
            case SIR.Apply(check @ SIR.Var(name, _, _), _: SIR.Const, _, _)
                if name.startsWith("check") =>
                uncalled(check)
            case SIR.Apply(f, arg, tp, anns) => SIR.Apply(term(f), term(arg), tp, anns)
            case SIR.LamAbs(param, body, typeParams, anns) =>
                SIR.LamAbs(param, any(body), typeParams, anns)
            case SIR.IfThenElse(c, t, f, tp, anns) =>
                SIR.IfThenElse(term(c), term(t), term(f), tp, anns)
            case SIR.Let(bindings, body, flags, anns) =>
                SIR.Let(
                  bindings.map(b => Binding(b.name, b.tp, any(b.value))),
                  any(body),
                  flags,
                  anns
                )
            case other => other
        any(sir)
    }

    test("a check that is not called is refused, and not left out") {
        agrees(
          PlutusV3.compile(ChecksMachine.checkInBranchIs),
          ChecksMachine.checkInBranch,
          accepted(_, List.Nil)
        )
        agrees(
          PlutusV3.compile(ChecksMachine.checkInLoopIs),
          ChecksMachine.checkInLoop,
          s => accepted(s, List(Transfer(owner, s.count)))
        )
        def castToUnit(check: SIR.Var) = SIR.Cast(check, SIRType.Unit, check.anns)
        val inBranch = compile(ChecksMachine.checkInBranch)
        val inLoop = compile(ChecksMachine.checkInLoop)
        for sir <- Seq(
              withoutCallsOfCheck(inBranch)(identity),
              withoutCallsOfCheck(inBranch)(castToUnit),
              withoutCallsOfCheck(inLoop)(castToUnit)
            )
        do
            val error = intercept[StepFormNotSupported](ThreadStepContext(sir))
            assert(error.getMessage.contains("a function that is not called"))
    }

    test("a function that only gives the context to another is threaded") {
        agrees(
          PlutusV3.compile(FunctionsMachine.nestedHelpersIs),
          FunctionsMachine.withNestedHelpers
        )
    }

    test("local functions in a function that is given the context are threaded") {
        agrees(
          PlutusV3.compile(FunctionsMachine.localInHelperIs),
          FunctionsMachine.withLocalInHelper
        )
    }

    test("a local function that is given a function with an operation is threaded") {
        agrees(
          PlutusV3.compile(FunctionsMachine.localHigherOrderIs),
          FunctionsMachine.withLocalHigherOrder
        )
    }

    test("a local function that is given the context is threaded") {
        agrees(
          PlutusV3.compile(FunctionsMachine.localContextIs),
          FunctionsMachine.withLocalContext
        )
    }

    test("a recursive local function that is given a function with an operation is threaded") {
        agrees(
          PlutusV3.compile(FunctionsMachine.localRecursiveIs),
          FunctionsMachine.withLocalRecursive
        )
    }

    test("a local function in a function with two second definitions is threaded in each") {
        agrees(
          PlutusV3.compile(FunctionsMachine.twoSecondDefinitionsIs),
          FunctionsMachine.withTwoSecondDefinitions
        )
    }

    test("a step with a specification clause compiles to the script without it") {
        val compiled = PlutusV3.compile(FunctionsMachine.clauseIs)
        agrees(compiled, FunctionsMachine.withClause)
        assert(
          compiled.program.cborEncoded.toSeq ==
              PlutusV3.compile(FunctionsMachine.noClauseIs).program.cborEncoded.toSeq
        )
    }

    test("a statement with an operation that is not threaded is refused, and not left out") {
        assertThrows[Exception](StatementsMachine.contextFunction(states.head, env))
        for sir <- Seq(
              compile(StatementsMachine.contextFunction),
              compile(StatementsMachine.closure)
            )
        do
            val error = intercept[StepFormNotSupported](ThreadStepContext(sir))
            assert(error.getMessage.contains("outside a step"))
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
