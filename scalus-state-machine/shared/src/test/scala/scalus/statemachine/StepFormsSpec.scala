package scalus.statemachine

import org.scalatest.funsuite.AnyFunSuite
import scalus.compiler.{compile, Compile, Options, UplcRepr, UplcRepresentation}
import scalus.compiler.sir.{AnnotatedSIR, Binding, SIR, SIRType}
import scalus.compiler.sir.lowering.LoweringException
import scalus.compiler.sir.typing.{Finding, Report, TypeChecker, Verdict}
import scalus.cardano.onchain.plutus.prelude.*
import scalus.cardano.onchain.plutus.v1.PubKeyHash
import scalus.uplc.builtin.{ByteString, Data, FromData, ToData}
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

/** Steps with functions that have a type parameter. */
@Compile
object GenericsMachine {

    /** Given a function with an operation, and the context. */
    def each[A, B](list: List[A], label: B, f: (B, A) => Unit)(using StepContext): Unit = {
        requireThat(!list.isEmpty)
        list.foreach(a => f(label, a))
    }

    def withModuleFunction(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            each(List(s.count, BigInt(2)), s.owner, (who, n) => transfer(who, n))
            continue(s)
        }

    /** Threaded at two types. */
    def withTwoTypes(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            List(s.count).foreach(n => transfer(s.owner, n))
            List(s.owner).foreach(who => requireAuthorizedBy(who))
            continue(s)
        }

    /** A local function with a type parameter that uses the context around it. */
    def withLocalFunction(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            def pay[A](list: List[A], amount: BigInt): Unit =
                if !list.isEmpty then transfer(s.owner, amount)
            pay(List(s.count), BigInt(1))
            pay(List(s.owner), BigInt(2))
            continue(s)
        }

    def moduleFunctionIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          withModuleFunction(s.to[CounterState], env.to[Env]).toData == expected
        )
    def twoTypesIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          withTwoTypes(s.to[CounterState], env.to[Env]).toData == expected
        )
    def localFunctionIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          withLocalFunction(s.to[CounterState], env.to[Env]).toData == expected
        )
}

/** Steps with a local function that is given a function with an operation, and has one itself. */
@Compile
object OwnOperationMachine {

    /** Its operation is one of the context around it. */
    def ofTheStep(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            def signed(f: BigInt => Unit): Unit = {
                requireAuthorizedBy(s.owner)
                f(BigInt(1))
            }
            signed(x => transfer(s.owner, x))
            continue(s)
        }

    /** It is given a context, and uses a function with an operation from around it. */
    def ofAnotherFunction(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            def pay(amount: BigInt): Unit = transfer(s.owner, amount)
            def signed(amount: BigInt)(using StepContext): Unit = {
                requireAuthorizedBy(s.owner)
                pay(amount)
            }
            signed(BigInt(1))
            continue(s)
        }

    /** Its operation is one of the context that it is given. */
    def ofItsOwn(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            def signed(f: BigInt => Unit)(using StepContext): Unit = {
                requireAuthorizedBy(s.owner)
                f(BigInt(1))
            }
            signed(x => transfer(s.owner, x))
            continue(s)
        }

    def ofItsOwnIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          ofItsOwn(s.to[CounterState], env.to[Env]).toData == expected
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

case class Payment(to: PubKeyHash, amount: BigInt) derives FromData, ToData

@Compile
object Payment

/** Steps with functions that have an operation in them and return a value. */
@Compile
object ValuesMachine {

    def checked(amount: BigInt)(using StepContext): BigInt = {
        requireThat(amount < BigInt(100))
        requireAuthorizedBy(PubKeyHash(ByteString.fromHex("bb")))
        amount + BigInt(1)
    }

    /** Pays each amount down from `n`, and returns their sum. */
    def countdown(to: PubKeyHash, n: BigInt)(using StepContext): BigInt =
        if n <= BigInt(0) then BigInt(0)
        else
            transfer(to, n)
            n + countdown(to, n - BigInt(1))

    def paying[A](to: PubKeyHash, value: A)(using StepContext): A = {
        transfer(to, BigInt(3))
        value
    }

    def twice(f: BigInt => BigInt, x: BigInt)(using StepContext): BigInt = {
        requireBefore(x)
        f(f(x))
    }

    def failing(n: BigInt)(using StepContext): BigInt = {
        requireBefore(n)
        if n > BigInt(3) then fail("too many") else n
    }

    private inline def next(s: CounterState, count: BigInt): Option[CounterState] =
        Option.Some(CounterState(s.owner, count))

    def ofHelper(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) { next(s, checked(checked(s.count)) * checked(BigInt(5))) }

    def unused(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            checked(s.count)
            val ignored = checked(BigInt(7))
            next(s, s.count)
        }

    def ofLocal(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            def pay(amount: BigInt): BigInt = {
                transfer(s.owner, amount)
                amount * BigInt(2)
            }
            next(s, pay(BigInt(1)) + pay(s.count))
        }

    def ofLocalRecursive(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            def pay(n: BigInt): List[BigInt] =
                if n <= BigInt(0) then List.Nil
                else
                    transfer(s.owner, n)
                    List.Cons(n, pay(n - BigInt(1)))
            next(s, pay(s.count).length)
        }

    def ofRecursive(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) { next(s, countdown(s.owner, s.count)) }

    def ofGeneric(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            val payment = paying(s.owner, Payment(s.owner, s.count))
            val amounts = paying(s.owner, List(payment.amount, paying(s.owner, BigInt(2))))
            next(paying(s.owner, s), amounts.head + amounts.length)
        }

    def ofGenericUnit(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            paying(s.owner, ())
            paying(s.owner, transfer(s.owner, s.count))
            next(s, s.count)
        }

    /** The type parameter of `paying` is a function here, with no operation in it. */
    def ofGenericFunction(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            val add = paying(s.owner, (x: BigInt) => x + s.count)
            next(s, add(BigInt(10)))
        }

    def ofBranch(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            val n = if s.count > BigInt(0) then checked(s.count) else BigInt(9)
            transfer(s.owner, n)
            next(s, n)
        }

    def ofCondition(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            if checked(s.count) > BigInt(2) then next(s, checked(BigInt(1))) else Option.None
        }

    def ofOption(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            def some(n: BigInt): Option[(BigInt, BigInt)] = {
                requireBefore(n)
                if n > BigInt(0) then Option.Some((n, n + BigInt(1))) else Option.None
            }
            some(s.count) match
                case Option.Some((a, b)) => next(s, a * b)
                case Option.None         => next(s, BigInt(0))
        }

    def passedOn(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            next(s, twice(x => { transfer(s.owner, x); x + BigInt(1) }, checked(s.count)))
        }

    /** `f` has an annotation around the type of the function. */
    def onceAnnotated(
        f: (BigInt => BigInt) @UplcRepr(UplcRepresentation.UplcConstrOnTypeVarRepr),
        x: BigInt
    ): BigInt = f(x)

    def passedToAnnotated(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            next(s, onceAnnotated(x => { transfer(s.owner, x); x + BigInt(1) }, checked(s.count)))
        }

    def passedLocal(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            def pay(amount: BigInt): Unit = transfer(s.owner, amount)
            def paid(amount: BigInt): BigInt = {
                transfer(s.owner, amount)
                amount
            }
            val units = List(BigInt(1), s.count).map(pay)
            List(s.count).foreach(x => paid(x))
            next(s, List(BigInt(5), s.count).map(paid).length + units.length)
        }

    def inMap(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            val doubled = List(s.count, BigInt(1), BigInt(2)).map { x =>
                transfer(s.owner, x)
                x * BigInt(2)
            }
            next(s, doubled.head * BigInt(100) + doubled.length)
        }

    def inMapToPairs(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            val all: List[List[(BigInt, BigInt)]] = List(s.count, BigInt(1)).map { x =>
                transfer(s.owner, x)
                if x > BigInt(2) then List((x, x), (x, BigInt(8))) else List.Nil
            }
            val none: List[List[(BigInt, BigInt)]] = List(s.count).map { x =>
                transfer(s.owner, x)
                List.Nil
            }
            next(s, all.head.length * BigInt(10) + none.head.length)
        }

    def inMapToCases(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            val payments = List(s.count, BigInt(1)).map(x => paying(s.owner, Payment(s.owner, x)))
            val amounts = payments.map { p =>
                transfer(p.to, p.amount)
                p.amount
            }
            next(s, amounts.head)
        }

    def inMapToUnit(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            val units = List(s.count, BigInt(1)).map(x => transfer(s.owner, x))
            next(s, units.length)
        }

    def inFilter(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            val kept = List(BigInt(1), s.count, BigInt(3)).filter { x =>
                transfer(s.owner, x)
                x > BigInt(2)
            }
            next(s, kept.length)
        }

    def inFind(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            val payments = List(Payment(s.owner, s.count), Payment(s.owner, BigInt(5)))
            payments.find { p =>
                transfer(p.to, p.amount)
                p.amount > BigInt(3)
            } match
                case Option.Some(p) => next(s, p.amount)
                case Option.None    => Option.None
        }

    def inExists(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            val found = List(s.count, BigInt(1)).exists { x =>
                transfer(s.owner, x)
                x > BigInt(3)
            }
            if found then next(s, BigInt(1)) else Option.None
        }

    def inFoldLeft(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            val sum = List(BigInt(1), BigInt(2), s.count).foldLeft(checked(s.count)) { (acc, x) =>
                transfer(s.owner, acc)
                acc * BigInt(2) + x
            }
            next(s, sum)
        }

    def inFoldRight(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            val sum = List(BigInt(1), BigInt(2), s.count).foldRight(BigInt(1)) { (x, acc) =>
                transfer(s.owner, acc)
                acc * BigInt(2) + x
            }
            next(s, sum)
        }

    def inNested(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            val sums = List(s.count, BigInt(1)).map { x =>
                List(BigInt(2), BigInt(3)).foldLeft(x) { (acc, y) =>
                    transfer(s.owner, x * y)
                    acc + checked(y)
                }
            }
            next(s, sums.head)
        }

    def inOptionMap(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            val some = if s.count > BigInt(0) then Option.Some(s.count) else Option.None
            some.map { x =>
                transfer(s.owner, x)
                CounterState(s.owner, x + BigInt(1))
            }
        }

    def bounded(n: BigInt)(using StepContext): BigInt =
        Spec.ensuring {
            requireThat(n < BigInt(50))
            n + BigInt(1)
        }(r => r <= BigInt(50))

    def withGuarantee(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) { next(s, bounded(bounded(s.count))) }

    def withFail(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) { next(s, failing(s.count)) }

    def adder(n: BigInt)(using StepContext): BigInt => BigInt = {
        requireThat(n > BigInt(0))
        (x: BigInt) => x + n
    }

    def ofFunction(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            val add = adder(s.count)
            next(s, add(BigInt(1)))
        }

    def ofHelperIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          ofHelper(s.to[CounterState], env.to[Env]).toData == expected
        )
    def unusedIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          unused(s.to[CounterState], env.to[Env]).toData == expected
        )
    def ofLocalIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          ofLocal(s.to[CounterState], env.to[Env]).toData == expected
        )
    def ofLocalRecursiveIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          ofLocalRecursive(s.to[CounterState], env.to[Env]).toData == expected
        )
    def ofRecursiveIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          ofRecursive(s.to[CounterState], env.to[Env]).toData == expected
        )
    def ofGenericIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          ofGeneric(s.to[CounterState], env.to[Env]).toData == expected
        )
    def ofGenericUnitIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          ofGenericUnit(s.to[CounterState], env.to[Env]).toData == expected
        )
    def ofGenericFunctionIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          ofGenericFunction(s.to[CounterState], env.to[Env]).toData == expected
        )
    def ofBranchIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          ofBranch(s.to[CounterState], env.to[Env]).toData == expected
        )
    def ofConditionIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          ofCondition(s.to[CounterState], env.to[Env]).toData == expected
        )
    def ofOptionIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          ofOption(s.to[CounterState], env.to[Env]).toData == expected
        )
    def passedOnIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          passedOn(s.to[CounterState], env.to[Env]).toData == expected
        )
    def passedToAnnotatedIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          passedToAnnotated(s.to[CounterState], env.to[Env]).toData == expected
        )
    def passedLocalIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          passedLocal(s.to[CounterState], env.to[Env]).toData == expected
        )
    def inMapIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          inMap(s.to[CounterState], env.to[Env]).toData == expected
        )
    def inMapToPairsIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          inMapToPairs(s.to[CounterState], env.to[Env]).toData == expected
        )
    def inMapToCasesIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          inMapToCases(s.to[CounterState], env.to[Env]).toData == expected
        )
    def inMapToUnitIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          inMapToUnit(s.to[CounterState], env.to[Env]).toData == expected
        )
    def inFilterIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          inFilter(s.to[CounterState], env.to[Env]).toData == expected
        )
    def inFindIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          inFind(s.to[CounterState], env.to[Env]).toData == expected
        )
    def inExistsIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          inExists(s.to[CounterState], env.to[Env]).toData == expected
        )
    def inFoldLeftIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          inFoldLeft(s.to[CounterState], env.to[Env]).toData == expected
        )
    def inFoldRightIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          inFoldRight(s.to[CounterState], env.to[Env]).toData == expected
        )
    def inNestedIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          inNested(s.to[CounterState], env.to[Env]).toData == expected
        )
    def inOptionMapIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          inOptionMap(s.to[CounterState], env.to[Env]).toData == expected
        )
    def withGuaranteeIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          withGuarantee(s.to[CounterState], env.to[Env]).toData == expected
        )
    def withFailIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          withFail(s.to[CounterState], env.to[Env]).toData == expected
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
                    assert(!run(other).isSuccess, s"another result is accepted at $s")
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

    for (name, check) <- Seq[(String, () => Unit)](
          "ofHelper" -> (() =>
              agrees(PlutusV3.compile(ValuesMachine.ofHelperIs), ValuesMachine.ofHelper)
          ),
          "unused" -> (() =>
              agrees(PlutusV3.compile(ValuesMachine.unusedIs), ValuesMachine.unused)
          ),
          "ofLocal" -> (() =>
              agrees(PlutusV3.compile(ValuesMachine.ofLocalIs), ValuesMachine.ofLocal)
          ),
          "ofLocalRecursive" -> (() =>
              agrees(
                PlutusV3.compile(ValuesMachine.ofLocalRecursiveIs),
                ValuesMachine.ofLocalRecursive
              )
          ),
          "ofRecursive" -> (() =>
              agrees(PlutusV3.compile(ValuesMachine.ofRecursiveIs), ValuesMachine.ofRecursive)
          ),
          "ofGeneric" -> (() =>
              agrees(PlutusV3.compile(ValuesMachine.ofGenericIs), ValuesMachine.ofGeneric)
          ),
          "ofGenericUnit" -> (() =>
              agrees(PlutusV3.compile(ValuesMachine.ofGenericUnitIs), ValuesMachine.ofGenericUnit)
          ),
          "ofGenericFunction" -> (() =>
              agrees(
                PlutusV3.compile(ValuesMachine.ofGenericFunctionIs),
                ValuesMachine.ofGenericFunction
              )
          ),
          "ofBranch" -> (() =>
              agrees(PlutusV3.compile(ValuesMachine.ofBranchIs), ValuesMachine.ofBranch)
          ),
          "ofCondition" -> (() =>
              agrees(PlutusV3.compile(ValuesMachine.ofConditionIs), ValuesMachine.ofCondition)
          ),
          "ofOption" -> (() =>
              agrees(PlutusV3.compile(ValuesMachine.ofOptionIs), ValuesMachine.ofOption)
          ),
          "passedOn" -> (() =>
              agrees(PlutusV3.compile(ValuesMachine.passedOnIs), ValuesMachine.passedOn)
          ),
          "passedToAnnotated" -> (() =>
              agrees(
                PlutusV3.compile(ValuesMachine.passedToAnnotatedIs),
                ValuesMachine.passedToAnnotated
              )
          ),
          "passedLocal" -> (() =>
              agrees(PlutusV3.compile(ValuesMachine.passedLocalIs), ValuesMachine.passedLocal)
          ),
          "inMap" -> (() => agrees(PlutusV3.compile(ValuesMachine.inMapIs), ValuesMachine.inMap)),
          "inMapToPairs" -> (() =>
              agrees(PlutusV3.compile(ValuesMachine.inMapToPairsIs), ValuesMachine.inMapToPairs)
          ),
          "inMapToCases" -> (() =>
              agrees(PlutusV3.compile(ValuesMachine.inMapToCasesIs), ValuesMachine.inMapToCases)
          ),
          "inMapToUnit" -> (() =>
              agrees(PlutusV3.compile(ValuesMachine.inMapToUnitIs), ValuesMachine.inMapToUnit)
          ),
          "inFilter" -> (() =>
              agrees(PlutusV3.compile(ValuesMachine.inFilterIs), ValuesMachine.inFilter)
          ),
          "inFind" -> (() =>
              agrees(PlutusV3.compile(ValuesMachine.inFindIs), ValuesMachine.inFind)
          ),
          "inExists" -> (() =>
              agrees(PlutusV3.compile(ValuesMachine.inExistsIs), ValuesMachine.inExists)
          ),
          "inFoldLeft" -> (() =>
              agrees(PlutusV3.compile(ValuesMachine.inFoldLeftIs), ValuesMachine.inFoldLeft)
          ),
          "inFoldRight" -> (() =>
              agrees(PlutusV3.compile(ValuesMachine.inFoldRightIs), ValuesMachine.inFoldRight)
          ),
          "inNested" -> (() =>
              agrees(PlutusV3.compile(ValuesMachine.inNestedIs), ValuesMachine.inNested)
          ),
          "inOptionMap" -> (() =>
              agrees(PlutusV3.compile(ValuesMachine.inOptionMapIs), ValuesMachine.inOptionMap)
          ),
          "withGuarantee" -> (() =>
              agrees(PlutusV3.compile(ValuesMachine.withGuaranteeIs), ValuesMachine.withGuarantee)
          ),
          "withFail" -> (() =>
              agrees(PlutusV3.compile(ValuesMachine.withFailIs), ValuesMachine.withFail)
          ),
        )
    do test(s"a function with an operation that returns a value is threaded: $name")(check())

    test("a recursion in the last place stays there") {
        def head(sir: SIR): String = sir match
            case SIR.Apply(f, _, _, _)          => head(f)
            case SIR.Var(name, _, _)            => name
            case SIR.ExternalVar(_, name, _, _) => name
            case _                              => ""
        val foldLeft = "scalus.cardano.onchain.plutus.prelude.List$.foldLeft$threaded"
        val threaded = ThreadStepContext(compile(ValuesMachine.inFoldLeft))
        val (calls, takenApart) = SIR.accumulate[(Int, Int)](
          threaded,
          (0, 0),
          Set.empty,
          (node, _, found) =>
              node match
                  case SIR.Match(scrutinee, _, _, _) if head(scrutinee).startsWith(foldLeft) =>
                      (found._1, found._2 + 1)
                  case v: SIR.ExternalVar if v.name.startsWith(foldLeft) => (found._1 + 1, found._2)
                  case v: SIR.Var if v.name.startsWith(foldLeft)         => (found._1 + 1, found._2)
                  case _                                                 => found
        )
        // the call in the step, whose result is taken apart, and the one in the definition
        assert(calls == 2)
        assert(takenApart == 1)
    }

    test("a function with an operation that returns a function is refused") {
        val error = intercept[StepFormNotSupported](
          ThreadStepContext(compile(ValuesMachine.ofFunction))
        )
        assert(error.getMessage.contains("returns a function"))
    }

    test("an operation under && is refused") {
        val error = intercept[StepFormNotSupported](
          ThreadStepContext(compile(FormsMachine.underAnd))
        )
        assert(error.getMessage.contains("&&"))
    }

    test("functions with a type parameter are threaded") {
        agrees(
          PlutusV3.compile(GenericsMachine.moduleFunctionIs),
          GenericsMachine.withModuleFunction
        )
        agrees(PlutusV3.compile(GenericsMachine.twoTypesIs), GenericsMachine.withTwoTypes)
        agrees(PlutusV3.compile(GenericsMachine.localFunctionIs), GenericsMachine.withLocalFunction)
    }

    test("the pass adds no violation of the types of SIR") {
        def report(sir: SIR): Report = TypeChecker.checkTerm("test.program", sir, scala.Nil)
        // what the code of the forms that the pass puts in has, as the plugin compiles it
        val forms: Seq[Report] = Seq[SIR](
          compile(StepThreaded.start),
          compile(StepThreaded.accepted),
          compile(StepThreaded.returned),
          compile(StepThreaded.requireAuthorizedBy),
          compile(StepThreaded.requireBefore),
          compile(StepThreaded.requireAfter),
          compile(StepThreaded.transfer),
          compile(StepThreaded.observe)
        ).map(report)
        val programs = Seq[(String, SIR)](
          "counter" -> compile(CounterStateMachine.step),
          "pool" -> compile(PoolStateMachine.step),
          "failInBranch" -> compile(ChecksMachine.failInBranch),
          "requireInLoop" -> compile(ChecksMachine.requireInLoop),
          "requireInHelper" -> compile(ChecksMachine.requireInHelper),
          "checkInLoop" -> compile(ChecksMachine.checkInLoop),
          "withHelper" -> compile(FormsMachine.withHelper),
          "withLocal" -> compile(FormsMachine.withLocal),
          "withLocalInHelper" -> compile(FunctionsMachine.withLocalInHelper),
          "withLocalHigherOrder" -> compile(FunctionsMachine.withLocalHigherOrder),
          "withLocalContext" -> compile(FunctionsMachine.withLocalContext),
          "withLocalRecursive" -> compile(FunctionsMachine.withLocalRecursive),
          "withTwoSecondDefinitions" -> compile(FunctionsMachine.withTwoSecondDefinitions),
          "withClause" -> compile(FunctionsMachine.withClause),
          "withModuleFunction" -> compile(GenericsMachine.withModuleFunction),
          "withTwoTypes" -> compile(GenericsMachine.withTwoTypes),
          "withLocalFunction" -> compile(GenericsMachine.withLocalFunction),
          "withValue" -> compile(FormsMachine.withValue),
          "ofHelper" -> compile(ValuesMachine.ofHelper),
          "unused" -> compile(ValuesMachine.unused),
          "ofLocal" -> compile(ValuesMachine.ofLocal),
          "ofLocalRecursive" -> compile(ValuesMachine.ofLocalRecursive),
          "ofRecursive" -> compile(ValuesMachine.ofRecursive),
          "ofGeneric" -> compile(ValuesMachine.ofGeneric),
          "ofGenericUnit" -> compile(ValuesMachine.ofGenericUnit),
          "ofGenericFunction" -> compile(ValuesMachine.ofGenericFunction),
          "ofBranch" -> compile(ValuesMachine.ofBranch),
          "ofCondition" -> compile(ValuesMachine.ofCondition),
          "ofOption" -> compile(ValuesMachine.ofOption),
          "passedOn" -> compile(ValuesMachine.passedOn),
          "passedToAnnotated" -> compile(ValuesMachine.passedToAnnotated),
          "passedLocal" -> compile(ValuesMachine.passedLocal),
          "inMap" -> compile(ValuesMachine.inMap),
          "inMapToPairs" -> compile(ValuesMachine.inMapToPairs),
          "inMapToCases" -> compile(ValuesMachine.inMapToCases),
          "inMapToUnit" -> compile(ValuesMachine.inMapToUnit),
          "inFilter" -> compile(ValuesMachine.inFilter),
          "inFind" -> compile(ValuesMachine.inFind),
          "inExists" -> compile(ValuesMachine.inExists),
          "inFoldLeft" -> compile(ValuesMachine.inFoldLeft),
          "inFoldRight" -> compile(ValuesMachine.inFoldRight),
          "inNested" -> compile(ValuesMachine.inNested),
          "inOptionMap" -> compile(ValuesMachine.inOptionMap),
          "withGuarantee" -> compile(ValuesMachine.withGuarantee),
          "withFail" -> compile(ValuesMachine.withFail),
          "ofItsOwn" -> compile(OwnOperationMachine.ofItsOwn)
        )
        // an implicit step of the program can be at another place after the pass: the value of a
        // branch, as the `None` of `finish`, is then an argument
        def moved(finding: Finding, before: Report): Boolean =
            finding.verdict != Verdict.Violation && before.findings.exists(known =>
                known.category == finding.category &&
                    known.actual.map(_.show) == finding.actual.map(_.show) &&
                    known.expected.map(_.show) == finding.expected.map(_.show)
            )
        val added = for
            (name, sir) <- programs
            before = report(sir)
            after = report(ThreadStepContext(sir))
            ofThePass = forms.map(form => after.gatedNotIn(form).toSet)
            finding <- after.gatedNotIn(before)
            if ofThePass.forall(_.contains(finding)) && !moved(finding, before)
        yield s"$name: ${finding.rule} in ${finding.definition}, ${finding.actual
                .map(_.show)} for ${finding.expected.map(_.show)}"
        assert(added.isEmpty, added.mkString("\n", "\n", ""))
    }

    test("a function given an operation is refused where it uses the context around it") {
        for (sir, message) <- Seq(
              compile(OwnOperationMachine.ofTheStep) -> "is given a function with an operation",
              compile(OwnOperationMachine.ofAnotherFunction) -> "is given the context"
            )
        do
            val error = intercept[StepFormNotSupported](ThreadStepContext(sir))
            assert(error.getMessage.contains(message))
            assert(error.getMessage.contains("(using StepContext)"))
        // as the message says to write it
        agrees(PlutusV3.compile(OwnOperationMachine.ofItsOwnIs), OwnOperationMachine.ofItsOwn)
    }

    test("a step compiled without the pass is refused, with the name of the pass") {
        for options <- Seq(Options.release, Options.debug, Options.default) do
            given Options = options
            val error = intercept[LoweringException](
              PlutusV3.compile(FormsMachine.helperIs).program
            )
            assert(error.getMessage.contains("add ThreadStepContext to Options.sirPasses"))
    }

    test("a program with no step is left as it is") {
        val sir = compile((x: BigInt) => x + BigInt(1))
        assert(ThreadStepContext(sir) eq sir)
    }
}
