package scalus.compiler

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.onchain.plutus.prelude.{fail as reject, require, List, Option}
import scalus.uplc.{Constant, PlutusV3, Term}
import scalus.uplc.builtin.Builtins.{chooseData, iData}
import scalus.uplc.eval.PlutusVM

import scala.util.{Success, Try}

@Compile
object ParameterlessMethods {
    def rejects: Unit = reject("rejects")
    def rejectsWithList(): Unit = reject("rejectsWithList")
    def increment: BigInt => BigInt = x => x + 1
    def incrementWithList(): BigInt => BigInt = x => x + 1
    def identity[A]: A => A = x => x
    def twice(f: BigInt => BigInt, x: BigInt): BigInt = f(f(x))
}

/** Each step returns its argument, so that a check left out of the script is seen as its success.
  */
@Compile
object ParameterlessChecks {
    def statement(n: BigInt): BigInt = {
        def check: Unit = require(n > 5)
        check
        n
    }
    def endOfFunction(n: BigInt): BigInt = {
        def outer(m: BigInt): Unit = {
            def check: Unit = require(m > 5)
            check
        }
        outer(n)
        n
    }
    def endOfLambda(n: BigInt): BigInt = {
        def check: Unit = require(n > 5)
        List(n).foreach { m =>
            require(m > 0)
            check
        }
        n
    }
    def branch(n: BigInt): BigInt = {
        def check: Unit = require(n > 5)
        if n > 100 then () else check
        n
    }
    def withEmptyList(n: BigInt): BigInt = {
        def check(): Unit = require(n > 5)
        check()
        n
    }
    def ofModule(n: BigInt): BigInt = {
        if n > 5 then () else ParameterlessMethods.rejects
        n
    }
    def ofModuleWithEmptyList(n: BigInt): BigInt = {
        if n > 5 then () else ParameterlessMethods.rejectsWithList()
        n
    }
}

@Compile
object ParameterlessValues {
    import ParameterlessMethods.*

    def result(n: BigInt): BigInt = {
        def next: BigInt = n + 1
        next
    }
    def operands(n: BigInt): BigInt = {
        def next: BigInt = n + 1
        next + next
    }
    def condition(n: BigInt): BigInt = {
        def positive: Boolean = n > 5
        if positive then n else 0
    }
    def scrutinee(n: BigInt): BigInt = {
        def some: Option[BigInt] = Option.Some(n)
        some match
            case Option.Some(value) => value
            case Option.None        => 0
    }
    def generic(n: BigInt): BigInt = {
        def empty[A]: List[A] = List.Nil
        empty[BigInt].length + n
    }
    def callsAnother(n: BigInt): BigInt = {
        def next: BigInt = n + 1
        def afterNext: BigInt = next + 1
        afterNext
    }
    def functionApplied(n: BigInt): BigInt = {
        def add: BigInt => BigInt = x => x + n
        add(n)
    }
    def functionPassed(n: BigInt): BigInt = {
        def add: BigInt => BigInt = x => x + n
        twice(add, n)
    }
    def functionOfUnit(n: BigInt): BigInt = {
        def constant: Unit => BigInt = _ => n
        constant(())
    }
    def functionOfNothing(n: BigInt): BigInt = {
        def constant: () => BigInt = () => n
        constant()
    }
    def functionWithEmptyList(n: BigInt): BigInt = {
        def add(): BigInt => BigInt = x => x + n
        add()(n)
    }
    def moduleFunctionApplied(n: BigInt): BigInt = increment(n)
    def moduleFunctionPassed(n: BigInt): BigInt = twice(increment, n)
    def moduleFunctionWithEmptyList(n: BigInt): BigInt = incrementWithList()(n)
    def moduleGenericFunction(n: BigInt): BigInt = identity[BigInt](n)
}

/** Methods with an empty parameter list beside another one. */
@Compile
object EmptyLists {
    def addFirst()(n: BigInt): BigInt = n + 1
    def addLast(n: BigInt)(): BigInt = n + 1
    def onlyEmpty()(): BigInt = 3
    def genericFirst[A]()(a: A): A = a

    def first(n: BigInt): BigInt = {
        def add()(m: BigInt): BigInt = m + n
        add()(addFirst()(n))
    }
    def last(n: BigInt): BigInt = {
        def add(m: BigInt)(): BigInt = m + n
        add(addLast(n)())()
    }
    def between(n: BigInt): BigInt = {
        def add(a: BigInt)()(b: BigInt): BigInt = a + b
        add(n)()(1)
    }
    def only(n: BigInt): BigInt = {
        def two()(): BigInt = 2
        onlyEmpty()() + two()() + n
    }
    def contextual(n: BigInt): BigInt = {
        def add()(using m: BigInt): BigInt = m + 1
        add()(using n)
    }
    def genericLast[A](a: A)(): A = a
    def genericFunction[A](a: A): () => A = () => a
    def generic(n: BigInt): BigInt =
        genericFirst[BigInt]()(n) + genericLast[BigInt](n)() + genericFunction[BigInt](n)()
    def asValue(n: BigInt): BigInt = {
        val add: BigInt => BigInt = addFirst()
        add(n)
    }
    def ofFunction(n: BigInt): BigInt = {
        val constant: () => BigInt => BigInt = () => m => m + n
        constant()(n)
    }
    def adder(n: BigInt): () => BigInt = () => n + 1
    def ofMethodResult(n: BigInt): BigInt = {
        def local(m: BigInt): () => BigInt = () => m + n
        adder(n)() + local(n)()
    }
    def ofBuiltinResult(n: BigInt): BigInt = {
        val small = () => n
        val large = () => n + 1
        chooseData(iData(n), large, large, large, small, large)()
    }
    def ofFunctionWithEmptyList(n: BigInt): BigInt = {
        def make(): () => BigInt = () => n + 1
        make()()
    }
    def check(n: BigInt): BigInt = {
        def positive()(m: BigInt): Unit = require(m > 5)
        positive()(n)
        n
    }
}

/** The name of a method without parameter lists is a call of it, on chain as on the JVM: whatever
  * the method returns, in a module or local.
  */
class ParameterlessMethodTest extends AnyFunSuite {
    private given PlutusVM = PlutusVM.makePlutusV3VM()
    private given Options = Options.release

    private type Script = PlutusV3[(BigInt, BigInt) => Unit]

    private def accepts(script: Script, n: BigInt, result: BigInt): Boolean = {
        def integer(value: BigInt) = Term.Const(Constant.Integer(value))
        (script.program $ integer(n) $ integer(result)).evaluateDebug.isSuccess
    }

    /** The script requires the result of `onJvm`, and fails where it throws. */
    private def agrees(script: Script, onJvm: BigInt => BigInt): Unit =
        for n <- Seq[BigInt](3, 7) do
            Try(onJvm(n)) match
                case Success(result) =>
                    assert(accepts(script, n, result), s"at $n the script refuses $result")
                    assert(!accepts(script, n, result + 1), s"at $n the script takes any result")
                case _ =>
                    assert(!accepts(script, n, n), s"at $n the script does not run the check")

    test("a check with no parameter list is run") {
        import ParameterlessChecks.*
        assert(Try(statement(3)).isFailure)
        agrees(PlutusV3.compile((n, r) => require(statement(n) == r)), statement)
        agrees(PlutusV3.compile((n, r) => require(endOfFunction(n) == r)), endOfFunction)
        agrees(PlutusV3.compile((n, r) => require(endOfLambda(n) == r)), endOfLambda)
        agrees(PlutusV3.compile((n, r) => require(branch(n) == r)), branch)
        agrees(PlutusV3.compile((n, r) => require(withEmptyList(n) == r)), withEmptyList)
        agrees(PlutusV3.compile((n, r) => require(ofModule(n) == r)), ofModule)
        agrees(
          PlutusV3.compile((n, r) => require(ofModuleWithEmptyList(n) == r)),
          ofModuleWithEmptyList
        )
    }

    test("the name of a local method is its value") {
        import ParameterlessValues.*
        agrees(PlutusV3.compile((n, r) => require(result(n) == r)), result)
        agrees(PlutusV3.compile((n, r) => require(operands(n) == r)), operands)
        agrees(PlutusV3.compile((n, r) => require(condition(n) == r)), condition)
        agrees(PlutusV3.compile((n, r) => require(scrutinee(n) == r)), scrutinee)
        agrees(PlutusV3.compile((n, r) => require(generic(n) == r)), generic)
        agrees(PlutusV3.compile((n, r) => require(callsAnother(n) == r)), callsAnother)
    }

    test("the name of a method that returns a function is the function") {
        import ParameterlessValues.*
        agrees(PlutusV3.compile((n, r) => require(functionApplied(n) == r)), functionApplied)
        agrees(PlutusV3.compile((n, r) => require(functionPassed(n) == r)), functionPassed)
        agrees(PlutusV3.compile((n, r) => require(functionOfUnit(n) == r)), functionOfUnit)
        agrees(PlutusV3.compile((n, r) => require(functionOfNothing(n) == r)), functionOfNothing)
        agrees(
          PlutusV3.compile((n, r) => require(functionWithEmptyList(n) == r)),
          functionWithEmptyList
        )
        agrees(
          PlutusV3.compile((n, r) => require(moduleFunctionApplied(n) == r)),
          moduleFunctionApplied
        )
        agrees(
          PlutusV3.compile((n, r) => require(moduleFunctionPassed(n) == r)),
          moduleFunctionPassed
        )
        agrees(
          PlutusV3.compile((n, r) => require(moduleFunctionWithEmptyList(n) == r)),
          moduleFunctionWithEmptyList
        )
        agrees(
          PlutusV3.compile((n, r) => require(moduleGenericFunction(n) == r)),
          moduleGenericFunction
        )
    }

    test("an empty parameter list beside another one is no argument") {
        import EmptyLists.*
        agrees(PlutusV3.compile((n, r) => require(first(n) == r)), first)
        agrees(PlutusV3.compile((n, r) => require(last(n) == r)), last)
        agrees(PlutusV3.compile((n, r) => require(between(n) == r)), between)
        agrees(PlutusV3.compile((n, r) => require(only(n) == r)), only)
        agrees(PlutusV3.compile((n, r) => require(contextual(n) == r)), contextual)
        agrees(PlutusV3.compile((n, r) => require(generic(n) == r)), generic)
        agrees(PlutusV3.compile((n, r) => require(asValue(n) == r)), asValue)
        agrees(PlutusV3.compile((n, r) => require(ofFunction(n) == r)), ofFunction)
        agrees(PlutusV3.compile((n, r) => require(EmptyLists.check(n) == r)), EmptyLists.check)
    }

    test("an empty list applied to a function that a method returns is a call of it") {
        import EmptyLists.*
        agrees(PlutusV3.compile((n, r) => require(ofMethodResult(n) == r)), ofMethodResult)
        agrees(PlutusV3.compile((n, r) => require(ofBuiltinResult(n) == r)), ofBuiltinResult)
        agrees(
          PlutusV3.compile((n, r) => require(ofFunctionWithEmptyList(n) == r)),
          ofFunctionWithEmptyList
        )
    }
}
