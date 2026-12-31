package scalus.compiler.sir.lowering

import org.scalatest.funsuite.AnyFunSuite
import scalus.*
import scalus.cardano.onchain.plutus.prelude.*
import scalus.compiler.{compile, Compile, Options, UplcRepr}
import scalus.compiler.UplcRepresentation.UplcConstr
import scalus.compiler.sir.SIR
import scalus.uplc.{Constant, Program, Term}
import scalus.uplc.builtin.ByteString
import scalus.uplc.eval.{PlutusVM, Result}

/** A list and an option with `UplcConstr`. The functions given to their methods are lowered as code
  * that builds native lists.
  */
@UplcRepr(UplcConstr)
case class NativeIntegers(
    @UplcRepr(UplcConstr) list: List[BigInt],
    @UplcRepr(UplcConstr) option: Option[BigInt]
)

/** Each method is used in a function that is given to a method of a native list or option. */
@Compile
object UplcConstrOnTypeVarReprFirstUseDefs {
    import UplcConstrOnTypeVarReprMethodDefs.*

    def native(n: BigInt): NativeIntegers =
        NativeIntegers(List.Cons(n, List.Cons(n + 1, List.Nil)), Option.Some(n))

    def lengthInMap[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        native(n).list.map(x => c.list.length + x).foldLeft(n)((a, x) => a * 10 + x)
    def headOptionInMap[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        native(n).list
            .map(x => readOption(c.list.headOption, v) + x)
            .foldLeft(n)((a, x) => a * 10 + x)
    def getInMap[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        native(n).list
            .map(x => readOption(c.list.get(n), v) + x)
            .foldLeft(n)((a, x) => a * 10 + x)
    def findInFilter[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        native(n).list
            .filter(x => readOption(c.list.find(y => v(y) > x), v) > 3)
            .foldLeft(n)((a, x) => a * 10 + x)
    def findMapInMap[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        native(n).list
            .map(x =>
                readOption(
                  c.list.findMap(y => if v(y) > x then Option.Some(y) else Option.None),
                  v
                )
            )
            .foldLeft(n)((a, x) => a * 10 + x)
    def appendedInOption[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        native(n).option.map(x => read(c.list.appended(c.list.head), v) + x).getOrElse(n)
    def optionMapInMap[A](o: Perhaps[A], v: A => BigInt, n: BigInt): BigInt =
        native(n).list
            .map(x => readOption(o.option.map(y => y), v) + x)
            .foldLeft(n)((a, x) => a * 10 + x)
}

/** The methods for `UplcConstrOnTypeVarRepr` are lowered at their first use, and the other uses
  * share the result. So a method must be the same wherever it is used first.
  */
class UplcConstrOnTypeVarReprFirstUseTest extends AnyFunSuite {
    import UplcConstrOnTypeVarReprFirstUseDefs.*
    import UplcConstrOnTypeVarReprMethodDefs.*

    private given PlutusVM = PlutusVM.makePlutusV3VM()

    /** The code of a method in `term`: its outer function, by the place in the source. */
    private def codeOf(term: Term, typeName: String, method: String): ByteString = {
        val file = s"UplcConstrOnTypeVarRepr${typeName}Operations.scala"
        def functions(t: Term): scala.List[Term] = t match
            case Term.LamAbs(_, _, ann)
                if ann.functionName == method && ann.pos.file.endsWith(file) =>
                scala.List(t)
            case Term.LamAbs(_, body, _)  => functions(body)
            case Term.Apply(f, arg, _)    => functions(f) ++ functions(arg)
            case Term.Force(body, _)      => functions(body)
            case Term.Delay(body, _)      => functions(body)
            case Term.Constr(_, args, _)  => args.flatMap(functions)
            case Term.Case(arg, cases, _) => functions(arg) ++ cases.flatMap(functions)
            case _                        => scala.Nil
        functions(term) match
            case scala.List(function) =>
                ByteString.fromArray(Program((1, 1, 0), function).deBruijnedProgram.flatEncoded)
            case found => fail(s"$typeName.$method is there ${found.size} times")
    }

    private def check(
        typeName: String,
        method: String,
        jvm: BigInt => BigInt,
        inside: => SIR,
        outside: => SIR
    ) = {
        for (mode, options) <- scala.List("release" -> Options.release, "debug" -> Options.debug) do
            test(s"$typeName.$method in native list code gives the right result, $mode") {
                given Options = options
                val term = inside.toUplc()
                for n <- scala.List[BigInt](1, 3, 5) do
                    (term $ Term.Const(Constant.Integer(n))).evaluateDebug match
                        case Result.Success(Term.Const(Constant.Integer(result), _), _, _, _) =>
                            assert(result == jvm(n), s"at $n")
                        case other => fail(s"at $n: $other")
            }
        test(s"$typeName.$method is the same when it is used first in native list code") {
            // The debug options don't optimize, so the function of the method is still there.
            given Options = Options.debug
            assert(
              codeOf(inside.toUplc(), typeName, method) == codeOf(
                outside.toUplc(),
                typeName,
                method
              )
            )
        }
    }

    check(
      "List",
      "length",
      n => lengthInMap(four(n, integer), integer, n),
      compile((n: BigInt) => lengthInMap(four(n, integer), integer, n)),
      compile((n: BigInt) => lengthOf(four(n, integer), integer, n))
    )
    check(
      "List",
      "headOption",
      n => headOptionInMap(four(n, integer), integer, n),
      compile((n: BigInt) => headOptionInMap(four(n, integer), integer, n)),
      compile((n: BigInt) => headOptionOf(four(n, integer), integer, n))
    )
    check(
      "List",
      "get",
      n => getInMap(four(n, integer), integer, n),
      compile((n: BigInt) => getInMap(four(n, integer), integer, n)),
      compile((n: BigInt) => getOf(four(n, integer), integer, n))
    )
    check(
      "List",
      "find",
      n => findInFilter(four(n, integer), integer, n),
      compile((n: BigInt) => findInFilter(four(n, integer), integer, n)),
      compile((n: BigInt) => findOf(four(n, integer), integer, n))
    )
    check(
      "List",
      "findMap",
      n => findMapInMap(four(n, integer), integer, n),
      compile((n: BigInt) => findMapInMap(four(n, integer), integer, n)),
      compile((n: BigInt) => findMapOf(four(n, integer), integer, n))
    )
    check(
      "List",
      "appended",
      n => appendedInOption(four(n, integer), integer, n),
      compile((n: BigInt) => appendedInOption(four(n, integer), integer, n)),
      compile((n: BigInt) => appendedOf(four(n, integer), integer, n))
    )
    check(
      "Option",
      "map",
      n => optionMapInMap(someFrom(n, integer), integer, n),
      compile((n: BigInt) => optionMapInMap(someFrom(n, integer), integer, n)),
      compile((n: BigInt) => optionMap(someFrom(n, integer), someFrom(n, integer), integer))
    )
}
