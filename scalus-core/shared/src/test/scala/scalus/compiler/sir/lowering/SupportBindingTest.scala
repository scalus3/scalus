package scalus.compiler.sir.lowering

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.onchain.plutus.prelude.*
import scalus.compiler.{compile, Compile}
import scalus.compiler.sir.SIR
import scalus.uplc.{Constant, Term}
import scalus.uplc.eval.{PlutusVM, Result}

@Compile
object SupportBindingDefs {
    def has(list: List[BigInt], x: BigInt): Boolean = list.contains(x)

    /** Each use of `length` is in a lambda of its own. */
    def inLambdas(n: BigInt): BigInt = {
        val c = UplcConstrOnTypeVarReprMethodDefs.four(n, UplcConstrOnTypeVarReprMethodDefs.integer)
        val first = (x: BigInt) => c.list.length + x
        val second = (x: BigInt) => c.list.length * x
        first(n) + second(n)
    }
}

/** The bindings of the support modules are lowered at their first use. */
class SupportBindingTest extends AnyFunSuite {
    private given PlutusVM = PlutusVM.makePlutusV3VM()

    private def lowered(sir: SIR): (Set[String], Term) = {
        val lowering = SirToUplcV3Lowering(
          sir,
          intrinsicModules = IntrinsicResolver.defaultIntrinsicModules,
          supportModules = IntrinsicResolver.defaultSupportModules
        )
        val context = lowering.newLoweringContext
        lowering.toLoweredValue(context)
        // the helpers that are no support bindings have other keys
        val names = for
            name <- context.cachedTopLevelHelpers.keySet.toSet
            module = name.take(name.lastIndexOf('.'))
            if IntrinsicResolver.defaultSupportModules.contains(module)
        yield name.split('.').takeRight(2).mkString(".")
        (names, lowering.lower())
    }

    test("a program that needs no support binding lowers none") {
        val (names, _) = lowered(compile((x: BigInt) => x + 1))
        assert(names.isEmpty)
    }

    test("a program lowers the support bindings that it uses") {
        val (names, _) = lowered(compile { (x: BigInt) =>
            SupportBindingDefs.has(List.Cons(x, List.Cons(x + 1, List.Nil)), x + 1)
        })
        assert(names == Set("BuiltinListSupport$.contains"))
    }

    test("a support binding whose first use is in a lambda serves the other uses too") {
        val (names, term) = lowered(compile((n: BigInt) => SupportBindingDefs.inLambdas(n)))
        assert(names == Set("UplcConstrOnTypeVarReprListOperations$.length"))
        (term $ Term.Const(Constant.Integer(5))).evaluateDebug match
            case Result.Success(Term.Const(Constant.Integer(result), _), _, _, _) =>
                assert(result == SupportBindingDefs.inLambdas(5))
            case other => fail(other.toString)
    }
}
