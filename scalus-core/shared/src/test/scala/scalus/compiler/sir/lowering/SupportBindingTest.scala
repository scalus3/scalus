package scalus.compiler.sir.lowering

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.onchain.plutus.prelude.*
import scalus.compiler.{compile, Compile, UplcRepr, UplcRepresentation}
import scalus.compiler.sir.SIR
import scalus.uplc.{Constant, Term}
import scalus.uplc.eval.{PlutusVM, Result}

case class SupportItem(x: BigInt, y: BigInt) derives Eq

@Compile
object SupportItem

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

    // Two functions that use the same support binding, for each form of a list

    def deleteX(list: List[SupportItem], item: SupportItem): BigInt =
        list.deleteFirst(item).head.x
    def deleteY(list: List[SupportItem], item: SupportItem): BigInt =
        list.deleteFirst(item).head.y

    def nativeX(list: List[SupportItem] @UplcRepr(UplcRepresentation.UplcConstr)): BigInt =
        list.filter(_.x > 1).head.x
    def nativeY(list: List[SupportItem] @UplcRepr(UplcRepresentation.UplcConstr)): BigInt =
        list.filter(_.x > 2).head.y

    def onTypeVarX(
        list: List[SupportItem] @UplcRepr(UplcRepresentation.UplcConstrOnTypeVarRepr)
    ): BigInt = list.filter(_.x > 1).head.x
    def onTypeVarY(
        list: List[SupportItem] @UplcRepr(UplcRepresentation.UplcConstrOnTypeVarRepr)
    ): BigInt = list.filter(_.x > 2).head.y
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

    /** The names of all parameters in the script. */
    private def parameters(term: Term): scala.List[String] = term match
        case Term.LamAbs(name, body, _) => name :: parameters(body)
        case Term.Apply(f, arg, _)      => parameters(f) ++ parameters(arg)
        case Term.Force(body, _)        => parameters(body)
        case Term.Delay(body, _)        => parameters(body)
        case Term.Constr(_, args, _)    => args.flatMap(parameters)
        case Term.Case(arg, cases, _)   => (arg :: cases).flatMap(parameters)
        case _                          => scala.List.empty

    for (binding, sir) <- scala.List(
          "BuiltinListSupport$.deleteFirst" -> compile { (item: SupportItem) =>
              SupportBindingDefs.deleteX(List.Cons(item, List.Cons(item, List.Nil)), item) +
                  SupportBindingDefs.deleteY(List.Cons(item, List.Cons(item, List.Nil)), item)
          },
          "UplcConstrListOperations$.filter" -> compile { (item: SupportItem) =>
              SupportBindingDefs.nativeX(List.Cons(item, List.Nil)) +
                  SupportBindingDefs.nativeY(List.Cons(item, List.Nil))
          },
          "UplcConstrOnTypeVarReprListOperations$.filter" -> compile { (item: SupportItem) =>
              SupportBindingDefs.onTypeVarX(List.Cons(item, List.Nil)) +
                  SupportBindingDefs.onTypeVarY(List.Cons(item, List.Nil))
          }
        )
    do
        test(s"two functions share one copy of $binding") {
            val (names, term) = lowered(sir)
            assert(names.contains(binding))
            // the variables of the support bindings have numbers of their own: `self's1001`
            val receivers = parameters(term).filter(_.matches("self.*'s\\d+"))
            assert(receivers.nonEmpty)
            assert(receivers == receivers.distinct)
        }
}
