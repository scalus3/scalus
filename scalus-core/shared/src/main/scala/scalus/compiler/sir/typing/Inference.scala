package scalus.compiler.sir.typing

import scalus.compiler.sir.SIRType
import scalus.compiler.sir.SIRType.{CaseClass, Fun, SumCaseClass, TypeLambda, TypeNothing, TypeVar}

import scala.collection.mutable

/** The inference of the type arguments of an application: section 9.3 of the design. */
private[scalus] object Inference {

    /** What the inference gives an application.
      *
      * @param tp
      *   the instance of the function type that the solutions give
      * @param polymorphic
      *   each solution that contains a `∀`
      */
    final case class Instance(tp: SIRType, polymorphic: List[SIRType])

    /** The instance of the type `function` of a function part, for an argument of the type
      * `argument` and an application that stores the type `stored`.
      *
      * spec [sir-types.infer.argument-first] [sir-types.infer.result-second]
      */
    def instantiate(function: TypeLambda, argument: SIRType, stored: SIRType): Instance = {
        val unifier = new Unifier(FreshVariables.above(function, argument, stored))
        val opened = unifier.open(function)
        opened match
            case Fun(parameter, result) =>
                unifier.unify(Types.unfold(argument), parameter)
                unifier.unify(result, Types.unfold(stored))
            case _ => ()
        Instance(unifier.close(opened), unifier.polymorphic)
    }

    /** Whether `instance` is the body of the polymorphic type `of`, with each bound variable
      * replaced by a monotype.
      */
    def isInstance(instance: SIRType, of: SIRType): Boolean = Types.unfold(of) match
        case polymorphic: TypeLambda =>
            val unifier = new Unifier(FreshVariables.above(polymorphic, instance))
            val opened = unifier.open(polymorphic)
            unifier.unify(opened, Types.unfold(instance))
            unifier.polymorphic.isEmpty && Types.equal(unifier.close(opened), instance)
        case _ => false

    /** One run of a first-order unification. Only a flexible variable gets a solution.
      *
      * spec [sir-types.infer.rigid]
      */
    private final class Unifier(fresh: FreshVariables) {
        private val flexible = mutable.Set.empty[TypeVar]

        /** No solution holds a variable that has a solution. */
        private val solutions = mutable.Map.empty[TypeVar, SIRType]
        private val polymorphicSolutions = List.newBuilder[SIRType]

        def polymorphic: List[SIRType] = polymorphicSolutions.result()

        /** The body of `tp`, with a new flexible variable for each bound variable. A new variable
          * cannot be a variable of the same name that is in scope.
          *
          * spec [sir-types.infer.flexible]
          */
        def open(tp: TypeLambda): SIRType = {
            val variables = tp.params.map(fresh(_))
            flexible ++= variables
            SIRType.substitute(tp.body, tp.params.zip(variables).toMap[TypeVar, SIRType], Map.empty)
        }

        /** `tp` under the solutions. A flexible variable with no solution gets `Nothing`.
          *
          * spec [sir-types.infer.default-nothing] [sir-types.infer.apply-instance]
          */
        def close(tp: SIRType): SIRType = {
            val unsolved = flexible.iterator.filterNot(solutions.contains).map(_ -> TypeNothing)
            SIRType.substitute(solved(tp), unsolved.toMap[TypeVar, SIRType], Map.empty)
        }

        private def solved(tp: SIRType): SIRType =
            SIRType.substitute(tp, solutions.toMap, Map.empty)

        /** Takes each solution that lets a value of the type `actual` be a value of the type
          * `expected`. Both types are unfolded. Two parts that do not unify give no solution, and
          * the other parts go on.
          *
          * spec [sir-types.infer.continue]
          */
        def unify(actual: SIRType, expected: SIRType): Unit =
            (solutionOf(actual), solutionOf(expected)) match {
                case (a: TypeVar, e: TypeVar) if a == e => ()
                // The bound variables of two polymorphic types are rigid.
                case (a: TypeLambda, e: TypeLambda) =>
                    if a.params.length == e.params.length then
                        val (body1, body2) = Types.bodies(a, e, fresh)
                        unify(body1, body2)
                // spec [sir-types.infer.actual-instance]
                case (a: TypeLambda, e)             => unify(open(a), e)
                case (a: TypeVar, e) if flexible(a) => solve(a, e)
                case (a, e: TypeVar) if flexible(e) => solve(e, a)
                // The parameter type flows in the opposite direction.
                case (Fun(in1, out1), Fun(in2, out2)) =>
                    unify(in2, in1)
                    unify(out1, out2)
                case (SumCaseClass(decl1, args1), SumCaseClass(decl2, args2))
                    if decl1.name == decl2.name =>
                    args1.lazyZip(args2).foreach(unify)
                case (CaseClass(constr1, args1, _), CaseClass(constr2, args2, _))
                    if constr1.name == constr2.name =>
                    args1.lazyZip(args2).foreach(unify)
                // spec [sir-types.infer.through-parent]
                case (a: CaseClass, e: SumCaseClass) => Types.parentType(a).foreach(unify(_, e))
                case (a: SumCaseClass, e: CaseClass) => Types.parentType(e).foreach(unify(a, _))
                case _                               => ()
            }

        /** A variable with a solution stands for that solution, so it gets no second one.
          *
          * spec [sir-types.infer.once]
          */
        private def solutionOf(tp: SIRType): SIRType = tp match
            case variable: TypeVar => solutions.getOrElse(variable, variable)
            case _                 => tp

        private def solve(variable: TypeVar, tp: SIRType): Unit = {
            val solution = solved(tp)
            // spec [sir-types.infer.nothing] [sir-types.infer.occurs]
            if solution != TypeNothing && !Types.freeVariables(solution)(variable) then
                // spec [sir-types.infer.mono]
                if Types.parts(solution).exists(_.isInstanceOf[TypeLambda]) then
                    polymorphicSolutions += solution
                val step = Map[TypeVar, SIRType](variable -> solution)
                solutions.mapValuesInPlace((_, old) => SIRType.substitute(old, step, Map.empty))
                solutions(variable) = solution
        }
    }
}
