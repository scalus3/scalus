package scalus.compiler.sir.typing

import org.scalatest.funsuite.AnyFunSuite
import scalus.compiler.sir.*
import scalus.compiler.sir.SIRType.{TypeNothing, TypeVar}
import scalus.compiler.sir.typing.Category.{Depth, Instantiation, Partial, Upcast}
import scalus.compiler.sir.typing.Fixtures.*
import scalus.compiler.sir.typing.Verdict.{ImplicitStep, Violation}

/** Section 9.3 of the design: the inference of the type arguments of an application. */
class InferenceTest extends AnyFunSuite {

    private val function = "sir-types.term.apply.function"
    private val argument = "sir-types.term.apply.argument"
    private val result = "sir-types.term.apply.result"
    private val instantiation = (function, ImplicitStep, Some(Instantiation))

    /** `∀A. List[A] → A → List[A]` */
    private val prependedType = forall(A, list(A) ->: A ->: list(A))

    /** `∀A. List[A] → Boolean` */
    private val isEmptyType = forall(A, list(A) ->: Bool)

    /** The binders of the example table: `prepended`, `isEmpty`, `xs: List[Integer]` and
      * `ys: List[Nothing]`.
      */
    private def inScope(term: SIR): SIR =
        lam(
          "prepended",
          prependedType,
          lam(
            "isEmpty",
            isEmptyType,
            lam("xs", list(Integer), lam("ys", list(TypeNothing), term))
          )
        )

    /** `prepended first second`, where the first application stores `stored`. */
    private def prepended(first: AnnotatedSIR, stored: SIRType, second: AnnotatedSIR): SIR =
        inScope(app(app(v("prepended", prependedType), first, stored), second, list(Integer)))

    private val xs = v("xs", list(Integer))
    private val ys = v("ys", list(TypeNothing))

    /** The instance that the inference gives the function part: the expected type of the finding of
      * the instantiation.
      */
    private def instance(term: SIR): SIRType =
        check(term).find(_.rule == function).flatMap(_.expected).get

    /** `λ(f: functionType). λ(a: argumentType). f a`, where the application stores `stored`. */
    private def applied(functionType: SIRType, argumentType: SIRType, stored: SIRType): SIR =
        lam(
          "f",
          functionType,
          lam("a", argumentType, app(v("f", functionType), v("a", argumentType), stored))
        )

    // The example table of section 9.3

    test("prepended xs 1 takes A := Integer from the argument [sir-types.infer.argument-first]") {
        val term = prepended(xs, Integer ->: list(Integer), int(1))
        assert(outcome(term) == Seq(instantiation))
        assert(Types.equal(instance(term), list(Integer) ->: Integer ->: list(Integer)))
    }

    test(
      "prepended Nil 1 takes A := Integer from the stored type [sir-types.infer.result-second] [sir-types.infer.nothing]"
    ) {
        val term = prepended(nil, Integer ->: list(Integer), int(1))
        assert(outcome(term) == Seq(instantiation, (argument, ImplicitStep, Some(Upcast))))
        assert(Types.equal(instance(term), list(Integer) ->: Integer ->: list(Integer)))
    }

    test(
      "prepended ys 1, with ys: List[Nothing], takes A := Integer from the stored type [sir-types.infer.nothing]"
    ) {
        val term = prepended(ys, Integer ->: list(Integer), int(1))
        assert(outcome(term) == Seq(instantiation, (argument, ImplicitStep, Some(Depth))))
    }

    test(
      "prepended xs e, where e is an Error, is a partial flow at the first application [sir-types.implicit.partial]"
    ) {
        val error = SIR.Error(str("failed"), anns)
        val term = prepended(xs, TypeNothing ->: list(Integer), error)
        assert(outcome(term) == Seq(instantiation, (result, ImplicitStep, Some(Partial))))
    }

    test(
      "prepended xs \"a\" is a violation at the result of the first application [sir-types.infer.once]"
    ) {
        val term = prepended(xs, Str ->: list(Integer), str("a"))
        assert(outcome(term) == Seq(instantiation, (result, Violation, None)))
    }

    test("isEmpty Nil takes A := Nothing [sir-types.infer.default-nothing]") {
        val term = inScope(app(v("isEmpty", isEmptyType), nil, Bool))
        assert(outcome(term) == Seq(instantiation, (argument, ImplicitStep, Some(Upcast))))
        assert(Types.equal(instance(term), list(TypeNothing) ->: Bool))
    }

    // The rules of section 9.3

    test(
      "a variable of the function part is not a variable in scope of the same name [sir-types.infer.flexible]"
    ) {
        // `λ[A](x: A). λ(f: ∀A. A → A). f x`: the `A` of `f` takes the solution `A` of the lambda.
        val identityType = forall(A, A ->: A)
        val body = lam("f", identityType, app(v("f", identityType), v("x", A), A))
        val term = lam("x", A, body, A)
        assert(outcome(term) == Seq(instantiation))
        assert(Types.equal(instance(term), A ->: A))
    }

    test("a rigid variable gets no solution [sir-types.infer.rigid]") {
        // `λ[A](x: A). λ(f: ∀B. B → B). f x`, where the application stores Integer
        val identityType = forall(B, B ->: B)
        val body = lam("f", identityType, app(v("f", identityType), v("x", A), Integer))
        assert(outcome(lam("x", A, body, A)) == Seq(instantiation, (result, Violation, None)))
    }

    test(
      "a polymorphic argument is instantiated when the parameter type is not polymorphic [sir-types.infer.actual-instance]"
    ) {
        // `f id`, with `f: ∀B. (Integer → B) → Integer` and `id: ∀A. A → A`: B := Integer
        val term = applied(forall(B, (Integer ->: B) ->: Integer), forall(A, A ->: A), Integer)
        assert(outcome(term) == Seq(instantiation, (argument, ImplicitStep, Some(Instantiation))))
        assert(Types.equal(instance(term), (Integer ->: Integer) ->: Integer))
    }

    test("a solution that contains its own variable is rejected [sir-types.infer.occurs]") {
        // `f id`, with `f: ∀A. (A → List[A]) → Integer` and `id: ∀B. B → B`
        val term = applied(forall(A, (A ->: list(A)) ->: Integer), forall(B, B ->: B), Integer)
        assert(outcome(term) == Seq(instantiation, (argument, Violation, None)))
    }

    test("a solution that contains a forall is reported [sir-types.infer.mono]") {
        // `f g`, with `f: ∀A. A → A` and `g: Integer → ∀B. B → B`
        val polymorphicResult = Integer ->: forall(B, B ->: B)
        val term = applied(forall(A, A ->: A), polymorphicResult, polymorphicResult)
        assert(outcome(term) == Seq(instantiation, ("sir-types.infer.mono", Violation, None)))
    }

    test(
      "a constructor type gives a solution through its parent type [sir-types.infer.through-parent]"
    ) {
        // `f c`, with `f: ∀A. List[A] → A` and `c: Cons[Integer]`, where the application stores
        // String: A := Integer comes from the argument, so the result is the violation.
        val term = applied(forall(A, list(A) ->: A), cons(Integer), Str)
        assert(
          outcome(term) ==
              Seq(instantiation, (argument, ImplicitStep, Some(Upcast)), (result, Violation, None))
        )
    }

    test("the unification continues after two parts that do not unify [sir-types.infer.continue]") {
        // `f g`, with `f: ∀A. (Integer → A) → A` and `g: String → Boolean`, where the application
        // stores String: A := Boolean comes from the result of `g`.
        val term = applied(forall(A, (Integer ->: A) ->: A), Str ->: Bool, Str)
        assert(
          outcome(term) ==
              Seq(instantiation, (argument, Violation, None), (result, Violation, None))
        )
        assert(Types.equal(instance(term), (Integer ->: Bool) ->: Bool))
    }

    test("the rules of the application apply to the instance [sir-types.infer.apply-instance]") {
        // `f 1`, with `f: ∀A. A → A → A`: the instance is Integer → Integer → Integer
        val term = lam(
          "f",
          forall(A, A ->: A ->: A),
          app(app(v("f", forall(A, A ->: A ->: A)), int(1), Integer ->: Integer), str("a"), Integer)
        )
        assert(outcome(term) == Seq(instantiation, (argument, Violation, None)))
    }

    test(
      "a polymorphic type that is no function type is not applied [sir-types.term.apply.function]"
    ) {
        val term = applied(forall(A, list(A)), Integer, Integer)
        assert(outcome(term).contains((function, Violation, None)))
    }

    test("an instance is the same in each run") {
        // A counter of the process gave the bound variable of a solution other ids in each run.
        val X = TypeVar("X", Some(3L))
        val function = forall(X, forall(A, A ->: X) ->: X)
        val argument = forall(B, B ->: B)
        val first = Inference.instantiate(function, argument, Integer)
        assert(first == Inference.instantiate(function, argument, Integer))
    }
}
