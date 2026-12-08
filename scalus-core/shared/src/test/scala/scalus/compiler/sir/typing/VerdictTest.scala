package scalus.compiler.sir.typing

import org.scalatest.funsuite.AnyFunSuite
import scalus.compiler.sir.*
import scalus.compiler.sir.SIRType.{TypeLambda, TypeNothing}
import scalus.compiler.sir.typing.Category.{Depth, ForallMove, Instantiation, Partial, Upcast}
import scalus.compiler.sir.typing.Fixtures.*
import scalus.compiler.sir.typing.Verdict.{ImplicitStep, Violation}
import scalus.uplc.Constant

/** Section 9.2 of the design: the verdict of each check, and the content of a finding.
  *
  * spec [sir-types.verdict.one]: a check has one verdict, so a test compares each finding of its
  * term.
  */
class VerdictTest extends AnyFunSuite {

    private val identityType = TypeLambda(List(A), A ->: A)

    private val letValue = "sir-types.term.let.value"
    private val ifBranch = "sir-types.term.if.branch"

    /** `λ(x: tp). λ(y: Option[Integer]). if true then x else y`, with the stored type
      * `Option[Integer]`. `[sir-types.term.if.branch]` compares `tp` with the stored type.
      */
    private def branch(tp: SIRType): SIR = {
        val stored = option(Integer)
        val condition = SIR.IfThenElse(bool(true), v("x", tp), v("y", stored), stored, anns)
        lam("x", tp, lam("y", stored, condition))
    }

    // The example table of section 9.2

    test("a branch of the type Option[Integer] is ok [sir-types.term.if.branch]") {
        assert(outcome(branch(option(Integer))) == Nil)
    }

    test("a branch of the type Some[Integer] is an implicit upcast [sir-types.implicit.upcast]") {
        assert(outcome(branch(some(Integer))) == Seq((ifBranch, ImplicitStep, Some(Upcast))))
    }

    test("a branch of the type Nothing is an implicit upcast [sir-types.implicit.upcast]") {
        assert(outcome(branch(TypeNothing)) == Seq((ifBranch, ImplicitStep, Some(Upcast))))
    }

    test(
      "a branch of the type Option[Nothing] is an implicit depth flow [sir-types.implicit.depth]"
    ) {
        assert(outcome(branch(option(TypeNothing))) == Seq((ifBranch, ImplicitStep, Some(Depth))))
    }

    test("a branch of the type Option[String] is a violation [sir-types.verdict.violation]") {
        assert(outcome(branch(option(Str))) == Seq((ifBranch, Violation, None)))
    }

    // The depth flows of the example table of section 8.4

    private val depthFlow = Seq((letValue, ImplicitStep, Some(Depth)))

    test("List[Nothing] to List[Integer] is a depth flow [sir-types.implicit.depth]") {
        assert(outcome(flow(list(TypeNothing), list(Integer))) == depthFlow)
    }

    test(
      "List[Some[Integer]] to List[Option[Integer]] is a depth flow [sir-types.implicit.depth]"
    ) {
        assert(outcome(flow(list(some(Integer)), list(option(Integer)))) == depthFlow)
    }

    test(
      "Cons[Nothing] to List[Integer] is a depth flow through the parent type [sir-types.implicit.depth]"
    ) {
        assert(outcome(flow(cons(TypeNothing), list(Integer))) == depthFlow)
    }

    test("Integer -> Nothing to Integer -> Integer is a depth flow [sir-types.implicit.depth]") {
        assert(outcome(flow(Integer ->: TypeNothing, Integer ->: Integer)) == depthFlow)
    }

    test(
      "the parameter of a function type flows in the opposite direction [sir-types.implicit.depth]"
    ) {
        assert(outcome(flow(option(Integer) ->: Integer, some(Integer) ->: Integer)) == depthFlow)
        assert(
          outcome(flow(some(Integer) ->: Integer, option(Integer) ->: Integer)) ==
              Seq((letValue, Violation, None))
        )
    }

    test(
      "two polymorphic types are a depth flow when their bodies are one [sir-types.implicit.depth]"
    ) {
        val actual = TypeLambda(List(A), A ->: list(TypeNothing))
        val expected = TypeLambda(List(B), B ->: list(B))
        assert(outcome(flow(actual, expected)) == depthFlow)
    }

    // A ∀ that moves across an arrow: a review of 2026-12-09 found 23 baseline entries of this form.

    private val forallMove = Seq((letValue, ImplicitStep, Some(ForallMove)))

    test(
      "∀A. Integer → List[A] to Integer → ∀A. List[A] is a forall move [sir-types.implicit.forall-move]"
    ) {
        val actual = forall(A, Integer ->: list(A))
        assert(outcome(flow(actual, Integer ->: forall(A, list(A)))) == forallMove)
    }

    test(
      "Integer → ∀A. List[A] to ∀A. Integer → List[A] is a forall move [sir-types.implicit.forall-move]"
    ) {
        val actual = Integer ->: forall(A, list(A))
        assert(outcome(flow(actual, forall(A, Integer ->: list(A)))) == forallMove)
    }

    test(
      "∀A. Integer → ∀A. List[A] to ∀A. Integer → List[A] is a forall move [sir-types.implicit.forall-move]"
    ) {
        // The value of AssocMap.empty: the inner ∀ shadows the outer one, so the outer one is vacuous.
        val actual = forall(A, Integer ->: forall(A, list(A)))
        assert(outcome(flow(actual, forall(A, Integer ->: list(A)))) == forallMove)
    }

    test(
      "a ∀ whose variable only an inner ∀ binds goes away in a forall move [sir-types.implicit.forall-move]"
    ) {
        // Integer → ∀A. (∀A. A) → Integer to Integer → (∀A. A) → Integer: the outer ∀A binds no
        // variable (a review of 2026-12-12).
        val bottom = forall(A, A)
        val actual = Integer ->: forall(A, bottom ->: Integer)
        assert(outcome(flow(actual, Integer ->: bottom ->: Integer)) == forallMove)
    }

    test("a forall move can change the order of the ∀ variables [sir-types.implicit.forall-move]") {
        // ∀B. Integer → ∀A. A → B to ∀A, B. Integer → A → B (a review of 2026-12-11)
        val actual = forall(B, Integer ->: forall(A, A ->: B))
        val expected = TypeLambda(List(A, B), Integer ->: A ->: B)
        assert(outcome(flow(actual, expected)) == forallMove)
    }

    test("a forall move with an instance is a violation [sir-types.implicit.forall-move]") {
        val actual = Integer ->: forall(A, list(A))
        assert(outcome(flow(actual, Integer ->: list(Integer))) == Seq((letValue, Violation, None)))
    }

    test("a vacuous ∀ is an instantiation, not a forall move [sir-types.implicit.instance]") {
        val actual = forall(A, Integer ->: forall(A, list(A)))
        val expected = Integer ->: forall(A, list(A))
        assert(
          outcome(flow(actual, expected)) == Seq((letValue, ImplicitStep, Some(Instantiation)))
        )
    }

    test(
      "a ∀ does not move across an arrow whose parameter has its variable [sir-types.implicit.forall-move]"
    ) {
        // λ[A](x: ∀A. A → List[A]). let y: A → ∀A. List[A] = x: the move would capture the A of
        // the parameter.
        val actual = forall(A, A ->: list(A))
        val expected = A ->: forall(A, list(A))
        assert(outcome(flow(actual, expected, A)) == Seq((letValue, Violation, None)))
    }

    // The rules of section 9.2

    test(
      "the application of a polymorphic function is an implicit instantiation [sir-types.implicit.instantiation]"
    ) {
        val term = lam("id", identityType, app(v("id", identityType), int(1), Integer))
        assert(
          outcome(term) == Seq(("sir-types.term.apply.function", ImplicitStep, Some(Instantiation)))
        )
    }

    test(
      "a strict rule gives an instance an implicit instantiation [sir-types.implicit.instance]"
    ) {
        assert(
          outcome(flow(identityType, Integer ->: Integer)) ==
              Seq((letValue, ImplicitStep, Some(Instantiation)))
        )
    }

    test("an instance rule gives an instance the verdict ok [sir-types.term.var.type]") {
        assert(outcome(lam("id", identityType, v("id", Integer ->: Integer))) == Nil)
        assert(
          outcome(lam("id", identityType, v("id", Integer ->: Str))) ==
              Seq(("sir-types.term.var.type", Violation, None))
        )
    }

    test("an upcast is tested before a depth flow [sir-types.verdict.order]") {
        assert(
          outcome(flow(TypeNothing, list(Integer))) == Seq((letValue, ImplicitStep, Some(Upcast)))
        )
    }

    test(
      "a partial flow is tested before a depth flow [sir-types.implicit.partial] [sir-types.verdict.order]"
    ) {
        // `f x`, where `f: Integer -> Integer -> Integer` and the application stores
        // `Nothing -> Integer`: the form that the plugin gives when the next argument is an error.
        val function = Integer ->: Integer ->: Integer
        val term = lam("f", function, app(v("f", function), int(1), TypeNothing ->: Integer))
        assert(outcome(term) == Seq(("sir-types.term.apply.result", ImplicitStep, Some(Partial))))
    }

    test("only the result of an application can be a partial flow [sir-types.implicit.partial]") {
        assert(outcome(flow(Integer ->: Integer, TypeNothing ->: Integer)) == depthFlow)
    }

    test("each finding of a term is reported [sir-types.verdict.all]") {
        val argument = "sir-types.term.apply.argument"
        assert(violations(add(str("a"), str("b"))) == Seq(argument, argument))
    }

    test(
      "a finding has its rule, verdict, category, definition, position and types [sir-types.finding.content]"
    ) {
        val condition = SIR.Const(Constant.Integer(1), Integer, AnnotationsDecl.empty)
        val term = SIR.IfThenElse(condition, int(10), int(20), Integer, anns)
        val Seq(finding) = check(term): @unchecked
        assert(finding.rule == "sir-types.term.if.condition")
        assert(finding.verdict == Violation)
        assert(finding.category.isEmpty)
        assert(finding.definition == plainDefinition)
        assert(finding.pos == condition.anns.pos)
        assert(finding.actual.exists(Types.equal(_, Integer)))
        assert(finding.expected.exists(Types.equal(_, SIRType.Boolean)))
    }

    test(
      "a finding in a linked definition has the name of that definition [sir-types.finding.content]"
    ) {
        val term = let("test.Lib$.one", Integer, add(str("a"), int(1)), int(2))
        assert(check(term).map(_.definition) == Seq("test.Lib$.one"))
        val value = let("test.Lib$.one", Integer, str("a"), int(2))
        assert(check(value).map(f => (f.rule, f.definition)) == Seq((letValue, "test.Lib$.one")))
    }

    test("a finding of an implicit step has both types [sir-types.finding.content]") {
        val Seq(finding) = check(flow(some(Integer), option(Integer))): @unchecked
        assert(finding.category.contains(Upcast))
        assert(finding.actual.exists(Types.equal(_, some(Integer))))
        assert(finding.expected.exists(Types.equal(_, option(Integer))))
    }
}
