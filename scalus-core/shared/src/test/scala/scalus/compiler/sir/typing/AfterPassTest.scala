package scalus.compiler.sir.typing

import org.scalatest.funsuite.AnyFunSuite
import scalus.compiler.sir.*
import scalus.compiler.sir.typing.Fixtures.*
import scalus.uplc.Constant

/** The comparison of the violations of a term before and after a SIR pass.
  *
  * spec [sir-types.test.pass-adds-none]
  *
  * Each test builds the input and the output of a pass by hand.
  */
class AfterPassTest extends AnyFunSuite {

    private val operand = "sir-types.term.bool-op.operand"

    /** The rules of the violations and the flows that a pass from `input` to `output` adds. */
    private def added(input: SIR, output: SIR): Seq[String] =
        report(output).gatedNotIn(report(input)).map(_.rule)

    /** `not 1`: one violation of `[sir-types.term.bool-op.operand]`. */
    private val notOne = SIR.Not(int(1), anns)

    test("a pass that breaks a type adds a violation") {
        val input = let("x", SIRType.Integer, int(1), add(v("x", SIRType.Integer), int(2)))
        val output = let("x", SIRType.Integer, str("a"), add(v("x", SIRType.Integer), int(2)))
        assert(added(input, output) == Seq("sir-types.term.let.value"))
    }

    test("a pass that keeps a violation adds none") {
        assert(added(notOne, SIR.Not(int(1), anns)) == Nil)
    }

    test("a pass that moves a violation to another definition adds none") {
        val output = let("test.Lib$.moved", SIRType.Boolean, notOne, bool(true))
        assert(report(output).findings.map(_.definition) == Seq("test.Lib$.moved"))
        assert(added(notOne, output) == Nil)
    }

    test("a pass that copies a term with a violation adds none") {
        assert(added(notOne, SIR.And(notOne, notOne, anns)) == Nil)
    }

    test("a violation of the same rule at another position is added") {
        val elsewhere = SIR.Const(Constant.Integer(2), SIRType.Integer, AnnotationsDecl.empty)
        assert(elsewhere.anns.pos != anns.pos)
        assert(added(notOne, SIR.And(notOne, SIR.Not(elsewhere, anns), anns)) == Seq(operand))
    }

    test("a violation with another type at the same position is added") {
        assert(added(notOne, SIR.Not(str("a"), anns)) == Seq(operand))
    }

    test("an unbound variable with another name at the same position is added") {
        val unboundX = v("x", SIRType.Integer)
        val output = add(unboundX, v("y", SIRType.Integer))
        assert(added(unboundX, output) == Seq("sir-types.term.var.bound"))
    }

    test("a violation whose types differ only in the id of a type variable is added") {
        // λ[A](y: A). let x: A = "a" in 1, with two type variables that both show as A
        def term(variable: SIRType.TypeVar): SIR =
            lam("y", variable, let("x", variable, str("a"), int(1)), variable)
        val input = term(SIRType.TypeVar("A", Some(920001L)))
        val output = term(SIRType.TypeVar("A", Some(920002L)))
        assert(added(input, output) == Seq("sir-types.term.let.value"))
    }

    test("a violation of a declaration at the position of another copy is not added") {
        // The two copies of the declaration differ only in their position.
        val here = twoFields("test.TwoFields")
        val elsewhere = here.copy(annotations = AnnotationsDecl.empty)
        assert(here.annotations.pos != elsewhere.annotations.pos)
        val input = SIR.Decl(here, int(1))
        val output = SIR.Decl(elsewhere, int(1))
        assert(report(input).findings.map(_.rule) == Seq("sir-types.decl.field-distinct"))
        assert(added(input, output) == Nil)
    }

    test("a linked definition that its module does not have is a violation of the linker") {
        val integer = SIRType.Integer
        val name = "test.Lib$.one"
        val library = module("test.Lib$", Binding(name, integer, notOne))
        val use = SIR.ExternalVar("test.Lib$", name, integer, anns)
        // The linker copies the definition as its module has it: no violation is new.
        val kept = let(name, integer, notOne, use)
        assert(Passes.linkerAdded(plainDefinition, kept, Seq(library)) == Nil)
        // A linker that changes the value of the definition adds a violation.
        val changed = let(name, integer, str("a"), use)
        val added = Passes.linkerAdded(plainDefinition, changed, Seq(library)).map(_.rule)
        assert(added == Seq("sir-types.term.let.value"))
    }

    test(
      "a hand-built pass that breaks a type is reported with its name [sir-types.test.after-pass]"
    ) {
        val integer = SIRType.Integer
        val linked = let("x", integer, int(1), add(v("x", integer), int(2)))
        val broken = let("x", integer, str("a"), add(v("x", integer), int(2)))
        val keeps: Passes.Pass = "Keeps" -> (term => term)
        val breaks: Passes.Pass = "Breaks" -> (_ => broken)
        // The pass after `Breaks` gets the broken term as its input, so it adds nothing.
        val added = Passes.added(plainDefinition, linked, Nil, Seq(keeps, breaks, keeps))
        assert(
          added.map((pass, violations) => pass -> violations.map(_.rule)) ==
              Seq("Breaks" -> Seq("sir-types.term.let.value"))
        )
    }

    test(
      "the passes of the pipeline add no violation to a well-typed term [sir-types.test.after-pass] [sir-types.test.pass-has-work]"
    ) {
        // Each pass has its own name. A review of 2026-12-12: `lower` runs
        // `MutualRecursionElimination` again, and the work of the first one counted for the second.
        assert(
          Passes.pipeline.map(_._1) == Seq(
            "EraseSpecifications",
            "RemoveTraces",
            "BooleanOptimizer",
            "MutualRecursionElimination",
            "StaticArgumentTransformation",
            // the SIR passes of BaseSimpleLowering.lower
            "lower: MutualRecursionElimination",
            "lower: LetFloating"
          )
        )
        assert(Passes.runs == Seq(Passes.pipeline, Passes.lowered))
        // λ(b: Boolean). not (not b): BooleanOptimizer removes the double negation
        val bool = SIRType.Boolean
        val linked = lam("b", bool, SIR.Not(SIR.Not(v("b", bool), anns), anns))
        assert(Passes.withWork(linked).contains("BooleanOptimizer"))
        assert(Passes.added(plainDefinition, linked, Nil) == Nil)
    }

    test("a pass that adds a depth flow is reported") {
        val input = flow(list(SIRType.Integer), list(SIRType.Integer))
        val output = flow(list(some(SIRType.Integer)), list(option(SIRType.Integer)))
        assert(report(output).findings.map(_.category) == Seq(Some(Category.Depth)))
        assert(added(input, output) == Seq("sir-types.term.let.value"))
    }

    test("a pass that adds a partial flow is reported") {
        val integer = SIRType.Integer
        val function = integer ->: integer ->: integer
        def applied(result: SIRType): SIR =
            lam("f", function, app(v("f", function), int(1), result))
        val output = applied(SIRType.TypeNothing ->: integer)
        assert(report(output).findings.map(_.category) == Seq(Some(Category.Partial)))
        assert(added(applied(integer ->: integer), output) == Seq("sir-types.term.apply.result"))
    }

    test("a pass that adds a forall move is reported") {
        val integer = SIRType.Integer
        val A = SIRType.TypeVar("A", Some(31L))
        val input = flow(integer ->: list(integer), integer ->: list(integer))
        val actual = SIRType.TypeLambda(List(A), integer ->: list(A))
        val output = flow(actual, integer ->: SIRType.TypeLambda(List(A), list(A)))
        assert(report(output).findings.map(_.category) == Seq(Some(Category.ForallMove)))
        assert(added(input, output) == Seq("sir-types.term.let.value"))
    }

    /** `Packed` with the constructor `Pack[A](value: A)`, whose `A` is no parent type argument: a
      * violation of `[sir-types.decl.no-existential]`. `id` is the id of `A`.
      */
    private def packed(id: Long): DataDecl = {
        val a = SIRType.TypeVar("A", Some(id))
        sum(
          "test.Packed",
          ConstrDecl("test.Packed$.Pack", List(field("value", a)), List(a), Nil, anns)
        )
    }

    test(
      "a violation of a declaration whose copies differ in the ids of their type variables is not added"
    ) {
        // The plugin gives each copy of a declaration its own type variables.
        val input = SIR.Decl(packed(930001L), int(1))
        val output = SIR.Decl(packed(930002L), int(1))
        assert(report(input).findings.map(_.rule) == Seq("sir-types.decl.no-existential"))
        assert(added(input, output) == Nil)
    }

    test(
      "the body of a program has each violation of a declaration that no module has [sir-types.test.program-body]"
    ) {
        // A review of 2026-12-12: the finding of a declaration has the name of the declaration,
        // not that of the program, so a filter by the program name dropped it.
        val program = SIR.Decl(packed(930003L), int(1))
        val rules = Passes.body(plainDefinition, program, Nil).map(_.rule)
        assert(rules == Seq("sir-types.decl.no-existential"))
        // The body has it, so it is no finding of the linker.
        assert(Passes.linkerAdded(plainDefinition, program, Nil) == Nil)
        // A declaration of a module is no finding of the body: the module report has it.
        val name = "test.Lib$.one"
        val value = SIR.Decl(packed(930004L), int(1))
        val library = module("test.Lib$", Binding(name, SIRType.Integer, value))
        val linked = let(name, SIRType.Integer, value, SIR.Decl(packed(930005L), int(1)))
        assert(Passes.body(plainDefinition, linked, Seq(library)) == Nil)
        assert(Passes.linkerAdded(plainDefinition, linked, Seq(library)) == Nil)
    }

    test("an upcast is no finding that a pass adds") {
        val input = lam("x", some(SIRType.Integer), v("x", some(SIRType.Integer)))
        val output = flow(some(SIRType.Integer), option(SIRType.Integer))
        assert(report(output).findings.map(_.category) == Seq(Some(Category.Upcast)))
        assert(added(input, output) == Nil)
    }
}
