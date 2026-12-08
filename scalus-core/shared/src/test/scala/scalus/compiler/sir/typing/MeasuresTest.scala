package scalus.compiler.sir.typing

import org.scalatest.funsuite.AnyFunSuite
import scalus.compiler.sir.*
import scalus.compiler.sir.SIRType.{SumCaseClass, TypeNothing}
import scalus.compiler.sir.typing.Fixtures.*

/** Section 9.4 of the design: the measures of terms. */
class MeasuresTest extends AnyFunSuite {

    private val listName = SIRType.List.dataDecl.name

    private def parameter(declaration: String, index: Int, covariant: Boolean): Step =
        Step.TypeParameter(declaration, index, covariant)

    /** The paths of the one finding of a value of the type `actual` where `expected` is expected.
      */
    private def paths(actual: SIRType, expected: SIRType): List[List[Step]] = {
        val Seq(finding) = check(flow(actual, expected)): @unchecked
        finding.paths
    }

    private val consCase =
        SIR.Case(
          SIR.Pattern.Constr(SIRType.List.Cons.constr, List("h", "t"), List(Integer)),
          int(1),
          anns
        )
    private val nilCase =
        SIR.Case(SIR.Pattern.Constr(SIRType.List.NilConstr, Nil, Nil), int(0), anns)
    private val wildcardCase = SIR.Case(SIR.Pattern.Wildcard, int(0), anns)

    /** `λ(xs: List[Integer]). match xs { cases }` */
    private def matchOf(cases: SIR.Case*): Report = {
        val term = SIR.Match(v("xs", list(Integer)), cases.toList, Integer, anns)
        report(lam("xs", list(Integer), term))
    }

    test("a depth flow has the path to its differing part [sir-types.measure.flow-path]") {
        val underList = List(List(parameter(listName, 0, covariant = true)))
        assert(paths(list(TypeNothing), list(Integer)) == underList)
        assert(paths(list(some(Integer)), list(option(Integer))) == underList)
    }

    test(
      "a depth flow under a constructor type has the variance of the constructor [sir-types.measure.depth-variance]"
    ) {
        // A review of 2026-12-12: a product declaration and its constructor have one name, and
        // the variance of the declaration was read. `Irregular` has no type parameter, and its
        // constructor has one, as `AssocMap` does.
        val a = SIRType.TypeVar("A", Some(940001L))
        val constr = ConstrDecl("test.Irregular", List(field("value", a)), List(a), Nil, anns)
        val irregular = DataDecl("test.Irregular", List(constr), Nil, anns)
        def of(arg: SIRType): SIRType = SIRType.CaseClass(constr, List(arg), None)
        val term = SIR.Decl(irregular, flow(of(list(TypeNothing)), of(list(Integer))))
        val depth = check(term).filter(_.category.contains(Category.Depth))
        val path =
            List(parameter("test.Irregular", 0, covariant = true), parameter(listName, 0, true))
        assert(depth.map(_.paths) == Seq(List(path)))
    }

    test(
      "a depth flow through the parent type has the path under the parent type [sir-types.measure.flow-path]"
    ) {
        val underList = List(List(parameter(listName, 0, covariant = true)))
        assert(paths(cons(TypeNothing), list(Integer)) == underList)
    }

    test(
      "the result and the parameter of a function type are steps of a path [sir-types.measure.flow-path]"
    ) {
        assert(
          paths(Integer ->: TypeNothing, Integer ->: Integer) == List(List(Step.FunctionResult))
        )
        assert(
          paths(option(Integer) ->: Integer, some(Integer) ->: Integer) ==
              List(List(Step.FunctionParameter))
        )
        assert(
          paths(Integer ->: list(TypeNothing), Integer ->: list(Integer)) ==
              List(List(Step.FunctionResult, parameter(listName, 0, covariant = true)))
        )
    }

    test("a depth flow with two differing parts has two paths [sir-types.measure.flow-path]") {
        val actual = SIRType.Tuple2(TypeNothing, TypeNothing)
        val expected = SIRType.Tuple2(Integer, SIRType.String)
        assert(
          paths(actual, expected) == List(
            List(parameter("scala.Tuple2", 0, covariant = true)),
            List(parameter("scala.Tuple2", 1, covariant = true))
          )
        )
    }

    test("a step has the variance of its type parameter [sir-types.measure.depth-variance]") {
        val actual = SumCaseClass(predicate, List(TypeNothing))
        val expected = SumCaseClass(predicate, List(Integer))
        assert(
          paths(actual, expected) == List(List(parameter("test.Predicate", 0, covariant = false)))
        )
    }

    test(
      "a partial flow has the path to the parameter that differs [sir-types.measure.flow-path]"
    ) {
        val function = Integer ->: Integer ->: Integer
        val term = lam("f", function, app(v("f", function), int(1), TypeNothing ->: Integer))
        val Seq(finding) = check(term): @unchecked
        assert(finding.paths == List(List(Step.FunctionParameter)))
    }

    test(
      "a finding that is no depth flow and no partial flow has no path [sir-types.measure.flow-path]"
    ) {
        assert(paths(some(Integer), option(Integer)) == Nil)
        assert(paths(Integer, SIRType.String) == Nil)
    }

    test(
      "a match with no wildcard case and no case for a constructor is counted [sir-types.measure.coverage]"
    ) {
        val report = matchOf(consCase)
        assert(report.matches == 1)
        assert(report.uncoveredMatches == 1)
    }

    test(
      "a match with a case for each constructor, or with a wildcard case, is not counted [sir-types.measure.coverage]"
    ) {
        assert(matchOf(consCase, nilCase).uncoveredMatches == 0)
        assert(matchOf(consCase, wildcardCase).uncoveredMatches == 0)
    }

    test("a match with no case is counted [sir-types.measure.coverage]") {
        // A review of 2026-12-09: a match with no case has no finding, and its type is each type.
        val term = SIR.Match(int(1), Nil, SIRType.String, anns)
        val measured = report(term)
        assert(measured.matches == 1)
        assert(measured.uncoveredMatches == 1)
    }

    test(
      "a counted match whose scrutinee has a constructor type is counted apart [sir-types.measure.coverage]"
    ) {
        val consType = cons(Integer)
        val term = SIR.Match(v("xs", consType), List(consCase), Integer, anns)
        val measured = report(lam("xs", consType, term))
        assert(measured.findings == Nil)
        assert(measured.uncoveredMatches == 1)
        assert(measured.uncoveredOnConstructor == 1)
        assert(matchOf(consCase).uncoveredOnConstructor == 0)
    }

    test("an unsafe cast in a listed module is counted [sir-types.measure.trusted-casts]") {
        val unsafe = lam("x", Integer, SIR.Cast(v("x", Integer), Bool, anns))
        val upcast = lam("x", some(Integer), SIR.Cast(v("x", some(Integer)), option(Integer), anns))
        val helpers = List(intrinsicHelpers, listedTest)
        def casts(term: SIR, definitions: Seq[Module]): Int =
            TypeChecker.checkTerm(listedDefinition, term, definitions, listed = true).trustedCasts
        assert(casts(unsafe, helpers) == 1)
        // A parameter with the name of a cast function is not that function: its application is
        // no cast (a review of 2026-12-11).
        val local = SIRType.FreeUnificator ->: SIRType.Integer
        val parameter =
            lam(typeProxyName, local, app(v(typeProxyName, local), str("a"), SIRType.Integer))
        assert(casts(parameter, helpers) == 0)
        // The name of a listed module alone is no listed module.
        assert(casts(unsafe, Nil) == 0)
        assert(casts(typeProxy(int(1), Bool), helpers) == 1)
        assert(casts(upcast, helpers) == 0)
        assert(report(unsafe).trustedCasts == 0)
    }

    test(
      "a term with the name of a listed definition is no listed definition [sir-types.cast.listed-only]"
    ) {
        // A review of 2026-12-12: a linked let needs the name and the type of a listed definition,
        // and the root term needed only the name.
        val unsafe = lam("x", Integer, SIR.Cast(v("x", Integer), Bool, anns))
        val measured = TypeChecker.checkTerm(listedDefinition, unsafe, List(listedTest))
        assert(measured.trustedCasts == 0)
        assert(ruleOfEachViolation(measured.findings) == Seq("sir-types.cast.listed-only"))
    }

    test(
      "the measures give the number of findings for each rule, verdict and category [sir-types.measure.by-rule]"
    ) {
        val body = let("y", option(Integer), v("x", some(Integer)), add(str("a"), str("b")))
        assert(
          Measures.lines(report(lam("x", some(Integer), body))) == Seq(
            "findings: 3, violations: 2",
            "sir-types.term.apply.argument | violation | - | 2",
            "sir-types.term.let.value | implicit step | upcast | 1",
            "depth flows: 0, with a parameter that is not covariant: 0, " +
                "with a function parameter: 0",
            "partial flows: 0",
            "declarations: 1, type parameters: 1, not covariant: 0",
            "not strictly positive: 0",
            "matches: 0, with no wildcard case and no case for a constructor: 0, " +
                "of them with a scrutinee of a constructor type: 0",
            "unsafe casts in a listed module: 0"
          )
        )
    }

    test(
      "the measures give the variance on the paths of the depth flows [sir-types.measure.depth-variance]"
    ) {
        val covariant = flow(list(TypeNothing), list(Integer))
        val notCovariant =
            flow(SumCaseClass(predicate, List(TypeNothing)), SumCaseClass(predicate, List(Integer)))
        val contravariant = flow(option(Integer) ->: Integer, some(Integer) ->: Integer)
        val depthLines = List(covariant, notCovariant, contravariant).map { term =>
            Measures.lines(report(term)).filter(_.startsWith("depth flows"))
        }
        def depthLine(invariant: Int, throughParameter: Int): Seq[String] = Seq(
          s"depth flows: 1, with a parameter that is not covariant: $invariant, " +
              s"with a function parameter: $throughParameter"
        )
        assert(depthLines == List(depthLine(0, 0), depthLine(1, 0), depthLine(0, 1)))
    }

    test("the declarations have a name for each one [sir-types.measure.variance]") {
        assert(
          Declarations.collect(List(optionDecl, predicate), Nil).names == Seq(
            "test.Option",
            "test.Predicate"
          )
        )
    }
}
