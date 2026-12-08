package scalus.compiler.sir.typing

import org.scalatest.funsuite.AnyFunSuite
import scalus.compiler.sir.*
import scalus.compiler.sir.SIRType.{SumCaseClass, TypeLambda, TypeNothing, TypeProxy}
import scalus.compiler.sir.typing.Fixtures.*

/** Section 8.2 of the design, and the two declaration measures of section 9.4. */
class DeclarationsTest extends AnyFunSuite {

    private val listName = SIRType.List.dataDecl.name

    private def rules(declarations: DataDecl*): Seq[String] =
        Declarations.collect(declarations, Nil).findings.map(_.rule)

    // The four checks of step 3

    test(
      "the two copies of List are equal [sir-types.decl.compare-unfolded] [sir-types.decl.compare-renamed]"
    ) {
        assert(rules(SIRType.List.dataDecl, listCopy(a => a)) == Nil)
    }

    test(
      "a constructor with a type parameter that its parent does not have is reported [sir-types.decl.no-existential]"
    ) {
        val pack = ConstrDecl("test.Packed$.Pack", List(field("value", A)), List(A), Nil, anns)
        assert(
          rules(sum("test.Packed", pack, constructor("test.Packed$.Empty"))) ==
              Seq("sir-types.decl.no-existential")
        )
    }

    test("a parameter that is not covariant is found [sir-types.measure.variance]") {
        val declarations = Declarations.collect(List(predicate, SIRType.List.dataDecl), Nil)
        assert(declarations.covariant("test.Predicate") == List(false))
        assert(declarations.covariant(listName) == List(true))
    }

    test("a declaration that is not strictly positive is found [sir-types.measure.positivity]") {
        val declarations = Declarations.collect(
          List(recursive("test.T", self => self ->: Integer), SIRType.List.dataDecl),
          Nil
        )
        assert(!declarations.strictlyPositive("test.T"))
        assert(declarations.strictlyPositive(listName))
    }

    // Section 8.2

    test("a declaration that only a field type names gets the rules [sir-types.decl.each]") {
        val inner = twoFields("test.Inner")
        val outer = product("test.Outer", Nil, field("inner", SumCaseClass(inner, Nil)))
        val findings = Declarations.collect(List(outer), Nil).findings
        assert(
          findings.map(f => (f.rule, f.definition)) == Seq(
            ("sir-types.decl.field-distinct", "test.Inner")
          )
        )
    }

    test("a declaration that only a type names gets the rules [sir-types.decl.each]") {
        val inner = twoFields("test.Inner")
        val types = List(Integer ->: list(SumCaseClass(inner, Nil)))
        assert(
          Declarations.collect(Nil, types).findings.map(_.rule) ==
              Seq("sir-types.decl.field-distinct")
        )
        assert(Declarations.collect(Nil, List(list(option(Integer)))).findings == Nil)
    }

    test("the findings of a declaration are reported once [sir-types.decl.once]") {
        val bad = twoFields("test.Bad")
        assert(rules(bad, bad, twoFields("test.Bad")) == Seq("sir-types.decl.field-distinct"))
    }

    test(
      "two declarations that differ after a proxy is read through are reported [sir-types.decl.compare-unfolded]"
    ) {
        val withProxy = product("test.Wrapper", Nil, field("x", proxyTo(SIRType.String)))
        assert(
          rules(product("test.Wrapper", Nil, field("x", Integer)), withProxy) == Seq(
            "sir-types.decl.unique"
          )
        )
        assert(rules(product("test.Wrapper", Nil, field("x", SIRType.String)), withProxy) == Nil)
    }

    test(
      "two declarations that differ beyond a renaming are reported [sir-types.decl.compare-renamed]"
    ) {
        val pair = product("test.Pair", List(A, B), field("a", A), field("b", B))
        val swapped = product("test.Pair", List(A, B), field("a", B), field("b", A))
        assert(rules(pair, swapped) == Seq("sir-types.decl.unique"))
        assert(rules(SIRType.List.dataDecl, listCopy(_ => Integer)) == Seq("sir-types.decl.unique"))
    }

    test("two declarations that have one name and differ are reported [sir-types.decl.unique]") {
        val one = sum("test.Same", constructor("test.Same$.K", field("x", Integer)))
        val other =
            sum("test.Same", constructor("test.Same$.K", field("x", Integer), field("y", Integer)))
        val findings = Declarations.collect(List(one, other, other), Nil).findings
        assert(
          findings.map(f => (f.rule, f.definition)) == Seq(("sir-types.decl.unique", "test.Same"))
        )
        assert(
          rules(one, sum("test.Same", constructor("test.Same$.K", field("x", Integer)))) == Nil
        )
    }

    test(
      "two constructors of one declaration that have one name are reported [sir-types.decl.constr-distinct]"
    ) {
        val twice = sum("test.Twice", constructor("test.Twice$.K"), constructor("test.Twice$.K"))
        assert(rules(twice) == Seq("sir-types.decl.constr-distinct"))
        assert(rules(optionDecl) == Nil)
    }

    test(
      "two fields of one constructor that have one name are reported [sir-types.decl.field-distinct]"
    ) {
        assert(rules(twoFields("test.Bad")) == Seq("sir-types.decl.field-distinct"))
        assert(rules(product("test.Good", Nil, field("x", Integer), field("y", Integer))) == Nil)
    }

    test(
      "a type variable in a field type that is not a type parameter is reported [sir-types.decl.field-closed]"
    ) {
        assert(
          rules(product("test.Open", Nil, field("x", list(A)))) == Seq(
            "sir-types.decl.field-closed"
          )
        )
        assert(rules(product("test.Closed", List(A), field("x", list(A)))) == Nil)
    }

    test("a forall inside a field type is reported [sir-types.decl.field-mono]") {
        val polymorphic = TypeLambda(List(B), B ->: B)
        assert(
          rules(product("test.Poly", Nil, field("f", Integer ->: polymorphic))) == Seq(
            "sir-types.decl.field-mono"
          )
        )
        assert(rules(product("test.Mono", Nil, field("f", Integer ->: Integer))) == Nil)
    }

    test(
      "a product declaration with other type parameters than its constructor is reported [sir-types.decl.product-params]"
    ) {
        assert(rules(SIRType.Varargs.dataDecl) == Seq("sir-types.decl.product-params"))
        // spec [sir-types.decl.parent-arity] [sir-types.decl.parent-regular]
        // [sir-types.decl.no-existential]: the three rules are for a declaration that is no product
        // declaration
        assert(rules(product("test.Box", List(A), field("value", A))) == Nil)
    }

    test(
      "a constructor with a wrong number of parent type arguments is reported [sir-types.decl.parent-arity]"
    ) {
        val some =
            ConstrDecl("test.Maybe$.Some", List(field("value", A)), List(A), List(A, A), anns)
        val decl =
            DataDecl("test.Maybe", List(some, constructor("test.Maybe$.None")), List(B), anns)
        assert(rules(decl).contains("sir-types.decl.parent-arity"))
        assert(!rules(optionDecl).contains("sir-types.decl.parent-arity"))
    }

    test(
      "a parent type argument that is no type parameter and not Nothing is reported [sir-types.decl.parent-regular]"
    ) {
        val intCase =
            ConstrDecl("test.Expr$.IntLit", List(field("value", Integer)), Nil, List(Integer), anns)
        val other = ConstrDecl("test.Expr$.Other", Nil, Nil, List(TypeNothing), anns)
        val decl = DataDecl("test.Expr", List(intCase, other), List(A), anns)
        assert(rules(decl) == Seq("sir-types.decl.parent-regular"))
    }

    // Section 9.4, the declaration measures

    test(
      "a parameter under a parameter that is not covariant is not covariant [sir-types.measure.variance]"
    ) {
        val uses = product("test.Uses", List(A), field("p", SumCaseClass(predicate, List(A))))
        assert(Declarations.collect(List(uses), Nil).covariant("test.Uses") == List(false))
    }

    test("a parameter on the left of two arrows is covariant [sir-types.measure.variance]") {
        val callback = product("test.Callback", List(A), field("f", (A ->: Integer) ->: Integer))
        assert(Declarations.collect(List(callback), Nil).covariant("test.Callback") == List(true))
    }

    test(
      "the parameter of a sum is covariant when each constructor has it at positive places [sir-types.measure.variance]"
    ) {
        val declarations = Declarations.collect(List(optionDecl), Nil)
        assert(declarations.covariant(optionDecl.name) == List(true))
    }

    test(
      "a constructor that belongs to no declaration counts as a product declaration [sir-types.measure.variance]"
    ) {
        val keys = product("test.Keys", List(A), field("pairs", list(SIRType.Tuple2(A, Integer))))
        val declarations = Declarations.collect(List(keys), Nil)
        assert(declarations.covariant("scala.Tuple2") == List(true, true))
        assert(declarations.covariant("test.Keys") == List(true))
    }

    test(
      "a declaration under a covariant parameter is strictly positive [sir-types.measure.positivity]"
    ) {
        val rose = recursive("test.Rose", self => list(self))
        assert(Declarations.collect(List(rose), Nil).strictlyPositive("test.Rose"))
    }

    test(
      "a declaration under a covariant parameter that is not strictly positive is not strictly positive [sir-types.measure.positivity]"
    ) {
        // A review of 2026-12-12: the parameter of `Callback` is covariant, as it is left of two
        // arrows, but T(c: Callback[T]) holds (T → Integer) → Integer, which Lean rejects.
        val callback = product("test.Callback", List(A), field("f", (A ->: Integer) ->: Integer))
        val t = recursive("test.T", self => SumCaseClass(callback, List(self)))
        assert(!Declarations.collect(List(t), Nil).strictlyPositive("test.T"))
    }

    test(
      "a declaration under a parameter that is not covariant is not strictly positive [sir-types.measure.positivity]"
    ) {
        val bad = recursive("test.Bad", self => SumCaseClass(predicate, List(self)))
        assert(!Declarations.collect(List(bad), Nil).strictlyPositive("test.Bad"))
    }

    test(
      "a declaration is not strictly positive when one that refers back to it is on the left of an arrow [sir-types.measure.positivity]"
    ) {
        // Even(next: Odd -> Integer), Odd(previous: Even)
        val oddProxy = new TypeProxy(null)
        val even = product("test.Even", Nil, field("next", oddProxy ->: Integer))
        val odd = product("test.Odd", Nil, field("previous", SumCaseClass(even, Nil)))
        oddProxy.ref = SumCaseClass(odd, Nil)
        val declarations = Declarations.collect(List(even), Nil)
        assert(!declarations.strictlyPositive("test.Even"))
        assert(declarations.strictlyPositive("test.Odd"))
    }

    test(
      "the constructors of a sum are known, and those of a product declaration are not [sir-types.type.parent-present]"
    ) {
        val declarations = Declarations.collect(List(optionDecl, predicate), Nil)
        assert(declarations.sumConstructors == Set("test.Option$.Some", "test.Option$.None"))
    }
}
