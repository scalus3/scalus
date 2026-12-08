package scalus.compiler.sir.typing

import org.scalatest.funsuite.AnyFunSuite
import scalus.compiler.sir.*
import scalus.compiler.sir.SIRType.{CaseClass, SumCaseClass, TypeLambda, TypeVar}
import scalus.compiler.sir.typing.Fixtures.*

/** Ill-typed terms that the checker of stage 0 accepted with no violation, found in a review of
  * 2026-12-08. Each one gives a value a type that it does not have.
  */
class SoundnessTest extends AnyFunSuite {

    private val A = TypeVar("A", Some(910001L))

    test("a ∀ cannot bind a type variable of a variable in scope [sir-types.term.forall-fresh]") {
        // λ[A](x: A). let y: ∀A. A = x in y, where the use of y stores Integer: a cast of each
        // value to Integer.
        val castToInteger =
            lam("x", A, let("y", TypeLambda(List(A), A), v("x", A), v("y", Integer)), A)
        assert(violations(castToInteger).contains("sir-types.term.forall-fresh"))
        // λ[A](x: A). λ[A](y: A). x
        val rebound = lam("x", A, lam("y", A, v("x", A), A), A)
        assert(violations(rebound).contains("sir-types.term.forall-fresh"))
    }

    test(
      "a ∀ cannot bind a type variable that is free in scope and that no binder binds [sir-types.term.forall-fresh]"
    ) {
        // A review of 2026-12-12: the field type of `Open` has the free variable Z, so a pattern
        // binds x: Z with no binder of Z. match p { Open(x) → let y: ∀Z. Z = x in y }, where the
        // use of y stores Integer, casts the field to Integer.
        val z = TypeVar("Z", Some(910005L))
        val open = product("test.Open", Nil, field("x", z))
        val openType = open.tp
        val pattern = SIR.Pattern.Constr(open.constructors.head, List("x"), Nil)
        val body = let("y", TypeLambda(List(z), z), v("x", z), v("y", Integer))
        val cases = List(SIR.Case(pattern, body, anns))
        val term = lam("p", openType, SIR.Match(v("p", openType), cases, Integer, anns))
        assert(violations(term).contains("sir-types.term.forall-fresh"))
    }

    test("each type variable that a ∀ binds again is reported [sir-types.term.forall-fresh]") {
        // λ[A, B](x: A)(y: B). λ[A, B](z: A). x: a review of 2026-12-09 found that only the first
        // clash was reported.
        val B = TypeVar("B", Some(910004L))
        val term = lam("x", A, lam("y", B, lam("z", A, v("x", A), A, B), B), A, B)
        val fresh = "sir-types.term.forall-fresh"
        assert(check(term).filter(_.rule == fresh).flatMap(_.actual) == Seq(A, B))
    }

    test(
      "a ∀ of a binding type and of its lambda can bind one variable [sir-types.term.forall-fresh]"
    ) {
        // The form of the plugin: let id: ∀A. A → A = λ[A](x: A). x in id
        val identityType = TypeLambda(List(A), A ->: A)
        val term = let("id", identityType, lam("x", A, v("x", A), A), v("id", identityType))
        assert(violations(term) == Nil)
    }

    test(
      "a constructor type whose stored parent names another declaration has no upcast [sir-types.type.parent-member]"
    ) {
        // Probe P11 with a forged constructor type: Y of A, with the stored parent B.
        val y = declA.constructors(1)
        val forged = SIR.Constr(y.name, declA, Nil, CaseClass(y, Nil, Some(declB.tp)), anns)
        val term = let("x", declB.tp, forged, matchB(v("x", declB.tp)))
        val found = violations(term)
        assert(found.contains("sir-types.type.parent-member"))
        assert(found.contains("sir-types.term.let.value"))
    }

    test(
      "two declarations cannot have a constructor of one name [sir-types.decl.constr-owner]"
    ) {
        // D1 = B(x: Integer) | C(y: String) and D2 = C | B, from a review of 2026-12-09. C of D1
        // has the tag 1, and a match on D2 reads the tag 1 as B: it adds 1 to the string "a".
        val b = constructor("t.B", field("x", Integer))
        val c = constructor("t.C", field("y", Str))
        val d1 = sum("t.D1", b, c)
        val d2 = sum("t.D2", c, b)
        val forged = SIR.Constr("t.C", d1, List(str("a")), CaseClass(c, Nil, Some(d2.tp)), anns)
        val cases = List(
          SIR.Case(SIR.Pattern.Constr(c, List("y"), Nil), int(0), anns),
          SIR.Case(SIR.Pattern.Constr(b, List("x"), Nil), add(v("x", Integer), int(1)), anns)
        )
        val term = SIR.Match(SIR.Cast(forged, d2.tp, anns), cases, Integer, anns)
        assert(violations(term).contains("sir-types.decl.constr-owner"))
    }

    test(
      "a constructor type holds the constructor of its declaration [sir-types.decl.constr-unique]"
    ) {
        // P1(1, 2).a with the stored type String, where the constructor type of P1 holds a copy
        // whose fields are strings.
        val copy = constructor("probe.P1", field("a", Str), field("b", Str))
        val p1 =
            SIR.Constr("probe.P1", declP1, List(int(1), int(2)), CaseClass(copy, Nil, None), anns)
        val term = SIR.Select(p1, "a", Str, anns)
        assert(violations(term).contains("sir-types.decl.constr-unique"))
    }

    test(
      "a constructor pattern holds the constructor of its declaration [sir-types.decl.constr-unique]"
    ) {
        // match xs: List[Integer] { Cons'(h, t) → h ++ "x"; Nil → "" }, where Cons' is a copy of
        // Cons whose head is a string.
        val a = TypeVar("A", Some(910002L))
        val consCopy = ConstrDecl(
          SIRType.List.Cons.name,
          List(field("head", Str), field("tail", list(a))),
          List(a),
          List(a),
          anns
        )
        val cases = List(
          SIR.Case(
            SIR.Pattern.Constr(consCopy, List("h", "t"), List(Integer)),
            appendStr(v("h", Str), str("x")),
            anns
          ),
          SIR.Case(SIR.Pattern.Constr(SIRType.List.NilConstr, Nil, Nil), str(""), anns)
        )
        val term = lam("xs", list(Integer), SIR.Match(v("xs", list(Integer)), cases, Str, anns))
        assert(violations(term).contains("sir-types.decl.constr-unique"))
    }

    test(
      "a selection needs the type arguments of the constructor of its scrutinee [sir-types.term.select.args]"
    ) {
        // A product declaration Box with no type parameter, whose constructor has one: the
        // datatype type Box gives no type argument for the field type A.
        val a = TypeVar("A", Some(910003L))
        val box = DataDecl(
          "test.Box",
          List(ConstrDecl("test.Box", List(field("x", a)), List(a), Nil, anns)),
          Nil,
          anns
        )
        val boxType = SumCaseClass(box, Nil)
        val term = lam("m", boxType, SIR.Select(v("m", boxType), "x", Integer, anns))
        assert(violations(term).contains("sir-types.term.select.args"))
    }
}
