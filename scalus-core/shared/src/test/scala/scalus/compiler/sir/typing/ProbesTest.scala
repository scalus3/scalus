package scalus.compiler.sir.typing

import org.scalatest.funsuite.AnyFunSuite
import scalus.compiler.sir.*
import scalus.compiler.sir.SIRType.{FreeUnificator, Fun, TypeLambda, TypeVar}
import scalus.compiler.sir.typing.Fixtures.*
import scalus.uplc.Constant

/** The 21 hand-built ill-typed terms of section 9.6 of the design. `SIRChecker` accepts each of
  * them, and the lowering lets seven of them pass.
  *
  * spec [sir-types.test.probes]
  *
  * Each test asserts on the first violation in the order of the walk: the stored types of a node,
  * then its parts in source order. A rule is applied as soon as its parts are checked.
  */
class ProbesTest extends AnyFunSuite {

    private val A = TypeVar("A", Some(900001L))
    private val T = TypeVar("T", Some(900002L))
    private val identity = TypeLambda(List(A), Fun(A, A))
    private val typeB = declB.tp
    private val typeQ1 = declQ1.constrType("probe.Q1")

    private val probes: Seq[(String, SIR, String)] = Seq(
      ("P01 addInteger \"a\" 1", add(str("a"), int(1)), "sir-types.term.apply.argument"),
      (
        "P02 appendString (addInteger 1 2) \"x\", where the inner application stores String",
        appendStr(
          app(app(SIRBuiltins.addInteger, int(1), Integer ->: Integer), int(2), SIRType.String),
          str("x")
        ),
        "sir-types.term.apply.result"
      ),
      (
        "P03 if 1 then 10 else 20",
        SIR.IfThenElse(int(1), int(10), int(20), Integer, anns),
        "sir-types.term.if.condition"
      ),
      (
        "P04 addInteger (if false then 1 else \"a\") 1",
        add(SIR.IfThenElse(bool(false), int(1), str("a"), Integer, anns), int(1)),
        "sir-types.term.if.branch"
      ),
      (
        "P05 let x: Integer = \"a\" in addInteger x 1",
        let("x", Integer, str("a"), add(v("x", Integer), int(1))),
        "sir-types.term.let.value"
      ),
      (
        "P06 (\\(x: String). addInteger x 1) \"a\", where the use of x stores Integer",
        app(lam("x", SIRType.String, add(v("x", Integer), int(1))), str("a"), Integer),
        "sir-types.term.var.type"
      ),
      (
        "P07 addInteger c 1, where c is the constant \"a\" with the stored type Integer",
        add(SIR.Const(Constant.String("a"), Integer, anns), int(1)),
        "sir-types.term.const.type"
      ),
      (
        "P08 (\\[A](x: A). addInteger x 1) \"s\"",
        app(lam("x", A, add(v("x", A), int(1)), A), str("s"), Integer),
        "sir-types.term.apply.argument"
      ),
      (
        "P09 let id: forall A. A -> A = \\[A](x: A). 1 in appendString (id \"s\") \"x\"",
        let(
          "id",
          identity,
          lam("x", A, int(1), A),
          appendStr(app(v("id", identity), str("s"), SIRType.String), str("x"))
        ),
        "sir-types.term.let.value"
      ),
      (
        "P10 a match on a value of A with the constructors of B",
        matchB(constr(declA, "probe.A$.Y")),
        "sir-types.term.match.member"
      ),
      (
        "P11 let x: B = y in match x, where y is a constructor application of A",
        let("x", typeB, constr(declA, "probe.A$.Y"), matchB(v("x", typeB))),
        "sir-types.term.let.value"
      ),
      (
        "P12 a selection of a field that the constructor does not have",
        SIR.Select(consInt(int(1), nil), "nope", Integer, anns),
        "sir-types.term.select.field"
      ),
      ("P13 Cons(1), with one argument missing", consInt(int(1)), "sir-types.term.constr.arity"),
      (
        "P14 Cons(\"a\", Nil) with the stored type Cons[Integer]",
        consInt(str("a"), nil),
        "sir-types.term.constr.argument"
      ),
      (
        "P15 if c then 10 else 20, where c is a cast of 1 to Boolean",
        SIR.IfThenElse(
          SIR.Cast(int(1), SIRType.Boolean, anns),
          int(10),
          int(20),
          Integer,
          anns
        ),
        "sir-types.cast.listed-only"
      ),
      (
        "P16 1 2, the application of a constant",
        app(int(1), int(2), Integer),
        "sir-types.term.apply.function"
      ),
      (
        "P17 (\\(x: A). x x) (\\(y: Integer). y), where A is a type variable",
        app(lam("x", A, app(v("x", A), v("x", A), A)), lam("y", Integer, v("y", Integer)), A),
        "sir-types.type.var-bound"
      ),
      (
        "P18 let x = \"a\" in addInteger x 1, where the binding type is FreeUnificator",
        let("x", FreeUnificator, str("a"), add(v("x", FreeUnificator), int(1))),
        "sir-types.type.no-wildcard"
      ),
      (
        "P19 a variable with no binder",
        add(v("nowhere", Integer), int(1)),
        "sir-types.term.var.bound"
      ),
      (
        "P20 (\\[T](x: T). match x { P -> 100; Q -> 200 }) y, where the use of x stores B " +
            "and y is a value of A",
        app(lam("x", T, matchB(v("x", typeB)), T), constr(declA, "probe.A$.Y"), Integer),
        "sir-types.term.var.type"
      ),
      (
        "P21 (\\[T](x: T). x.a) p, where the use of x stores Q1 and p is a value of P1",
        app(
          lam("x", T, SIR.Select(v("x", typeQ1), "a", Integer, anns), T),
          constr(declP1, "probe.P1", int(1), int(2)),
          Integer
        ),
        "sir-types.term.var.type"
      )
    )

    for (name, term, rule) <- probes do
        test(s"$name is reported by [$rule]") {
            assert(violations(term).headOption.contains(rule))
        }
}
