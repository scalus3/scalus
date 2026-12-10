package scalus.uplc

import org.scalatest.funsuite.AnyFunSuite
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import scalus.*
import scalus.cardano.ledger.Word64
import scalus.uplc.builtin.ByteString
import scalus.uplc.Constant.asConstant
import scalus.uplc.Term.*
import scalus.uplc.Term.asTerm
import scalus.uplc.TermDSL.given
import scalus.uplc.test.ArbitraryInstances

import scala.language.implicitConversions

class TermDSLTest extends AnyFunSuite with ScalaCheckPropertyChecks with ArbitraryInstances:
    test("constant as Constant") {
        val int: Constant = asConstant(2)
        assert(int == Constant.Integer(2))
        val bigint: Constant = asConstant(BigInt(2))
        assert(bigint == Constant.Integer(2))
        val bool: Constant = asConstant(true)
        assert(bool == Constant.Bool(true))
        val ba: Constant = asConstant(ByteString(2, 3))
        assert(ba == Constant.ByteString(ByteString(2, 3)))
        val s: Constant = asConstant("Hello")
        assert(s == Constant.String("Hello"))
        val u: Constant = asConstant(())
        assert(u == Constant.Unit)
        val li: Constant = asConstant(Seq(1, 2))
        assert(
          li ==
              Constant.List(DefaultUni.Integer, Constant.Integer(1) :: Constant.Integer(2) :: Nil)
        )
        val p: Constant = asConstant((1, false))
        assert(
          p ==
              Constant.Pair(
                Constant.Integer(1),
                Constant.Bool(false)
              )
        )
    }
    test("constant as Term") {
        val int: Term = 2
        assert(int == 2.asTerm)
        val bigint: Term = BigInt(2)
        assert(bigint == BigInt(2).asTerm)
        val bool: Term = true
        assert(bool == true.asTerm)
        val ba: Term = ByteString(2, 3)
        assert(ba == ByteString(2, 3).asTerm)
        val s: Term = "Hello"
        assert(s == "Hello".asTerm)
        val u: Term = ()
        assert(u == ().asTerm)
        val li: Term = Seq(1, 2)
        assert(
          li == Seq(1, 2).asTerm
        )
        val p: Term = (1, false)
        assert(
          p == (1, false).asTerm
        )
    }

    test("exists an implicit conversion from Constant to Term") {
        val int: Term = Constant.Integer(2)
        assert(int == 2.asTerm)
    }

    test("force/delay/λ/apply/vr") {
        forAll { (t: Term) =>
            assert(vr"a" == Term.Var(NamedDeBruijn("a", 0)))
            assert(!t == Term.Force(t))
            assert(~t == Term.Delay(t))
            assert((t $ t) == Term.Apply(t, t))
            assert(λ("x")(t) == Term.LamAbs("x", t))
            assert(lam("x")(t) == Term.LamAbs("x", t))
            assert(lam("x", "y")(t) == Term.LamAbs("x", Term.LamAbs("y", t)))
        }
    }

    test("vr interpolator keeps its arguments") {
        val j = 7
        assert(vr"o$j" == vr("o7"))
        assert(vr"foo${j}bar${j + 1}" == vr("foo7bar8"))
    }

    test("lam over a sequence of names") {
        val body = vr"a" $ vr"b"
        assert(lam(Seq("a", "b"))(body) == lam("a", "b")(body))
        assert(lam(Seq.empty)(body) == body)
    }

    test("let binds a value to a name") {
        assert(let("x", 1.asTerm)(vr"x") == (lam("x")(vr"x") $ 1.asTerm))
    }

    test("lets binds in order, so a later value sees an earlier name") {
        val nested = let("x", 1.asTerm)(let("y", vr"x")(vr"y"))
        assert(lets("x" -> 1.asTerm, "y" -> vr"x")(vr"y") == nested)
        assert(lets()(vr"y") == vr"y")
    }

    test("caseOf and constr") {
        val (a, b) = (vr"a", vr"b")
        assert(caseOf(a)(b, a) == Term.Case(a, List(b, a)))
        assert(constr(2, a, b) == Term.Constr(Word64(2L), List(a, b)))
        assert(constr(1) == Term.Constr(Word64(1L), Nil))
        assert(constr0(a, b) == Term.Constr(Word64.Zero, List(a, b)))
        assert(constr0() == Term.Constr(Word64.Zero, Nil))
        assertThrows[IllegalArgumentException](constr(-1, a))
    }

    test("pretty Apply") {
        val t = vr"f" $ vr"x" $ vr"y" $ vr"z"
        assert(t.show == "[f x y z]")
    }

    test("pretty array constant") {
        val t: Term =
            Term.Const(Constant.Array(DefaultUni.Integer, IndexedSeq(Constant.Integer(1))))
        assert(t.show == "(con (array integer) [1])")
    }
