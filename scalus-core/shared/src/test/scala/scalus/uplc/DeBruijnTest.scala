package scalus.uplc

import org.scalatest.funsuite.AnyFunSuite
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import scalus.cardano.ledger.{MajorProtocolVersion, Word64}
import scalus.uplc.Term.*
import scalus.uplc.test.ArbitraryInstances

class DeBruijnTest extends AnyFunSuite with ScalaCheckPropertyChecks with ArbitraryInstances:

    /** A variable carrying a De Bruijn index. */
    private def ix(name: String, index: Int): Term = Var(NamedDeBruijn(name, index))

    test("deBruijnTerm") {
        assert(DeBruijn.deBruijnTerm(lam("x", "x", "y")(vr"x")) == lam("x", "x", "y")(ix("x", 2)))
    }

    test("fromDeBruijnTerm") {
        val deBruijnedTerm = DeBruijn.deBruijnTerm(lam("x", "x", "y")(vr"x"))
        assert(deBruijnedTerm == lam("x", "x", "y")(ix("x", 2)))
        assert(DeBruijn.fromDeBruijnTerm(deBruijnedTerm) == lam("i0", "i1", "i2")(ix("i1", 2)))
    }

    test("deBruijnTerm numbers free variables -1, -2, ... in traversal order, per occurrence") {
        val t = lam("x")(vr"f" $ vr"x") $ (vr"g" $ vr"f")
        assert(
          DeBruijn.deBruijnTerm(t) ==
              (lam("x")(ix("f", -1) $ ix("x", 1)) $ (ix("g", -2) $ ix("f", -3)))
        )
    }

    test("deBruijnTerm resolves a binder shadowed and then restored") {
        // (\x -> (\x -> x) x): the inner x is the inner binder, the outer one after it the outer.
        val t = lam("x")(lam("x")(vr"x") $ vr"x")
        assert(DeBruijn.deBruijnTerm(t) == lam("x")(lam("x")(ix("x", 1)) $ ix("x", 1)))
    }

    test("deBruijnTerm indexes variables inside Constr and Case") {
        val t = lam("a", "b")(Case(vr"a", List(Constr(Word64.Zero, List(vr"b")))))
        assert(
          DeBruijn.deBruijnTerm(t) ==
              lam("a", "b")(Case(ix("a", 2), List(Constr(Word64.Zero, List(ix("b", 1))))))
        )
    }

    test("deBruijnTerm with throwOnFreeVariable names the variable and the scope") {
        val e = intercept[IllegalArgumentException](
          DeBruijn.deBruijnTerm(lam("a", "b")(vr"c"), true)
        )
        assert(
          e.getMessage == "Unresolved variable 'c' in De Bruijn conversion. Available variables in scope: [b, a]"
        )
    }

    test("deBruijnTerm with throwOnFreeVariable lists a shadowed name once") {
        val e = intercept[IllegalArgumentException](
          DeBruijn.deBruijnTerm(lam("x", "x", "y")(vr"c"), true)
        )
        assert(e.getMessage.endsWith("Available variables in scope: [y, x]"))
    }

    test("fromDeBruijnTerm keeps the name of a free variable") {
        val t = lam("_")(ix("free", -1) $ ix("_", 1))
        assert(DeBruijn.fromDeBruijnTerm(t) == lam("i0")(ix("free", -1) $ ix("i0", 1)))
    }

    test("deBruijnTerm and fromDeBruijnTerm resolve binders 200 levels deep") {
        val names = (0 until 200).map(i => s"v$i")
        val deBruijned = DeBruijn.deBruijnTerm(lam(names.head, names.tail*)(vr"v0" $ vr"v199"))
        assert(deBruijned == lam(names.head, names.tail*)(ix("v0", 200) $ ix("v199", 1)))
        val binders = (0 until 200).map(i => s"i$i")
        assert(
          DeBruijn.fromDeBruijnTerm(deBruijned) ==
              lam(binders.head, binders.tail*)(ix("i0", 200) $ ix("i199", 1))
        )
    }

    test("fromDeBruijnTerm keeps an index past the binders as a free variable") {
        assert(DeBruijn.fromDeBruijnTerm(lam("x")(ix("x", 2))) == lam("i0")(ix("free1", 2)))
        assert(DeBruijn.fromDeBruijnTerm(ix("i3", 3)) == ix("free3", 3))
        // One free variable seen from two depths gets one name.
        assert(
          DeBruijn.fromDeBruijnTerm(lam("x")(ix("y", 2) $ lam("z")(ix("y", 3)))) ==
              lam("i0")(ix("free1", 2) $ lam("i1")(ix("free1", 3)))
        )
    }

    test("fromDeBruijnTerm keeps index 0 as a free variable") {
        assert(DeBruijn.fromDeBruijnTerm(lam("x")(ix("x", 0))) == lam("i0")(ix("free0", 0)))
    }

    test("fromDeBruijnTerm does not let a binder capture a free variable") {
        // The flat decoder names a variable with index 3 `i3`, and the fourth binder is `i3` too.
        val t = lam("a", "b", "c")(ix("i1", 1)) $ lam("d")(Constr(Word64.Zero, List(ix("i3", 3))))
        val named = DeBruijn.fromDeBruijnTerm(t)
        val expected =
            lam("i0", "i1", "i2")(ix("i2", 1)) $ lam("i3")(
              Constr(Word64.Zero, List(ix("free2", 3)))
            )
        assert(named == expected)
        val Apply(_, LamAbs(_, Constr(_, List(Var(v, _)), _), _), _) =
            DeBruijn.deBruijnTerm(named): @unchecked
        assert(v.index < 0) // still free, not bound by `i3`
    }

    test("checkScope accepts a closed term") {
        assert(DeBruijn.checkScope(lam("x", "y")(ix("x", 2) $ ix("y", 1))).isEmpty)
    }

    test("checkScope reports an index 0 or past the enclosing binders, wherever it sits") {
        assert(DeBruijn.checkScope(lam("x")(ix("x", 0))) == Some(NamedDeBruijn("x", 0)))
        assert(
          DeBruijn.checkScope(lam("x")(ix("x", 1) $ Force(Delay(ix("y", 2))))) ==
              Some(NamedDeBruijn("y", 2))
        )
    }

    test("checkScope does not look inside Constr or Case before protocol version 12") {
        val inConstr = lam("x")(Constr(Word64.Zero, List(ix("y", 5))))
        val inCase = lam("x")(Case(ix("y", 5), Nil))
        for term <- List(inConstr, inCase) do
            assert(DeBruijn.checkScope(term).isEmpty)
            assert(DeBruijn.checkScope(term, MajorProtocolVersion.vanRossemPV).isEmpty)
    }

    test("from protocol version 12 checkScope looks inside Constr and Case, in Plutus's order") {
        val pv12 = MajorProtocolVersion.dijkstraPV
        def free(name: String) = NamedDeBruijn(name, 5)
        // the fields of a Constr, in order
        assert(
          DeBruijn.checkScope(lam("x")(Constr(Word64.Zero, List(ix("x", 1), ix("a", 5)))), pv12) ==
              Some(free("a"))
        )
        // the scrutinee of a Case, then its branches in order
        assert(
          DeBruijn.checkScope(lam("x")(Case(ix("s", 5), List(ix("b", 5)))), pv12) ==
              Some(free("s"))
        )
        assert(
          DeBruijn.checkScope(
            lam("x")(Case(ix("x", 1), List(ix("x", 1), lam("y")(ix("b", 5))))),
            pv12
          ) == Some(free("b"))
        )
        // a binder inside a branch counts for the levels below it
        assert(
          DeBruijn.checkScope(lam("x")(Case(ix("x", 1), List(lam("y")(ix("x", 2))))), pv12).isEmpty
        )
        // outside Constr and Case, the same as before
        assert(DeBruijn.checkScope(lam("x")(ix("x", 0)), pv12) == Some(NamedDeBruijn("x", 0)))
    }

    test("fromDeBruijnTerm(deBruijnTerm(t)) == t") {
        forAll { (t: Term) =>
            val deBruijnedTerm = DeBruijn.deBruijnTerm(t)
            val namedTerm = DeBruijn.fromDeBruijnTerm(deBruijnedTerm)
            val deBruijnedTerm2 = DeBruijn.deBruijnTerm(namedTerm)
            val namedTerm2 = DeBruijn.fromDeBruijnTerm(deBruijnedTerm2)
            assert(namedTerm == namedTerm2)
        }
    }
