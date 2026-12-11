package scalus.uplc.builtin

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.onchain.plutus.prelude.List as PList
import scalus.uplc.builtin.Data.{B, Constr, I}

/** `==` and `hashCode` of [[Data]] are structural, with the entries of a map in order, as the
  * derived `Eq` of the reference's `Data`. They recurse at most `Data.MaxRecursionDepth` levels and
  * defer what is deeper (#420): these tests cover data around that depth and far below it. On
  * JavaScript, the deep data here overflows the default stack of a comparison that recurses once
  * per level; `DataEqualitySmallStackTest` checks the JVM on a small stack.
  */
class DataEqualityTest extends AnyFunSuite {
    private def i(n: Int): Data = I(BigInt(n))
    private def map(entries: (Data, Data)*): Data = Data.Map(PList.from(entries.toList))
    private def list(items: Data*): Data = Data.List(PList.from(items.toList))

    private val ab = map(i(1) -> i(1), i(2) -> i(2))
    private val ba = map(i(2) -> i(2), i(1) -> i(1))

    private def deep(depth: Int, bottom: Data)(wrap: Data => Data): Data =
        (0 until depth).foldLeft(bottom)((inner, _) => wrap(inner))

    private val wraps: Seq[(String, Data => Data)] = Seq(
      "list" -> (d => Data.List(PList.singleton(d))),
      "constr" -> (d => Constr(0, PList.singleton(d))),
      "map value" -> (d => map(i(0) -> d)),
      "map key" -> (d => map(d -> i(0)))
    )

    test("maps with the same entries in another order are different") {
        assert(ab != ba)
        assert(!Builtins.equalsData(ab, ba))
    }

    test("a repeated entry makes a map different") {
        val repeated = map(i(1) -> i(1), i(2) -> i(2), i(1) -> i(1))
        assert(ab != repeated)
        assert(map(i(1) -> i(1), i(1) -> i(1)) != map(i(1) -> i(1)))
    }

    test("equal values are equal and hash alike") {
        val rebuilt = map(i(1) -> i(1), i(2) -> i(2))
        assert(ab == rebuilt)
        assert(ab.hashCode == rebuilt.hashCode)
        assert(Builtins.equalsData(ab, rebuilt))
        val bytes = B(ByteString.fromHex("deadbeef"))
        assert(bytes == B(ByteString.fromHex("deadbeef")))
        assert(bytes.hashCode == B(ByteString.fromHex("deadbeef")).hashCode)
        assert(Constr(BigInt(2).pow(70), PList(bytes)) == Constr(BigInt(2).pow(70), PList(bytes)))
    }

    test("the order counts inside lists, constructors and map keys and values") {
        assert(list(ab) != list(ba))
        assert(Constr(0, PList(ab)) != Constr(0, PList(ba)))
        assert(map(ab -> i(0)) != map(ba -> i(0)))
        assert(map(i(0) -> ab) != map(i(0) -> ba))
        assert(list(i(1), i(2)) != list(i(2), i(1)))
    }

    test("different shapes are different") {
        assert(Data.Map(PList.Nil) != Data.List(PList.Nil))
        assert(Constr(0, PList.Nil) != Constr(1, PList.Nil))
        assert(Constr(0, PList(i(1))) != Constr(0, PList.Nil))
        assert(Constr(0, PList.Nil) != Constr(0, PList(i(1))))
        assert(list(i(1), i(2)) != list(i(1)))
        assert(map(i(1) -> i(1)) != map(i(1) -> i(1), i(2) -> i(2)))
        assert(i(1) != B(ByteString.fromHex("01")))
        assert(!ab.equals("not data"))
        assert(!ab.equals(null))
    }

    test("a set of maps keeps both orders") {
        assert(Set(ab, ba, ab).size == 2)
    }

    test("data around the depths where the recursion is cut") {
        val cut = Data.MaxRecursionDepth
        for
            (name, wrap) <- wraps
            depth <- (cut - 4 to cut + 4) ++ (2 * cut - 4 to 2 * cut + 4)
        do
            val clue = s"$name, depth $depth"
            val left = deep(depth, ab)(wrap)
            val equal = deep(depth, ab)(wrap)
            assert(left == equal, clue)
            assert(left.hashCode == equal.hashCode, clue)
            assert(left != deep(depth, ba)(wrap), clue)
            assert(left != deep(depth + 1, ab)(wrap), clue)
            assert(deep(depth + 1, ab)(wrap) != left, clue)
    }

    test("a difference next to a deferred node decides the comparison") {
        val deepAb = deep(3 * Data.MaxRecursionDepth, ab)(wraps.head._2)
        val deepBa = deep(3 * Data.MaxRecursionDepth, ba)(wraps.head._2)
        assert(list(deepAb, i(1)) != list(deepAb, i(2)))
        assert(list(i(1), deepAb) != list(i(2), deepAb))
        assert(list(deepAb, i(1)) != list(deepBa, i(1)))
        assert(list(deepAb, deepBa) != list(deepBa, deepAb))
        assert(
          list(deepAb, deepBa) == list(deep(3 * Data.MaxRecursionDepth, ab)(wraps.head._2), deepBa)
        )
    }

    test("the hash depends on what lies below the cut, and on where it lies") {
        val wrap = wraps.head._2
        val deepAb = deep(3 * Data.MaxRecursionDepth, ab)(wrap)
        val deepBa = deep(3 * Data.MaxRecursionDepth, ba)(wrap)
        assert(deepAb.hashCode != deepBa.hashCode)
        assert(list(deepAb, deepBa).hashCode != list(deepBa, deepAb).hashCode)
    }

    test("data nested 100000 levels deep is compared and hashed") {
        for (name, wrap) <- wraps do
            val left = deep(100000, ab)(wrap)
            val equal = deep(100000, ab)(wrap)
            val other = deep(100000, ba)(wrap)
            assert(left == equal, name)
            assert(left.hashCode == equal.hashCode, name)
            assert(left != other, name)
            assert(Builtins.equalsData(left, equal), name)
            assert(!Builtins.equalsData(left, other), name)
    }

    test("a map of 200000 entries is compared and hashed") {
        val entries = (0 until 200000).map(n => (i(n), i(n)))
        val left = Data.Map(PList.from(entries))
        val right = Data.Map(PList.from(entries))
        assert(left == right)
        assert(left.hashCode == right.hashCode)
        assert(left != Data.Map(PList.from(entries.reverse)))
    }
}
