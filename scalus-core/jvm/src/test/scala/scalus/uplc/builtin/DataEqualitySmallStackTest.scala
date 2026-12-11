package scalus.uplc.builtin

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.onchain.plutus.prelude.List as PList
import scalus.uplc.builtin.Data.{Constr, I}
import scalus.uplc.test.SmallStack

/** `==`, `hashCode` and `equalsData` of deep and long [[Data]] on a 256 KiB stack, which holds a
  * few hundred levels of a recursion over the nesting (#420).
  */
class DataEqualitySmallStackTest extends AnyFunSuite {
    private def i(n: Int): Data = I(BigInt(n))
    private def map(entries: (Data, Data)*): Data = Data.Map(PList.from(entries.toList))

    private val ab = map(i(1) -> i(1), i(2) -> i(2))
    private val ba = map(i(2) -> i(2), i(1) -> i(1))

    private def deep(depth: Int, bottom: Data)(wrap: Data => Data): Data =
        (0 until depth).foldLeft(bottom)((inner, _) => wrap(inner))

    test("data nested 100000 levels deep is compared and hashed on a small stack") {
        val wraps: Seq[(String, Data => Data)] = Seq(
          "list" -> (d => Data.List(PList.singleton(d))),
          "constr" -> (d => Constr(0, PList.singleton(d))),
          "map value" -> (d => map(i(0) -> d)),
          "map key" -> (d => map(d -> i(0)))
        )
        for (name, wrap) <- wraps do
            val left = deep(100000, ab)(wrap)
            val equal = deep(100000, ab)(wrap)
            val other = deep(100000, ba)(wrap)
            SmallStack.run {
                assert(left == equal, name)
                assert(left.hashCode == equal.hashCode, name)
                assert(left != other, name)
                assert(Builtins.equalsData(left, equal), name)
                assert(!Builtins.equalsData(left, other), name)
            }
    }

    test("a map of 200000 entries is compared and hashed on a small stack") {
        val entries = (0 until 200000).map(n => (i(n), i(n)))
        val left = Data.Map(PList.from(entries))
        val right = Data.Map(PList.from(entries))
        val reversed = Data.Map(PList.from(entries.reverse))
        SmallStack.run {
            assert(left == right)
            assert(left.hashCode == right.hashCode)
            assert(left != reversed)
        }
    }
}
