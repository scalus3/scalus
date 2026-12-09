package scalus.uplc.builtin.internal

import scalus.uplc.builtin.{BuiltinArray, BuiltinList}
import scalus.uplc.eval.{BuiltinException, CekValue, KnownTypeUnliftingError}
import scalus.uplc.{Constant, DefaultUni}

import scala.collection.mutable.ListBuffer

/** `multiIndexArray`, as `PlutusCore.Arrays` of Plutus, for the CEK machine, the JIT and
  * [[scalus.uplc.builtin.Builtins.multiIndexArray]].
  *
  * Plutus counts the indices while it reads them, not to walk the list twice. Here the count comes
  * first, so that the loop that reads them checks only the bounds. That fails the same calls at the
  * same cost, which is charged before the builtin runs: only the message of a call with more than
  * 1024 indices and one out of bounds among the first 1024 differs.
  */
object ArrayOps {

    /** The most indices `multiIndexArray` takes (Plutus `maximumIndexCount`). */
    final val MaximumIndexCount = 1024

    /** The elements of `array` at `indices`, the elements of a `list integer` constant. */
    def multiIndexArray(array: IndexedSeq[Constant], indices: List[Constant]): List[Constant] = {
        if indices.lengthCompare(MaximumIndexCount) > 0 then tooManyIndices()
        val length = array.length
        val elements = ListBuffer.empty[Constant]
        var rest = indices
        while rest.nonEmpty do
            rest.head match
                case Constant.Integer(i) => elements += array(checkedIndex(i, length))
                case _ =>
                    throw new KnownTypeUnliftingError(
                      DefaultUni.List(DefaultUni.Integer),
                      CekValue.VCon(Constant.List(DefaultUni.Integer, indices))
                    )
            rest = rest.tail
        elements.toList
    }

    /** The elements of `array` at `indices`, off-chain. */
    def multiIndexArray[A](array: BuiltinArray[A], indices: BuiltinList[BigInt]): BuiltinList[A] = {
        var count = 0
        var rest = indices
        while !rest.isEmpty do
            count += 1
            if count > MaximumIndexCount then tooManyIndices()
            rest = rest.tail
        val length = array.length.toInt
        val elements = new Array[Any](count)
        rest = indices
        var n = 0
        while n < count do
            val i = rest.head
            checkedIndex(i, length)
            elements(n) = array(i)
            rest = rest.tail
            n += 1
        var result: BuiltinList[A] = BuiltinList.Nil
        while n > 0 do
            n -= 1
            result = BuiltinList.Cons(elements(n).asInstanceOf[A], result)
        result
    }

    /** `i` as an `Int`, if it is an index of an array of `length`. Checked on the `BigInt`: 2^32
      * would wrap to 0 as an `Int`.
      */
    private def checkedIndex(i: BigInt, length: Int): Int = {
        val index = if i.isValidInt then i.toInt else -1
        if index < 0 || index >= length then
            throw new BuiltinException(
              s"multiIndexArray: index $i out of bounds for array of length $length"
            )
        index
    }

    private def tooManyIndices(): Nothing =
        throw new BuiltinException(
          s"multiIndexArray: too many indices (maximum is $MaximumIndexCount)"
        )
}
