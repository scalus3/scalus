package scalus.uplc.builtin

import scalus.uplc.builtin.Data.{B, Constr, I, List, Map}
import scalus.cardano.onchain.plutus.prelude.List as PList

import scala.annotation.tailrec
import scala.collection.mutable.ArrayBuffer
import scala.compiletime.asMatchable
import scala.util.hashing.MurmurHash3
import scala.util.hashing.MurmurHash3.{finalizeHash, mix}

/** The universal data type for Plutus smart contracts.
  *
  * `Data` is the core serializable type used throughout Cardano for representing:
  *   - Script datums attached to UTxOs
  *   - Redeemers passed to validators
  *   - Arbitrary structured data in smart contracts
  *
  * It corresponds to the `BuiltinData` type in Plutus Core and can represent any algebraic data
  * type through its five constructors:
  *
  *   - [[Data.Constr]] - Constructor application with tag and arguments (for sum/product types)
  *   - [[Data.Map]] - Key-value mappings
  *   - [[Data.List]] - Ordered sequences
  *   - [[Data.I]] - Arbitrary-precision integers
  *   - [[Data.B]] - Byte strings
  *
  * ==Encoding Convention==
  *
  * Scalus uses the standard Plutus Data encoding:
  *   - Sum types use `Constr` with constructor index as tag
  *   - Product types (case classes) use `Constr` with fields as arguments
  *   - `Option[A]` encodes as `Constr(0, [])` for `None`, `Constr(1, [value])` for `Some`
  *   - `Boolean` encodes as `Constr(0, [])` for `false`, `Constr(1, [])` for `true`
  *
  * ==UPLC Builtin Operations==
  *
  * The following UPLC builtins operate on Data:
  *   - `chooseData` - Pattern match on Data constructor
  *   - `constrData`, `mapData`, `listData`, `iData`, `bData` - Construct Data values
  *   - `unConstrData`, `unMapData`, `unListData`, `unIData`, `unBData` - Deconstruct Data values
  *   - `equalsData` - Structural equality comparison
  *   - `serialiseData` - CBOR serialization (Plutus V2+)
  *
  * @example
  *   {{{
  *   // Encoding a simple value
  *   val intData: Data = Data.I(42)
  *
  *   // Encoding a product type (pair)
  *   val pairData: Data = Data.Constr(0, List(Data.I(1), Data.I(2)))
  *
  *   // Encoding a sum type (Option)
  *   val someData: Data = Data.Constr(1, List(Data.I(42)))  // Some(42)
  *   val noneData: Data = Data.Constr(0, List.Nil)          // None
  *   }}}
  *
  * @see
  *   [[scalus.uplc.builtin.ToData]] for automatic encoding to Data
  * @see
  *   [[scalus.uplc.builtin.FromData]] for automatic decoding from Data
  * @see
  *   [[https://plutus.cardano.intersectmbo.org/resources/plutus-core-spec.pdf Plutus Core Specification]]
  */
sealed abstract class Data {

    /** Structural equality, as the derived `Eq` of the reference's `Data`: the entries of a
      * [[Data.Map]] are an ordered list, so their order and repetitions count.
      *
      * The reference does not limit the nesting depth, and neither does this comparison: it holds
      * at most 128 levels on the stack, whatever the depth of the data.
      */
    override def equals(that: Any): Boolean = that.asMatchable match
        case that: Data => Data.equal(this, that)
        case _          => false

    /** A hash that agrees with [[equals]]. Like it, it holds at most 128 levels on the stack. */
    override def hashCode: Int = Data.hash(this)

    /** Debug string representation matching the Pretty instance format. It does not recurse, so the
      * nesting depth is not limited by the stack.
      */
    override def toString: String = {
        val out = new StringBuilder
        // what is still to write, the next one last: a value, or the text between values
        val pending = ArrayBuffer[Data | String](this)

        def pushItems[A](items: PList[A], close: String)(push: A => Unit): Unit = {
            pending += close
            var separated = false
            items.toScalaList.reverseIterator.foreach { item =>
                if separated then pending += ", "
                push(item)
                separated = true
            }
        }

        while pending.nonEmpty do
            pending.remove(pending.length - 1) match
                case text: String => out.append(text)
                case Constr(constr, args) =>
                    out.append('<').append(constr).append(", [")
                    pushItems(args, "]>")(pending += _)
                case Map(values) =>
                    out.append('{')
                    pushItems(values, "}") { (k, v) =>
                        pending += v
                        pending += ": "
                        pending += k
                    }
                case List(values) =>
                    out.append('[')
                    pushItems(values, "]")(pending += _)
                case I(value) => out.append(value)
                case B(value) => out.append('"').append(value.toHex).append('"')
        out.toString
    }
}

/** Companion object for [[Data]] providing constructors and type class instances.
  *
  * Use the [[ToData]] and [[FromData]] type classes for automatic conversion between Scala types
  * and Data.
  */
object Data extends DataApi:

    /** Type class for converting values to Data representation. */
    type ToData[A] = scalus.uplc.builtin.ToData[A]

    extension [A: ToData](a: A)
        /** Converts this value to its Data representation using the ToData type class. */
        inline def toData: Data = summon[ToData[A]](a)

    extension (inline data: Data)
        /** Converts this Data to type A using the FromData type class.
          * @throws Exception
          *   if the Data structure doesn't match the expected type
          */
        inline def to[A](using inline ev: FromData[A]): A = ev(data)

    /** Type class for converting Data back to typed values. */
    type FromData[A] = scalus.uplc.builtin.FromData[A]

    /** Converts Data to type A using the FromData type class.
      *
      * @param data
      *   the Data to convert
      * @return
      *   the converted value
      * @throws Exception
      *   if the Data structure doesn't match the expected type
      */
    inline def fromData[A](inline data: Data)(using inline ev: scalus.uplc.builtin.FromData[A]): A =
        ev(
          data
        )

    /** Constructor application - represents sum types and product types.
      *
      * This is the primary way to encode algebraic data types in Plutus:
      *   - For sum types, `constr` is the constructor index (0, 1, 2, ...)
      *   - For product types (case classes), `constr` is typically 0
      *   - `args` contains the constructor's field values
      *
      * Corresponds to UPLC builtins `constrData` and `unConstrData`.
      *
      * @param constr
      *   the constructor index, any integer, as in Plutus. Before protocol version 11 a script can
      *   build a negative index, or one of 2^64 or more, with `constrData`; from 11 `constrData`
      *   takes only 0 to 2^64 - 1. Ledger data allows only 0 to 2^64 - 1: decoding CBOR or JSON
      *   rejects any other index, as Plutus and cardano-api do.
      * @param args
      *   the constructor arguments as a list of Data values
      *
      * @example
      *   {{{
      *   // A pair (Int, String)
      *   Constr(0, List(I(42), B(ByteString.fromString("hello"))))
      *
      *   // Either.Left(10)
      *   Constr(0, List(I(10)))
      *
      *   // Either.Right("x")
      *   Constr(1, List(B(ByteString.fromString("x"))))
      *   }}}
      */
    case class Constr(constr: BigInt, args: PList[Data]) extends Data

    /** Key-value mapping - represents associative data structures.
      *
      * Used to encode `Map[K, V]` types where both keys and values are Data. Note that duplicate
      * keys are allowed (this is a list of pairs, not a true map). Equality compares the pairs in
      * order, as Plutus does: maps with the same entries in a different order are not equal.
      *
      * Corresponds to UPLC builtins `mapData` and `unMapData`.
      *
      * @param values
      *   list of key-value pairs
      *
      * @example
      *   {{{
      *   // A map from integers to strings
      *   Map(List((I(1), B(hex"aa")), (I(2), B(hex"bb"))))
      *   }}}
      */
    case class Map(values: PList[(Data, Data)]) extends Data

    /** Ordered sequence - represents list types.
      *
      * Used to encode `List[A]` types where elements are Data.
      *
      * Corresponds to UPLC builtins `listData` and `unListData`.
      *
      * @param values
      *   the list elements
      *
      * @example
      *   {{{
      *   // A list of integers [1, 2, 3]
      *   List(PList(I(1), I(2), I(3)))
      *   }}}
      */
    case class List(values: PList[Data]) extends Data

    /** Arbitrary-precision integer.
      *
      * Corresponds to UPLC builtins `iData` and `unIData`.
      *
      * @param value
      *   the integer value
      *
      * @example
      *   {{{
      *   I(42)
      *   I(-1000000000000000000L)
      *   }}}
      */
    case class I(value: BigInt) extends Data

    /** Byte string - represents binary data.
      *
      * Used to encode `ByteString`, `PubKeyHash`, `CurrencySymbol`, `TokenName`, etc.
      *
      * Corresponds to UPLC builtins `bData` and `unBData`.
      *
      * @param value
      *   the byte string
      *
      * @example
      *   {{{
      *   B(ByteString.fromHex("deadbeef"))
      *   B(ByteString.empty)
      *   }}}
      */
    case class B(value: ByteString) extends Data

    /** The unit value encoded as Data.
      *
      * Equivalent to `Constr(0, Nil)` - an empty constructor with tag 0.
      */
    val unit: Data = Constr(0, PList.Nil)

    /** The deepest nesting that `equals` and `hashCode` follow by recursion.
      *
      * A node at this depth is not entered: it goes on a list on the heap, and is entered later by
      * recursion from depth 0 again. Data of any depth is so handled in chunks of this many levels,
      * by recursion, which is fast, with at most one chunk on the stack. A level takes at most
      * about 1 KB of stack (a map level, in the JVM's interpreter or in Node without JIT), so a
      * chunk fits on a 256 KiB stack.
      */
    private[builtin] inline val MaxRecursionDepth = 128

    /** What is deferred at `MaxRecursionDepth`, in pairs: the last pair pushed is popped first, its
      * second element first. Its array is allocated at the first push.
      */
    private final class Deferred {
        private var items: Array[AnyRef] = NoDeferred
        private var size = 0

        def push(first: AnyRef, second: AnyRef): Unit = {
            if size + 2 > items.length then
                items = Array.copyOf(items, math.max(16, 2 * items.length))
            items(size) = first
            items(size + 1) = second
            size += 2
        }

        def nonEmpty: Boolean = size > 0

        def pop(): AnyRef = {
            size -= 1
            items(size)
        }
    }

    private val NoDeferred: Array[AnyRef] = new Array[AnyRef](0)

    /** The comparison found a difference. Never pushed to. */
    private val Unequal = Deferred()

    /** Equal so far, with nothing deferred. Never pushed to: the first pair deferred goes to a new
      * holder, so data less deep than `MaxRecursionDepth` is compared without allocating.
      */
    private val NothingDeferred = Deferred()

    private def equal(left: Data, right: Data): Boolean = {
        var deferred = equalUpTo(left, right, 0, NothingDeferred)
        while (deferred ne Unequal) && deferred.nonEmpty do
            val b = deferred.pop().asInstanceOf[Data]
            val a = deferred.pop().asInstanceOf[Data]
            deferred = equalUpTo(a, b, 0, deferred)
        deferred ne Unequal
    }

    /** Compares `a` and `b` by recursion; a pair at `MaxRecursionDepth` is deferred, and counts as
      * equal until it is compared. Returns `Unequal`, or what is deferred so far: `deferred`, or a
      * new holder when this call deferred the first pair.
      *
      * The comparison methods are kept under 325 bytes of bytecode, the most that HotSpot's C2
      * inlines into a hot caller: inlined, a small value is compared without calls. So each side is
      * matched by its type and read by its fields, as an extractor pattern calls `unapply` and
      * copies its results; a list that is not a `Cons` is `Nil` (`case _`), as `case PList.Nil`
      * calls `Nil.equals`; and leaves are compared in `equalLeaf`. Matching the tuple `(a, b)`
      * would also allocate it for every node.
      */
    private def equalUpTo(a: Data, b: Data, depth: Int, deferred: Deferred): Deferred =
        if a eq b then deferred
        else if depth == MaxRecursionDepth then defer(a, b, deferred)
        else
            a match
                case a: Constr =>
                    b match
                        case b: Constr =>
                            if equalInts(a.constr, b.constr) then
                                equalItems(a.args, b.args, depth + 1, deferred)
                            else Unequal
                        case _ => Unequal
                case a: Map =>
                    b match
                        case b: Map => equalEntries(a.values, b.values, depth + 1, deferred)
                        case _      => Unequal
                case a: List =>
                    b match
                        case b: List => equalItems(a.values, b.values, depth + 1, deferred)
                        case _       => Unequal
                case _ => if equalLeaf(a, b) then deferred else Unequal

    private def defer(a: Data, b: Data, deferred: Deferred): Deferred = {
        val holder = if deferred eq NothingDeferred then Deferred() else deferred
        holder.push(a, b)
        holder
    }

    private def equalLeaf(a: Data, b: Data): Boolean = a match
        case a: I =>
            b match
                case b: I => equalInts(a.value, b.value)
                case _    => false
        case a: B =>
            b match
                case b: B => a.value.equals(b.value)
                case _    => false
        case _ => false

    /** `BigInt` keeps one instance of each value from -1024 to 1024, which decoding and arithmetic
      * return, so equal small values are mostly the same object. The typed `equals` is used, as
      * `==` goes through `BoxesRunTime`.
      */
    private inline def equalInts(x: BigInt, y: BigInt): Boolean = (x eq y) || x.equals(y)

    @tailrec
    private def equalItems(
        xs: PList[Data],
        ys: PList[Data],
        depth: Int,
        deferred: Deferred
    ): Deferred = xs match
        case xs: PList.Cons[Data] =>
            ys match
                case ys: PList.Cons[Data] =>
                    val next = equalUpTo(xs.head, ys.head, depth, deferred)
                    if next eq Unequal then Unequal else equalItems(xs.tail, ys.tail, depth, next)
                case _ => Unequal
        case _ =>
            ys match
                case _: PList.Cons[?] => Unequal
                case _                => deferred

    @tailrec
    private def equalEntries(
        xs: PList[(Data, Data)],
        ys: PList[(Data, Data)],
        depth: Int,
        deferred: Deferred
    ): Deferred = xs match
        case xs: PList.Cons[(Data, Data)] =>
            ys match
                case ys: PList.Cons[(Data, Data)] =>
                    val x = xs.head
                    val y = ys.head
                    val afterKey = equalUpTo(x._1, y._1, depth, deferred)
                    if afterKey eq Unequal then Unequal
                    else
                        val afterValue = equalUpTo(x._2, y._2, depth, afterKey)
                        if afterValue eq Unequal then Unequal
                        else equalEntries(xs.tail, ys.tail, depth, afterValue)
                case _ => Unequal
        case _ =>
            ys match
                case _: PList.Cons[?] => Unequal
                case _                => deferred

    /** The sum of the hashes of the chunks: the first from the root, then one for each node
      * deferred at `MaxRecursionDepth`. A deferred node is hashed from the hash of what precedes
      * it, so where it stands counts.
      */
    private def hash(root: Data): Int = {
        val deferred = Deferred()
        var sum = hashUpTo(root, MurmurHash3.productSeed, 0, deferred)
        while deferred.nonEmpty do
            val seed = Int.unbox(deferred.pop())
            val node = deferred.pop().asInstanceOf[Data]
            sum += hashUpTo(node, seed, 0, deferred)
        sum
    }

    /** The hash of `d` from `seed`, by recursion; a node at `MaxRecursionDepth` is deferred with
      * its seed, and counts as 0 here. Written as `equalUpTo` is, to stay small enough for C2 to
      * inline.
      */
    private def hashUpTo(d: Data, seed: Int, depth: Int, deferred: Deferred): Int =
        if depth == MaxRecursionDepth then deferHash(d, seed, deferred)
        else
            d match
                case d: Constr =>
                    hashItems(
                      d.args,
                      mix(mix(seed, 0), d.constr.hashCode),
                      0,
                      depth + 1,
                      deferred
                    )
                case d: Map  => hashEntries(d.values, mix(seed, 1), 0, depth + 1, deferred)
                case d: List => hashItems(d.values, mix(seed, 2), 0, depth + 1, deferred)
                case d: I    => finalizeHash(mix(mix(seed, 3), d.value.hashCode), 2)
                case d: B    => finalizeHash(mix(mix(seed, 4), d.value.hashCode), 2)

    private def deferHash(d: Data, seed: Int, deferred: Deferred): Int = {
        deferred.push(d, Int.box(seed))
        0
    }

    @tailrec
    private def hashItems(xs: PList[Data], h: Int, n: Int, depth: Int, deferred: Deferred): Int =
        xs match
            case xs: PList.Cons[Data] =>
                hashItems(
                  xs.tail,
                  mix(h, hashUpTo(xs.head, h, depth, deferred)),
                  n + 1,
                  depth,
                  deferred
                )
            case _ => finalizeHash(h, n)

    @tailrec
    private def hashEntries(
        xs: PList[(Data, Data)],
        h: Int,
        n: Int,
        depth: Int,
        deferred: Deferred
    ): Int = xs match
        case xs: PList.Cons[(Data, Data)] =>
            val entry = xs.head
            val withKey = mix(h, hashUpTo(entry._1, h, depth, deferred))
            hashEntries(
              xs.tail,
              mix(withKey, hashUpTo(entry._2, withKey, depth, deferred)),
              n + 2,
              depth,
              deferred
            )
        case _ => finalizeHash(h, n)
