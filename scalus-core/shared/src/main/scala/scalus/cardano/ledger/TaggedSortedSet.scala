package scalus.cardano.ledger

import io.bullet.borer.{Decoder, Encoder, Reader}
import org.typelevel.paiges.Doc
import org.typelevel.paiges.Doc.*
import scalus.utils.{Pretty, Style}

import scala.collection.immutable.SortedSet

/** Represents a tagged sorted set, which is a sorted set of elements with a tag.
  *
  * Under the hood it's a `SortedSet` because we need to enforce the order of elements. Also, it
  * allows make right CBOR serialization with tag 258.
  *
  * Important: This implementation allows duplicates in input (i.e. does not throw exception),
  * silently removes duplicates and does not keep order in data (sorts elements by given ordering).
  */
opaque type TaggedSortedSet[A] = SortedSet[A]
object TaggedSortedSet extends TaggedSeq:
    inline def apply[A](s: SortedSet[A]): TaggedSortedSet[A] = s
    inline def apply[A: Ordering](elems: A*): TaggedSortedSet[A] = from(elems)
    inline def empty[A: Ordering]: TaggedSortedSet[A] = SortedSet.empty
    inline def from[A: Ordering](s: IterableOnce[A]): TaggedSortedSet[A] = SortedSet.from(s)

    extension [A](s: TaggedSortedSet[A])
        inline def toSet: SortedSet[A] = s
        inline def toSeq: IndexedSeq[A] = s.toIndexedSeq
        inline def toIndexedSeq: IndexedSeq[A] = s.toIndexedSeq

    given [A: Encoder]: Encoder[TaggedSortedSet[A]] = writeTagged(_, _)
    given [A: Decoder: Ordering](using
        pv: ProtocolVersion = ProtocolVersion.conwayPV
    ): Decoder[TaggedSortedSet[A]] =
        if pv >= ProtocolVersion.conwayPV
        then r => from(checkNonEmpty(readTagged(r)))
        else r => from(readTagged(r))

    /** Reads a set as the ledger's `decodeSet` does: from protocol version 9 a repeated element
      * fails decoding. The given decoder drops repeats instead, which the witness set needs: the
      * ledger keeps its key and bootstrap witnesses lenient until protocol version 12
      * (`addrWitsSetDecoder` in Alonzo/TxWits.hs).
      *
      * Two elements repeat when the ordering finds them equal, as with the ledger's `Ord`: two
      * bootstrap witnesses of one key repeat, whatever their signatures.
      *
      * From protocol version 9 an empty set fails too, as the CDDL's `nonempty_set`, unless
      * `nonEmpty` is false, for a `set`, such as the inputs of a transaction body.
      */
    private[ledger] def readDistinct[A: Decoder: Ordering](r: Reader, nonEmpty: Boolean = true)(
        using pv: ProtocolVersion
    ): TaggedSortedSet[A] =
        if pv >= ProtocolVersion.conwayPV then
            val read = readTagged(r)
            val elements = if nonEmpty then checkNonEmpty(read) else read
            val set = from(elements)
            if set.size != elements.size then
                r.validationFailure(
                  s"Final number of elements: ${set.size}" +
                      s" does not match the total count that was decoded: ${elements.size}"
                )
            set
        else from(readTagged(r))

    given [A](using p: Pretty[A]): Pretty[TaggedSortedSet[A]] with
        def pretty(a: TaggedSortedSet[A], style: Style): Doc =
            val items = a.toSeq.map(p.pretty(_, style)).toList
            fill(comma + line, items).tightBracketBy(char('['), char(']')).grouped
