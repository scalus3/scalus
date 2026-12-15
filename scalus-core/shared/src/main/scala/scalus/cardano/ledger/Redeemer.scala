package scalus.cardano.ledger

import io.bullet.borer.*
import io.bullet.borer.derivation.ArrayBasedCodecs.*
import org.typelevel.paiges.Doc
import org.typelevel.paiges.Doc.*
import scalus.uplc.builtin.Data
import scalus.utils.{Pretty, Style}

import scala.collection.immutable
import scala.collection.immutable.TreeMap
import scala.math.Ordered.orderingToOrdered
import scala.math.Ordering.ordered

/** Represents the purpose of a redeemer in Cardano
  *
  * 0: spend 1: mint 2: cert 3: reward 4: voting 5: proposing 6: guarding (Dijkstra, protocol
  * version 12)
  *
  * The CBOR form is the ordinal.
  */
enum RedeemerTag:
    case Spend, Mint, Cert, Reward, Voting, Proposing

    /** The redeemer of a guard script (Dijkstra), whose index is the guard's position among the
      * guards of the transaction. It decodes only from protocol version 12.
      */
    case Guarding

object RedeemerTag:
    given Ordering[RedeemerTag] with
        def compare(x: RedeemerTag, y: RedeemerTag): Int =
            x.ordinal.compareTo(y.ordinal)

    /** CBOR encoder for RedeemerTag */
    given Encoder[RedeemerTag] with
        def write(w: Writer, value: RedeemerTag): Writer =
            w.writeInt(value.ordinal)

    /** CBOR decoder for RedeemerTag, as the ledger reads a purpose tag at the protocol version:
      * [[Guarding]], 6, only from protocol version 12.
      */
    given decoder(using pv: ProtocolVersion): Decoder[RedeemerTag] = Decoder { r =>
        val last = if pv >= ProtocolVersion.dijkstraPV then Guarding.ordinal else Proposing.ordinal
        val ordinal = r.readInt()
        if ordinal < 0 || ordinal > last then
            r.validationFailure(s"Invalid RedeemerTag value: $ordinal")
        RedeemerTag.fromOrdinal(ordinal)
    }

    /** The given decoder of Scalus 1.5, kept under its name for compiled code. It reads at protocol
      * version 9.
      */
    @deprecated("use RedeemerTag.decoder, which takes the protocol version", "1.5.0")
    object given_Decoder_RedeemerTag extends Decoder[RedeemerTag]:
        def read(r: Reader): RedeemerTag = decoder(using ProtocolVersion.conwayPV).read(r)

/** Represents a single redeemer in Cardano transaction A redeemer contains the execution context
  * for a script
  */
case class Redeemer(
    /** The purpose of the redeemer */
    tag: RedeemerTag,

    /** The index within the purpose group */
    index: Int,

    /** The data passed to the script */
    data: Data,

    /** The execution units allocated to the script */
    exUnits: ExUnits
) derives Codec:
    require(index >= 0, s"Redeemer index must be non-negative, got $index")

object Redeemer {
    import Doc.*

    /** A redeemer of its own, `[tag, index, data, ex_units]`, is an element of the array form of
      * [[Redeemers]], which decodes only below protocol version 12: so its tag reads as at 9, and
      * [[RedeemerTag.Guarding]] fails.
      */
    private given Decoder[RedeemerTag] = RedeemerTag.decoder(using ProtocolVersion.conwayPV)

    given Ordering[Redeemer] with
        def compare(x: Redeemer, y: Redeemer): Int =
            x.tag.compareTo(y.tag) match
                case 0 => x.index.compareTo(y.index)
                case c => c

    /** Pretty prints Redeemer showing tag, index, data, and execution units */
    given Pretty[Redeemer] with
        def pretty(a: Redeemer, style: Style): Doc =
            import scalus.uplc.builtin.Data
            val dataDoc = Pretty[Data].pretty(a.data, style)
            val exUnitsDoc = Pretty[ExUnits].pretty(a.exUnits, style)
            (text(s"${a.tag}#${a.index}") & dataDoc & exUnitsDoc).grouped
}

/** Represents a collection of redeemers in the transaction witness set */
sealed trait Redeemers:
    /** Convert to list of Redeemer objects */
    def toSeq: Seq[Redeemer] = toIndexedSeq

    /** Convert to list of Redeemer objects */
    def toIndexedSeq: IndexedSeq[Redeemer] = this match
        case Redeemers.Array(list) => list
        case Redeemers.Map(map) =>
            map.view.map { case ((tag, index), (data, exUnits)) =>
                Redeemer(tag, index, data, exUnits)
            }.toIndexedSeq

    def toMap: immutable.Map[(RedeemerTag, Int), (Data, ExUnits)] = this match
        case Redeemers.Array(redeemers) =>
            immutable.TreeMap.from(
              redeemers.iterator.map(r => ((r.tag, r.index), (r.data, r.exUnits)))
            )
        case Redeemers.Map(redeemers) => redeemers

    def isEmpty: Boolean = this match
        case Redeemers.Array(redeemers) => redeemers.isEmpty
        case Redeemers.Map(redeemers)   => redeemers.isEmpty

    /** Calculate total execution units from all redeemers */
    lazy val totalExUnits: ExUnits = this match
        case Redeemers.Array(redeemers) =>
            redeemers.foldLeft(ExUnits.zero)(_ + _.exUnits)
        case Redeemers.Map(redeemers) =>
            redeemers.values.foldLeft(ExUnits.zero) { case (acc, (_, exUnits)) => acc + exUnits }

object Redeemers:
    /** Array-based representation (legacy format) */
    final case class Array(redeemers: IndexedSeq[Redeemer]) extends Redeemers:
        require(redeemers.nonEmpty, "Must have at least one redeemer")

    /** Map-based representation (new format) Maps (tag, index) pairs to (data, exUnits) pairs
      */
    final case class Map(redeemers: immutable.Map[(RedeemerTag, Int), (Data, ExUnits)])
        extends Redeemers:
        require(redeemers.nonEmpty, "Must have at least one redeemer")

    def apply(redeemers: Redeemer*): Redeemers = from(redeemers)

    def from(redeemers: IterableOnce[Redeemer]): Redeemers =
        // Convert to map format, preserve order
        Map(
          immutable.TreeMap.from(
            redeemers.iterator.map(r => ((r.tag, r.index), (r.data, r.exUnits)))
          )
        )

    /** CBOR encoder for Redeemers */
    given Encoder[Redeemers] with
        def write(w: Writer, value: Redeemers): Writer = value match
            case Redeemers.Array(redeemers) =>
                // Write as array of redeemers
                w.writeIndexedSeq(redeemers)

            case Redeemers.Map(redeemers) =>
                // Write as map from keys to data+exunits
                w.writeMapHeader(redeemers.size)
                // Canonically, the map is sorted by keys, so we can use TreeMap
                TreeMap.from(redeemers).foreach { case ((tag, index), (data, exUnits)) =>
                    // Write key as [tag, index]
                    w.writeArrayHeader(2)
                    w.write(tag)
                    w.writeInt(index)

                    // Write value as [data, exUnits]
                    w.writeArrayHeader(2)
                    w.write(data)
                    w.write(exUnits)
                }
                w

    /** CBOR decoder for Redeemers, as the ledger decodes them at the protocol version (`decCBOR` of
      * `RedeemersRaw` in Alonzo/TxWits.hs):
      *
      *   - below protocol version 9 only the array form decodes;
      *   - from 9 the map form decodes too, of a definite or an indefinite length, and neither form
      *     may be empty. A key repeated in the map keeps its last value;
      *   - from 12 only the map form decodes, and a repeated key fails.
      *
      * A key repeated in the array keeps its last entry, as the ledger reads the array into a map.
      * An empty array, which the ledger accepts below 9, fails as well: [[Redeemers]] has no empty
      * value.
      */
    given decoder(using pv: ProtocolVersion): Decoder[Redeemers] = Decoder { r =>
        if r.hasMapHeader || r.hasMapStart then
            if pv < ProtocolVersion.conwayPV then
                r.validationFailure(
                  "Redeemers in the map form decode only from protocol version 9"
                )
            val distinct = pv >= ProtocolVersion.dijkstraPV
            var map = immutable.VectorMap.empty[(RedeemerTag, Int), (Data, ExUnits)]
            LedgerMap.readEntries(r) {
                val key = r.read[(RedeemerTag, Int)]()
                if distinct && map.contains(key) then r.validationFailure(s"Repeated redeemer $key")
                map = map.updated(key, r.read[(Data, ExUnits)]())
            }
            if map.isEmpty then r.validationFailure("Expected redeemers map to be non-empty")
            Redeemers.Map(map)
        else if pv >= ProtocolVersion.dijkstraPV then
            r.validationFailure("List encoding of redeemers not supported starting with PV 12")
        else if r.hasArrayHeader || r.hasArrayStart then
            val all = r.read[IndexedSeq[Redeemer]]()
            // The ledger reads the list into a map (`Map.fromList`): the last entry of a key wins
            val last = all.iterator.zipWithIndex.map((e, i) => (e.tag, e.index) -> i).toMap
            val redeemers = all.zipWithIndex.collect {
                case (e, i) if last((e.tag, e.index)) == i => e
            }
            if redeemers.isEmpty then
                if pv >= ProtocolVersion.conwayPV then
                    r.validationFailure("Empty list found, expected non-empty")
                else
                    r.validationFailure(
                      "An empty list of redeemers, which the ledger accepts below protocol " +
                          "version 9, has no Redeemers value"
                    )
            Redeemers.Array(redeemers)
        else r.validationFailure("Expected Array or Map for Redeemers")
    }

    /** The given decoder of Scalus 1.5, kept under its name for compiled code. It reads at protocol
      * version 9.
      */
    @deprecated("use Redeemers.decoder, which takes the protocol version", "1.5.0")
    object given_Decoder_Redeemers extends Decoder[Redeemers]:
        def read(r: Reader): Redeemers = decoder(using ProtocolVersion.conwayPV).read(r)

    /** Pretty prints Redeemers as a list */
    given Pretty[Redeemers] with
        def pretty(a: Redeemers, style: Style): Doc =
            val items = a.toSeq.map(Pretty[Redeemer].pretty(_, style))
            fill(comma + line, items.toList).tightBracketBy(char('['), char(']')).grouped
