package scalus.cardano.ledger

import io.bullet.borer.*
import org.typelevel.paiges.Doc
import scalus.json.Json
import scalus.serialization.cbor.NestedCbor
import scalus.uplc.builtin.{platform, ByteString}
import scalus.utils.Pretty.{ctr, inParens, lit}
import scalus.utils.{Pretty, Style}

import scala.annotation.tailrec

// SlotNo wrapped value
type SlotNo = Long

/** ValidityInterval is a half-open interval: closed on bottom, open on top.
  *
  * [[None]] on bottom is negative infinity, [[None]] on top is positive infinity
  */
case class ValidityInterval(
    invalidBefore: Option[SlotNo],
    invalidHereafter: Option[SlotNo]
)

/** Cardano Timelock script
  *
  * Timelock scripts are used to enforce time-based constraints on transactions. Implemented
  * according to "A Formal Specification of the Cardano Ledger with a Native Multi-Asset
  * Implementation" specification.
  *
  * @see
  *   [evalTimelock](https://github.com/IntersectMBO/cardano-ledger/blob/d428f5bfcf60c9e0d9503f097175e61c968fefb9/eras/allegra/impl/src/Cardano/Ledger/Allegra/Scripts.hs#L346)
  */
enum Timelock:
    case Signature(keyHash: AddrKeyHash)
    case AllOf(scripts: IndexedSeq[Timelock])
    case AnyOf(scripts: IndexedSeq[Timelock])
    case MOf(m: Int, scripts: IndexedSeq[Timelock])
    case TimeStart(lockStart: SlotNo)
    case TimeExpire(lockExpire: SlotNo)

    /** Holds when `credential` is one of the guards of the transaction (`script_require_guard`,
      * Dijkstra, protocol version 12). It decodes only from protocol version 12.
      */
    case RequireGuard(credential: Credential)

    @transient lazy val scriptHash: ScriptHash = Hash(
      platform.blake2b_224(
        ByteString.unsafeFromArray(0 +: Cbor.encode(this).toByteArray)
      )
    )

    // String representation of Timelock
    lazy val show: String = this match
        case Timelock.TimeStart(i)  => s"(Start >= $i)"
        case Timelock.TimeExpire(i) => s"(Expire < $i)"
        case Timelock.AllOf(xs) =>
            val inner = xs.map(_.show).mkString(" ")
            s"(AllOf $inner)"
        case Timelock.AnyOf(xs) =>
            val inner = xs.map(_.show).mkString(" ")
            s"(AnyOf $inner)"
        case Timelock.MOf(m, xs) =>
            val inner = xs.map(_.show).mkString(" ")
            s"(MOf $m $inner)"
        case Timelock.Signature(hash)          => s"(Signature $hash)"
        case Timelock.RequireGuard(credential) => s"(Guard $credential)"

    /** Evaluates a Timelock script against a set of validator keys and a validity interval, as in a
      * transaction without guards: a [[Timelock.RequireGuard]] does not hold.
      *
      * @param validatorKeys
      *   Set of validator key hashes
      * @param interval
      *   The transaction validity interval
      * @return
      *   true if the script evaluates to true, false otherwise
      */
    def evaluate(
        validatorKeys: Set[AddrKeyHash],
        interval: ValidityInterval
    ): Boolean = evaluate(validatorKeys, interval, Set.empty)

    /** Evaluates a Timelock script as [[evaluate]] of two arguments, in a transaction with `guards`
      * (`evalDijkstraNativeScript` in Dijkstra/Scripts.hs).
      *
      * @param validatorKeys
      *   Set of validator key hashes
      * @param interval
      *   The transaction validity interval
      * @param guards
      *   The guards of the transaction, key 14 of its body: a [[Timelock.RequireGuard]] holds when
      *   its credential is one of them. Below protocol version 12 it must be empty.
      * @return
      *   true if the script evaluates to true, false otherwise
      */
    def evaluate(
        validatorKeys: Set[AddrKeyHash],
        interval: ValidityInterval,
        guards: Set[Credential]
    ): Boolean = {
        this match
            case Timelock.Signature(keyHash) =>
                validatorKeys.contains(keyHash)

            case Timelock.AllOf(scripts) =>
                scripts.forall(s => s.evaluate(validatorKeys, interval, guards))

            case Timelock.AnyOf(scripts) =>
                scripts.exists(s => s.evaluate(validatorKeys, interval, guards))

            case Timelock.MOf(m, scripts) =>
                // Using a recursive approach to validate M of N scripts
                @tailrec
                def isValidMOf(n: Int, remaining: Seq[Timelock]): Boolean =
                    if n <= 0 then true
                    else
                        remaining match
                            case Seq() => false
                            case Seq(script, tail*) =>
                                if script.evaluate(validatorKeys, interval, guards) then
                                    isValidMOf(n - 1, tail)
                                else isValidMOf(n, tail)

                isValidMOf(m, scripts)

            case Timelock.TimeStart(lockStart) =>
                Timelock.lteNegInfty(lockStart, interval.invalidBefore)

            case Timelock.TimeExpire(lockExpire) =>
                Timelock.ltePosInfty(interval.invalidHereafter, lockExpire)

            case Timelock.RequireGuard(credential) => guards.contains(credential)
    }

    def toCbor: Array[Byte] = Cbor.encode(this).toByteArray

// Companion object with factory methods
object Timelock:
    /** Timelock encoder, based on the Haskell code, which uses sum types with tags.
      *
      * It does not recurse over the scripts of `AllOf`, `AnyOf` and `MOf`: it keeps the lists of
      * scripts it has opened on the heap (`NestedCbor.writeNested`), so how deep it writes does not
      * depend on the stack of the thread that writes. A list of scripts is written as borer writes
      * an `IndexedSeq`.
      */
    given Encoder[Timelock] = Encoder((w, value) => NestedCbor.writeNested(w, value)(head(w, _)))

    /** Writes `script` without the scripts it holds, and returns those, or null. */
    private def head(w: Writer, script: Timelock): NestedCbor.Held[Timelock] | Null = {
        // opens the list of `scripts`, which are written next
        def holding(scripts: IndexedSeq[Timelock]): NestedCbor.Held[Timelock] = {
            w.writeArrayOpen(scripts.size)
            NestedCbor.Held(scripts.iterator, true)
        }

        script match
            case Timelock.Signature(hash) =>
                w.writeArrayHeader(2)
                    .write(0) // Tag for Signature
                    .write(hash)
                null

            case Timelock.AllOf(scripts) =>
                w.writeArrayHeader(2)
                    .write(1) // Tag for AllOf
                holding(scripts)

            case Timelock.AnyOf(scripts) =>
                w.writeArrayHeader(2)
                    .write(2) // Tag for AnyOf
                holding(scripts)

            case Timelock.MOf(m, scripts) =>
                w.writeArrayHeader(3)
                    .write(3) // Tag for MOfN
                    .write(m)
                holding(scripts)

            case Timelock.TimeStart(slot) =>
                w.writeArrayHeader(2)
                    .write(4) // Tag for TimeStart
                    .write(slot)
                null

            case Timelock.TimeExpire(slot) =>
                w.writeArrayHeader(2)
                    .write(5) // Tag for TimeExpire
                    .write(slot)
                null

            case Timelock.RequireGuard(credential) =>
                w.writeArrayHeader(2)
                    .write(6) // Tag for RequireGuard
                    .write(credential)
                null
    }

    /** Reads a definite- or indefinite-length array, as `decodeRecordSum` in cardano-ledger. The
      * nested lists accept both too, as `decodeStrictSeq`. A definite-length array must hold
      * exactly the fields of its constructor, tag included: 3 for `MOf`, 2 for the others, as
      * `matchSize` checks.
      *
      * The decoder does not recurse over the scripts of `AllOf`, `AnyOf` and `MOf`: it keeps those
      * it has opened on the heap (`NestedCbor`), so how deep it reads does not depend on the stack
      * of the thread that reads. It reads at most
      * [[scalus.serialization.cbor.Cbor.maxMetadataAndScriptNestingLevels]] levels of arrays: a
      * deeper script fails to decode.
      *
      * [[Timelock.RequireGuard]], tag 6, decodes only from protocol version 12, as the Dijkstra
      * native script; below 12 tag 6 fails, as in the `Timelock` of Allegra to Conway.
      */
    given decoder(using ProtocolVersion): Decoder[Timelock] = Decoder(readTimelock(_))

    /** The given decoder of Scalus 1.5, kept under its name for compiled code. It reads at protocol
      * version 9.
      */
    @deprecated("use Timelock.decoder, which takes the protocol version", "1.5.0")
    def given_Decoder_Timelock: Decoder[Timelock] = decoder(using ProtocolVersion.conwayPV)

    private def readTimelock(r: Reader)(using ProtocolVersion): Timelock = {
        readScript(r, depth = 0) match
            case script: Timelock  => script
            case open: OpenScripts =>
                // each open script is two arrays deep: its own and its list's
                NestedCbor.readNested(open, r)(opened => readScript(r, depth = 2 * opened))
    }

    /** A script of scripts, `AllOf`, `AnyOf` or `MOf`, whose list of scripts is being read: the
      * size of its array, or -1 if indefinite; the script it makes of its list; the scripts read so
      * far; and how many are still to read, or -1 for an indefinite list.
      */
    private final class OpenScripts(
        size: Long,
        make: IndexedSeq[Timelock] => Timelock,
        private var remaining: Int
    ) extends NestedCbor.Open[Timelock] {
        // as borer reads an `IndexedSeq`
        private val scripts = IndexedSeq.newBuilder[Timelock]

        def isComplete(r: Reader): Boolean = NestedCbor.isEnd(r, remaining)

        def add(script: Timelock): Unit = {
            scripts += script
            if remaining > 0 then remaining -= 1
        }

        /** The script, once its list is read, with its array closed. */
        def close(r: Reader): Timelock = closed(r, size, make(scripts.result()))
    }

    /** Reads a script held in `depth` arrays that holds no other, or opens one that does. */
    private def readScript(r: Reader, depth: Int)(using
        pv: ProtocolVersion
    ): Timelock | OpenScripts = {
        NestedCbor.checkDepth(r, depth, "a native script")
        val size = if r.tryReadArrayStart() then -1L else r.readArrayHeader()
        def holding(make: IndexedSeq[Timelock] => Timelock): OpenScripts =
            openScripts(r, depth + 1, size, make)

        r.readInt() match {
            case 0 => // Signature
                LedgerStrings.requireDefinite(r)
                closed(r, size, Timelock.Signature(r.read[AddrKeyHash]()))

            case 1 => // AllOf
                holding(Timelock.AllOf(_))

            case 2 => // AnyOf
                holding(Timelock.AnyOf(_))

            case 3 => // MOfN
                val m = r.read[Int]()
                holding(Timelock.MOf(m, _))

            case 4 => // TimeStart
                closed(r, size, Timelock.TimeStart(r.read[SlotNo]()))

            case 5 => // TimeExpire
                closed(r, size, Timelock.TimeExpire(r.read[SlotNo]()))

            case 6 if pv >= ProtocolVersion.dijkstraPV => // RequireGuard
                closed(r, size, Timelock.RequireGuard(r.read[Credential]()))

            case tag =>
                r.validationFailure(s"Invalid Timelock tag: $tag")
        }
    }

    /** Opens the list of scripts, held in `depth` arrays, of a script whose array has `size`
      * fields, or -1 if indefinite. The list is read as borer reads an `IndexedSeq`, definite or
      * indefinite.
      */
    private def openScripts(
        r: Reader,
        depth: Int,
        size: Long,
        make: IndexedSeq[Timelock] => Timelock
    ): OpenScripts = {
        NestedCbor.checkDepth(r, depth, "a native script")
        if r.hasArrayHeader then
            OpenScripts(size, make, NestedCbor.definite(r, r.readArrayHeader(), "Iterable"))
        else if r.tryReadArrayStart() then OpenScripts(size, make, -1)
        else r.unexpectedDataItem(expected = "Array for deserializing an Iterable instance")
    }

    /** `script`, whose fields are read from an array of `size` fields, or -1 if indefinite: closes
      * the array, which must hold exactly the fields of the script's constructor.
      */
    private def closed(r: Reader, size: Long, script: Timelock): Timelock = {
        r.readArrayClose(size < 0, script)
        val expected = script match
            case _: Timelock.MOf => 3L
            case _               => 2L
        if size >= 0 && size != expected then
            r.validationFailure(s"Timelock array of size $size, expected $expected")
        else script
    }

    /** Reads a Timelock script from a CBOR encoded byte array, as the ledger reads one at
      * `protocolVersion`.
      *
      * @param cbor
      *   The CBOR encoded byte array
      * @return
      *   The Timelock script
      */
    def fromCbor(cbor: Array[Byte], protocolVersion: ProtocolVersion): Timelock =
        Cbor.decode(cbor).to[Timelock](using decoder(using protocolVersion)).value

    /** Reads a Timelock script from a CBOR encoded byte array, as at protocol version 9. */
    @deprecated("use fromCbor(cbor, protocolVersion)", "1.5.0")
    def fromCbor(cbor: Array[Byte]): Timelock = fromCbor(cbor, ProtocolVersion.conwayPV)

    // Helper method to check if a slot is in a validity interval
    def inInterval(slot: SlotNo, interval: ValidityInterval): Boolean =
        (interval.invalidBefore, interval.invalidHereafter) match
            case (None, None)              => true
            case (None, Some(top))         => slot < top
            case (Some(bottom), None)      => bottom <= slot
            case (Some(bottom), Some(top)) => bottom <= slot && slot < top

    /** Checks if less-than-equal comparison holds where Nothing is negative infinity
      * @return
      *   true if i <= j, false if i > j or j is SNothing
      */
    def lteNegInfty(i: SlotNo, j: Option[SlotNo]): Boolean = j match
        case None    => false // i > -∞
        case Some(j) => i <= j

    /** Checks if less-than-equal comparison holds where Nothing is positive infinity
      * @return
      *   true if i <= j, false if i > j or i is SNothing
      */
    def ltePosInfty(i: Option[SlotNo], j: SlotNo): Boolean = i match
        case None    => false // ∞ > j
        case Some(i) => i <= j

    /** ReadWriter for Timelock in Blockfrost JSON format.
      *
      * Blockfrost uses the following JSON format for native scripts:
      *   - sig: `{"type": "sig", "keyHash": "..."}`
      *   - all: `{"type": "all", "scripts": [...]}`
      *   - any: `{"type": "any", "scripts": [...]}`
      *   - atLeast: `{"type": "atLeast", "required": n, "scripts": [...]}`
      *   - after: `{"type": "after", "slot": n}`
      *   - before: `{"type": "before", "slot": n}`
      */
    given blockfrostReadWriter: upickle.default.ReadWriter[Timelock] = {
        import upickle.default.*
        given upickle.default.ReadWriter[Timelock] = blockfrostReadWriter

        readwriter[ujson.Value].bimap(
          {
              case Timelock.Signature(keyHash) =>
                  ujson.Obj("type" -> "sig", "keyHash" -> keyHash.toHex)
              case Timelock.AllOf(scripts) =>
                  ujson.Obj("type" -> "all", "scripts" -> ujson.Arr.from(scripts.map(writeJs)))
              case Timelock.AnyOf(scripts) =>
                  ujson.Obj("type" -> "any", "scripts" -> ujson.Arr.from(scripts.map(writeJs)))
              case Timelock.MOf(m, scripts) =>
                  ujson.Obj(
                    "type" -> "atLeast",
                    "required" -> m,
                    "scripts" -> ujson.Arr.from(scripts.map(writeJs))
                  )
              case Timelock.TimeStart(slot) =>
                  ujson.Obj("type" -> "after", "slot" -> slot)
              case Timelock.TimeExpire(slot) =>
                  ujson.Obj("type" -> "before", "slot" -> slot)
              case Timelock.RequireGuard(_) =>
                  throw IllegalArgumentException(
                    "Blockfrost JSON has no form for a RequireGuard native script"
                  )
          },
          json => {
              val scriptType = json("type").str
              scriptType match {
                  case "sig" =>
                      Timelock.Signature(Hash(ByteString.fromHex(json("keyHash").str)))
                  case "all" =>
                      Timelock.AllOf(json("scripts").arr.map(read[Timelock](_)).toIndexedSeq)
                  case "any" =>
                      Timelock.AnyOf(json("scripts").arr.map(read[Timelock](_)).toIndexedSeq)
                  case "atLeast" =>
                      Timelock.MOf(
                        json("required").num.toInt,
                        json("scripts").arr.map(read[Timelock](_)).toIndexedSeq
                      )
                  case "after" =>
                      Timelock.TimeStart(json("slot").num.toLong)
                  case "before" =>
                      Timelock.TimeExpire(json("slot").num.toLong)
                  case other =>
                      throw new RuntimeException(s"Unknown timelock script type: $other")
              }
          }
        )
    }

    /** Parses a Timelock script from Blockfrost JSON string.
      *
      * @param json
      *   the JSON string representing the script
      * @return
      *   the Timelock script
      */
    def fromBlockfrostJson(json: String): Timelock =
        upickle.default.read[Timelock](json)

    /** Parses a Timelock script from the JSON of Ogmios.
      *
      * Ogmios uses the following JSON format for native scripts:
      *   - signature: `{"clause": "signature", "from": "<key hash>"}`
      *   - all: `{"clause": "all", "from": [...]}`
      *   - any: `{"clause": "any", "from": [...]}`
      *   - some: `{"clause": "some", "atLeast": n, "from": [...]}`
      *   - after: `{"clause": "after", "slot": n}`
      *   - before: `{"clause": "before", "slot": n}`
      *
      * @throws IllegalArgumentException
      *   if a clause is unknown
      */
    def fromOgmiosJson(json: String): Timelock = readOgmios(Json.read(json))

    /** [[fromOgmiosJson]] for a JSON tree that the caller already parsed. */
    private[cardano] def readOgmios(clause: Json): Timelock = {
        def scripts = clause("from").arr.map(readOgmios).toIndexedSeq
        clause("clause").str match
            case "signature" => Signature(Hash(ByteString.fromHex(clause("from").str)))
            case "all"       => AllOf(scripts)
            case "any"       => AnyOf(scripts)
            case "some"      => MOf(clause("atLeast").num.toIntExact, scripts)
            case "before"    => TimeExpire(clause("slot").num.toLongExact)
            case "after"     => TimeStart(clause("slot").num.toLongExact)
            case other => throw IllegalArgumentException(s"unknown native script clause: $other")
    }

    import Doc.*

    /** Pretty prints Timelock scripts in a readable format */
    given Pretty[Timelock] with
        def pretty(a: Timelock, style: Style): Doc = a match
            case Timelock.TimeStart(slot) =>
                ctr("TimeStart", style) + inParens(lit(str(slot), style))
            case Timelock.TimeExpire(slot) =>
                ctr("TimeExpire", style) + inParens(lit(str(slot), style))
            case Timelock.AllOf(xs) =>
                val inner = fill(comma + space, xs.map(pretty(_, style)).toList)
                (ctr("AllOf", style) + inParens(inner)).grouped
            case Timelock.AnyOf(xs) =>
                val inner = fill(comma + space, xs.map(pretty(_, style)).toList)
                (ctr("AnyOf", style) + inParens(inner)).grouped
            case Timelock.MOf(m, xs) =>
                val scriptsDoc = fill(comma + space, xs.map(pretty(_, style)).toList)
                val inner = lit(str(m), style) + comma + space + scriptsDoc
                (ctr("MOf", style) + inParens(inner)).grouped
            case Timelock.Signature(hash) =>
                ctr("Signature", style) + inParens(Pretty[AddrKeyHash].pretty(hash, style))
            case Timelock.RequireGuard(credential) =>
                ctr("RequireGuard", style) + inParens(Pretty[Credential].pretty(credential, style))
