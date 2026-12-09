package scalus.cardano.ledger

import io.bullet.borer.{Cbor, Encoder, Tag, Writer}
import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.ledger.TransactionWitnessSet.given
import scalus.uplc.builtin.{ByteString, Data}

import scala.annotation.nowarn
import scala.deriving.Mirror
import scala.util.Try

/** The witness set and the auxiliary data at protocol version 12 (Dijkstra): V4 scripts under key 8
  * of the witness set and key 5 of the auxiliary data, and the rules by which the ledger decodes
  * both (`AlonzoTxWitsRaw` in Alonzo/TxWits.hs, `AlonzoTxAuxDataRaw` in Alonzo/TxAuxData.hs). The
  * duplicate fixtures are those of the Dijkstra era's `Binary/Golden.hs` in cardano-ledger.
  */
class DijkstraWitnessSetTest extends AnyFunSuite {
    private val v8 = ProtocolVersion.valentinePV
    private val v9 = ProtocolVersion.conwayPV
    private val v11 = ProtocolVersion.vanRossemPV
    private val v12 = ProtocolVersion.dijkstraPV

    private def decodeWitnessSet(bytes: Array[Byte], pv: ProtocolVersion) = {
        given OriginalCborByteArray = OriginalCborByteArray(bytes)
        given ProtocolVersion = pv
        Cbor.decode(bytes).to[TransactionWitnessSet].valueTry
    }

    private def decodeAuxiliaryData(bytes: Array[Byte], pv: ProtocolVersion) = {
        given ProtocolVersion = pv
        Cbor.decode(bytes).to[AuxiliaryData].valueTry
    }

    private def encode[A: Encoder](a: A): Array[Byte] = Cbor.encode(a).toByteArray

    /** Writes CBOR by hand, so that a test can repeat what a Scala `Set` or `Map` would merge. */
    private final class Raw(val write: Writer => Unit)
    private given Encoder[Raw] = (w, raw) => { raw.write(w); w }
    private def cbor(write: Writer => Unit): Array[Byte] = encode(Raw(write))

    private def cborArray(items: (Writer => Unit)*): Writer => Unit = { w =>
        w.writeArrayOpen(items.size)
        items.foreach(_(w))
        w.writeArrayClose()
    }
    private def cborSet(items: (Writer => Unit)*): Writer => Unit = { w =>
        w.writeTag(Tag.Other(258))
        cborArray(items*)(w)
    }
    private def cborMap(entries: (Writer => Unit, Writer => Unit)*): Writer => Unit = { w =>
        w.writeMapOpen(entries.size)
        entries.foreach((k, v) => { k(w); v(w) })
        w.writeMapClose()
    }
    private def indefiniteMap(entries: (Writer => Unit, Writer => Unit)*): Writer => Unit = { w =>
        w.writeMapStart()
        entries.foreach((k, v) => { k(w); v(w) })
        w.writeBreak()
    }
    private def value[A: Encoder](a: A): Writer => Unit = _.write(a)

    /** Asserts that decoding failed, and that `reason` is among the messages of the failure. */
    private def assertRejected(result: Try[?], reason: String): Unit = {
        assert(result.isFailure, s"decoded: $result")
        val messages = Iterator
            .iterate(result.failed.get)(_.getCause)
            .takeWhile(_ != null)
            .map(e => String.valueOf(e.getMessage))
            .toList
        assert(messages.exists(_.contains(reason)), messages)
    }

    // The bytes of a Plutus script: decoding does not look inside them
    private val plutus = ByteString.fromHex("4e4d01000033222220051200120011")
    private val v4Script = Script.PlutusV4(plutus)

    private val vkeyWitness = VKeyWitness(ByteString.fill(32, 1), ByteString.fill(64, 2))
    private def bootstrapWitness(signature: Byte) =
        BootstrapWitness(
          ByteString.fill(32, 1),
          ByteString.fill(64, signature),
          ByteString.fill(32, 0),
          ByteString.empty
        )

    // ==================== key 8 ====================

    test("a V4-only witness set round-trips at protocol version 12, and its script is found") {
        val witnessSet = TransactionWitnessSet(Seq(v4Script), None, Set.empty, Seq.empty)
        val bytes = encode(witnessSet)
        val decoded = decodeWitnessSet(bytes, v12).get
        assert(decoded == witnessSet)
        assert(encode(decoded).sameElements(bytes))
        assert(decoded.plutusV4Scripts.toMap == Map(v4Script.scriptHash -> v4Script))
        assert(decoded.scriptsByHash == Map(v4Script.scriptHash -> v4Script))
        assert(decoded.plutusScriptsByHash == Map(v4Script.scriptHash -> v4Script))
        assert(!decoded.isEmpty)
    }

    test("key 8 fails below protocol version 12") {
        val bytes = encode(TransactionWitnessSet(plutusV4Scripts = TaggedSortedStrictMap(v4Script)))
        assertRejected(decodeWitnessSet(bytes, v11), "Unknown key 8")
    }

    test("a key the witness set does not have fails at every protocol version") {
        val bytes = cbor(cborMap(value(9) -> value(0)))
        for pv <- Seq(v8, v9, v11, v12) do
            assertRejected(decodeWitnessSet(bytes, pv), "Unknown key 9")
    }

    test("a repeated key fails, and a map of indefinite length decodes") {
        val witnesses = cborSet(value(vkeyWitness))
        val repeated = cbor(cborMap(value(0) -> witnesses, value(0) -> witnesses))
        for pv <- Seq(v9, v12) do assertRejected(decodeWitnessSet(repeated, pv), "Repeated key 0")
        val indefinite = cbor(indefiniteMap(value(0) -> witnesses))
        for pv <- Seq(v9, v12) do
            assert(decodeWitnessSet(indefinite, pv).get.vkeyWitnesses.toSet == Set(vkeyWitness))
    }

    test("from protocol version 9 an empty Plutus-script map and an empty redeemers map fail") {
        val emptyScripts =
            for key <- Seq(3, 6, 7) yield key -> cbor(cborMap(value(key) -> cborSet()))
        for (key, bytes) <- emptyScripts do
            assertRejected(decodeWitnessSet(bytes, v9), "non-empty")
            // V3 scripts, key 7, come with protocol version 9
            if key != 7 then assert(decodeWitnessSet(bytes, v8).isSuccess, s"key $key at version 8")
        assertRejected(decodeWitnessSet(cbor(cborMap(value(8) -> cborSet())), v12), "non-empty")
        val emptyMap = cbor(cborMap(value(5) -> cborMap()))
        for pv <- Seq(v9, v12) do
            assertRejected(decodeWitnessSet(emptyMap, pv), "Expected redeemers map to be non-empty")
        val emptyArray = cbor(cborMap(value(5) -> cborArray()))
        assertRejected(decodeWitnessSet(emptyArray, v9), "Empty list found, expected non-empty")
    }

    // ==================== duplicates, from Binary/Golden.hs ====================

    private val nativeScript = cborArray(value(1), cborArray()) // all of nothing
    private val redeemer = cborArray(value(0), value(10)) -> cborArray(
      value(20),
      cborArray(value(30), value(40))
    )

    /** The fixtures that fail at protocol version 12 and decode at 11, keeping one element */
    private val lenientBefore12 = Seq(
      "vkey witnesses" -> cbor(
        cborMap(value(0) -> cborSet(value(vkeyWitness), value(vkeyWitness)))
      ),
      "bootstrap witnesses" -> cbor(
        cborMap(value(2) -> cborSet(value(bootstrapWitness(2)), value(bootstrapWitness(2))))
      ),
      "native scripts" -> cbor(cborMap(value(1) -> cborSet(nativeScript, nativeScript))),
      "Plutus data" -> cbor(cborMap(value(4) -> cborSet(value(0), value(0)))),
      "redeemers" -> cbor(cborMap(value(5) -> cborMap(redeemer, redeemer)))
    )

    for (name, bytes) <- lenientBefore12 do
        test(s"repeated $name fail at protocol version 12 and decode at 11") {
            assert(decodeWitnessSet(bytes, v12).isFailure)
            val decoded = decodeWitnessSet(bytes, v11).get
            val count = name match
                case "vkey witnesses"      => decoded.vkeyWitnesses.toSet.size
                case "bootstrap witnesses" => decoded.bootstrapWitnesses.toSet.size
                case "native scripts"      => decoded.nativeScripts.toMap.size
                case "Plutus data"         => decoded.plutusData.value.toMap.size
                case _                     => decoded.redeemers.get.value.toSeq.size
            assert(count == 1)
        }

    test("the messages of the repeated elements are those of the ledger") {
        val messages = Map(
          "vkey witnesses" -> "does not match the total count that was decoded: 2",
          "bootstrap witnesses" -> "does not match the total count that was decoded: 2",
          "native scripts" -> "Duplicates found, expected no duplicates",
          "Plutus data" -> "Duplicates found, expected no duplicates",
          "redeemers" -> "Repeated redeemer"
        )
        for (name, bytes) <- lenientBefore12 do
            assertRejected(decodeWitnessSet(bytes, v12), messages(name))
    }

    test("redeemers in the array form fail from protocol version 12 and decode at 11") {
        val spend = cborArray(value(0), value(10), value(20), cborArray(value(30), value(40)))
        val definite = cbor(cborMap(value(5) -> cborArray(spend)))
        val indefinite = cbor(cborMap(value(5) -> { (w: Writer) =>
            w.writeArrayStart()
            spend(w)
            w.writeBreak()
        }))
        for bytes <- Seq(definite, indefinite) do
            assert(decodeWitnessSet(bytes, v11).get.redeemers.get.value.toSeq.size == 1)
            assertRejected(
              decodeWitnessSet(bytes, v12),
              "List encoding of redeemers not supported starting with PV 12"
            )
        // The map form still decodes at 12
        assert(decodeWitnessSet(cbor(cborMap(value(5) -> cborMap(redeemer))), v12).isSuccess)
    }

    test("redeemers in the map form fail below protocol version 9, in the array form decode") {
        val map = cbor(cborMap(value(5) -> cborMap(redeemer)))
        assertRejected(
          decodeWitnessSet(map, v8),
          "Redeemers in the map form decode only from protocol version 9"
        )
        assert(decodeWitnessSet(map, v9).isSuccess)
        val array = cbor(
          cborMap(
            value(5) -> cborArray(
              cborArray(value(0), value(10), value(20), cborArray(value(30), value(40)))
            )
          )
        )
        assert(decodeWitnessSet(array, v8).get.redeemers.get.value.toSeq.size == 1)
    }

    test("a redeemer repeated in the array form keeps its last entry below protocol version 12") {
        def spend(data: Int, units: Int) =
            cborArray(value(0), value(10), value(data), cborArray(value(units), value(units)))
        val bytes = cbor(cborMap(value(5) -> cborArray(spend(20, 1), spend(21, 5))))
        for pv <- Seq(v8, v11) do
            val redeemers = decodeWitnessSet(bytes, pv).get.redeemers.get.value
            assert(
              redeemers.toSeq == Seq(Redeemer(RedeemerTag.Spend, 10, Data.I(21), ExUnits(5, 5)))
            )
            assert(redeemers.totalExUnits == ExUnits(5, 5))
    }

    test("the given decoder of Redeemers in Scalus 1.5 reads at protocol version 9") {
        val repeated = cbor(cborMap(redeemer, redeemer))
        val array =
            cbor(
              cborArray(cborArray(value(0), value(10), value(20), cborArray(value(30), value(40))))
            )
        // The test reads with the deprecated given of Scalus 1.5 on purpose
        @nowarn("msg=use Redeemers.decoder")
        val old = Redeemers.given_Decoder_Redeemers
        assert(Cbor.decode(repeated).to[Redeemers](using old).value.toSeq.size == 1)
        assert(Cbor.decode(array).to[Redeemers](using old).value.toSeq.size == 1)
    }

    test("two bootstrap witnesses of one key repeat at protocol version 12, whatever they sign") {
        val bytes =
            cbor(
              cborMap(value(2) -> cborSet(value(bootstrapWitness(2)), value(bootstrapWitness(3))))
            )
        assertRejected(decodeWitnessSet(bytes, v12), "does not match the total count")
    }

    test("repeated V1 to V3 scripts fail from protocol version 9, and repeated V4 scripts at 12") {
        for key <- Seq(3, 6, 7) do
            val bytes = cbor(cborMap(value(key) -> cborSet(value(plutus), value(plutus))))
            for pv <- Seq(v11, v12) do
                assertRejected(decodeWitnessSet(bytes, pv), "does not match the total count")
        val v4 = cbor(cborMap(value(8) -> cborSet(value(plutus), value(plutus))))
        assertRejected(decodeWitnessSet(v4, v12), "does not match the total count")
        assertRejected(decodeWitnessSet(v4, v11), "Unknown key 8")
    }

    // ==================== the witness set of Scalus 1.5 ====================

    test("the constructor, apply and copy of Scalus 1.5 keep working, and copy keeps V4 scripts") {
        val e = TransactionWitnessSet.empty
        // The test calls the deprecated constructor and apply of Scalus 1.5 on purpose
        @nowarn("msg=use (the constructor|apply) with plutusV4Scripts")
        val built = Seq(
          new TransactionWitnessSet(
            e.vkeyWitnesses,
            e.nativeScripts,
            e.bootstrapWitnesses,
            e.plutusV1Scripts,
            e.plutusData,
            e.redeemers,
            e.plutusV2Scripts,
            e.plutusV3Scripts
          ),
          TransactionWitnessSet(
            e.vkeyWitnesses,
            e.nativeScripts,
            e.bootstrapWitnesses,
            e.plutusV1Scripts,
            e.plutusData,
            e.redeemers,
            e.plutusV2Scripts,
            e.plutusV3Scripts
          )
        )
        assert(built.forall(_ == e))
        val withV4 = TransactionWitnessSet(plutusV4Scripts = TaggedSortedStrictMap(v4Script))
        val script = Script.PlutusV3(plutus)
        // The test calls the deprecated copy of Scalus 1.5 on purpose
        @nowarn("msg=use copy with named arguments")
        val copied = withV4.copy(
          e.vkeyWitnesses,
          e.nativeScripts,
          e.bootstrapWitnesses,
          e.plutusV1Scripts,
          e.plutusData,
          e.redeemers,
          e.plutusV2Scripts,
          TaggedSortedStrictMap[ScriptHash, Script.PlutusV3](script)
        )
        assert(copied.plutusV4Scripts == withV4.plutusV4Scripts)
        assert(copied.plutusV3Scripts.toMap == Map(script.scriptHash -> script))
    }

    test("fromProduct takes the 8 fields of Scalus 1.5 as well as the 9 of today") {
        val mirror = summon[Mirror.ProductOf[TransactionWitnessSet]]
        val withV4 = TransactionWitnessSet(plutusV4Scripts = TaggedSortedStrictMap(v4Script))
        assert(mirror.fromProduct(withV4) == withV4)
        val old = Tuple.fromArray(withV4.productIterator.take(8).toArray[Any])
        assert(mirror.fromProduct(old) == TransactionWitnessSet.empty)
    }

    test("the Plutus scripts of a language fail below the protocol version that introduced it") {
        val v6 = ProtocolVersion(6, 0)
        val v7 = ProtocolVersion.vasilPV
        val scripts = cborArray(value(plutus))
        val v2 = cbor(cborMap(value(6) -> scripts))
        assertRejected(
          decodeWitnessSet(v2, v6),
          "PlutusV2 is not supported until protocol version 7"
        )
        assert(
          decodeWitnessSet(v2, v7).get.scriptsByHash.keySet == Set(
            Script.PlutusV2(plutus).scriptHash
          )
        )
        val v3 = cbor(cborMap(value(7) -> scripts))
        assertRejected(
          decodeWitnessSet(v3, v8),
          "PlutusV3 is not supported until protocol version 9"
        )
        assert(
          decodeWitnessSet(v3, v9).get.scriptsByHash.keySet == Set(
            Script.PlutusV3(plutus).scriptHash
          )
        )
    }

    // ==================== auxiliary data, key 5 ====================

    test("auxiliary data with a V4 script round-trips at protocol version 12; key 5 fails at 11") {
        val auxiliaryData: AuxiliaryData =
            AuxiliaryData.AlonzoFormat(plutusV4Scripts = IndexedSeq(plutus))
        val bytes = encode(auxiliaryData)
        val decoded = decodeAuxiliaryData(bytes, v12).get
        assert(decoded == auxiliaryData)
        assert(encode(decoded).sameElements(bytes))
        assert(decoded.getPlutusV4Scripts == IndexedSeq(plutus))
        assert(decoded.getPlutusScripts == IndexedSeq(plutus))
        assert(decoded.getAllScripts == IndexedSeq(plutus))
        assertRejected(
          decodeAuxiliaryData(bytes, v11),
          "PlutusV4 is not supported until protocol version 12"
        )
    }

    test("auxiliary data: an unknown key or a repeated key fails; an indefinite map decodes") {
        def alonzo(write: Writer => Unit): Array[Byte] = cbor { w =>
            w.writeTag(Tag.Other(259))
            write(w)
        }
        val unknown = alonzo(cborMap(value(6) -> cborArray()))
        for pv <- Seq(v9, v12) do assertRejected(decodeAuxiliaryData(unknown, pv), "Unknown key 6")
        val scripts = cborArray(value(plutus))
        val repeated = alonzo(cborMap(value(4) -> scripts, value(4) -> scripts))
        for pv <- Seq(v9, v12) do
            assertRejected(decodeAuxiliaryData(repeated, pv), "Repeated key 4")
        val indefinite = alonzo(indefiniteMap(value(4) -> scripts))
        assert(
          decodeAuxiliaryData(indefinite, v9).get ==
              AuxiliaryData.AlonzoFormat(plutusV3Scripts = IndexedSeq(plutus))
        )
    }

    test("auxiliary data: a repeated metadata label fails from protocol version 9, in every form") {
        val labels = cborMap(value(674) -> value("a"), value(674) -> value("b"))
        val metadata = cbor(labels)
        val withScripts = cbor(cborArray(labels, cborArray()))
        val alonzo = cbor { w =>
            w.writeTag(Tag.Other(259))
            cborMap(value(0) -> labels)(w)
        }
        for bytes <- Seq(metadata, withScripts, alonzo) do
            assertRejected(decodeAuxiliaryData(bytes, v9), "Repeated map key")
            assert(
              decodeAuxiliaryData(bytes, v8).get.getMetadata.values.toSeq ==
                  Seq(Metadatum.Text("b"))
            )
    }

    test("auxiliary data in the array form may have an indefinite length") {
        def indefinite(items: (Writer => Unit)*): Array[Byte] = cbor { w =>
            w.writeArrayStart()
            items.foreach(_(w))
            w.writeBreak()
        }
        assert(
          decodeAuxiliaryData(indefinite(cborMap(), cborArray()), v9).get ==
              AuxiliaryData.MetadataWithScripts(Map.empty, IndexedSeq.empty)
        )
        assertRejected(
          decodeAuxiliaryData(indefinite(cborMap(), cborArray(), cborArray()), v9),
          "Expected 2 elements for MetadataWithScripts"
        )
    }

    test("the given decoder of Scalus 1.5 reads at protocol version 9") {
        val v3 =
            encode[AuxiliaryData](AuxiliaryData.AlonzoFormat(plutusV3Scripts = IndexedSeq(plutus)))
        val v4 =
            encode[AuxiliaryData](AuxiliaryData.AlonzoFormat(plutusV4Scripts = IndexedSeq(plutus)))
        // The test reads with the deprecated given of Scalus 1.5 on purpose
        @nowarn("msg=use AuxiliaryData.decoder")
        val old = AuxiliaryData.given_Decoder_AuxiliaryData
        assert(Cbor.decode(v3).to[AuxiliaryData](using old).valueTry.isSuccess)
        assert(Cbor.decode(v4).to[AuxiliaryData](using old).valueTry.isFailure)
    }
}
