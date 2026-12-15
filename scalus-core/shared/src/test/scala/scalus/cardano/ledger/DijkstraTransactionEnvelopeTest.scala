package scalus.cardano.ledger

import org.scalatest.funsuite.AnyFunSuite
import scalus.serialization.cbor.Cbor
import scalus.uplc.builtin.ByteString

import scala.util.Try

/** The envelope of a transaction from protocol version 12 (Dijkstra). A submitted transaction is
  * `[body, witnesses, auxiliary data / nil]`, or `[body, witnesses, true, auxiliary data / nil]`;
  * `false` in that position fails (`decodeDijkstraTopTxInMempool`). A transaction of a block body
  * has its flag last, `[body, witnesses, auxiliary data / nil, isValid]`, and it may be `false`
  * (`decodeDijkstraTopTxInBlock`).
  *
  * The envelopes are those of `goldenIsPhase2ValidFlag` and `goldenBlockTransaction` in the
  * Dijkstra era's `Binary/Golden.hs` of cardano-ledger. Their body has one input where upstream's
  * has none: an empty input set decodes only from step 3 of the plan.
  */
class DijkstraTransactionEnvelopeTest extends AnyFunSuite {
    private val v11 = ProtocolVersion.vanRossemPV
    private val v12 = ProtocolVersion.dijkstraPV

    private val input = TransactionInput(TransactionHash.fromHex("33" * 32), 0)
    private val body: Array[Byte] =
        Cbor.encode(TransactionBody(TaggedSortedSet(input), IndexedSeq.empty, Coin(0)))
    private val emptyWitnesses: Array[Byte] = Array(0xa0.toByte) // {}
    private val cborTrue: Array[Byte] = Array(0xf5.toByte)
    private val cborFalse: Array[Byte] = Array(0xf4.toByte)
    private val cborNull: Array[Byte] = Array(0xf6.toByte)
    private val auxiliaryData: Array[Byte] =
        Cbor.encode[AuxiliaryData](AuxiliaryData.Metadata(Map(Word64(1) -> Metadatum.Int(2))))

    /** A definite-length array of `items` */
    private def array(items: Array[Byte]*): Array[Byte] =
        items.foldLeft(Array((0x80 + items.size).toByte))(_ ++ _)

    /** An indefinite-length array of `items` */
    private def indefinite(items: Array[Byte]*): Array[Byte] =
        items.foldLeft(Array(0x9f.toByte))(_ ++ _) ++ Array(0xff.toByte)

    private def hex(bytes: Array[Byte]): String = ByteString.unsafeFromArray(bytes).toHex

    private def decode(bytes: Array[Byte], pv: ProtocolVersion): Try[Transaction] =
        Try(Transaction.fromCbor(bytes)(using pv))

    private def decodeBlock(bytes: Array[Byte], pv: ProtocolVersion): Try[Transaction] =
        Try(Transaction.fromBlockCbor(bytes, pv))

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

    // ==================== submitted transactions ====================

    test("a submitted transaction without the flag decodes at 12, valid, with its bytes") {
        val bytes = array(body, emptyWitnesses, cborNull)
        val tx = decode(bytes, v12).get
        assert(tx.isValid)
        assert(hex(tx.toCbor) == hex(bytes))
    }

    test("a submitted transaction with the flag true decodes at 12, with its bytes") {
        val bytes = array(body, emptyWitnesses, cborTrue, cborNull)
        val tx = decode(bytes, v12).get
        assert(tx.isValid)
        assert(hex(tx.toCbor) == hex(bytes))
    }

    test("a submitted transaction with the flag false fails at 12 and decodes at 11") {
        val bytes = array(body, emptyWitnesses, cborFalse, cborNull)
        assertRejected(decode(bytes, v12), "Value `false` not allowed for `isPhase2Valid`")
        assert(!decode(bytes, v11).get.isValid)
    }

    // ==================== transactions of a block ====================

    test("a transaction of a block decodes with its flag last, true or false") {
        for isValid <- Seq(true, false) do
            val flag = if isValid then cborTrue else cborFalse
            val tx = decodeBlock(array(body, emptyWitnesses, cborNull, flag), v12).get
            assert(tx.isValid == isValid)
            assert(hex(tx.body.raw) == hex(body))
            assert(tx.auxiliaryData.isEmpty)
    }

    test("a transaction of a block encodes as a submitted one, which decodes again") {
        val tx = decodeBlock(array(body, emptyWitnesses, auxiliaryData, cborTrue), v12).get
        val submitted = array(body, emptyWitnesses, cborTrue, auxiliaryData)
        assert(hex(tx.toCbor) == hex(submitted))
        val again = decode(tx.toCbor, v12).get
        assert(again == tx)
        assert(again.id == tx.id)
        assert(hex(again.auxiliaryData.get.raw) == hex(auxiliaryData))
    }

    test("an invalid transaction of a block encodes with its flag false, as before 12") {
        val tx = decodeBlock(array(body, emptyWitnesses, cborNull, cborFalse), v12).get
        val submitted = array(body, emptyWitnesses, cborFalse, cborNull)
        assert(hex(tx.toCbor) == hex(submitted))
        assertRejected(decode(tx.toCbor, v12), "Value `false` not allowed for `isPhase2Valid`")
    }

    test("a transaction of a block decodes from an indefinite-length array") {
        val tx = decodeBlock(indefinite(body, emptyWitnesses, cborNull, cborTrue), v12).get
        assert(tx.isValid)
        assert(hex(tx.toCbor) == hex(array(body, emptyWitnesses, cborTrue, cborNull)))
    }

    test("a transaction of a block fails with the flag before the auxiliary data, or without it") {
        assert(decodeBlock(array(body, emptyWitnesses, cborTrue, cborNull), v12).isFailure)
        assert(decodeBlock(array(body, emptyWitnesses, cborNull), v12).isFailure)
    }

    test("a transaction of a block fails below protocol version 12") {
        assertRejected(
          decodeBlock(array(body, emptyWitnesses, cborNull, cborTrue), v11),
          "only from protocol version 12"
        )
    }
}
