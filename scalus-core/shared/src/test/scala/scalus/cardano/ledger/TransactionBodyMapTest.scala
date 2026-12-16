package scalus.cardano.ledger

import io.bullet.borer.{Cbor, Encoder, Tag, Writer}
import org.scalatest.funsuite.AnyFunSuite
import scalus.uplc.builtin.ByteString

import scala.util.Try

/** The map of a transaction body decodes as the ledger's keyed decoder reads it (`decodeSparse` in
  * cardano-ledger-binary, Decoding/Coders.hs), at every protocol version: a definite or an
  * indefinite length, a repeated key fails, and so does a body without inputs, outputs or fee.
  *
  * The input set may be empty, as the CDDL's `set<transaction_input>`: the ledger rejects an empty
  * one in the UTXO rule, not when decoding. Upstream's Dijkstra fixtures (`Binary/Golden.hs`) have
  * such a body.
  */
class TransactionBodyMapTest extends AnyFunSuite {
    private val v7 = ProtocolVersion.vasilPV
    private val v8 = ProtocolVersion.valentinePV
    private val v9 = ProtocolVersion.conwayPV
    private val v11 = ProtocolVersion.vanRossemPV
    private val v12 = ProtocolVersion.dijkstraPV

    private def input(byte: String) =
        TransactionInput(TransactionHash.fromByteString(ByteString.fromHex(byte * 32)), 0)

    /** Writes CBOR by hand, so that a test can write what the encoder never writes. */
    private final class Raw(val write: Writer => Unit)
    private given Encoder[Raw] = (w, raw) => { raw.write(w); w }
    private def cbor(write: Writer => Unit): Array[Byte] = Cbor.encode(Raw(write)).toByteArray
    private def value[A: Encoder](a: A): Writer => Unit = _.write(a)

    private def cborArray(items: (Writer => Unit)*): Writer => Unit = { w =>
        w.writeArrayOpen(items.size)
        items.foreach(_(w))
        w.writeArrayClose()
    }
    private def tagged(items: (Writer => Unit)*): Writer => Unit =
        w => cborArray(items*)(w.writeTag(Tag.Other(258)))

    private val inputs = 0 -> cborArray(value(input("01")))
    private val outputs = 1 -> cborArray()
    private val fee = 2 -> value(Coin(0))

    /** A body of `fields`, in their order, as a map of a definite or an indefinite length */
    private def bodyBytes(fields: Seq[(Int, Writer => Unit)], indefinite: Boolean): Array[Byte] =
        cbor { w =>
            if indefinite then w.writeMapStart() else w.writeMapHeader(fields.size)
            fields.foreach((key, write) => write(w.writeInt(key)))
            if indefinite then w.writeBreak()
        }

    private def decode(bytes: Array[Byte], pv: ProtocolVersion): Try[TransactionBody] = {
        given OriginalCborByteArray = OriginalCborByteArray(bytes)
        given ProtocolVersion = pv
        Cbor.decode(bytes).to[TransactionBody].valueTry
    }

    private def body(pv: ProtocolVersion, indefinite: Boolean = false)(
        fields: (Int, Writer => Unit)*
    ): Try[TransactionBody] = decode(bodyBytes(fields, indefinite), pv)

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

    private def hex(bytes: Array[Byte]): String = ByteString.unsafeFromArray(bytes).toHex

    test("a body without inputs, outputs or fee fails to decode, naming the missing keys") {
        for pv <- Seq(v7, v9, v12) do
            assertRejected(body(pv)(outputs, fee), "TransactionBody has no inputs (key 0)")
            assertRejected(body(pv)(inputs, fee), "TransactionBody has no outputs (key 1)")
            assertRejected(body(pv)(inputs, outputs), "TransactionBody has no fee (key 2)")
            assertRejected(
              body(pv)(),
              "TransactionBody has no inputs (key 0), outputs (key 1), fee (key 2)"
            )
    }

    test("a repeated key fails at every protocol version, even with the same value") {
        for pv <- Seq(v7, v9, v12) do
            assertRejected(body(pv)(inputs, outputs, fee, fee), "Repeated key 2 in TransactionBody")
            assertRejected(
              body(pv)(inputs, outputs, fee, 3 -> value(10L), 3 -> value(10L)),
              "Repeated key 3 in TransactionBody"
            )
    }

    test("a body of an indefinite-length map decodes as the definite one, in any key order") {
        val fields = Seq(fee, 3 -> value(10L), inputs, outputs)
        for pv <- Seq(v7, v9, v12) do
            val expected = body(pv)(fields*).get
            assert(body(pv, indefinite = true)(fields*).get == expected)
            assert(expected.fee == Coin(0) && expected.ttl.contains(10L))
            assert(expected.inputs.toSeq == Seq(input("01")))
    }

    test("an empty input set decodes, with or without the set tag") {
        for pv <- Seq(v7, v9, v12) do
            assert(body(pv)(0 -> cborArray(), outputs, fee).get.inputs.toSeq.isEmpty)
            assert(body(pv)(0 -> tagged(), outputs, fee).get.inputs.toSeq.isEmpty)
    }

    test("a repeated input still fails from protocol version 9, and merges below it") {
        val twice = 0 -> cborArray(value(input("01")), value(input("01")))
        for pv <- Seq(v9, v12) do
            assertRejected(body(pv)(twice, outputs, fee), "does not match the total count")
        assert(body(v8)(twice, outputs, fee).get.inputs.toSeq == Seq(input("01")))
    }

    test("upstream's body without inputs decodes at 12 and re-encodes with the same bytes") {
        // {0: 258([]), 1: [], 2: 0}, the body of `goldenIsPhase2ValidFlag` in Binary/Golden.hs
        val bytes = ByteString.fromHex("a300d901028001800200").bytes
        val decoded = decode(bytes, v12).get
        assert(decoded == TransactionBody(TaggedSortedSet.empty, IndexedSeq.empty, Coin(0)))
        assert(hex(Cbor.encode(decoded).toByteArray) == hex(bytes))
    }

    test("empty proposal procedures fail from protocol version 9, and decode below it") {
        for pv <- Seq(v9, v12) do
            assertRejected(
              body(pv)(inputs, outputs, fee, 20 -> cborArray()),
              "Proposal procedures (key 20) must be non-empty"
            )
            assertRejected(
              body(pv)(inputs, outputs, fee, 20 -> tagged()),
              "Proposal procedures (key 20) must be non-empty"
            )
        assert(
          body(v8)(inputs, outputs, fee, 20 -> cborArray()).get.proposalProcedures.toSeq.isEmpty
        )
    }

    test("sub-transactions fail as not supported from 12, and as an unknown key below it") {
        // The body of upstream's `goldenSubTransactions`: one sub-transaction, whose body has no
        // inputs and no outputs
        val emptySet = tagged()
        val subTransaction = cborArray(
          w => {
              w.writeMapHeader(2)
              emptySet(w.writeInt(0))
              cborArray()(w.writeInt(1))
          },
          w => w.writeMapHeader(0),
          w => w.writeNull()
        )
        val fields = Seq(0 -> emptySet, outputs, fee, 23 -> cborArray(subTransaction))
        assertRejected(
          body(v12)(fields*),
          "Sub-transactions (key 23 of TransactionBody) are not supported"
        )
        assertRejected(body(v11)(fields*), "Unknown key 23 in TransactionBody")
    }

    test("a key no era has fails at every protocol version") {
        for pv <- Seq(v7, v9, v12) do
            assertRejected(body(pv)(inputs, outputs, fee, 10 -> value(0)), "Unknown key 10")
            assertRejected(body(pv)(inputs, outputs, fee, 12 -> value(0)), "Unknown key 12")
    }
}
