package scalus.cardano.ledger

import io.bullet.borer.Cbor
import org.scalatest.funsuite.AnyFunSuite
import scalus.uplc.builtin.ByteString

/** The map of a transaction body decodes as the ledger's keyed decoder reads it (`decodeSparse` in
  * cardano-ledger-binary, Decoding/Coders.hs), at every protocol version: a definite or an
  * indefinite length, a repeated key fails, and so does a body without inputs, outputs or fee.
  *
  * The input set may be empty, as the CDDL's `set<transaction_input>`: the ledger rejects an empty
  * one in the UTXO rule, not when decoding. Upstream's Dijkstra fixtures (`Binary/Golden.hs`) have
  * such a body.
  */
class TransactionBodyMapTest extends AnyFunSuite with TransactionBodyCbor {
    private val v7 = ProtocolVersion.vasilPV
    private val v8 = ProtocolVersion.valentinePV
    private val v9 = ProtocolVersion.conwayPV
    private val v11 = ProtocolVersion.vanRossemPV
    private val v12 = ProtocolVersion.dijkstraPV

    private def input(byte: String) =
        TransactionInput(TransactionHash.fromByteString(ByteString.fromHex(byte * 32)), 0)

    private val inputs = 0 -> cborArray(value(input("01")))
    private val outputs = 1 -> cborArray()
    private val fee = 2 -> value(Coin(0))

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
