package scalus.uplc.eval

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.ledger.*
import scalus.cardano.ledger.TransactionWitnessSet.given
import scalus.uplc.builtin.ByteString

import scala.scalajs.js

/** The JavaScript API decodes a transaction as a node of the protocol version it is given. */
class JTransactionDecodingTest extends AnyFunSuite {
    private val v4 = Script.PlutusV4(ByteString.fromHex("4e4d01000033222220051200120011"))
    private val withV4 = Transaction(
      TransactionBody(
        TaggedSortedSet(TransactionInput(TransactionHash.fromHex("00" * 32), 0)),
        IndexedSeq.empty,
        Coin.zero
      ),
      TransactionWitnessSet(plutusV4Scripts = TaggedSortedStrictMap(v4))
    )
    private val hex = ByteString.unsafeFromArray(withV4.toCbor).toHex

    private def typeErrorFrom(body: => Any): js.TypeError =
        intercept[js.JavaScriptException](body).exception match
            case e: js.TypeError => e
            case other           => fail(s"expected TypeError, got $other")

    test("a transaction with a V4 script decodes from protocol version 12 only") {
        assert(
          JEvaluator.transactionOf(hex, 12).witnessSet.scriptsByHash.keySet == Set(v4.scriptHash)
        )
        val error = typeErrorFrom(JEvaluator.transactionOf(hex, 11))
        assert(error.message.contains("Unknown key 8"), error.message)
    }

    test("a protocol version below 1 is a TypeError") {
        val error = typeErrorFrom(JEvaluator.transactionOf(hex, 0))
        assert(error.message.contains("protocolMajorVersion must be positive"), error.message)
    }
}
