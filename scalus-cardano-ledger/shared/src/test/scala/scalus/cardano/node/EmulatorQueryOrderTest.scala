package scalus.cardano.node

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.address.{Network, ShelleyAddress, ShelleyDelegationPart, ShelleyPaymentPart}
import scalus.cardano.ledger.*
import scalus.uplc.builtin.ByteString

/** The order of the UTxOs of a source `Or` and `And` in `EmulatorBase.evalQuery`. `limit` and
  * `offset` cut the result in that order, so a change of the order changes what a query returns.
  */
class EmulatorQueryOrderTest extends AnyFunSuite {

    private def address(keyByte: Int): ShelleyAddress = ShelleyAddress(
      Network.Testnet,
      ShelleyPaymentPart.Key(
        AddrKeyHash.fromByteString(ByteString.fromArray(Array.fill(28)(keyByte.toByte)))
      ),
      ShelleyDelegationPart.Null
    )

    private def input(byte: Int): TransactionInput = TransactionInput(
      TransactionHash.fromByteString(ByteString.fromArray(Array.fill(32)(byte.toByte))),
      0
    )

    private val addressA = address(1)
    private val addressB = address(2)
    private val atA = input(0xa0)
    private val atB = input(0xb0)

    // A map of two entries keeps the order of insertion: the output at A comes first
    private val utxos: Utxos = Map(
      atA -> TransactionOutput(addressA, Value.ada(1)),
      atB -> TransactionOutput(addressB, Value.ada(2))
    )

    test("a source Or gives the UTxOs of its left side first") {
        val source =
            UtxoSource.Or(UtxoSource.FromAddress(addressB), UtxoSource.FromAddress(addressA))
        val all = EmulatorBase.evalQuery(utxos, UtxoQuery(source))
        val first = EmulatorBase.evalQuery(utxos, UtxoQuery(source).limit(1))
        assert(all.keys.toSeq == Seq(atB, atA))
        assert(first.keySet == Set(atB))
    }

    test("a source And gives the UTxOs in the order of its left side") {
        val both = UtxoSource.Or(UtxoSource.FromAddress(addressB), UtxoSource.FromAddress(addressA))
        val source = UtxoSource.And(both, UtxoSource.FromInputs(Set(atA, atB)))
        val first = EmulatorBase.evalQuery(utxos, UtxoQuery(source).limit(1))
        assert(first.keySet == Set(atB))
    }
}
