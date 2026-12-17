package scalus.cardano.txbuilder

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.address.Network.Mainnet
import scalus.cardano.ledger.*
import scalus.testing.kit.Party.{Alice, Bob, Charles}
import scalus.uplc.builtin.ByteString

import scala.annotation.nowarn

/** A required signature is a key-hash guard of the body (key 14). */
class RequireSignatureGuardsTest extends AnyFunSuite {
    private val conway = CardanoInfo.mainnet
    private val dijkstra = conway.copy(protocolParams =
        conway.protocolParams.copy(protocolVersion = ProtocolVersion.dijkstraPV)
    )

    private val utxo = Utxo(
      Input(TransactionHash.fromByteString(ByteString.fromHex("0" * 64)), 0),
      Output(Alice.address(Mainnet), Value.ada(100))
    )

    private def built(env: CardanoInfo)(step: TxBuilder => TxBuilder): Transaction =
        step(TxBuilder(env).spend(utxo)).build(changeTo = Alice.address(Mainnet)).transaction

    private val Seq(first, second) =
        Seq(Bob.addrKeyHash, Charles.addrKeyHash).sorted[AddrKeyHash]: @unchecked

    test("two steps that require one key give one guard") {
        for env <- Seq(conway, dijkstra) do
            val tx = built(env)(_.requireSignature(first).requireSignature(first))
            assert(tx.body.value.guards.toSeq == Seq(Credential.KeyHash(first)))
    }

    test("required signatures are key-hash guards, sorted, as the required signers of Conway") {
        for env <- Seq(conway, dijkstra) do
            val tx = built(env)(_.requireSignature(second).requireSignature(first))
            assert(
              tx.body.value.guards.toSeq ==
                  Seq(Credential.KeyHash(first), Credential.KeyHash(second))
            )
            assert(tx.body.value.keyHashGuards.toSeq == Seq(first, second))
    }

    test("txGuardsL focuses on the guards") {
        val tx = built(conway)(_.requireSignature(first))
        assert(txGuardsL.get(tx).toSeq == Seq(Credential.KeyHash(first)))
        val guards = TaggedOrderedStrictSet(Credential.KeyHash(second), Credential.KeyHash(first))
        assert(txGuardsL.replace(guards)(tx).body.value.guards == guards)
    }

    @nowarn("cat=deprecation") // the lens of Scalus 1.5
    private val requiredSignersL = txRequiredSignersL

    test("the deprecated txRequiredSignersL reads the key hashes, and writes requiredSigners") {
        val tx = built(conway)(_.requireSignature(second))
        assert(requiredSignersL.get(tx).toSeq == Seq(second))
        // A legacy write: the new set of key hashes, sorted
        val replaced = requiredSignersL.replace(TaggedSortedSet(second, first))(tx)
        assert(
          replaced.body.value.guards.toSeq ==
              Seq(Credential.KeyHash(first), Credential.KeyHash(second))
        )
    }
}
