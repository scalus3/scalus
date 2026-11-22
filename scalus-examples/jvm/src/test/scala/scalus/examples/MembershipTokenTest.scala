package scalus.examples

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.address.*
import scalus.cardano.ledger.*
import scalus.cardano.node.Emulator
import scalus.cardano.txbuilder.TxBuilder
import scalus.crypto.tree.MerkleTree
import scalus.testing.budget.{BudgetPinsSuite, BudgetTable}
import scalus.testing.kit.{Party, ScalusTest}
import scalus.uplc.builtin.{ByteString, Data}
import scalus.uplc.builtin.Data.toData
import scalus.utils.await

class MembershipTokenTest extends AnyFunSuite with ScalusTest with BudgetPinsSuite {
    override protected def budgetTable: BudgetTable = MembershipTokenTestBudgets

    private given env: CardanoInfo = CardanoInfo.mainnet

    private val contract = MembershipTokenContract.withErrorTraces

    // Build a Merkle tree from Alice, Bob, and some extras (addrKeyHash <: ByteString)
    private val memberPkhs: IndexedSeq[ByteString] = IndexedSeq(
      Party.Alice.addrKeyHash,
      Party.Bob.addrKeyHash,
      Party.Charles.addrKeyHash,
      Party.Dave.addrKeyHash,
      Party.Eve.addrKeyHash
    )
    private val tree = MerkleTree.fromElements(memberPkhs)

    // Apply the Merkle root and the tree depth to get the parameterized script
    private val applied = contract(MembershipParams(tree.rootHash, tree.depth).toData)
    private val script = applied.script
    private val policyId = script.scriptHash
    private val scriptAddress = ShelleyAddress(
      env.network,
      ShelleyPaymentPart.Script(policyId),
      ShelleyDelegationPart.Null
    )

    test("Alice can mint membership token with valid Merkle proof") {
        val emulator = Emulator.withAddresses(Seq(Party.Alice.address))
        val aliceUtxos = emulator.findUtxos(Party.Alice.address).await().toOption.get

        val alicePkh: ByteString = Party.Alice.addrKeyHash
        val proof = tree.proveMembership(alicePkh)
        val redeemer = MembershipRedeemer.Mint(Data.B(proof)).toData
        val tokenName = AssetName(alicePkh)
        val datum = MembershipDatum(alicePkh)

        val tx = TxBuilder(env)
            .mint(applied, Map(tokenName -> 1L), _ => redeemer)
            .requireSignatures(Set(Party.Alice.addrKeyHash))
            .payTo(Party.Alice.address, Value.asset(policyId, tokenName, 1L))
            .payTo(scriptAddress, Value.lovelace(2_000_000L), datum)
            .complete(aliceUtxos, Party.Alice.address)
            .sign(Party.Alice.signer)
            .transaction

        emulator.submitOk(tx)
    }

    test("Alice can burn membership token and reclaim deposit") {
        val emulator = Emulator.withAddresses(Seq(Party.Alice.address))

        // Step 1: Mint
        val aliceUtxos1 = emulator.findUtxos(Party.Alice.address).await().toOption.get

        val alicePkh: ByteString = Party.Alice.addrKeyHash
        val proof = tree.proveMembership(alicePkh)
        val mintRedeemer = MembershipRedeemer.Mint(Data.B(proof)).toData
        val tokenName = AssetName(alicePkh)
        val datum = MembershipDatum(alicePkh)

        val mintTx = TxBuilder(env)
            .mint(
              applied,
              Map(tokenName -> 1L),
              _ => mintRedeemer
            )
            .requireSignatures(Set(Party.Alice.addrKeyHash))
            .payTo(Party.Alice.address, Value.asset(policyId, tokenName, 1L))
            .payTo(scriptAddress, Value.lovelace(2_000_000L), datum)
            .complete(aliceUtxos1, Party.Alice.address)
            .sign(Party.Alice.signer)
            .transaction

        emulator.submitSetup(mintTx)

        // Step 2: Find the deposit UTxO at the script address
        val depositUtxo = mintTx.utxos
            .find { case (_, txOut) => txOut.address == scriptAddress }
            .map(Utxo(_))
            .getOrElse(fail("No deposit UTxO found"))

        // Step 3: Burn token + reclaim deposit
        val aliceUtxos2 = emulator.findUtxos(Party.Alice.address).await().toOption.get
        val burnRedeemer = MembershipRedeemer.Burn.toData

        val burnTx = TxBuilder(env)
            .mint(
              applied,
              Map(tokenName -> -1L),
              _ => burnRedeemer
            )
            .requireSignatures(Set(Party.Alice.addrKeyHash))
            .spend(depositUtxo, burnRedeemer, script)
            .requireSignatures(Set(Party.Alice.addrKeyHash))
            .payTo(Party.Alice.address, Value.lovelace(2_000_000L))
            .complete(aliceUtxos2, Party.Alice.address)
            .sign(Party.Alice.signer)
            .transaction

        emulator.submitOk(burnTx)
    }

    test("Fail: a proof of another depth cannot mint") {
        // The script fixes the depth. Bob's key hash with a one-step proof is the claim that a
        // verifier which reads the depth from the proof would check against an internal node.
        val emulator = Emulator.withAddresses(Seq(Party.Bob.address))
        val bobUtxos = emulator.findUtxos(Party.Bob.address).await().toOption.get
        val bobPkh: ByteString = Party.Bob.addrKeyHash
        val shortProof = tree.proveMembership(bobPkh).drop(33)
        val redeemer = MembershipRedeemer.Mint(Data.B(shortProof)).toData
        val tokenName = AssetName(bobPkh)

        buildFails("MerkleTree: invalid proof length") {
            TxBuilder(env)
                .mint(applied, Map(tokenName -> 1L), _ => redeemer)
                .requireSignatures(Set(Party.Bob.addrKeyHash))
                .payTo(Party.Bob.address, Value.asset(policyId, tokenName, 1L))
                .payTo(scriptAddress, Value.lovelace(2_000_000L), MembershipDatum(bobPkh))
                .complete(bobUtxos, Party.Bob.address)
                .transaction
        }
    }

    test("non-member cannot mint membership token") {
        val emulator = Emulator.withAddresses(Seq(Party.Faith.address))

        val faithUtxos = emulator.findUtxos(Party.Faith.address).await().toOption.get

        // Faith is NOT in the Merkle tree — use Alice's proof (wrong for Faith's pkh)
        val alicePkh: ByteString = Party.Alice.addrKeyHash
        val faithPkh: ByteString = Party.Faith.addrKeyHash
        val proof = tree.proveMembership(alicePkh)
        val redeemer = MembershipRedeemer.Mint(Data.B(proof)).toData
        val tokenName = AssetName(faithPkh)
        val datum = MembershipDatum(faithPkh)

        val result = scala.util.Try {
            TxBuilder(env)
                .mint(
                  applied,
                  Map(tokenName -> 1L),
                  _ => redeemer
                )
                .requireSignatures(Set(Party.Faith.addrKeyHash))
                .payTo(Party.Faith.address, Value.asset(policyId, tokenName, 1L))
                .payTo(scriptAddress, Value.lovelace(2_000_000L), datum)
                .complete(faithUtxos, Party.Faith.address)
        }

        assert(result.isFailure, "Non-member minting should fail")
    }
}
