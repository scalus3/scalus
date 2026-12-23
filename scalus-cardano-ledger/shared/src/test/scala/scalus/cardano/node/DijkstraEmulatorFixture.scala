package scalus.cardano.node

import org.scalatest.Assertions
import scalus.cardano.address.{Address, Network, StakeAddress, StakePayload}
import scalus.cardano.ledger.*
import scalus.cardano.txbuilder.TxBuilder
import scalus.testing.kit.Party.Alice
import scalus.uplc.PlutusV3
import scalus.uplc.builtin.{ByteString, Data}

/** An emulator at protocol version 11 or 12, and transactions of Alice for it, whose bodies a test
  * changes.
  */
trait DijkstraEmulatorFixture extends Assertions {

    protected val v11 = ProtocolVersion.vanRossemPV
    protected val v12 = ProtocolVersion.dijkstraPV

    protected val genesis = TransactionHash.fromByteString(ByteString.fromHex("0" * 64))
    protected val alice = Alice.address(Network.Mainnet)
    protected val alwaysOk: Script.PlutusV3 = PlutusV3.alwaysOk.script
    protected val scriptInput = Input(genesis, 10)

    protected val stakeKey: Credential =
        StakeAddress(Network.Mainnet, StakePayload.Stake(Alice.account.stakeKeyHash)).credential

    protected def params(version: ProtocolVersion): ProtocolParams =
        CardanoInfo.mainnet.protocolParams.copy(protocolVersion = version)

    protected def emulator(version: ProtocolVersion, extra: Utxos = Map.empty): Emulator = {
        val utxos: Utxos =
            (0 until 5).map(i => Input(genesis, i) -> Output(alice, Value.ada(1000))).toMap +
                (scriptInput -> Output(
                  Address(Network.Mainnet, Credential.ScriptHash(alwaysOk.scriptHash)),
                  Value.ada(10),
                  DatumOption.Inline(Data.unit)
                )) ++ extra
        val context = rules.Context.testMainnet()
        Emulator.withState(
          EmulatorInitialState.empty.withUtxos(utxos),
          context.copy(env = context.env.copy(params = params(version)))
        )
    }

    protected def builder(version: ProtocolVersion): TxBuilder =
        TxBuilder(CardanoInfo.mainnet.copy(protocolParams = params(version)))

    /** A payment that the emulator accepts at `version`. */
    protected def payment(version: ProtocolVersion): Transaction =
        builder(version)
            .payTo(alice, Value.ada(5))
            .complete(emulator(version).utxos.filter(_._2.address == alice), alice)
            .sign(Alice.signer)
            .transaction

    /** `tx` with a change of its body, signed again. The change makes the tx bigger, so the last
      * output, Alice's change, pays a higher fee: the fee check must not fail first.
      */
    protected def changed(tx: Transaction)(f: TransactionBody => TransactionBody): Transaction = {
        val extraFee = Coin(100_000)
        def withFee(body: TransactionBody) = {
            val change = body.outputs.last.value
            val paid = change.withValue(change.value - Value(extraFee))
            body.copy(
              fee = body.fee + extraFee,
              outputs = body.outputs.init :+ Sized(paid)
            )
        }
        Alice.signer.sign(
          tx.withBody(body => f(withFee(body)))
              .withWitness(_.copy(vkeyWitnesses = TaggedSortedSet.empty))
        )
    }

    /** The emulator's failures; the submit of the tx must fail too, and must not change the state.
      */
    protected def failures(
        version: ProtocolVersion,
        tx: Transaction,
        extra: Utxos = Map.empty
    ): Seq[TransactionException] = {
        val e = emulator(version, extra)
        val before = e.utxos
        val all = e.ledgerFailures(tx)
        assert(e.submitSync(tx).isLeft)
        assert(e.utxos == before)
        all
    }
}
