package scalus.cardano.txbuilder

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.address.Network.Mainnet
import scalus.cardano.address.{StakeAddress, StakePayload}
import scalus.cardano.ledger.*
import scalus.testing.kit.Party.Alice
import scalus.uplc.builtin.ByteString

/** From protocol version 12 the ledger has no stake registration or deregistration without a
  * deposit (tags 0 and 1), so the builder writes the deposit forms, tags 7 and 8.
  */
class DijkstraCertificateStepsTest extends AnyFunSuite {
    private val conway = CardanoInfo.mainnet
    private val dijkstra = conway.copy(protocolParams =
        conway.protocolParams.copy(protocolVersion = ProtocolVersion.dijkstraPV)
    )
    private val deposit = Coin(conway.protocolParams.stakeAddressDeposit)

    private val utxo = Utxo(
      Input(TransactionHash.fromByteString(ByteString.fromHex("0" * 64)), 0),
      Output(Alice.address(Mainnet), Value.ada(100))
    )

    private def certificates(env: CardanoInfo)(step: TxBuilder => TxBuilder): Seq[Certificate] =
        step(TxBuilder(env).spend(utxo))
            .build(changeTo = Alice.address(Mainnet))
            .transaction
            .body
            .value
            .certificates
            .toSeq

    test("registerStake states no deposit below protocol version 12, and the deposit from 12") {
        val stake = StakeAddress(Mainnet, StakePayload.Stake(Alice.account.stakeKeyHash))
        val credential = stake.credential
        assert(
          certificates(conway)(_.registerStake(stake)) ==
              Seq(Certificate.RegCert(credential, None))
        )
        assert(
          certificates(dijkstra)(_.registerStake(stake)) ==
              Seq(Certificate.RegCert(credential, Some(deposit)))
        )
    }

    test("registerStake of a script stake address needs the script from protocol version 12") {
        val native = Script.Native(Timelock.AllOf(IndexedSeq.empty))
        val stake = StakeAddress(Mainnet, StakePayload.Script(native.scriptHash))
        val credential = stake.credential
        // Below 12 the registration states no deposit, which needs no witness of the credential
        assert(
          certificates(conway)(_.registerStake(stake)) ==
              Seq(Certificate.RegCert(credential, None))
        )
        // A registration that states its deposit needs the script, at any protocol version
        def failsWithoutScript(env: CardanoInfo)(step: TxBuilder => TxBuilder): Unit = {
            val error = intercept[TxBuilderException.BuildStepException](certificates(env)(step))
            assert(error.stepError.isInstanceOf[StepError.WrongCredentialType], error)
        }
        failsWithoutScript(dijkstra)(_.registerStake(stake))
        failsWithoutScript(conway)(
          _.addSteps(
            TransactionBuilderStep.IssueCertificate(
              Certificate.RegCert(credential, Some(deposit)),
              PubKeyWitness
            )
          )
        )
        assert(
          certificates(dijkstra)(_.registerStake(stake, NativeScriptWitness.attached(native))) ==
              Seq(Certificate.RegCert(credential, Some(deposit)))
        )
    }

    test("deregisterStake without a refund states the deposit from protocol version 12") {
        val native = Script.Native(Timelock.AllOf(IndexedSeq.empty))
        val stake = StakeAddress(Mainnet, StakePayload.Script(native.scriptHash))
        val step =
            (b: TxBuilder) => b.deregisterStake(stake, None, NativeScriptWitness.attached(native))
        assert(
          certificates(dijkstra)(step) == Seq(
            Certificate.UnregCert(stake.credential, Some(deposit))
          )
        )
    }
}
