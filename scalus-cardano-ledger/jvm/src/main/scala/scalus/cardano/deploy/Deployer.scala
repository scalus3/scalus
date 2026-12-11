package scalus.cardano.deploy

import scalus.cardano.address.Network
import scalus.cardano.blueprint.Contract
import scalus.cardano.ledger.*
import scalus.cardano.ledger.utils.MinCoinSizedTransactionOutput
import scalus.cardano.node.BlockfrostProvider
import scalus.cardano.txbuilder.{TransactionSigner, TxBuilder}
import scalus.cardano.wallet.hd.HdAccount
import scalus.crypto.ed25519.JvmEd25519Signer
import scalus.uplc.Program
import scalus.utils.await

import scala.concurrent.ExecutionContext
import scala.concurrent.duration.*

/** Deploys a compiled Cardano smart contract as a reference script UTXO.
  */
object Deployer {

    private val Timeout = 30.seconds

    /** Deploy a Contract's script as a reference script UTXO. Blocks the calling thread.
      *
      * @param contractClassName
      *   fully qualified class name of the Contract singleton, including the trailing "$" (e.g.
      *   "myapp.MyContract$")
      * @param network
      *   Cardano network: "preview", "preprod", or "mainnet"
      * @param blockfrostApiKey
      *   Blockfrost API key
      * @param mnemonic
      *   BIP-39 mnemonic for signing; the reference-script UTXO is created at the sender's own base
      *   address derived from this mnemonic
      * @return
      *   transaction hash hex string
      */
    def deploy(
        contractClassName: String,
        network: String,
        blockfrostApiKey: String,
        mnemonic: String
    ): String = {
        val blockfrostUrl = network match
            case "preview" => BlockfrostProvider.previewUrl
            case "preprod" => BlockfrostProvider.preprodUrl
            case "mainnet" => BlockfrostProvider.mainnetUrl
            case other     => throw IllegalArgumentException(s"Unknown network: $other")
        deploy(contractClassName, network, blockfrostApiKey, mnemonic, blockfrostUrl)
    }

    /** Deploy through a Blockfrost-compatible API at `blockfrostUrl`, for example
      * [[BlockfrostProvider.demeterPreprodUrl]]. See the other `deploy` for the parameters.
      */
    def deploy(
        contractClassName: String,
        network: String,
        blockfrostApiKey: String,
        mnemonic: String,
        blockfrostUrl: String
    ): String = {
        val cls = Class.forName(contractClassName)
        val contract = cls.getField("MODULE$").get(null).asInstanceOf[Contract]

        val validator = contract.blueprint.validators.headOption
            .getOrElse(
              throw IllegalStateException(s"Contract $contractClassName has no validators")
            )
        val compiledCodeHex = validator.compiledCode
            .getOrElse(
              throw IllegalStateException(s"Contract $contractClassName has no compiledCode")
            )
        val language =
            contract.blueprint.preamble.plutusVersion.getOrElse(Language.PlutusV3)
        val program = Program.fromCborHex(compiledCodeHex)
        val script: Script = language match
            case Language.PlutusV1 => Script.PlutusV1(program.cborByteString)
            case Language.PlutusV2 => Script.PlutusV2(program.cborByteString)
            case Language.PlutusV3 => Script.PlutusV3(program.cborByteString)
            case other => throw IllegalArgumentException(s"Unsupported language: $other")

        given ExecutionContext = ExecutionContext.global
        val (cardanoNetwork, slotConfig) = network match
            case "preview" => (Network.Testnet, SlotConfig.preview)
            case "preprod" => (Network.Testnet, SlotConfig.preprod)
            case "mainnet" => (Network.Mainnet, SlotConfig.mainnet)
            case other     => throw IllegalArgumentException(s"Unknown network: $other")
        val provider = BlockfrostProvider
            .create(blockfrostApiKey, blockfrostUrl, cardanoNetwork, slotConfig)
            .await(Timeout)

        given scalus.crypto.ed25519.Ed25519Signer = JvmEd25519Signer
        val account = HdAccount.fromMnemonic(mnemonic)
        val senderAddress = account.baseAddress(provider.network)

        val scriptRef = Some(ScriptRef(script))
        val draftOutput =
            TransactionOutput.Babbage(senderAddress, Value.lovelace(0), None, scriptRef)
        val minCoin = MinCoinSizedTransactionOutput.ensureMinAda(
          Sized(draftOutput),
          provider.cardanoInfo.protocolParams
        )
        val output = TransactionOutput.Babbage(senderAddress, Value(minCoin), None, scriptRef)

        val tx = TxBuilder(provider.cardanoInfo)
            .output(output)
            .complete(provider, senderAddress)
            .await(Timeout)
            .sign(new TransactionSigner(Set(account.paymentKeyPair)))
            .transaction

        provider.submit(tx).await(Timeout) match
            case Right(txHash) => txHash.toHex
            case Left(error)   => throw RuntimeException(s"Deploy failed: ${error.message}")
    }

}
