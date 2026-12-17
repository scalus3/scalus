package scalus.bloxbean

import org.scalatest.funsuite.AnyFunSuite
import scalus.*
import scalus.bloxbean.Interop.??
import scalus.uplc.builtin.ByteString.*
import scalus.uplc.builtin.{platform, ByteString, Data}
import scalus.cardano.address.Address.addr
import scalus.cardano.address.{Address, Network}
import scalus.cardano.ledger.*
import scalus.compiler.compile
import scalus.examples.PubKeyValidator

import scala.collection.immutable.SortedSet

class PlutusScriptEvaluatorTest extends AnyFunSuite {

    lazy val apiKey = System.getenv("BLOCKFROST_API_KEY") ?? sys.error(
      "BLOCKFROST_API_KEY is not set, please set it before running the test"
    )

    test("PlutusScriptEvaluator PlutusV2") {
        val evaluator = PlutusScriptEvaluator(
          CardanoInfo.mainnet,
          EvaluatorMode.EvaluateAndComputeCost
        )

        inline def requiredPubKeyHash =
            hex"e1ac75d278929abc5e113cd1cd611a35af2520e7b3056ecac3da186b"

        val pubKeyValidator =
            compile(PubKeyValidator.validatorV2(requiredPubKeyHash))
                .toUplc()
                .plutusV2
        val s = Script.PlutusV2(ByteString.unsafeFromArray(pubKeyValidator.cborEncoded))
        val input = Input(Hash(platform.blake2b_256(utf8"asdf")), 0)
        val datum = Data.unit
        val dataHash: DataHash = Hash(platform.blake2b_256(datum.toCborByteString))
        val outputAddress =
            addr"addr1qxwg0u9fpl8dac9rkramkcgzerjsfdlqgkw0q8hy5vwk8tzk5pgcmdpe5jeh92guy4mke4zdmagv228nucldzxv95clqe35r3m"
        val utxo = Map(
          input -> Output(
            address = Address(Network.Mainnet, Credential.ScriptHash(s.scriptHash)),
            datumHash = dataHash,
            value = Value.lovelace(2)
          )
        )
        val redeemer = Redeemer(RedeemerTag.Spend, 0, Data.unit, ExUnits(0, 0))
        val tx = Transaction(
          TransactionBody(
            inputs = TaggedSortedSet(SortedSet(input)),
            outputs = Vector(
              Sized(
                Output(
                  address = outputAddress,
                  value = Value.lovelace(2)
                )
              )
            ),
            fee = Coin(0),
            guards = TaggedOrderedStrictSet(Credential.KeyHash(Hash(requiredPubKeyHash))),
          ),
          witnessSet = TransactionWitnessSet(
            scripts = Seq(s),
            redeemers = Some(Redeemers(redeemer)),
            vkeyWitnesses = Set.empty,
            plutusData = Seq(datum)
          ),
        )
        val redeemers = evaluator.evalPlutusScripts(tx, utxo)
        assert(redeemers.size == 1)
        val redeemerResult = redeemers.head
        assert(redeemerResult.exUnits.memory == 11373L)
        assert(redeemerResult.exUnits.steps == 3260071L)
    }

    test("PlutusScriptEvaluator PlutusV3") {
        val evaluator = PlutusScriptEvaluator(
          CardanoInfo.mainnet,
          EvaluatorMode.EvaluateAndComputeCost
        )

        inline def requiredPubKeyHash =
            hex"e1ac75d278929abc5e113cd1cd611a35af2520e7b3056ecac3da186b"

        val pubKeyValidator =
            compile(PubKeyValidator.validatorV3(requiredPubKeyHash))
                .toUplc()
                .plutusV3
        val s = Script.PlutusV3(ByteString.unsafeFromArray(pubKeyValidator.cborEncoded))
        val input = Input(Hash(platform.blake2b_256(utf8"asdf")), 0)
        val datum = Data.unit
        val dataHash: DataHash = Hash(platform.blake2b_256(datum.toCborByteString))
        val outputAddress =
            addr"addr1qxwg0u9fpl8dac9rkramkcgzerjsfdlqgkw0q8hy5vwk8tzk5pgcmdpe5jeh92guy4mke4zdmagv228nucldzxv95clqe35r3m"
        val utxo = Map(
          input -> Output(
            address = Address(Network.Mainnet, Credential.ScriptHash(s.scriptHash)),
            datumHash = dataHash,
            value = Value.lovelace(2)
          )
        )
        val redeemer = Redeemer(RedeemerTag.Spend, 0, Data.unit, ExUnits(0, 0))
        val tx = Transaction(
          TransactionBody(
            inputs = TaggedSortedSet(SortedSet(input)),
            outputs = Vector(
              Sized(
                Output(
                  address = outputAddress,
                  value = Value.lovelace(2)
                )
              )
            ),
            fee = Coin(0),
            guards = TaggedOrderedStrictSet(Credential.KeyHash(Hash(requiredPubKeyHash))),
          ),
          witnessSet = TransactionWitnessSet(
            scripts = Seq(s),
            redeemers = Some(Redeemers(redeemer)),
            vkeyWitnesses = Set.empty,
            plutusData = Seq(datum)
          ),
        )
        val redeemers = evaluator.evalPlutusScripts(tx, utxo)
        assert(redeemers.size == 1)
        val redeemerResult = redeemers.head
        assert(redeemerResult.exUnits.memory == 10773L)
        assert(redeemerResult.exUnits.steps == 3164071L)
    }

    test("evaluate block 11544748") {
        validateBlock(11544748, expectedTxAmount = 22)
    }

    test("evaluate block 11544518") {
        validateBlock(11544518, expectedTxAmount = 33)
    }

    test("evaluate block 11553070") {
        validateBlock(11553070, expectedTxAmount = 53)
    }

    private def validateBlock(num: Long, expectedTxAmount: Int): Unit = {
        val bytes = getClass.getResourceAsStream(s"/blocks/block-$num.cbor").readAllBytes()
        given OriginalCborByteArray = OriginalCborByteArray(bytes)
        val block = BlockFile.fromCborArray(bytes).block
        assert(block.txCount == expectedTxAmount)
        validateTransactions(block.transactions)
    }

    private def validateTransactions(txs: Seq[Transaction]): Unit = {
        for tx <- txs do {
            if tx.witnessSet.redeemers.nonEmpty && tx.isValid then {
                validateTransaction(tx)
            }
        }
    }

    // The blocks under /blocks were produced around epoch 544 (Plomin); evaluating them with the
    // current mainnet params (van Rossem cost models) would exceed the on-chain recorded budgets.
    private lazy val blocksEraCardanoInfo = CardanoInfo(
      ProtocolParams.fromBlockfrostJson(
        getClass.getResourceAsStream("/blockfrost-params-epoch-544.json")
      ),
      Network.Mainnet,
      SlotConfig.mainnet
    )

    private def validateTransaction(tx: Transaction): Unit = {
//        val utxos = bloxbeanResolveUtxo(tx)
        val utxos = resolveUtxoFromResources(tx)
        val evaluator = PlutusScriptEvaluator(
          blocksEraCardanoInfo,
          EvaluatorMode.EvaluateAndComputeCost
        )
        //        DebugUtils.dumpTxInfo(tx, utxos)

        val actualRedeemers = Redeemers.from(evaluator.evalPlutusScripts(tx, utxos)).toMap
        val expectedRedeemers = tx.witnessSet.redeemers.get.value.toMap
        for (key, (_, actualExUnits)) <- actualRedeemers do
            val expectedExUnits = expectedRedeemers(key)._2
            assert(actualExUnits.memory <= expectedExUnits.memory)
            assert(actualExUnits.steps <= expectedExUnits.steps)
    }

    private def resolveUtxoFromResources(
        tx: Transaction
    ): Map[TransactionInput, TransactionOutput] = {
        val utxoResolver = ResourcesUtxoResolver()
//        utxoResolver.copyToResources(tx)
        utxoResolver.resolveUtxos(tx)
//        Map.empty
    }
}
