package scalus.testing.integration

import org.scalatest.concurrent.Eventually
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.time.{Millis, Seconds, Span}
import org.testcontainers.containers.GenericContainer
import org.testcontainers.containers.wait.strategy.Wait
import org.testcontainers.utility.DockerImageName
import scalus.cardano.address.{Address, Network}
import scalus.cardano.ledger.*
import scalus.cardano.onchain.plutus.prelude.List as OnchainList
import scalus.cardano.node.*
import scalus.cardano.txbuilder.{TransactionSigner, TxBuilder}
import scalus.testing.kit.Party
import scalus.testing.yaci.YaciDevKit
import scalus.uplc.PlutusV1
import scalus.uplc.PlutusV2
import scalus.uplc.PlutusV3
import scalus.uplc.builtin.Builtins.{blake2b_256, serialiseData}
import scalus.uplc.builtin.{ByteString, Data}
import scalus.utils.await

import java.time.Instant
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.duration.*
import scala.util.Random

/** Integration test of `OgmiosProvider`, `KupoClient` and `KupmiosProvider` against real services.
  *
  * The services are the Ogmios of the Yaci DevKit container and a Kupo container that this test
  * starts next to it, both on the devnet of the container. The tests share the chain and run in the
  * order written: each one builds on the transaction of the one before.
  *
  * Other suites share the container and spend from Alice, and a container may be reused. So the
  * suite funds a payment key of its own from Alice, new for each run, and checks Alice only
  * relative to what the node holds.
  *
  * Kupo runs as `cardanosolutions/kupo` with `--since origin --match "*"`, so it indexes every
  * output. spec [kupmios.assume.patterns]
  */
class KupmiosIntegrationTest extends AnyFunSuite with YaciDevKit with Eventually {

    private val ogmiosPort = 1337
    private val kupoPort = 1442

    private lazy val ogmiosUrl =
        s"http://${container.getHost}:${container.getMappedPort(ogmiosPort)}"

    private lazy val kupoContainer: GenericContainer[?] = {
        // Kupo reaches the Ogmios of the Yaci container through the port that Docker maps on the
        // host. `host-gateway` makes the name work on Linux as well as on Docker Desktop.
        val kupo = new GenericContainer(DockerImageName.parse("cardanosolutions/kupo:v2.12.0"))
        kupo.withExposedPorts(kupoPort)
        kupo.withExtraHost("host.docker.internal", "host-gateway")
        kupo.withCommand(
          "--ogmios-host",
          "host.docker.internal",
          "--ogmios-port",
          container.getMappedPort(ogmiosPort).toString,
          "--host",
          "0.0.0.0",
          "--port",
          kupoPort.toString,
          "--since",
          "origin",
          "--match",
          "*",
          "--in-memory"
        )
        // 200 is healthy, 202 is still syncing
        kupo.waitingFor(
          Wait.forHttp("/health")
              .forPort(kupoPort)
              .forStatusCodeMatching(code => code == 200 || code == 202)
        )
        kupo
    }

    private lazy val ogmios = OgmiosProvider.create(ogmiosUrl).await(60.seconds)
    private lazy val kupo =
        KupoClient(s"http://${kupoContainer.getHost}:${kupoContainer.getMappedPort(kupoPort)}")
    private lazy val provider = KupmiosProvider(ogmios, kupo)

    private val alice = Party.Alice
    private val bob = Party.Bob
    private lazy val aliceAddress = alice.account.baseAddress(Network.Testnet)
    private lazy val bobAddress = bob.account.baseAddress(Network.Testnet)

    // A payment key that no other suite and no earlier run has used
    private lazy val fresh = alice.account.withPaymentIndex(Random.nextInt(Int.MaxValue))
    private lazy val freshAddress = fresh.baseAddress(Network.Testnet)
    private lazy val freshSigner = new TransactionSigner(Set(fresh.paymentKeyPair))

    override def beforeAll(): Unit = {
        super.beforeAll()
        kupoContainer.start()
    }

    override def afterAll(): Unit = {
        // Stop only the container that this test started. A failing stop must not leak the
        // Yaci container, so the parent cleanup runs in any case.
        try kupoContainer.stop()
        finally super.afterAll()
    }

    // Kupo indexes asynchronously. Wait until it has seen the tip that the node reports.
    private def awaitKupoAtTip(): Unit = {
        val tip = provider.currentSlot.await(30.seconds)
        eventually(timeout(Span(120, Seconds)), interval(Span(500, Millis))) {
            val health = kupo.health.await(10.seconds)
            assert(health.connected)
            assert(health.mostRecentCheckpoint.exists(_ >= tip))
        }
    }

    private def submitAndConfirm(tx: Transaction): Unit =
        provider.submitAndPoll(tx, maxAttempts = 60, delayMs = 1000).await(90.seconds) match {
            case Right(hash) => assert(hash == tx.id)
            case Left(error) => fail(s"submitAndPoll failed: $error")
        }

    private def unspentAt(address: Address): Utxos =
        provider.findUtxos(address).await(30.seconds) match {
            case Right(utxos) => utxos
            case Left(error)  => fail(s"findUtxos failed: $error")
        }

    private def build(f: TxBuilder => TxBuilder): Transaction =
        f(TxBuilder(provider.cardanoInfo))
            .complete(provider, freshAddress)
            .await(60.seconds)
            .sign(freshSigner)
            .transaction

    // =========================================================================
    // State shared by the tests below
    // =========================================================================

    private var fundedBefore: Utxos = Map.empty

    // =========================================================================
    // OgmiosProvider.create
    // =========================================================================

    test("OgmiosProvider.create reads the parameters and the slot config of the devnet") {
        // spec [kupmios.ogmios.slot-config] [kupmios.ogmios.params]
        awaitKupoAtTip()
        val info = provider.cardanoInfo
        assert(info.network == Network.Testnet)
        assert(info.protocolParams.txFeePerByte == 44)
        assert(info.slotConfig.slotLength == 1000)
        // The wall clock and the node agree on the slot, within a few slots
        val nodeSlot = provider.currentSlot.await(30.seconds)
        val clockSlot = info.slotConfig.timeToSlot(System.currentTimeMillis())
        assert(math.abs(nodeSlot - clockSlot) <= 5, s"node slot $nodeSlot, clock slot $clockSlot")
    }

    // What the node holds at Alice: the output of the genesis of the devnet, which no block
    // creates, and whatever other suites left there.
    private lazy val aliceAtNode: Utxos = ogmios.findUtxos(aliceAddress).await(30.seconds) match {
        case Right(utxos) => utxos
        case Left(error)  => fail(s"OgmiosProvider.findUtxos failed: $error")
    }

    test("the outputs of Alice at the node are found by input") {
        // spec [kupmios.inputs-direct]
        assert(aliceAtNode.nonEmpty)
        val byInput = provider
            .findUtxos(UtxoQuery(UtxoSource.FromInputs(aliceAtNode.keySet)))
            .await(30.seconds)
            .fold(error => fail(s"FromInputs failed: $error"), identity)
        assert(byInput == aliceAtNode)
    }

    test("a query by address lacks only the outputs whose transaction Kupo never saw") {
        // spec [kupmios.assume.no-genesis-outputs] [kupmios.assume.patterns]: Kupo does not index
        // the genesis outputs, so a search by address does not find them
        awaitKupoAtTip()
        val viaKupo = unspentAt(aliceAddress)
        assert(viaKupo.keySet.subsetOf(aliceAtNode.keySet))
        for input <- aliceAtNode.keySet -- viaKupo.keySet do
            val pattern = s"*@${input.transactionId.toHex}"
            assert(kupo.matches(pattern, unspentOnly = false).await(30.seconds).matches.isEmpty)
    }

    private lazy val fundingTx: Transaction = TxBuilder(ogmios.cardanoInfo)
        .payTo(freshAddress, Value.ada(100))
        .payTo(freshAddress, Value.ada(100))
        .payTo(freshAddress, Value.ada(100))
        .complete(ogmios, aliceAddress)
        .await(60.seconds)
        .sign(alice.signer)
        .transaction

    test("a transaction through OgmiosProvider alone funds a new key with outputs Kupo indexes") {
        // spec [kupmios.poll.loop] [kupmios.tx-status.result]
        assert(ogmios.submit(fundingTx).await(30.seconds) == Right(fundingTx.id))
        assert(
          provider.pollForConfirmation(fundingTx.id, 60, 1000).await(90.seconds) ==
              TransactionStatus.Confirmed
        )
    }

    test("KupmiosProvider.findUtxos by address returns the funded UTxOs") {
        // spec [kupmios.find-then-confirm] [kupmios.node-output-data]
        val utxos = unspentAt(freshAddress)
        assert(utxos.keySet == (0 until 3).map(TransactionInput(fundingTx.id, _)).toSet)
        assert(utxos.values.forall(_.address == freshAddress))
        fundedBefore = utxos
    }

    // =========================================================================
    // A payment with a validity interval
    // =========================================================================

    private lazy val paymentTx: Transaction = build(
      _.payTo(bobAddress, Value.ada(10))
          .validFrom(Instant.now().minusSeconds(60))
          .validTo(Instant.now().plusSeconds(600))
    )

    test("submitAndPoll confirms a payment with a validity interval") {
        // spec [kupmios.poll.loop] [kupmios.tx-status.result] [kupmios.ogmios.slot-config]
        assert(paymentTx.body.value.validityStartSlot.isDefined)
        assert(paymentTx.body.value.ttl.isDefined)
        submitAndConfirm(paymentTx)
        // No wait for Kupo is needed here or in the tests below: `checkTransaction` is a Kupo match
        // on the transaction id, so `submitAndPoll` returns only after Kupo indexed the block of
        // the transaction. spec [kupmios.tx-status.query]
        assert(
          provider.checkTransaction(paymentTx.id).await(30.seconds) == TransactionStatus.Confirmed
        )
    }

    test("after confirmation the spent inputs are gone and the new output is found") {
        // spec [kupmios.find-then-confirm] [kupmios.node-output-data]
        val spent = paymentTx.body.value.inputs.toSet
        val freshUnspent = unspentAt(freshAddress)
        assert(spent.nonEmpty && spent.forall(i => !freshUnspent.contains(i)))

        val atBob = unspentAt(bobAddress)
        val created = atBob.filter(_._1.transactionId == paymentTx.id)
        assert(created.size == 1)
        assert(created.values.head.value == Value.ada(10))

        val byTransaction = provider
            .findUtxos(UtxoQuery(UtxoSource.FromTransaction(paymentTx.id)))
            .await(30.seconds)
            .fold(error => fail(s"FromTransaction failed: $error"), identity)
        assert(
          byTransaction.keySet == paymentTx.body.value.outputs.indices
              .map(i => TransactionInput(paymentTx.id, i))
              .toSet
        )
        assert(byTransaction.get(created.head._1).contains(created.head._2))
    }

    // =========================================================================
    // Inline datum, datum hash and reference scripts
    // =========================================================================

    private val inlineDatum: Data =
        Data.List(OnchainList(Data.I(42), Data.B(ByteString.fromHex("cafe"))))
    private val hashedDatum: Data = Data.Constr(1, OnchainList(Data.I(99)))
    private val hashedDatumHash = DataHash.fromByteString(blake2b_256(serialiseData(hashedDatum)))
    private val scriptV1 = PlutusV1.alwaysOk.script
    private val scriptV2 = PlutusV2.alwaysOk.script
    private val scriptV3 = PlutusV3.alwaysOk.script

    private lazy val scriptsTx: Transaction = build(
      _.output(
        TransactionOutput(
          freshAddress,
          Value.ada(30),
          Some(DatumOption.Inline(inlineDatum)),
          Some(ScriptRef(scriptV3))
        )
      ).output(
        TransactionOutput(freshAddress, Value.ada(30), None, Some(ScriptRef(scriptV2)))
      ).output(
        TransactionOutput(freshAddress, Value.ada(30), None, Some(ScriptRef(scriptV1)))
      ).payTo(freshAddress, Value.ada(5), hashedDatumHash)
          .attach(hashedDatum)
    )

    test("an output with an inline datum and a reference script reads back unchanged") {
        // spec [kupmios.find-then-confirm] [kupmios.node-output-data]
        submitAndConfirm(scriptsTx)
        val found = provider
            .findUtxos(UtxoQuery(UtxoSource.FromTransaction(scriptsTx.id)))
            .await(30.seconds)
            .fold(error => fail(s"FromTransaction failed: $error"), identity)
        assert(found.size == scriptsTx.body.value.outputs.size)
        def withScript(hash: ScriptHash) =
            found.values.find(_.scriptRef.exists(_.script.scriptHash == hash)).get

        // Assumption: script.cbor of Ogmios holds the same bytes as Script.PlutusVx
        val v3 = withScript(scriptV3.scriptHash)
        assert(v3.scriptRef.get.script == scriptV3)
        assert(v3.datumOption.contains(DatumOption.Inline(inlineDatum)))
        assert(withScript(scriptV2.scriptHash).scriptRef.get.script == scriptV2)
        assert(withScript(scriptV1.scriptHash).scriptRef.get.script == scriptV1)
        // and the node holds exactly what the transaction created (Ogmios has no era marker, so
        // compare the content, not the Shelley or Babbage form)
        def content(o: TransactionOutput) = (o.address, o.value, o.datumOption, o.scriptRef)
        assert(
          found.values.map(content).toSet == scriptsTx.body.value.outputs
              .map(o => content(o.value))
              .toSet
        )
    }

    test("KupoClient.script returns the reference scripts that Kupo saw") {
        // spec [kupmios.node-output-data]
        for script <- Seq(scriptV1, scriptV2, scriptV3) do
            assert(kupo.script(script.scriptHash).await(30.seconds).contains(script))
        val unknown = Hash.scriptHash(ByteString.fill(28, 7))
        assert(kupo.script(unknown).await(30.seconds).isEmpty)
    }

    test("getDatum returns the datum of a datum hash that Kupo saw") {
        // spec [kupmios.datum]
        assert(provider.getDatum(hashedDatumHash).await(30.seconds).contains(hashedDatum))
        val unknown = DataHash.fromByteString(blake2b_256(serialiseData(Data.I(123456789))))
        assert(provider.getDatum(unknown).await(30.seconds).isEmpty)
    }

    // =========================================================================
    // A token with an empty asset name
    // =========================================================================

    test("FromAsset for the empty asset name returns only the output with that asset") {
        // spec [kupmios.kupo.raw-pattern] [kupmios.node-matches-source]: the Kupo pattern is
        // {policy}. ; one output holds the empty name, the other only the name 41 of the policy
        val policy = scriptV3.scriptHash
        val named = AssetName.fromHex("41")
        val tx = build(
          _.mint(scriptV3, Map(AssetName.empty -> 1L, named -> 1L), Data.unit)
              .payTo(freshAddress, Value.asset(policy, AssetName.empty, 1, Coin.ada(2)))
              .payTo(freshAddress, Value.asset(policy, named, 1, Coin.ada(2)))
        )
        submitAndConfirm(tx)
        def holds(name: AssetName)(output: TransactionOutput) =
            output.value.assets.assets.get(policy).exists(_.contains(name))
        val outputs = tx.body.value.outputs.map(_.value)
        val withEmpty = TransactionInput(tx.id, outputs.indexWhere(holds(AssetName.empty)))
        val withNamed = TransactionInput(tx.id, outputs.indexWhere(holds(named)))
        assert(withEmpty != withNamed)

        val found = provider
            .findUtxos(UtxoQuery(UtxoSource.FromAsset(policy, AssetName.empty)))
            .await(30.seconds)
            .fold(error => fail(s"FromAsset failed: $error"), identity)
        assert(found.keySet.filter(_.transactionId == tx.id) == Set(withEmpty))
        assert(found.values.forall(holds(AssetName.empty)))

        // Kupo itself reads {policy}. as the empty name only, not as every name of the policy
        val raw = kupo
            .matches(s"${policy.toHex}.", unspentOnly = true)
            .await(30.seconds)
            .matches
            .map(_.input)
            .filter(_.transactionId == tx.id)
            .toSet
        assert(raw == Set(withEmpty))
    }

    // =========================================================================
    // A rejected transaction
    // =========================================================================

    test("a transaction that spends a spent input is rejected with a NodeSubmitError") {
        // spec [kupmios.ogmios.submit-rejected]
        // an input that the payment spent, with the output that Kupmios returned before
        val spentInput = paymentTx.body.value.inputs.toSet.find(fundedBefore.contains).get
        val spentOutput = fundedBefore(spentInput)
        val doubleSpend = TxBuilder(provider.cardanoInfo)
            .spend(Utxo(spentInput, spentOutput))
            .payTo(bobAddress, Value.ada(10))
            .complete(Map(spentInput -> spentOutput), freshAddress)
            .sign(freshSigner)
            .transaction
        provider.submit(doubleSpend).await(30.seconds) match {
            case Left(error: NodeSubmitError.ValidationError) =>
                // the real Ogmios rejects with its custom code 3997 and gives the reason of the
                // node in `data.error`, which the message must carry
                assert(error.errorCode.contains("3997"))
                assert(error.message.contains("All inputs are spent"), error.message)
            case other => fail(s"expected a NodeSubmitError, got $other")
        }
    }
}
