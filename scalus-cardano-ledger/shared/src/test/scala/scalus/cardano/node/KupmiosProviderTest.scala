package scalus.cardano.node

import org.scalatest.funsuite.AsyncFunSuite
import scalus.cardano.address.{Address, Network, ShelleyAddress, ShelleyDelegationPart, ShelleyPaymentPart}
import scalus.cardano.ledger.*
import scalus.cardano.node.OgmiosFixtures.*
import scalus.json.Json
import scalus.uplc.builtin.{platform, ByteString, Data}
import sttp.capabilities.Effect
import sttp.client4.{Backend, GenericRequest, Response, StringBody}
import sttp.client4.testing.{BackendStub, ResponseStub}
import sttp.monad.MonadError
import sttp.model.{Header, StatusCode}

import java.io.IOException
import java.util.concurrent.atomic.AtomicInteger
import scala.collection.mutable
import scala.concurrent.{ExecutionContext, Future}

/** [[KupmiosProvider]] over [[OgmiosProvider]] and [[KupoClient]], both on one stub backend. The
  * stub plays an Ogmios v7 and a Kupo v2.12.0 and records every request that reaches either of
  * them, in order.
  */
class KupmiosProviderTest extends AsyncFunSuite {

    // The tests that wait with BlockfrostProviderPlatform.delayFuture complete a Future from a
    // timer. On JS the serial context of AsyncFunSuite fails on that, so run on the global one.
    override implicit def executionContext: ExecutionContext = ExecutionContext.global

    private val ogmiosUrl = "http://ogmios.test:1337"
    private val kupoUrl = "http://kupo.test:1442"

    // ── Test data ──────────────────────────────────────────────────────────

    private def address(keyByte: Int): ShelleyAddress = ShelleyAddress(
      Network.Testnet,
      ShelleyPaymentPart.Key(
        AddrKeyHash.fromByteString(ByteString.fromArray(Array.fill(28)(keyByte.toByte)))
      ),
      ShelleyDelegationPart.Null
    )

    private val addrA = address(1)
    private val addrB = address(2)

    private def txId(byte: Int): TransactionHash =
        TransactionHash.fromByteString(ByteString.fromArray(Array.fill(32)(byte.toByte)))

    private def ref(byte: Int, index: Int): TransactionInput = TransactionInput(txId(byte), index)

    private val policyHex = "ab" * 28

    /** The datum 42 in CBOR, and its blake2b-256 hash. */
    private val datumCborHex = "182a"
    private val datumHashHex = platform.blake2b_256(ByteString.fromHex(datumCborHex)).toHex

    private def kupoMatchJson(input: TransactionInput, a: ShelleyAddress, lovelace: Long): String =
        s"""{"transaction_index": 0, "transaction_id": "${input.transactionId.toHex}",
           |  "output_index": ${input.index}, "address": "${a.toBech32.get}",
           |  "value": {"coins": $lovelace, "assets": {}},
           |  "datum_hash": null, "script_hash": null,
           |  "created_at": {"slot_no": 100, "header_hash": "${"44" * 32}"},
           |  "spent_at": null}""".stripMargin

    /** The Ogmios JSON of an output with an address and a value, the assets of the value too. */
    private def nodeUtxoJson(input: TransactionInput, out: TransactionOutput): String = {
        val assets = out.value.assets.assets.map { (policy, names) =>
            names
                .map((name, quantity) => s""""${name.bytes.toHex}": $quantity""")
                .mkString(s""", "${policy.toHex}": {""", ", ", "}")
        }.mkString
        s"""{"transaction": {"id": "${input.transactionId.toHex}"}, "index": ${input.index},
           |  "address": "${out.address.encode.get}",
           |  "value": {"ada": {"lovelace": ${out.value.coin.value}}$assets}}""".stripMargin
    }

    private def output(a: Address, lovelace: Long): TransactionOutput =
        TransactionOutput(a, Value.lovelace(lovelace), datumOption = None, scriptRef = None)

    /** An output at `a` with 3 ada and `quantity` of the asset `{policyHex}.{nameHex}`. */
    private def withAsset(a: Address, nameHex: String, quantity: Long): TransactionOutput =
        TransactionOutput(
          a,
          Value.asset(
            ScriptHash.fromHex(policyHex),
            AssetName.fromHex(nameHex),
            quantity,
            Coin(3000000)
          ),
          datumOption = None,
          scriptRef = None
        )

    // ── The stub of both services ──────────────────────────────────────────

    /** The two services, as one stub. `kupo` maps a Kupo pattern to the unspent outputs it matches,
      * `node` maps an output reference to the output that the node holds.
      */
    private class World {
        val kupo = mutable.Map.empty[String, Seq[(TransactionInput, ShelleyAddress, Long)]]
        val node = mutable.Map.empty[TransactionInput, TransactionOutput]
        val datums = mutable.Map.empty[String, String]
        @volatile var kupoDown = false
        @volatile var ogmiosDown = false
        @volatile var onKupoRequest: String => Unit = _ => ()

        /** The first this many requests to Kupo fail, as an unreachable host does. */
        @volatile var kupoFailsFirst = 0
        private val kupoAttempts = new AtomicInteger(0)

        /** Every request to Kupo, the failed ones too. */
        def kupoAttemptCount: Int = kupoAttempts.get

        /** Every request, in order: `kupo <url>` or `ogmios <method>`. */
        private val seen = mutable.ArrayBuffer.empty[String]
        private val utxoRequests = mutable.ArrayBuffer.empty[Seq[TransactionInput]]
        private val submitted = mutable.ArrayBuffer.empty[Json]

        def log: Seq[String] = synchronized(seen.toSeq)
        def kupoRequests: Seq[String] = log.collect { case s"kupo $url" => url }
        def ogmiosMethods: Seq[String] = log.collect { case s"ogmios $method" => method }

        /** The output references of each `queryLedgerState/utxo` request. */
        def utxoReferences: Seq[Seq[TransactionInput]] = synchronized(utxoRequests.toSeq)
        def submissions: Seq[Json] = synchronized(submitted.toSeq)

        private def record(entry: String): Unit = synchronized(seen += entry)

        private def kupoAnswer(url: String) = {
            record(s"kupo $url")
            onKupoRequest(url)
            val path = url.stripPrefix(s"$kupoUrl/")
            if path.startsWith("matches/") then {
                val pattern = path.stripPrefix("matches/").stripSuffix("?unspent")
                val found = synchronized(kupo.getOrElse(pattern, Seq.empty))
                ResponseStub.adjust(
                  found.map((i, a, l) => kupoMatchJson(i, a, l)).mkString("[", ",", "]"),
                  StatusCode.Ok,
                  Seq(Header("X-Most-Recent-Checkpoint", "500"))
                )
            } else
                ResponseStub.adjust(
                  synchronized(datums.getOrElse(path.stripPrefix("datums/"), "null"))
                )
        }

        private def ogmiosAnswer(body: Json) = {
            val method = body("method").str
            record(s"ogmios $method")
            def result(text: String) =
                ResponseStub.adjust(s"""{"jsonrpc": "2.0", "method": "$method", "result": $text}""")
            method match
                case "queryLedgerState/protocolParameters" => result(paramsJson)
                case "queryNetwork/genesisConfiguration" =>
                    result(
                      s"""{"era": "shelley", "startTime": "$mainnetStart", "networkMagic": 42,
                         |  "network": "mainnet", "epochLength": 432000,
                         |  "slotLength": {"milliseconds": 1000}}""".stripMargin
                    )
                case "queryLedgerState/eraSummaries" => result(mainnetSummaries)
                case "queryLedgerState/tip" =>
                    result(s"""{"slot": 123, "id": "${"55" * 32}", "height": 7}""")
                case "submitTransaction" =>
                    synchronized(submitted += body("params"))
                    result(s"""{"transaction": {"id": "${txId(0x77).toHex}"}}""")
                case "queryLedgerState/utxo" =>
                    val wanted = body("params")("outputReferences").arr.toSeq.map { r =>
                        TransactionInput(
                          TransactionHash.fromHex(r("transaction")("id").str),
                          r("index").num.toIntExact
                        )
                    }
                    synchronized(utxoRequests += wanted)
                    val held = synchronized(wanted.flatMap(i => node.get(i).map(i -> _)))
                    result(
                      held
                          .map(nodeUtxoJson)
                          .mkString("[", ",", "]")
                    )
                case other => fail(s"unexpected Ogmios request $other")
        }

        val backend: Backend[Future] = {
            val stub = BackendStub.asynchronousFuture.whenRequestMatchesPartial { case request =>
                val url = request.uri.toString
                if url.startsWith(kupoUrl) then kupoAnswer(url)
                else
                    request.body match
                        case StringBody(text, _, _) => ogmiosAnswer(Json.read(text))
                        case other                  => fail(s"unexpected body $other")
            }
            new Backend[Future] {
                override def send[T](
                    request: GenericRequest[T, Effect[Future]]
                ): Future[Response[T]] = {
                    val toKupo = request.uri.toString.startsWith(kupoUrl)
                    val down =
                        if toKupo then kupoAttempts.incrementAndGet() <= kupoFailsFirst || kupoDown
                        else ogmiosDown
                    if down then Future.failed(new IOException("connection refused"))
                    else stub.send(request)
                }
                override def close(): Future[Unit] = stub.close()
                override def monad: MonadError[Future] = stub.monad
            }
        }
    }

    private def providerOn(world: World): Future[KupmiosProvider] =
        OgmiosProvider
            .create(ogmiosUrl, world.backend)
            .map(ogmios => KupmiosProvider(ogmios, KupoClient(kupoUrl, world.backend)))

    /** A world where Kupo and the node agree on `inputs`, held by `a` with 3 ada each. */
    private def agreeing(pattern: String, inputs: TransactionInput*): World = {
        val world = new World
        world.kupo(pattern) = inputs.map((_, addrA, 3000000L))
        inputs.foreach(i => world.node(i) = output(addrA, 3000000))
        world
    }

    // ── Rules ──────────────────────────────────────────────────────────────

    test("KupmiosProvider takes the OgmiosProvider and the KupoClient, and shares the info") {
        // spec [kupmios.api.compose] [kupmios.api.shared-info] [kupmios.api.no-defaults]
        val world = new World
        for
            ogmios <- OgmiosProvider.create(ogmiosUrl, world.backend)
            // two arguments and no more: the constructor has no default parameter and no
            // ExecutionContext
            kupmios = KupmiosProvider(ogmios, KupoClient(kupoUrl, world.backend))
        yield
            assert(kupmios.cardanoInfo eq ogmios.cardanoInfo)
            assert(kupmios.executionContext eq ogmios.executionContext)
    }

    test("fetchLatestParams, currentSlot and submit go to Ogmios") {
        // spec [kupmios.delegate]
        val world = new World
        val transaction = Transaction(
          TransactionBody(
            TaggedSortedSet.empty,
            IndexedSeq(Sized(TransactionOutput(addrA, Value.lovelace(2000000)))),
            Coin(170000)
          )
        )
        for
            provider <- providerOn(world)
            params <- provider.fetchLatestParams
            slot <- provider.currentSlot
            submitted <- provider.submit(transaction)
        yield
            assert(params == ProtocolParams.fromOgmiosJson(paramsJson))
            assert(slot == 123L)
            assert(submitted == Right(txId(0x77)))
            assert(
              world.submissions.map(p => p("transaction")("cbor").str) ==
                  Seq(ByteString.fromArray(transaction.toCbor).toHex)
            )
            assert(world.kupoRequests.isEmpty)
    }

    test("every leaf source is served, with its Kupo pattern") {
        // spec [kupmios.all-sources]
        val keyHash = AddrKeyHash.fromByteString(ByteString.fromArray(Array.fill(28)(9.toByte)))
        val scriptHash = ScriptHash.fromHex("cd" * 28)
        val scriptAddress = ShelleyAddress(
          Network.Testnet,
          ShelleyPaymentPart.Script(scriptHash),
          ShelleyDelegationPart.Null
        )
        // the source, its Kupo pattern, and an output that the node holds and that matches it
        val cases: Seq[(UtxoSource, Option[String], TransactionInput, TransactionOutput)] = Seq(
          (UtxoSource.FromAddress(addrA), Some(addrA.toBech32.get), ref(1, 0), output(addrA, 3)),
          (
            UtxoSource.FromPaymentCredential(Credential.KeyHash(keyHash)),
            Some(s"${"09" * 28}/*"),
            ref(1, 0),
            output(address(9), 3)
          ),
          (
            UtxoSource.FromPaymentCredential(Credential.ScriptHash(scriptHash)),
            Some(s"${"cd" * 28}/*"),
            ref(1, 0),
            output(scriptAddress, 3)
          ),
          (
            UtxoSource.FromAsset(ScriptHash.fromHex(policyHex), AssetName.fromHex("4142")),
            Some(s"$policyHex.4142"),
            ref(1, 0),
            withAsset(addrA, "4142", 1)
          ),
          (
            UtxoSource.FromTransaction(txId(3)),
            Some(s"*@${txId(3).toHex}"),
            ref(3, 0),
            output(addrA, 3)
          ),
          (UtxoSource.FromInputs(Set(ref(1, 0))), None, ref(1, 0), output(addrA, 3))
        )
        Future
            .traverse(cases) { (source, pattern, input, held) =>
                val world = new World
                pattern.foreach(p => world.kupo(p) = Seq((input, addrA, 3L)))
                world.node(input) = held
                for
                    provider <- providerOn(world)
                    found <- provider.findUtxos(UtxoQuery(source))
                yield {
                    assert(found == Right(Map(input -> held)), source)
                    assert(
                      world.kupoRequests == pattern.map(p => s"$kupoUrl/matches/$p?unspent").toSeq,
                      source
                    )
                }
            }
            .map(_ => succeed)
    }

    test("Kupo is read first, the node second, and only unspent matches are asked for") {
        // spec [kupmios.find-then-confirm]
        val world = agreeing(addrA.toBech32.get, ref(1, 0))
        for
            provider <- providerOn(world)
            before = world.log.size
            _ <- provider.findUtxos(UtxoQuery(UtxoSource.FromAddress(addrA)))
        yield assert(
          world.log.drop(before) ==
              Seq(
                s"kupo $kupoUrl/matches/${addrA.toBech32.get}?unspent",
                "ogmios queryLedgerState/utxo"
              )
        )
    }

    test("an output that Kupo lists and the node does not hold is dropped") {
        // spec [kupmios.node-is-source], and the illustrative example of the spec: Kupo is one
        // block behind, a#0 was spent in the newest block and b#1 was created in it
        val a0 = ref(0xa, 0)
        val b1 = ref(0xb, 1)
        val c2 = ref(0xc, 2)
        val world = new World
        world.kupo(addrA.toBech32.get) = Seq((a0, addrA, 3000000L), (c2, addrA, 3000000L))
        world.node(b1) = output(addrA, 3000000)
        world.node(c2) = output(addrA, 3000000)
        for
            provider <- providerOn(world)
            found <- provider.findUtxos(UtxoQuery(UtxoSource.FromAddress(addrA)))
        yield
            assert(found == Right(Map(c2 -> output(addrA, 3000000))))
            assert(world.utxoReferences == Seq(Seq(a0, c2)))
    }

    test("the value of an output comes from the node, not from Kupo") {
        // spec [kupmios.node-output-data]: Kupo and the node agree on the address only
        val one = ref(1, 0)
        val world = new World
        world.kupo(addrA.toBech32.get) = Seq((one, addrA, 9000000L))
        world.node(one) = output(addrA, 4000000)
        for
            provider <- providerOn(world)
            found <- provider.findUtxos(UtxoQuery(UtxoSource.FromAddress(addrA)))
        yield assert(found == Right(Map(one -> output(addrA, 4000000))))
    }

    test("an output whose address at the node is not the queried address is dropped") {
        // spec [kupmios.node-matches-source] [kupmios.match-on-node-data]: Kupo lists the output
        // at addrA, the node holds it at addrB
        val (one, two) = (ref(1, 0), ref(2, 0))
        val world = new World
        world.kupo(addrA.toBech32.get) = Seq((one, addrA, 9000000L), (two, addrA, 3000000L))
        world.node(one) = output(addrB, 4000000)
        world.node(two) = output(addrA, 3000000)
        for
            provider <- providerOn(world)
            found <- provider.findUtxos(UtxoQuery(UtxoSource.FromAddress(addrA)))
        yield assert(found == Right(Map(two -> output(addrA, 3000000))))
    }

    test("FromAsset keeps the outputs that hold the asset at the node") {
        // spec [kupmios.node-matches-source], the illustrative example of the spec: Kupo returns
        // d#0 and e#1, the node holds both, and only d#0 holds the asset
        val d0 = ref(0xd, 0)
        val e1 = ref(0xe, 1)
        val world = new World
        world.kupo(s"$policyHex.4142") = Seq((d0, addrA, 3000000L), (e1, addrA, 3000000L))
        world.node(d0) = withAsset(addrA, "4142", 1)
        world.node(e1) = withAsset(addrA, "4143", 1) // another asset of the same policy
        for
            provider <- providerOn(world)
            found <- provider.findUtxos(
              UtxoQuery(
                UtxoSource.FromAsset(ScriptHash.fromHex(policyHex), AssetName.fromHex("4142"))
              )
            )
        yield
            assert(found == Right(Map(d0 -> withAsset(addrA, "4142", 1))))
            assert(world.utxoReferences.map(_.toSet) == Seq(Set(d0, e1)))
    }

    test("every leaf source is judged on the data of the node") {
        // spec [kupmios.match-on-node-data]: Kupo lists the output for each source, the node holds
        // an output that does not match it, so the result is empty
        val keyHash = AddrKeyHash.fromByteString(ByteString.fromArray(Array.fill(28)(9.toByte)))
        val cases: Seq[(UtxoSource, String, TransactionInput)] = Seq(
          (UtxoSource.FromAddress(addrB), addrB.toBech32.get, ref(1, 0)),
          (
            UtxoSource.FromPaymentCredential(Credential.KeyHash(keyHash)),
            s"${"09" * 28}/*",
            ref(1, 0)
          ),
          (
            UtxoSource.FromAsset(ScriptHash.fromHex(policyHex), AssetName.fromHex("4142")),
            s"$policyHex.4142",
            ref(1, 0)
          ),
          // the reference of the output is not of the transaction
          (UtxoSource.FromTransaction(txId(3)), s"*@${txId(3).toHex}", ref(4, 0))
        )
        Future
            .traverse(cases) { (source, pattern, input) =>
                val world = new World
                world.kupo(pattern) = Seq((input, addrA, 3000000L))
                world.node(input) = output(addrA, 3000000)
                for
                    provider <- providerOn(world)
                    found <- provider.findUtxos(UtxoQuery(source))
                yield
                    assert(found == Right(Map.empty), source)
                    assert(world.utxoReferences == Seq(Seq(input)), source)
            }
            .map(_ => succeed)
    }

    test("FromInputs goes to the node and never to Kupo") {
        // spec [kupmios.inputs-direct]
        val held = ref(1, 0)
        val missing = ref(2, 0)
        val world = new World
        world.node(held) = output(addrA, 3000000)
        for
            provider <- providerOn(world)
            found <- provider.findUtxos(UtxoQuery(UtxoSource.FromInputs(Set(held, missing))))
        yield
            assert(found == Right(Map(held -> output(addrA, 3000000))))
            assert(world.kupoRequests.isEmpty)
            assert(world.utxoReferences.map(_.toSet) == Seq(Set(held, missing)))
    }

    test("no match from Kupo means no request to the node") {
        // spec [kupmios.empty-short-circuit]
        val world = new World
        for
            provider <- providerOn(world)
            none <- provider.findUtxos(UtxoQuery(UtxoSource.FromAddress(addrA)))
            noInputs <- provider.findUtxos(UtxoQuery(UtxoSource.FromInputs(Set.empty)))
        yield
            assert(none == Right(Map.empty))
            assert(noInputs == Right(Map.empty))
            assert(world.kupoRequests.size == 1)
            assert(world.utxoReferences.isEmpty)
    }

    test("an And that no output satisfies sends nothing to the node") {
        // spec [kupmios.empty-short-circuit] [kupmios.combine-and]
        val world = new World
        world.kupo(addrA.toBech32.get) = Seq((ref(1, 0), addrA, 3000000L))
        world.kupo(s"*@${txId(3).toHex}") = Seq((ref(2, 0), addrA, 3000000L))
        for
            provider <- providerOn(world)
            found <- provider.findUtxos(
              UtxoQuery(UtxoSource.FromAddress(addrA) && UtxoSource.FromTransaction(txId(3)))
            )
        yield
            assert(found == Right(Map.empty))
            assert(world.utxoReferences.isEmpty)
    }

    test("at most 500 output references go in one request to the node") {
        // spec [kupmios.batch], over the matches of Kupo and over FromInputs
        val inputs = (0 until 1200).map(i => ref(i % 250, i / 250))
        val world = agreeing(addrA.toBech32.get, inputs*)
        for
            provider <- providerOn(world)
            byAddress <- provider.findUtxos(UtxoQuery(UtxoSource.FromAddress(addrA)))
            byAddressRequests = world.utxoReferences
            _ = assert(byAddressRequests.size == 3)
            byInputs <- provider.findUtxos(UtxoQuery(UtxoSource.FromInputs(inputs.toSet)))
        yield {
            assert(byAddress.map(_.keySet) == Right(inputs.toSet))
            assert(byInputs.map(_.keySet) == Right(inputs.toSet))
            assert(world.utxoReferences.forall(_.size <= 500))
            assert(byAddressRequests.flatten.toSet == inputs.toSet)
            assert(world.utxoReferences.flatten.size == 2400)
        }
    }

    test("Or sources ask the node once for the union, and keep what matches either side") {
        // spec [kupmios.combine-or] [kupmios.node-matches-source]
        val (r1, r2, r3, r4) = (ref(1, 0), ref(2, 0), ref(3, 0), ref(4, 0))
        val asset = s"$policyHex.4142"
        val world = new World
        world.kupo(addrA.toBech32.get) = Seq((r1, addrA, 3000000L), (r2, addrA, 3000000L))
        world.kupo(asset) = Seq((r2, addrA, 3000000L), (r3, addrA, 3000000L), (r4, addrA, 1L))
        world.node(r1) = output(addrA, 3000000) // the address side
        world.node(r2) = withAsset(addrA, "4142", 1) // both sides
        world.node(r3) = withAsset(addrB, "4142", 1) // the asset side
        world.node(r4) = output(addrB, 3000000) // neither side
        val source = UtxoSource.FromAddress(addrA) ||
            UtxoSource.FromAsset(ScriptHash.fromHex(policyHex), AssetName.fromHex("4142"))
        for
            provider <- providerOn(world)
            found <- provider.findUtxos(UtxoQuery(source))
        yield
            assert(found.map(_.keySet) == Right(Set(r1, r2, r3)))
            assert(world.utxoReferences.map(_.toSet) == Seq(Set(r1, r2, r3, r4)))
            assert(world.utxoReferences.flatten.size == 4)
    }

    test("And sources ask the node for the intersection, and keep what matches both sides") {
        // spec [kupmios.combine-and] [kupmios.node-matches-source]
        val (r1, r2, r3, r4) = (ref(1, 0), ref(2, 0), ref(3, 0), ref(4, 0))
        val asset = s"$policyHex.4142"
        val world = new World
        world.kupo(addrA.toBech32.get) = Seq(r1, r2, r4).map((_, addrA, 3000000L))
        world.kupo(asset) = Seq(r2, r3, r4).map((_, addrA, 3000000L))
        Seq(r1, r3).foreach(i => world.node(i) = withAsset(addrA, "4142", 1))
        world.node(r2) = withAsset(addrA, "4142", 1)
        world.node(r4) = output(addrA, 3000000) // Kupo lists it under both, it has no asset
        val source = UtxoSource.FromAddress(addrA) &&
            UtxoSource.FromAsset(ScriptHash.fromHex(policyHex), AssetName.fromHex("4142"))
        for
            provider <- providerOn(world)
            found <- provider.findUtxos(UtxoQuery(source))
        yield
            assert(found.map(_.keySet) == Right(Set(r2)))
            assert(world.utxoReferences.map(_.toSet) == Seq(Set(r2, r4)))
    }

    test("the FromInputs side of an And needs no Kupo match") {
        // spec [kupmios.and-inputs-direct]: Kupo has not indexed the input, as for a genesis
        // output; the node holds it at addrA and the other at addrB
        val (atA, atB) = (ref(1, 0), ref(2, 0))
        val world = new World
        world.node(atA) = output(addrA, 3000000)
        world.node(atB) = output(addrB, 3000000)
        val inputs = UtxoSource.FromInputs(Set(atA, atB))
        for
            provider <- providerOn(world)
            left <- provider.findUtxos(UtxoQuery(inputs && UtxoSource.FromAddress(addrA)))
            right <- provider.findUtxos(UtxoQuery(UtxoSource.FromAddress(addrA) && inputs))
        yield
            assert(left == Right(Map(atA -> output(addrA, 3000000))))
            assert(right == left)
            assert(world.kupoRequests.isEmpty)
            assert(world.utxoReferences.map(_.toSet) == Seq(Set(atA, atB), Set(atA, atB)))
    }

    test("limit counts the outputs that the node confirmed, not the matches of Kupo") {
        // spec [kupmios.filter-after-confirm]
        val (r1, r2, r3) = (ref(1, 0), ref(2, 0), ref(3, 0))
        val world = new World
        world.kupo(addrA.toBech32.get) = Seq(r1, r2, r3).map((_, addrA, 3000000L))
        world.node(r1) = output(addrA, 3000000)
        world.node(r3) = output(addrA, 3000000)
        for
            provider <- providerOn(world)
            found <- provider.findUtxos(UtxoQuery(UtxoSource.FromAddress(addrA)).limit(2))
        yield assert(found.map(_.keySet) == Right(Set(r1, r3)))
    }

    test("an address that cannot be encoded is NotSupported, with the query of the caller") {
        // spec [kupmios.find-then-confirm]: a network that has no bech32 prefix has no encoding
        val unencodable = addrA.copy(network = Network.Other(5))
        val query = UtxoQuery(UtxoSource.FromAddress(unencodable)) && UtxoFilter.MinLovelace(
          Coin(1000000)
        )
        val world = new World
        for
            provider <- providerOn(world)
            result <- provider.findUtxos(query)
        yield
            assert(result.left.exists {
                case UtxoQueryError.NotSupported(q, _) => q == query
                case _                                 => false
            })
            assert(world.kupoRequests.isEmpty)
    }

    test("an asset with an empty name is asked for as {policy}.") {
        // spec [kupmios.all-sources]: confirmed against a real Kupo
        val one = ref(1, 0)
        val world = agreeing(s"$policyHex.", one)
        world.node(one) = withAsset(addrA, "", 1)
        for
            provider <- providerOn(world)
            found <- provider.findUtxos(
              UtxoQuery(UtxoSource.FromAsset(ScriptHash.fromHex(policyHex), AssetName.empty))
            )
        yield
            assert(found.map(_.keySet) == Right(Set(one)))
            assert(world.kupoRequests == Seq(s"$kupoUrl/matches/$policyHex.?unspent"))
    }

    test("filter and minTotal apply to the outputs of the node") {
        // spec [kupmios.filter-after-confirm]
        val (r1, r2, r3) = (ref(1, 0), ref(2, 0), ref(3, 0))
        val world = new World
        // Kupo says 9 ada for r1 and 1 ada for r2, the node says the opposite
        world.kupo(addrA.toBech32.get) =
            Seq((r1, addrA, 9000000L), (r2, addrA, 1000000L), (r3, addrA, 3000000L))
        world.node(r1) = output(addrA, 1000000)
        world.node(r2) = output(addrA, 9000000)
        world.node(r3) = output(addrA, 3000000)
        val query = UtxoQuery(UtxoSource.FromAddress(addrA))
        for
            provider <- providerOn(world)
            filtered <- provider.findUtxos(query && UtxoFilter.MinLovelace(Coin(2000000)))
            enough <- provider.findUtxos(query.minTotal(Coin(9000000)))
        yield
            assert(filtered.map(_.keySet) == Right(Set(r2, r3)))
            // the outputs come in the order of the node's answer: r1 has 1 ada and r2 9 ada there,
            // so 9 ada is reached with r1 and r2. With the values of Kupo, r1 alone would do.
            assert(enough.map(_.keySet) == Right(Set(r1, r2)))
    }

    test("skip counts the outputs that the node confirmed, not the matches of Kupo") {
        // spec [kupmios.filter-after-confirm]
        val (r1, r2, r3) = (ref(1, 0), ref(2, 0), ref(3, 0))
        val world = new World
        world.kupo(addrA.toBech32.get) = Seq(r1, r2, r3).map((_, addrA, 3000000L))
        world.node(r2) = output(addrA, 3000000) // the node dropped r1
        world.node(r3) = output(addrA, 3000000)
        for
            provider <- providerOn(world)
            found <- provider.findUtxos(UtxoQuery(UtxoSource.FromAddress(addrA)).skip(1))
        yield
            // a skip of 1 on the 3 matches of Kupo would leave r2 and r3, both held by the node
            assert(found.map(_.size) == Right(1))
            assert(found.exists(_.keySet.subsetOf(Set(r2, r3))))
    }

    test("an Or of two queries is combined and paginated after the node confirmed") {
        // spec [kupmios.combine-or] [kupmios.filter-after-confirm]
        val (r1, r2, r3) = (ref(1, 0), ref(2, 0), ref(3, 0))
        val world = new World
        world.kupo(addrA.toBech32.get) = Seq((r1, addrA, 3000000L), (r2, addrA, 3000000L))
        world.kupo(s"*@${txId(3).toHex}") = Seq((r3, addrA, 3000000L))
        Seq(r1, r3).foreach(i => world.node(i) = output(addrA, 3000000))
        val query = UtxoQuery(UtxoSource.FromAddress(addrA)) ||
            UtxoQuery(UtxoSource.FromTransaction(txId(3)))
        for
            provider <- providerOn(world)
            all <- provider.findUtxos(query)
            limited <- provider.findUtxos(query.limit(1))
        yield
            assert(all.map(_.keySet) == Right(Set(r1, r3)))
            assert(limited.map(_.size) == Right(1))
    }

    test("getDatum returns what KupoClient.datum returns") {
        // spec [kupmios.datum]
        val world = new World
        world.datums(datumHashHex) = s"""{"datum": "$datumCborHex"}"""
        val known: DataHash = Hash(ByteString.fromHex(datumHashHex))
        val unknown: DataHash = Hash(ByteString.fromHex("23" * 32))
        for
            provider <- providerOn(world)
            found <- provider.getDatum(known)
            missing <- provider.getDatum(unknown)
        yield
            assert(found == Some(Data.I(42)))
            assert(missing.isEmpty)
            assert(
              world.kupoRequests == Seq(
                s"$kupoUrl/datums/$datumHashHex",
                s"$kupoUrl/datums/${"23" * 32}"
              )
            )
            assert(world.utxoReferences.isEmpty)
    }

    test("getDatum fails when the datum from Kupo does not hash to the requested hash") {
        // spec [kupmios.datum-verified]: Kupo answers for the hash of 42 with the datum 43
        val world = new World
        world.datums(datumHashHex) = """{"datum": "182b"}"""
        for
            provider <- providerOn(world)
            failed <- provider.getDatum(Hash(ByteString.fromHex(datumHashHex))).failed
        yield assert(failed.getMessage.contains(datumHashHex), failed)
    }

    test("getDatum hashes the bytes of Kupo, not a new encoding of the datum") {
        // spec [kupmios.datum-verified]: 42 as a two-byte integer (19002a) is valid CBOR that
        // decodes to the same Data as 182a, and has another hash
        val longForm = "19002a"
        val longHashHex = platform.blake2b_256(ByteString.fromHex(longForm)).toHex
        val world = new World
        world.datums(longHashHex) = s"""{"datum": "$longForm"}"""
        for
            provider <- providerOn(world)
            found <- provider.getDatum(Hash(ByteString.fromHex(longHashHex)))
        yield assert(found == Some(Data.I(42)))
    }

    // ── checkTransaction and pollForConfirmation ───────────────────────────

    private val txPattern = s"*@${txId(3).toHex}"

    test("checkTransaction asks Kupo for every match of the transaction, spent or not") {
        // spec [kupmios.tx-status.query]
        val world = agreeing(txPattern, ref(3, 0))
        for
            provider <- providerOn(world)
            _ <- provider.checkTransaction(txId(3))
        yield assert(world.kupoRequests == Seq(s"$kupoUrl/matches/$txPattern"))
    }

    test("checkTransaction is Confirmed with one match or more, NotFound with none") {
        // spec [kupmios.tx-status.result] [kupmios.tx-status.no-pending]
        val one = agreeing(txPattern, ref(3, 0))
        val many = agreeing(txPattern, ref(3, 0), ref(3, 1), ref(3, 2))
        val none = new World
        for
            confirmedOne <- providerOn(one).flatMap(_.checkTransaction(txId(3)))
            confirmedMany <- providerOn(many).flatMap(_.checkTransaction(txId(3)))
            notFound <- providerOn(none).flatMap(_.checkTransaction(txId(3)))
        yield {
            assert(confirmedOne == TransactionStatus.Confirmed)
            assert(confirmedMany == TransactionStatus.Confirmed)
            assert(notFound == TransactionStatus.NotFound)
            assert(
              Seq(confirmedOne, confirmedMany, notFound).forall(_ != TransactionStatus.Pending)
            )
            assert(one.ogmiosMethods.count(_ == "queryLedgerState/utxo") == 0)
        }
    }

    /** A world where Kupo indexes the transaction at its `n`-th match request. */
    private def confirmingAt(n: Int): World = {
        val world = new World
        val calls = new java.util.concurrent.atomic.AtomicInteger(0)
        world.onKupoRequest = _ =>
            if calls.incrementAndGet() >= n then
                world.synchronized { world.kupo(txPattern) = Seq((ref(3, 0), addrA, 1L)) }
        world
    }

    test("pollForConfirmation calls checkTransaction until Confirmed") {
        // spec [kupmios.poll.loop]
        val world = confirmingAt(3)
        for
            provider <- providerOn(world)
            status <- provider.pollForConfirmation(txId(3), 10, 1)
        yield
            assert(status == TransactionStatus.Confirmed)
            assert(world.kupoRequests.size == 3)
    }

    test("pollForConfirmation waits delayMs between two calls") {
        // spec [kupmios.poll.delay]: 3 calls leave 2 waits
        val world = confirmingAt(3)
        for
            provider <- providerOn(world)
            start = System.nanoTime()
            status <- provider.pollForConfirmation(txId(3), 10, 100)
        yield {
            val elapsedMs = (System.nanoTime() - start) / 1000000
            assert(status == TransactionStatus.Confirmed)
            assert(elapsedMs >= 190L, s"elapsed $elapsedMs ms")
        }
    }

    test("pollForConfirmation stops after maxAttempts and returns the last status") {
        // spec [kupmios.poll.last-status] [kupmios.poll.loop]
        val world = new World
        for
            provider <- providerOn(world)
            status <- provider.pollForConfirmation(txId(3), 4, 1)
        yield
            assert(status == TransactionStatus.NotFound)
            assert(world.kupoRequests.size == 4)
    }

    test("a failed checkTransaction call counts as one call with the status NotFound") {
        // spec [kupmios.poll.failed-call]
        val world = confirmingAt(1)
        world.kupoFailsFirst = 2
        for
            provider <- providerOn(world)
            status <- provider.pollForConfirmation(txId(3), 10, 1)
        yield
            assert(status == TransactionStatus.Confirmed)
            assert(world.kupoAttemptCount == 3)
    }

    test("pollForConfirmation returns NotFound after maxAttempts failed calls") {
        // spec [kupmios.poll.failed-call]
        val world = new World
        for
            provider <- providerOn(world)
            _ = world.kupoDown = true
            status <- provider.pollForConfirmation(txId(3), 4, 1)
            // checkTransaction itself still fails on a failure of Kupo
            failed <- provider.checkTransaction(txId(3)).failed
        yield
            assert(status == TransactionStatus.NotFound)
            assert(world.kupoAttemptCount == 5) // 4 polls and the direct call
            assert(failed.isInstanceOf[IOException])
    }

    // ── failures ───────────────────────────────────────────────────────────

    test("a failed request to Kupo or to the node is UtxoQueryError.NetworkError") {
        // spec [kupmios.query-transport]
        val query = UtxoQuery(UtxoSource.FromAddress(addrA))
        val kupoFails = agreeing(addrA.toBech32.get, ref(1, 0))
        val nodeFails = agreeing(addrA.toBech32.get, ref(1, 0))
        val inputsFail = new World
        for
            kupoProvider <- providerOn(kupoFails)
            nodeProvider <- providerOn(nodeFails)
            inputsProvider <- providerOn(inputsFail)
            _ = kupoFails.kupoDown = true
            _ = nodeFails.ogmiosDown = true
            _ = inputsFail.ogmiosDown = true
            fromKupo <- kupoProvider.findUtxos(query)
            fromNode <- nodeProvider.findUtxos(query)
            fromInputs <- inputsProvider.findUtxos(
              UtxoQuery(UtxoSource.FromInputs(Set(ref(1, 0))))
            )
        yield
            assert(fromKupo.left.exists(_.isInstanceOf[UtxoQueryError.NetworkError]))
            assert(fromNode.left.exists(_.isInstanceOf[UtxoQueryError.NetworkError]))
            assert(fromInputs.left.exists(_.isInstanceOf[UtxoQueryError.NetworkError]))
            // Kupo failed first, so the node was never asked
            assert(kupoFails.utxoReferences.isEmpty)
    }
}
