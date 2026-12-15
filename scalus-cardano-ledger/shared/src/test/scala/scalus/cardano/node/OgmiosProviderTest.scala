package scalus.cardano.node

import org.scalatest.funsuite.AsyncFunSuite
import scalus.cardano.address.{Address, Network, ShelleyAddress, ShelleyDelegationPart, ShelleyPaymentPart}
import scalus.cardano.ledger.*
import scalus.cardano.node.OgmiosFixtures.*
import scalus.json.Json
import scalus.uplc.builtin.{ByteString, Data}
import sttp.capabilities.Effect
import sttp.client4.{Backend, GenericRequest, Response, StringBody}
import sttp.client4.testing.{BackendStub, ResponseStub, StubBody}
import sttp.monad.MonadError
import sttp.model.{Method, StatusCode}

import java.io.IOException
import scala.collection.mutable
import scala.concurrent.{ExecutionContext, Future}

/** [[OgmiosProvider]] against a stub of Ogmios v7. The stub answers with JSON that is written by
  * hand from the Ogmios schema, and records each JSON-RPC request that the provider sends.
  */
class OgmiosProviderTest extends AsyncFunSuite {

    // The tests that wait with BlockfrostProviderPlatform.delayFuture complete a Future from a
    // timer. On JS the serial context of AsyncFunSuite fails on that, so run on the global one.
    override implicit def executionContext: ExecutionContext = ExecutionContext.global

    private val baseUrl = "http://ogmios.test:1337"

    // ── Test data ──────────────────────────────────────────────────────────

    private def address(keyByte: Int): ShelleyAddress = ShelleyAddress(
      Network.Testnet,
      ShelleyPaymentPart.Key(
        AddrKeyHash.fromByteString(ByteString.fromArray(Array.fill(28)(keyByte.toByte)))
      ),
      ShelleyDelegationPart.Null
    )

    private val addr1 = address(1)

    private def txId(byte: Int): TransactionHash =
        TransactionHash.fromByteString(ByteString.fromArray(Array.fill(32)(byte.toByte)))

    private val policy = "ab" * 28
    private val v2Cbor = "46010000222601"
    private val keyHash = "cd" * 28

    private def bech32(a: ShelleyAddress): String = a.toBech32.get

    /** An Ogmios UTxO entry. `extra` is the rest of the fields, as JSON members. */
    private def utxoJson(
        tx: TransactionHash,
        index: Int,
        a: ShelleyAddress,
        extra: String
    ): String =
        s"""{"transaction": {"id": "${tx.toHex}"}, "index": $index, "address": "${bech32(a)}",
           |  "value": {"ada": {"lovelace": 3000000}}$extra}""".stripMargin

    // ── The stub backend ───────────────────────────────────────────────────

    private case class Recorded(
        httpMethod: Method,
        url: String,
        contentType: Option[String],
        body: Json
    ) {
        def method: String = body("method").str
        def params: Option[Json] = body.get("params")
    }

    private type Reply = Response[StubBody]

    private def success(result: String): Reply =
        ResponseStub.adjust(s"""{"jsonrpc": "2.0", "method": "x", "result": $result}""")

    private def failure(
        code: Int,
        message: String,
        data: String = "{}",
        status: StatusCode = StatusCode.Ok
    ): Reply =
        ResponseStub.adjust(
          s"""{"jsonrpc": "2.0", "method": "x",
             |  "error": {"code": $code, "message": "$message", "data": $data}}""".stripMargin,
          status
        )

    /** A backend that fails every request, as an unreachable host does, once `down` is set. */
    private class SwitchBackend(delegate: Backend[Future]) extends Backend[Future] {
        @volatile var down = false

        override def send[T](request: GenericRequest[T, Effect[Future]]): Future[Response[T]] =
            if down then Future.failed(new IOException("connection refused"))
            else delegate.send(request)

        override def close(): Future[Unit] = delegate.close()

        override def monad: MonadError[Future] = delegate.monad
    }

    private class Stub(answer: Recorded => Reply) {
        private val requests = mutable.ArrayBuffer.empty[Recorded]

        def all: Seq[Recorded] = synchronized(requests.toSeq)

        def recorded(method: String): Seq[Recorded] = all.filter(_.method == method)

        val backend: SwitchBackend = new SwitchBackend(
          BackendStub.asynchronousFuture.whenRequestMatchesPartial { case request =>
              val text = request.body match
                  case StringBody(s, _, _) => s
                  case other               => fail(s"unexpected body $other")
              val seen = Recorded(
                request.method,
                request.uri.toString,
                request.header("Content-Type"),
                Json.read(text)
              )
              synchronized(requests += seen)
              answer(seen)
          }
        )
    }

    /** What a healthy node answers to the three requests of the factory. */
    private def factoryAnswer(
        startTime: String = mainnetStart,
        network: String = "mainnet",
        summaries: String = mainnetSummaries
    ): PartialFunction[String, String] = {
        case "queryLedgerState/protocolParameters" => paramsJson
        case "queryNetwork/genesisConfiguration"   => genesisJson(startTime, network)
        case "queryLedgerState/eraSummaries"       => summaries
    }

    private def stubWith(
        extra: PartialFunction[Recorded, Reply] = PartialFunction.empty,
        factory: PartialFunction[String, String] = factoryAnswer()
    ): Stub = new Stub(r =>
        extra.applyOrElse(
          r,
          (r: Recorded) =>
              factory
                  .andThen(success)
                  .applyOrElse(r.method, (m: String) => fail(s"unexpected request $m"))
        )
    )

    private def providerOn(stub: Stub): Future[OgmiosProvider] =
        OgmiosProvider.create(baseUrl, stub.backend)

    // ── Rules ──────────────────────────────────────────────────────────────

    test("the factory sends JSON-RPC 2.0 POST requests to the base URL") {
        // spec [kupmios.ogmios.http-post] [kupmios.api.ogmios-factory]
        val stub = stubWith()
        providerOn(stub).map { _ =>
            assert(
              stub.all.map(_.method).toSet == Set(
                "queryLedgerState/protocolParameters",
                "queryNetwork/genesisConfiguration",
                "queryLedgerState/eraSummaries"
              )
            )
            assert(stub.all.size == 3)
            stub.all.foreach { r =>
                assert(r.httpMethod == Method.POST)
                assert(r.url == baseUrl)
                assert(r.contentType.exists(_.startsWith("application/json")))
                assert(r.body("jsonrpc").str == "2.0")
            }
            val params = stub.all.map(r => r.method -> r.params).toMap
            assert(params("queryLedgerState/protocolParameters").isEmpty)
            assert(params("queryLedgerState/eraSummaries").isEmpty)
            assert(
              params("queryNetwork/genesisConfiguration").map(Json.write) ==
                  Some("""{"era":"shelley"}""")
            )
        }
    }

    test("a base URL with a trailing slash gives requests to the URL without it") {
        val stub = stubWith {
            case r if r.method == "queryLedgerState/tip" => success("""{"slot": 7}""")
        }
        for
            // the factory with the ExecutionContext as an ordinary parameter
            provider <- OgmiosProvider.create(s"$baseUrl/", stub.backend, executionContext)
            _ <- provider.currentSlot
        yield
            assert(stub.all.size == 4)
            assert(stub.all.forall(_.url == baseUrl), stub.all.map(_.url).toString)
    }

    test("the parameters of cardanoInfo and fetchLatestParams come from fromOgmiosJson") {
        // spec [kupmios.ogmios.params]
        val stub = stubWith()
        val expected = ProtocolParams.fromOgmiosJson(paramsJson)
        for
            provider <- providerOn(stub)
            fetched <- provider.fetchLatestParams
        yield
            assert(provider.cardanoInfo.protocolParams == expected)
            assert(fetched == expected)
            // once for the factory, once for fetchLatestParams
            assert(stub.recorded("queryLedgerState/protocolParameters").size == 2)
    }

    test("the mainnet era summary and startTime give SlotConfig.mainnet") {
        // spec [kupmios.ogmios.slot-config] test vector
        providerOn(stubWith()).map { provider =>
            assert(provider.cardanoInfo.slotConfig == SlotConfig.mainnet)
        }
    }

    test("SlotConfig is built from the last era summary, in the units of the table") {
        // spec [kupmios.ogmios.slot-config]
        // startTime 2020-01-01T00:00:00Z = 1577836800000 ms
        val summaries =
            s"[${eraSummary(0, 0, 0, 20000, 21600)}, ${eraSummary(100, 7, 3, 500, 600)}]"
        val stub = stubWith(factory =
            factoryAnswer(startTime = "2020-01-01T00:00:00Z", summaries = summaries)
        )
        providerOn(stub).map { provider =>
            assert(
              provider.cardanoInfo.slotConfig ==
                  SlotConfig(
                    zeroTime = 1577836800000L + 100 * 1000,
                    zeroSlot = 7,
                    slotLength = 500,
                    epochLength = 600,
                    zeroEpoch = 3
                  )
            )
        }
    }

    test("a startTime with fractional seconds is read") {
        // spec [kupmios.ogmios.slot-config]
        val summaries = s"[${eraSummary(0, 0, 0, 1000, 432000)}]"
        val stub = stubWith(factory =
            factoryAnswer(startTime = "2020-01-01T00:00:00.5Z", summaries = summaries)
        )
        providerOn(stub).map { provider =>
            assert(provider.cardanoInfo.slotConfig.zeroTime == 1577836800500L)
        }
    }

    test("Network comes from the network field of the Shelley genesis") {
        // spec [kupmios.ogmios.network]
        for
            mainnet <- providerOn(stubWith())
            testnet <- providerOn(stubWith(factory = factoryAnswer(network = "testnet")))
        yield
            assert(mainnet.cardanoInfo.network == Network.Mainnet)
            assert(testnet.cardanoInfo.network == Network.Testnet)
    }

    test("currentSlot is the slot of the tip") {
        val stub = stubWith {
            case r if r.method == "queryLedgerState/tip" =>
                success("""{"slot": 4492900, "id": "%s"}""".format("ef" * 32))
        }
        for
            provider <- providerOn(stub)
            slot <- provider.currentSlot
        yield
            assert(slot == 4492900L)
            assert(stub.recorded("queryLedgerState/tip").map(_.params) == Seq(None))
    }

    test("currentSlot is 0 when the tip is origin") {
        val stub = stubWith {
            case r if r.method == "queryLedgerState/tip" => success("\"origin\"")
        }
        for
            provider <- providerOn(stub)
            slot <- provider.currentSlot
        yield assert(slot == 0L)
    }

    // An Ogmios v7 answer with one output of every kind that the provider decodes
    private val nativeCbor = "8200581c" + keyHash
    private val allOutputs: Seq[(TransactionInput, String)] = Seq(
      (
        TransactionInput(txId(0xa0), 0),
        utxoJson(txId(0xa0), 0, addr1, "")
      ),
      (
        TransactionInput(txId(0xa1), 1),
        utxoJson(txId(0xa1), 1, addr1, s""", "datum": "182a"""")
      ),
      (
        TransactionInput(txId(0xa2), 2),
        utxoJson(txId(0xa2), 2, addr1, s""", "datumHash": "${"11" * 32}"""")
      ),
      (
        TransactionInput(txId(0xa3), 3),
        utxoJson(
          txId(0xa3),
          3,
          addr1,
          s""", "script": {"language": "plutus:v2", "cbor": "$v2Cbor"}"""
        )
      ),
      (
        TransactionInput(txId(0xa4), 4),
        utxoJson(
          txId(0xa4),
          4,
          addr1,
          s""", "script": {"language": "native", "cbor": "$nativeCbor",
             |  "json": {"clause": "signature", "from": "$keyHash"}}""".stripMargin
        )
      ),
      (
        TransactionInput(txId(0xa5), 5),
        utxoJson(
          txId(0xa5),
          5,
          addr1,
          s""", "script": {"language": "native",
             |  "json": {"clause": "all", "from": [
             |    {"clause": "signature", "from": "$keyHash"},
             |    {"clause": "any", "from": [{"clause": "before", "slot": 100},
             |                              {"clause": "after", "slot": 50}]},
             |    {"clause": "some", "atLeast": 1, "from": [{"clause": "signature", "from": "$keyHash"}]}
             |  ]}}""".stripMargin
        )
      )
    )

    /** An output with native assets and a lovelace amount above Int. */
    private val assetOutput =
        s"""{"transaction": {"id": "${txId(0xa6).toHex}"}, "index": 6, "address": "${bech32(
            addr1
          )}",
           |  "value": {"ada": {"lovelace": 5000000000}, "$policy": {"706174617465": 1337, "": 2}}}""".stripMargin

    private def utxoAnswer(entries: String*): String = entries.mkString("[", ",", "]")

    private def byAddress(
        address: ShelleyAddress,
        entries: String*
    ): PartialFunction[Recorded, Reply] = {
        case r
            if r.method == "queryLedgerState/utxo" &&
                r.params.exists(
                  _.get("addresses").exists(_.arr.map(_.str).toSeq == Seq(bech32(address)))
                ) =>
            success(utxoAnswer(entries*))
    }

    test("FromAddress asks for the address and decodes every kind of output") {
        // spec [kupmios.ogmios.sources] [kupmios.ogmios.native-script]
        val stub = stubWith(byAddress(addr1, (allOutputs.map(_._2) :+ assetOutput)*))
        for
            provider <- providerOn(stub)
            result <- provider.findUtxos(UtxoQuery(UtxoSource.FromAddress(addr1)))
        yield
            val request = stub.recorded("queryLedgerState/utxo").head
            assert(Json.write(request.params.get) == s"""{"addresses":["${bech32(addr1)}"]}""")
            val utxos = result.toOption.get
            assert(utxos.size == 7)
            def out(i: Int) = utxos(TransactionInput(txId(0xa0 + i), i))

            // an output of Ada only
            assert(out(0).address == addr1)
            assert(out(0).value == Value.lovelace(3000000))
            assert(out(0).datumOption.isEmpty && out(0).scriptRef.isEmpty)
            // inline datum is base16 CBOR; datumHash alone is a hash
            assert(out(1).datumOption == Some(DatumOption.Inline(Data.I(42))))
            assert(
              out(2).datumOption == Some(DatumOption.Hash(Hash(ByteString.fromHex("11" * 32))))
            )
            // a Plutus reference script
            assert(out(3).scriptRef == Some(ScriptRef(Script.PlutusV2(ByteString.fromHex(v2Cbor)))))
            // a native script is read from cbor when present ...
            assert(
              out(4).scriptRef ==
                  Some(
                    ScriptRef(
                      Script.Native
                          .fromCbor(ByteString.fromHex(nativeCbor).bytes, ProtocolVersion.conwayPV)
                    )
                  )
            )
            // ... and from json when cbor is absent
            val keyHashValue = AddrKeyHash.fromByteString(ByteString.fromHex(keyHash))
            val timelock = Timelock.AllOf(
              IndexedSeq(
                Timelock.Signature(keyHashValue),
                Timelock.AnyOf(IndexedSeq(Timelock.TimeExpire(100), Timelock.TimeStart(50))),
                Timelock.MOf(1, IndexedSeq(Timelock.Signature(keyHashValue)))
              )
            )
            assert(out(5).scriptRef == Some(ScriptRef(Script.Native(timelock))))
            // native assets and an amount above Int
            val assets = utxos(TransactionInput(txId(0xa6), 6)).value
            assert(assets.coin == Coin(5000000000L))
            assert(
              assets.assets.assets(ScriptHash.fromHex(policy)) ==
                  Map(
                    AssetName(ByteString.fromHex("706174617465")) -> 1337L,
                    AssetName(ByteString.empty) -> 2L
                  )
            )
    }

    test("FromInputs asks for the output references") {
        // spec [kupmios.ogmios.sources]
        val inputs = Set(TransactionInput(txId(0xa0), 0), TransactionInput(txId(0xa1), 1))
        val stub = stubWith {
            case r if r.method == "queryLedgerState/utxo" =>
                success(utxoAnswer(allOutputs.take(2).map(_._2)*))
        }
        for
            provider <- providerOn(stub)
            result <- provider.findUtxos(UtxoQuery(UtxoSource.FromInputs(inputs)))
        yield
            val refs = stub.recorded("queryLedgerState/utxo").head.params.get("outputReferences")
            assert(
              refs.arr.map(r => (r("transaction")("id").str, r("index").num.toInt)).toSet ==
                  inputs.map(i => (i.transactionId.toHex, i.index))
            )
            assert(result.toOption.get.keySet == inputs)
    }

    test("FromInputs returns the outputs that the node has, not an error for the others") {
        // spec [kupmios.ogmios.sources]: a spent input is missing from the answer
        val asked = Set(TransactionInput(txId(0xa0), 0), TransactionInput(txId(0xa1), 1))
        val stub = stubWith {
            case r if r.method == "queryLedgerState/utxo" =>
                success(utxoAnswer(allOutputs.head._2))
        }
        for
            provider <- providerOn(stub)
            result <- provider.findUtxos(UtxoQuery(UtxoSource.FromInputs(asked)))
        yield
            assert(stub.recorded("queryLedgerState/utxo").size == 1)
            assert(result.toOption.get.keySet == Set(TransactionInput(txId(0xa0), 0)))
    }

    test("at most 500 output references go in one request") {
        // spec [kupmios.batch]
        val inputs = (0 until 1001).map(i => TransactionInput(txId(0xb0), i)).toSet
        val stub = stubWith {
            case r if r.method == "queryLedgerState/utxo" =>
                val entries = r.params.get("outputReferences").arr.map { ref =>
                    utxoJson(
                      TransactionHash.fromHex(ref("transaction")("id").str),
                      ref("index").num.toInt,
                      addr1,
                      ""
                    )
                }
                success(utxoAnswer(entries.toSeq*))
        }
        for
            provider <- providerOn(stub)
            result <- provider.findUtxos(UtxoQuery(UtxoSource.FromInputs(inputs)))
        yield
            val sizes = stub
                .recorded("queryLedgerState/utxo")
                .map(_.params.get("outputReferences").arr.size)
            assert(sizes.sorted == Seq(1, 500, 500))
            assert(result.toOption.get.keySet == inputs)
    }

    test("the batches of one query go to the node one after the other") {
        // spec [kupmios.ogmios.sequential-batches]
        val inputs = (0 until 1001).map(i => TransactionInput(txId(0xb0), i)).toSet
        val stub = stubWith {
            case r if r.method == "queryLedgerState/utxo" => success(utxoAnswer())
        }
        // each answer comes 20 ms late, and the backend counts the requests in flight
        object counter {
            var inFlight = 0
            var most = 0
        }
        val slow = new Backend[Future] {
            override def send[T](
                request: GenericRequest[T, Effect[Future]]
            ): Future[Response[T]] = {
                counter.synchronized {
                    counter.inFlight += 1
                    counter.most = math.max(counter.most, counter.inFlight)
                }
                BlockfrostProviderPlatform
                    .delayFuture(20)
                    .flatMap(_ => stub.backend.send(request))
                    .andThen(_ => counter.synchronized(counter.inFlight -= 1))
            }
            override def close(): Future[Unit] = stub.backend.close()
            override def monad: MonadError[Future] = stub.backend.monad
        }
        val byInputs = UtxoSource.FromInputs(inputs)
        val byAddress = UtxoSource.FromAddress(addr1)
        // the batches of one source, the sides of an Or and an And of sources, and the sides of an
        // Or of queries
        val queries = Seq(
          UtxoQuery(byInputs),
          UtxoQuery(byInputs || byAddress),
          UtxoQuery(byInputs && byAddress),
          UtxoQuery(byInputs) || UtxoQuery(byAddress)
        )
        for
            provider <- OgmiosProvider.create(baseUrl, slow)
            _ = counter.synchronized(counter.most = 0)
            // one query after the other, so that the count is of the requests of one query
            found <- queries.foldLeft(Future.successful(Seq.empty[Either[UtxoQueryError, Utxos]])) {
                (done, q) => done.flatMap(rs => provider.findUtxos(q).map(rs :+ _))
            }
        yield
            assert(found.forall(_ == Right(Map.empty)))
            // 3 batches alone and for the And, whose address side the node's outputs decide; 3
            // batches and one address request for each Or
            assert(stub.recorded("queryLedgerState/utxo").size == 2 * 3 + 2 * 4)
            assert(counter.synchronized(counter.most) == 1)
    }

    test("Or is a union and And is an intersection of the sources") {
        // spec [kupmios.ogmios.sources] [kupmios.ogmios.and-one-side] [kupmios.ogmios.and-match]
        val in0 = TransactionInput(txId(0xa0), 0)
        val in1 = TransactionInput(txId(0xa1), 1)
        val elsewhere = utxoJson(txId(0xa2), 2, address(2), "")
        val onAddress = utxoAnswer(allOutputs.take(2).map(_._2)*) // a0#0, a1#1
        val stub = stubWith {
            case r
                if r.method == "queryLedgerState/utxo" && r.params.exists(
                  _.get("addresses").isDefined
                ) =>
                success(onAddress)
            case r if r.method == "queryLedgerState/utxo" =>
                success(
                  utxoAnswer(allOutputs(1)._2, elsewhere)
                ) // a1#1, and a2#2 at another address
        }
        val byAddress = UtxoSource.FromAddress(addr1)
        val inputs = UtxoSource.FromInputs(Set(in1, TransactionInput(txId(0xa2), 2)))
        for
            provider <- providerOn(stub)
            union <- provider.findUtxos(UtxoQuery(UtxoSource.Or(byAddress, inputs)))
            before = stub.recorded("queryLedgerState/utxo").size
            intersection <- provider.findUtxos(UtxoQuery(UtxoSource.And(byAddress, inputs)))
        yield
            assert(union.toOption.get.keySet == Set(in0, in1, TransactionInput(txId(0xa2), 2)))
            assert(intersection.toOption.get.keySet == Set(in1))
            // the And asks for the inputs only: the address of each output decides the other side
            val sent = stub.recorded("queryLedgerState/utxo").drop(before)
            assert(sent.size == 1 && sent.head.params.exists(_.get("outputReferences").isDefined))
    }

    test("a leaf source other than FromInputs and FromAddress is NotSupported, with no request") {
        // spec [kupmios.ogmios.unsupported-source]
        val asset = UtxoSource.FromAsset(ScriptHash.fromHex(policy), AssetName.empty)
        val address = UtxoSource.FromAddress(addr1)
        val queries = Seq(
          UtxoQuery(asset),
          UtxoQuery(UtxoSource.Or(address, asset)),
          UtxoQuery(UtxoSource.And(asset, address)),
          UtxoQuery(UtxoSource.FromTransaction(txId(1))),
          UtxoQuery(
            UtxoSource.FromPaymentCredential(Credential.KeyHash(AddrKeyHash.fromHex("01" * 28)))
          ),
          UtxoQuery(address) || UtxoQuery(asset)
        )
        val stub = stubWith()
        for
            provider <- providerOn(stub)
            results <- Future.traverse(queries)(provider.findUtxos)
        yield
            results.foreach(r => assert(r.left.exists(_.isInstanceOf[UtxoQueryError.NotSupported])))
            assert(stub.recorded("queryLedgerState/utxo").isEmpty)
    }

    test("an address that cannot be encoded is NotSupported, with the query of the caller") {
        // spec [kupmios.ogmios.sources]: a network that has no bech32 prefix has no encoding
        val unencodable = addr1.copy(network = Network.Other(5))
        val query = UtxoQuery(UtxoSource.FromAddress(unencodable)) && UtxoFilter.MinLovelace(
          Coin(1000000)
        )
        val stub = stubWith()
        for
            provider <- providerOn(stub)
            result <- provider.findUtxos(query)
        yield
            assert(result.left.exists {
                case UtxoQueryError.NotSupported(q, _) => q == query
                case _                                 => false
            })
            assert(stub.recorded("queryLedgerState/utxo").isEmpty)
    }

    test("the filter, skip, limit and minTotal of the query apply to the answer of the node") {
        // spec [kupmios.ogmios.sources] (client-side evaluation)
        val entries = (0 until 4).map(i =>
            utxoJson(txId(0xc0 + i), i, addr1, "").replace("3000000", s"${(i + 1) * 1000000}")
        )
        def entryInput(i: Int) = TransactionInput(txId(0xc0 + i), i)
        val stub = stubWith(byAddress(addr1, entries*))
        def query(f: UtxoQuery => UtxoQuery) = f(UtxoQuery(UtxoSource.FromAddress(addr1)))
        def lovelace(r: Either[UtxoQueryError, Utxos]) =
            r.toOption.get.values.map(_.value.coin.value).toSet
        for
            provider <- providerOn(stub)
            filtered <- provider.findUtxos(query(_ && UtxoFilter.MinLovelace(Coin(3000000))))
            limited <- provider.findUtxos(query(_.limit(2)))
            skipped <- provider.findUtxos(query(_.skip(3)))
            enough <- provider.findUtxos(query(_.minTotal(Coin(2500000))))
        yield
            assert(lovelace(filtered) == Set(3000000L, 4000000L))
            assert(limited.toOption.get.size == 2)
            assert(skipped.toOption.get.size == 1)
            // the outputs in the order of the node's answer until the total reaches 2.5 ada: 1 + 2
            assert(enough.toOption.get.keySet == Set(entryInput(0), entryInput(1)))
    }

    test("getDatum fails with UnsupportedOperationException") {
        // spec [kupmios.ogmios.no-datum-lookup]
        for
            provider <- providerOn(stubWith())
            result <- provider.getDatum(Hash(ByteString.fromHex("11" * 32))).failed
        yield assert(result.isInstanceOf[UnsupportedOperationException])
    }

    test("checkTransaction fails with UnsupportedOperationException") {
        // spec [kupmios.ogmios.no-tx-status]
        val stub = stubWith()
        for
            provider <- providerOn(stub)
            result <- provider.checkTransaction(txId(1)).failed
        yield
            assert(result.isInstanceOf[UnsupportedOperationException])
            assert(stub.recorded("queryLedgerState/utxo").isEmpty)
    }

    test("submitAndPoll fails with UnsupportedOperationException before it submits") {
        // spec [kupmios.ogmios.no-submit-and-poll]: a caller that retries must not pay twice
        val stub = submitStub(success(s"""{"transaction": {"id": "${transaction.id.toHex}"}}"""))
        for
            provider <- providerOn(stub)
            before = stub.all.size
            result <- provider.submitAndPoll(transaction).failed
        yield
            assert(result.isInstanceOf[UnsupportedOperationException])
            assert(stub.recorded("submitTransaction").isEmpty)
            assert(stub.all.size == before)
    }

    test("pollForConfirmation fails with UnsupportedOperationException") {
        // spec [kupmios.ogmios.no-poll]
        val stub = stubWith()
        for
            provider <- providerOn(stub)
            before = stub.all.size
            result <- provider.pollForConfirmation(txId(1), 3, 1).failed
        yield
            assert(result.isInstanceOf[UnsupportedOperationException])
            assert(stub.all.size == before)
    }

    // ── submit ─────────────────────────────────────────────────────────────

    private val transaction: Transaction = Transaction(
      TransactionBody(
        TaggedSortedSet.empty,
        IndexedSeq(Sized(TransactionOutput(addr1, Value.lovelace(2000000)))),
        Coin(170000)
      )
    )

    private def submitStub(answer: Reply): Stub = stubWith {
        case r if r.method == "submitTransaction" => answer
    }

    test("submit sends the CBOR and returns the transaction id of the Ogmios result") {
        // spec [kupmios.ogmios.submit-ok]
        val ogmiosId = txId(0x77)
        assert(ogmiosId != transaction.id)
        val stub = submitStub(success(s"""{"transaction": {"id": "${ogmiosId.toHex}"}}"""))
        for
            provider <- providerOn(stub)
            result <- provider.submit(transaction)
        yield
            assert(result == Right(ogmiosId))
            val request = stub.recorded("submitTransaction").head
            assert(
              Json.write(request.params.get) ==
                  s"""{"transaction":{"cbor":"${ByteString
                          .fromArray(transaction.toCbor)
                          .toHex}"}}"""
            )
    }

    test("submit maps a JSON-RPC error to a NodeSubmitError") {
        // spec [kupmios.ogmios.submit-rejected]
        def submitWith(error: Reply) =
            providerOn(submitStub(error)).flatMap(_.submit(transaction))
        val unknown =
            """{"unknownOutputReferences": [{"transaction": {"id": "%s"}, "index": 3}]}""".format(
              txId(9).toHex
            )
        for
            missing <- submitWith(failure(3117, "unknown output references", unknown))
            expired <- submitWith(failure(3118, "outside of validity interval"))
            value <- submitWith(failure(3123, "value not conserved"))
            other <- submitWith(failure(3101, "missing signatories"))
            // Ogmios may answer a rejection with a status other than 200
            badRequest <- submitWith(
              failure(3123, "value not conserved", status = StatusCode.BadRequest)
            )
        yield
            assert(badRequest.left.exists(_.isInstanceOf[NodeSubmitError.ValueNotConserved]))
            missing match
                case Left(NodeSubmitError.UtxoNotAvailable(message, inputs)) =>
                    assert(message.contains("unknown output references"))
                    assert(inputs == Set(TransactionInput(txId(9), 3)))
                case other => fail(s"unexpected $other")
            assert(expired.left.exists(_.isInstanceOf[NodeSubmitError.TransactionExpired]))
            assert(value.left.exists(_.isInstanceOf[NodeSubmitError.ValueNotConserved]))
            // every other error keeps its message and its code
            other match
                case Left(NodeSubmitError.ValidationError(message, code)) =>
                    assert(message.contains("missing signatories"))
                    assert(code == Some("3101"))
                case o => fail(s"unexpected $o")
    }

    test("submit treats an error object without a code or a message as a rejection") {
        // spec [kupmios.ogmios.submit-rejected]
        def submitWith(error: String) =
            providerOn(submitStub(ResponseStub.adjust(error))).flatMap(_.submit(transaction))
        for
            empty <- submitWith("""{"jsonrpc": "2.0", "error": {}}""")
            noMessage <- submitWith("""{"jsonrpc": "2.0", "error": {"code": 3101}}""")
            noCode <- submitWith("""{"jsonrpc": "2.0", "error": {"message": "refused"}}""")
        yield
            assert(empty.left.exists(_.isInstanceOf[NodeSubmitError]), empty.toString)
            assert(noMessage == Left(NodeSubmitError.ValidationError("", Some("3101"))))
            assert(noCode == Left(NodeSubmitError.ValidationError("refused", None)))
    }

    test("submit keeps the justification of a custom rejection") {
        // spec [kupmios.ogmios.submit-rejected]
        // recorded from the Ogmios v6.14 of Yaci DevKit, HTTP status 400, for a spent input
        val message =
            "A transaction was rejected due to custom rules that prevented it from entering " +
                "the mempool. A justification is given as 'data.error'."
        val data =
            """{"error": "All inputs are spent. Transaction has probably already been included"}"""
        for
            provider <- providerOn(
              submitStub(failure(3997, message, data, status = StatusCode.BadRequest))
            )
            result <- provider.submit(transaction)
        yield result match
            case Left(NodeSubmitError.ValidationError(text, code)) =>
                assert(text.contains("All inputs are spent"))
                assert(code == Some("3997"))
            case other => fail(s"unexpected $other")
    }

    test("submit returns a NetworkSubmitError when the HTTP request fails") {
        // spec [kupmios.ogmios.submit-transport]
        val serverError = stubWith {
            case r if r.method == "submitTransaction" =>
                ResponseStub.adjust("boom", StatusCode.InternalServerError)
        }
        val goneAfterFactory = stubWith()
        for
            onStatus <- providerOn(serverError).flatMap(_.submit(transaction))
            provider <- providerOn(goneAfterFactory)
            _ = goneAfterFactory.backend.down = true
            gone <- provider.submit(transaction)
        yield
            // the HTTP request was sent, and the failure is the answer to it
            assert(serverError.recorded("submitTransaction").size == 1)
            assert(onStatus.left.exists(_.isInstanceOf[NetworkSubmitError.ConnectionError]))
            assert(gone.left.exists(_.isInstanceOf[NetworkSubmitError.ConnectionError]))
    }

    // ── query transport ────────────────────────────────────────────────────

    private val addressQuery = UtxoQuery(UtxoSource.FromAddress(addr1))

    test("a query returns NetworkError when the request fails or the answer is not a result") {
        // spec [kupmios.ogmios.query-transport]
        def answering(reply: Reply) = stubWith {
            case r if r.method == "queryLedgerState/utxo" => reply
        }
        val badAnswers = Seq(
          ResponseStub.adjust("boom", StatusCode.InternalServerError),
          ResponseStub.adjust("not json"),
          ResponseStub.adjust("""{"jsonrpc": "2.0", "result": {"unexpected": "shape"}}"""),
          failure(2001, "era mismatch")
        )
        val gone = stubWith()
        for
            results <- Future.traverse(badAnswers)(r =>
                providerOn(answering(r)).flatMap(_.findUtxos(addressQuery))
            )
            provider <- providerOn(gone)
            _ = gone.backend.down = true
            unreachable <- provider.findUtxos(addressQuery)
        yield
            assert(gone.recorded("queryLedgerState/utxo").isEmpty) // the request never got there
            val all = results :+ unreachable
            assert(all.forall(_.left.exists(_.isInstanceOf[UtxoQueryError.NetworkError])))
    }
}
