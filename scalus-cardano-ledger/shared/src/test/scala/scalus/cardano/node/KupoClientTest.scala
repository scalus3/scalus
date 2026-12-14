package scalus.cardano.node

import org.scalatest.funsuite.AsyncFunSuite
import scalus.cardano.address.{Network, ShelleyAddress, ShelleyDelegationPart, ShelleyPaymentPart}
import scalus.cardano.ledger.*
import scalus.uplc.builtin.{ByteString, Data}
import sttp.capabilities.Effect
import sttp.client4.{Backend, GenericRequest, Response}
import sttp.client4.testing.{BackendStub, ResponseStub, StubBody}
import sttp.monad.MonadError
import sttp.model.{Header, Method, StatusCode}

import java.io.IOException
import scala.collection.mutable
import scala.concurrent.Future

/** [[KupoClient]] against a stub of Kupo v2.12.0. The stub answers with JSON that is written by
  * hand from the Kupo schema, and records the URL of each request.
  */
class KupoClientTest extends AsyncFunSuite {

    private val baseUrl = "http://kupo.test:1442"
    private val checkpointHeader = "X-Most-Recent-Checkpoint"

    private val keyAddress = ShelleyAddress(
      Network.Testnet,
      ShelleyPaymentPart.Key(
        AddrKeyHash.fromByteString(ByteString.fromArray(Array.fill(28)(1.toByte)))
      ),
      ShelleyDelegationPart.Null
    )
    private val txHex = "11" * 32
    private val policy = "ab" * 28
    private val datumHashHex = "22" * 32
    private val scriptHashHex = "33" * 28
    private def dataHash(hex: String): DataHash = Hash(ByteString.fromHex(hex))

    private val headerHashHex = "44" * 32
    private val headerHash = BlockHash.fromHex(headerHashHex)

    /** One Kupo match, as in the `Match` schema, for an unspent output. */
    private val matchJson: String =
        s"""{"transaction_index": 3, "transaction_id": "$txHex", "output_index": 1,
           |  "address": "${keyAddress.toBech32.get}",
           |  "value": {"coins": 3000000, "assets": {"$policy": 5, "$policy.4142": 7}},
           |  "datum_hash": "$datumHashHex", "datum_type": "hash",
           |  "script_hash": "$scriptHashHex",
           |  "created_at": {"slot_no": 100, "header_hash": "$headerHashHex"},
           |  "spent_at": null}""".stripMargin

    /** A spent match with no datum and no script. */
    private val spentJson: String =
        s"""{"transaction_index": 0, "transaction_id": "$txHex", "output_index": 0,
           |  "address": "${keyAddress.toBech32.get}", "value": {"coins": 1000000},
           |  "datum_hash": null, "script_hash": null,
           |  "created_at": {"slot_no": 90, "header_hash": "$headerHashHex"},
           |  "spent_at": {"slot_no": 120, "header_hash": "$headerHashHex",
           |    "transaction_id": null, "input_index": null, "redeemer": null}}""".stripMargin

    private class Stub(answer: String => Response[StubBody]) {
        private val seen = mutable.ArrayBuffer.empty[(Method, String)]
        def requests: Seq[(Method, String)] = synchronized(seen.toSeq)
        val backend = BackendStub.asynchronousFuture.whenRequestMatchesPartial { case request =>
            val url = request.uri.toString
            synchronized(seen += request.method -> url)
            answer(url)
        }
    }

    private def ok(body: String, checkpoint: Option[Long] = Some(500)) =
        ResponseStub.adjust(
          body,
          StatusCode.Ok,
          checkpoint.map(c => Header(checkpointHeader, c.toString)).toSeq
        )

    private def clientOn(stub: Stub) = KupoClient(baseUrl, stub.backend)

    test("the pattern goes into the request path as it is") {
        // spec [kupmios.kupo.raw-pattern]
        val patterns = Seq(
          keyAddress.toBech32.get,
          s"${"ab" * 28}/*",
          s"$policy.4142",
          s"$policy.*",
          s"*@$txHex",
          "*/*"
        )
        val stub = new Stub(_ => ok("[]"))
        val client = clientOn(stub)
        for _ <- Future.traverse(patterns)(p =>
                client.matches(p, unspentOnly = false).zip(client.matches(p, unspentOnly = true))
            )
        yield {
            val expected =
                patterns.flatMap(p => Seq(s"$baseUrl/matches/$p", s"$baseUrl/matches/$p?unspent"))
            assert(stub.requests.map(_._1).toSet == Set(Method.GET))
            assert(stub.requests.map(_._2).toSet == expected.toSet)
            assert(stub.requests.size == expected.size)
        }
    }

    test("matches reads every field of a match and the checkpoint from the header") {
        // spec [kupmios.kupo.checkpoint]
        val stub = new Stub(_ => ok(s"[$matchJson, $spentJson]", Some(777)))
        clientOn(stub).matches("*", unspentOnly = false).map { result =>
            assert(result.checkpoint == 777L)
            val matches = result.matches
            assert(matches.size == 2)
            val unspent = result.matches(0)
            assert(unspent.input == TransactionInput(TransactionHash.fromHex(txHex), 1))
            assert(unspent.address == keyAddress)
            assert(
              unspent.value == Value.assets(
                Map(
                  ScriptHash.fromHex(policy) -> Map(
                    AssetName(ByteString.empty) -> 5L,
                    AssetName(ByteString.fromHex("4142")) -> 7L
                  )
                ),
                Coin(3000000)
              )
            )
            assert(unspent.datumHash == Some(dataHash(datumHashHex)))
            assert(unspent.datumType == Some(KupoDatumType.Hash))
            assert(unspent.transactionIndex == 3)
            assert(unspent.scriptHash == Some(ScriptHash.fromHex(scriptHashHex)))
            assert(unspent.createdAt == KupoPoint(100L, headerHash))
            assert(unspent.spentAt.isEmpty)
            val spent = result.matches(1)
            assert(spent.value == Value.lovelace(1000000))
            assert(spent.datumHash.isEmpty && spent.scriptHash.isEmpty)
            assert(spent.datumType.isEmpty) // Kupo sends no datum_type without a datum
            assert(spent.transactionIndex == 0)
            assert(spent.createdAt == KupoPoint(90L, headerHash))
            assert(spent.spentAt == Some(KupoPoint(120L, headerHash)))
        }
    }

    test("matches reads the datum type inline") {
        val inline = matchJson.replace(""""datum_type": "hash"""", """"datum_type": "inline"""")
        val stub = new Stub(_ => ok(s"[$inline]"))
        clientOn(stub).matches("*", unspentOnly = false).map { result =>
            assert(result.matches.map(_.datumType) == List(Some(KupoDatumType.Inline)))
        }
    }

    test("matches fails when the checkpoint header is missing") {
        // spec [kupmios.kupo.checkpoint]
        val stub = new Stub(_ => ok("[]", checkpoint = None))
        recoverToSucceededIf[RuntimeException](clientOn(stub).matches("*", true))
    }

    test("datum returns the decoded datum, and None when Kupo answers null") {
        // spec [kupmios.kupo.datum-null]
        val other = "55" * 32
        val stub = new Stub(url =>
            if url.endsWith(datumHashHex) then ok("""{"datum": "182a"}""") else ok("null")
        )
        val client = clientOn(stub)
        for
            found <- client.datum(dataHash(datumHashHex))
            missing <- client.datum(dataHash(other))
        yield {
            assert(found == Some(Data.I(42)))
            assert(missing.isEmpty)
            assert(
              stub.requests.map(_._2) == Seq(
                s"$baseUrl/datums/$datumHashHex",
                s"$baseUrl/datums/$other"
              )
            )
        }
    }

    test("script returns native and Plutus scripts, and None when Kupo answers null") {
        // spec [kupmios.kupo.datum-null]
        val key = "cd" * 28
        val nativeHash = "66" * 28
        val v2Hash = "77" * 28
        val absentHash = "88" * 28
        val stub = new Stub(url =>
            if url.endsWith(nativeHash) then
                ok(s"""{"language": "native", "script": "8200581c$key"}""")
            else if url.endsWith(v2Hash) then
                ok("""{"language": "plutus:v2", "script": "46010000222601"}""")
            else ok("null")
        )
        val client = clientOn(stub)
        for
            native <- client.script(ScriptHash.fromHex(nativeHash))
            v2 <- client.script(ScriptHash.fromHex(v2Hash))
            absent <- client.script(ScriptHash.fromHex(absentHash))
        yield {
            assert(
              native == Some(
                Script.Native(
                  Timelock.Signature(AddrKeyHash.fromByteString(ByteString.fromHex(key)))
                )
              )
            )
            assert(v2 == Some(Script.PlutusV2(ByteString.fromHex("46010000222601"))))
            assert(absent.isEmpty)
            assert(stub.requests.head._2 == s"$baseUrl/scripts/$nativeHash")
        }
    }

    test("health reads the connection status and the checkpoint") {
        val body =
            """{"connection_status": "connected", "most_recent_checkpoint": 61264845,
              |  "most_recent_node_tip": 82838775, "seconds_since_last_block": 2,
              |  "network_synchronization": 0.73956, "configuration": {"indexes": "installed"},
              |  "version": "v2.12.0"}""".stripMargin
        val syncing = new Stub(_ => ResponseStub.adjust(body, StatusCode.Accepted))
        val noCheckpoint = new Stub(_ =>
            ResponseStub.adjust(
              body
                  .replace("\"connected\"", "\"disconnected\"")
                  .replace("61264845", "null"),
              StatusCode.ServiceUnavailable
            )
        )
        for
            a <- clientOn(syncing).health
            b <- clientOn(noCheckpoint).health
        yield {
            assert(syncing.requests == Seq(Method.GET -> s"$baseUrl/health"))
            assert(a == KupoHealth(connected = true, Some(61264845L), Some(82838775L)))
            assert(b == KupoHealth(connected = false, None, Some(82838775L)))
        }
    }

    test("health fails for a status other than 200, 202 and 503, and the message names it") {
        val body = """{"connection_status": "connected", "most_recent_checkpoint": 1}"""
        val failures = Seq(StatusCode.InternalServerError, StatusCode.NotFound).map { status =>
            clientOn(new Stub(_ => ResponseStub.adjust(body, status))).health.failed
                .map(e => status.code -> e.getMessage)
        }
        Future.sequence(failures).map { results =>
            results.foreach((code, message) => assert(message.contains(s"HTTP $code"), message))
            assert(results.size == 2)
        }
    }

    test("a base URL with a trailing slash gives the same requests, with an explicit context") {
        val stub = new Stub(url => ok(if url.contains("/matches/") then "[]" else "null"))
        val client = KupoClient(s"$baseUrl/", stub.backend, executionContext)
        for
            _ <- client.matches("*", unspentOnly = true)
            _ <- client.datum(dataHash(datumHashHex))
        yield assert(
          stub.requests.map(_._2) ==
              Seq(s"$baseUrl/matches/*?unspent", s"$baseUrl/datums/$datumHashHex")
        )
    }

    /** A backend that fails every request, as an unreachable host does. */
    private object DownBackend extends Backend[Future] {
        override def send[T](request: GenericRequest[T, Effect[Future]]): Future[Response[T]] =
            Future.failed(new IOException("connection refused"))
        override def close(): Future[Unit] = Future.unit
        override def monad: MonadError[Future] = BackendStub.asynchronousFuture.monad
    }

    test("a failed request, an error status or an unparseable body is a failed Future") {
        // spec [kupmios.kupo.transport]
        val hash = dataHash(datumHashHex)
        val down = KupoClient(baseUrl, DownBackend)
        val badStatus = clientOn(
          new Stub(_ => ResponseStub.adjust("""{"hint": "bad"}""", StatusCode.BadRequest))
        )
        val garbage = clientOn(new Stub(_ => ok("not json")))
        val wrongShape = clientOn(new Stub(_ => ok("""[{"transaction_id": "x"}]""")))
        for
            a <- down.matches("*", true).failed
            b <- down.datum(hash).failed
            c <- down.script(ScriptHash.fromHex(scriptHashHex)).failed
            d <- down.health.failed
            e <- badStatus.matches("*", true).failed
            f <- badStatus.datum(hash).failed
            g <- garbage.matches("*", true).failed
            h <- garbage.datum(hash).failed
            i <- wrongShape.matches("*", true).failed
        yield {
            assert(a.isInstanceOf[IOException] && b.isInstanceOf[IOException])
            assert(c.isInstanceOf[IOException] && d.isInstanceOf[IOException])
            assert(Seq(e, f, g, h, i).forall(_.isInstanceOf[RuntimeException]))
            assert(e.getMessage.contains("400"))
        }
    }
}
