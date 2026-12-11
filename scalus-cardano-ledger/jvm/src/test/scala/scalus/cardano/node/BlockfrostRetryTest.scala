package scalus.cardano.node

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.ledger.{CardanoInfo, TransactionHash}
import scalus.uplc.builtin.ByteString
import sttp.client4.Backend
import sttp.client4.testing.{BackendStub, ResponseStub}
import sttp.model.StatusCode

import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.duration.*
import scala.concurrent.{Await, ExecutionContext, Future}
import scala.jdk.CollectionConverters.*

/** A Blockfrost-compatible host answers HTTP 429 when the caller is over its request limit. Demeter
  * sends it with an empty body and no `Retry-After` header.
  */
class BlockfrostRetryTest extends AnyFunSuite {

    private given ExecutionContext = ExecutionContext.global

    private val tooManyRequests = ResponseStub.adjust("", StatusCode.TooManyRequests)
    private val scriptCbor = ResponseStub.adjust("""{"cbor":"4e4d01000033"}""")

    /** A provider that does not wait between attempts. */
    private def providerOn(
        backend: Backend[Future],
        baseUrl: String = "https://example.test"
    ): BlockfrostProvider =
        new BlockfrostProvider("key", baseUrl, 5, CardanoInfo.mainnet)(using
          backend,
          summon[ExecutionContext]
        ) {
            override private[node] def retryWaitMs(attempt: Int): Long = 1
        }

    test("a request that gets HTTP 429 is sent again") {
        val backend = BackendStub.asynchronousFuture.whenAnyRequest
            .thenRespondCyclic(tooManyRequests, scriptCbor)

        val cbor = Await.result(providerOn(backend).fetchScriptCbor("ab" * 28), 30.seconds)

        assert(cbor == ByteString.fromHex("4e4d01000033"))
    }

    test("a request that always gets HTTP 429 fails after a bounded number of tries") {
        val requests = new AtomicInteger(0)
        val backend = BackendStub.asynchronousFuture.whenAnyRequest.thenRespond {
            requests.incrementAndGet()
            tooManyRequests
        }

        val result = Await.ready(providerOn(backend).fetchScriptCbor("ab" * 28), 30.seconds)

        assert(result.value.get.isFailure)
        assert(requests.get == BlockfrostProvider.maxRequestAttempts)
    }

    // Demeter counts its request limit per minute
    test("the waits between the attempts cover one minute") {
        val waits =
            (1 until BlockfrostProvider.maxRequestAttempts).map(BlockfrostProvider.retryDelayMs)
        assert(waits.sum >= 60000)
    }

    test("the request for the parameters of a new provider is sent again after HTTP 429") {
        val requests = new AtomicInteger(0)
        given Backend[Future] = BackendStub.asynchronousFuture.whenAnyRequest.thenRespond {
            requests.incrementAndGet()
            tooManyRequests
        }

        val result = Await.ready(
          BlockfrostProvider.fetchProtocolParams("key", "https://example.test", _ => 1),
          30.seconds
        )

        assert(result.value.get.isFailure)
        assert(requests.get == BlockfrostProvider.maxRequestAttempts)
    }

    // A Dolos host without mempool routes answers 400 `Invalid path` and counts the request
    // toward the limit of the caller.
    test("a host without mempool routes gets one mempool request, not one per poll") {
        val mempoolRequests = new AtomicInteger(0)
        val backend = BackendStub.asynchronousFuture
            .whenRequestMatches(_.uri.path.headOption.contains("mempool"))
            .thenRespond {
                mempoolRequests.incrementAndGet()
                ResponseStub.adjust("Invalid path", StatusCode.BadRequest)
            }
            .whenAnyRequest
            .thenRespondNotFound()
        val provider = providerOn(backend)
        val txHash = TransactionHash.fromHex("cd" * 32)

        val statuses =
            (1 to 3).map(_ => Await.result(provider.checkTransaction(txHash), 30.seconds))

        assert(statuses.forall(_ == TransactionStatus.NotFound))
        assert(mempoolRequests.get == 1)
    }

    test("a base URL with a trailing slash gives the same request path") {
        val paths = new ConcurrentLinkedQueue[String]()
        val backend = BackendStub.asynchronousFuture.whenAnyRequest.thenRespondF { request =>
            paths.add(request.uri.path.mkString("/", "/", ""))
            Future.successful(scriptCbor)
        }
        val hash = "ab" * 28

        Await.result(providerOn(backend, "https://example.test/").fetchScriptCbor(hash), 30.seconds)

        assert(paths.asScala.toList == List(s"/scripts/$hash/cbor"))
    }
}
