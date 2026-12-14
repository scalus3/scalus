package scalus.cardano.node

import scalus.cardano.address.Address
import scalus.cardano.ledger.*
import scalus.uplc.builtin.Data
import sttp.client4.*
import sttp.model.Uri

import scala.annotation.targetName
import scala.concurrent.{ExecutionContext, Future}

/** A block of the chain, as Kupo reports it. */
final case class KupoPoint(slot: SlotNo, headerHash: BlockHash)

/** What the output of a [[KupoMatch]] held: a datum hash only, or an inline datum. Kupo reports the
  * hash in both cases; the datum is at [[KupoClient.datum]].
  */
enum KupoDatumType extends Enum[KupoDatumType] {
    case Hash, Inline
}

/** An output that matches a Kupo pattern.
  *
  * @param datumHash
  *   the hash of the datum of the output, if it has one
  * @param datumType
  *   whether the output held the datum hash only or the datum inline, when it has a datum
  * @param scriptHash
  *   the hash of the script of the output, if it has one
  * @param createdAt
  *   the block that holds the transaction that created the output
  * @param transactionIndex
  *   the position of that transaction in the block
  * @param spentAt
  *   the block that spent the output, if it is spent
  */
final case class KupoMatch(
    input: TransactionInput,
    address: Address,
    value: Value,
    datumHash: Option[DataHash],
    datumType: Option[KupoDatumType],
    scriptHash: Option[ScriptHash],
    createdAt: KupoPoint,
    transactionIndex: Int,
    spentAt: Option[KupoPoint]
)

/** The matches of a pattern, and the slot of the most recent block that Kupo had indexed. */
final case class KupoMatches(matches: Seq[KupoMatch], checkpoint: SlotNo)

/** The answer of `GET /health`, whatever its HTTP status (200 healthy, 202 syncing, 503
  * disconnected).
  */
final case class KupoHealth(
    connected: Boolean,
    mostRecentCheckpoint: Option[SlotNo],
    mostRecentNodeTip: Option[SlotNo]
)

/** A typed client of a Kupo indexer. It returns what Kupo says, with no check against a node.
  *
  * Kupo returns an empty list for a pattern that it does not index. Every method returns a failed
  * `Future` when the HTTP request fails, Kupo answers with an error status, or the answer does not
  * parse. spec [kupmios.kupo.transport]
  */
final class KupoClient private (
    baseUrl: String,
    backend: Backend[Future],
    ec: ExecutionContext
) {
    private given ExecutionContext = ec

    /** `GET /matches/{pattern}`, with `?unspent` when `unspentOnly`.
      *
      * The pattern goes into the path as it is: `/`, `*`, `.` and `@` are syntax of a pattern. spec
      * [kupmios.kupo.raw-pattern]
      */
    def matches(pattern: String, unspentOnly: Boolean): Future[KupoMatches] = {
        val query = if unspentOnly then "?unspent" else ""
        get(s"/matches/$pattern$query").map { response =>
            val checkpoint = response
                .header(KupoClient.checkpointHeader)
                .getOrElse(
                  throw RuntimeException(s"Kupo answered without ${KupoClient.checkpointHeader}")
                )
            // spec [kupmios.kupo.checkpoint]
            KupoMatches(KupoJson.readMatches(body(response)), checkpoint.toLong)
        }
    }

    /** `GET /datums/{hash}`: the datum, or `None` when Kupo does not know it. */
    def datum(hash: DataHash): Future[Option[Data]] = datumCbor(hash).map(_.map(Data.fromCbor))

    /** As [[datum]], with the CBOR bytes of the datum as Kupo sent them. */
    private[node] def datumCbor(hash: DataHash): Future[Option[Array[Byte]]] =
        get(s"/datums/${hash.toHex}").map(response => KupoJson.readDatumCbor(body(response)))

    /** `GET /scripts/{hash}`: the script, or `None` when Kupo does not know it. */
    def script(hash: ScriptHash): Future[Option[Script]] =
        get(s"/scripts/${hash.toHex}").map(response => KupoJson.readScript(body(response)))

    /** `GET /health`. A 202 or a 503 status is an answer, not a failure: any other status than 200
      * fails the `Future` with a message that names it.
      */
    def health: Future[KupoHealth] =
        send("/health").map { response =>
            if !KupoClient.healthStatuses.contains(response.code.code) then
                throw RuntimeException(
                  s"Kupo GET /health: HTTP ${response.code.code}: ${body(response).take(200)}"
                )
            KupoJson.readHealth(body(response))
        }

    private def send(path: String): Future[Response[Either[String, String]]] =
        basicRequest.get(Uri.unsafeParse(s"$baseUrl$path")).send(backend)

    private def get(path: String): Future[Response[Either[String, String]]] =
        send(path).map { response =>
            if response.code.isSuccess then response
            else
                throw RuntimeException(
                  s"Kupo GET $path: HTTP ${response.code.code}: ${body(response).take(200)}"
                )
        }

    private def body(response: Response[Either[String, String]]): String =
        response.body.fold(identity, identity)
}

object KupoClient {

    /** The statuses of `/health` that carry a health answer: healthy, syncing, disconnected. */
    private val healthStatuses = Set(200, 202, 503)

    private val checkpointHeader = "X-Most-Recent-Checkpoint"

    /** A client of the Kupo at `baseUrl`, such as `http://localhost:1442`, with the default HTTP
      * backend of the platform.
      */
    @targetName("applyUsing") // the JVM name, so that `apply(baseUrl, ec)` has its own
    def apply(baseUrl: String)(using ec: ExecutionContext): KupoClient = apply(baseUrl, ec)

    /** As `apply(baseUrl)`, with the `ExecutionContext` as an ordinary parameter. */
    def apply(baseUrl: String, ec: ExecutionContext): KupoClient =
        apply(baseUrl, BlockfrostProviderPlatform.defaultBackend, ec)

    /** As `apply(baseUrl)`, over `backend`. */
    @targetName("applyUsing")
    def apply(baseUrl: String, backend: Backend[Future])(using
        ec: ExecutionContext
    ): KupoClient = apply(baseUrl, backend, ec)

    /** As `apply(baseUrl, backend)`, with the `ExecutionContext` as an ordinary parameter. */
    def apply(baseUrl: String, backend: Backend[Future], ec: ExecutionContext): KupoClient =
        new KupoClient(NodeServices.trimTrailingSlash(baseUrl), backend, ec)
}
