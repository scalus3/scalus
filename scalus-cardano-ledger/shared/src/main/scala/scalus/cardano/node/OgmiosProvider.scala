package scalus.cardano.node

import scalus.cardano.address.Address
import scalus.cardano.ledger.*
import scalus.json.Json
import scalus.uplc.builtin.Data
import sttp.client4.*

import scala.annotation.targetName
import scala.concurrent.{ExecutionContext, Future}
import scala.util.control.NonFatal

/** A [[BlockchainProvider]] that talks to Ogmios and to nothing else.
  *
  * Ogmios serves the protocol parameters, the tip, the submission of a transaction, and UTxO
  * queries by address and by output reference. It has no index, so a query by asset, by transaction
  * or by payment credential is `UtxoQueryError.NotSupported`, and it has no datum lookup and no
  * transaction status: [[getDatum]], [[checkTransaction]] and [[pollForConfirmation]] fail with
  * `UnsupportedOperationException`. [[submitAndPoll]] fails the same way before it sends anything;
  * submit with [[submit]].
  *
  * Create it with [[OgmiosProvider.create(baseUrl:String)*]]. The factory reads the protocol
  * parameters, the Shelley genesis and the era summaries once.
  */
final class OgmiosProvider private (
    baseUrl: String,
    backend: Backend[Future],
    override val cardanoInfo: CardanoInfo
)(using ec: ExecutionContext)
    extends BlockchainProvider {

    override def executionContext: ExecutionContext = ec

    override def fetchLatestParams: Future[ProtocolParams] =
        query("queryLedgerState/protocolParameters", None)
            .map(ProtocolParams.readOgmios) // spec [kupmios.ogmios.params]

    override def currentSlot: Future[SlotNo] =
        query("queryLedgerState/tip", None).map(OgmiosJson.readTipSlot)

    /** Ogmios has no datum lookup. spec [kupmios.ogmios.no-datum-lookup] */
    override def getDatum(datumHash: DataHash): Future[Option[Data]] =
        Future.failed(
          UnsupportedOperationException("Ogmios cannot look up a datum by its hash")
        )

    /** Ogmios has no lookup of a transaction. spec [kupmios.ogmios.no-tx-status] */
    override def checkTransaction(txHash: TransactionHash): Future[TransactionStatus] =
        Future.failed(
          UnsupportedOperationException("Ogmios cannot tell the status of a transaction")
        )

    /** Ogmios has no lookup of a transaction, so it cannot poll. spec [kupmios.ogmios.no-poll] */
    override def pollForConfirmation(
        txHash: TransactionHash,
        maxAttempts: Int,
        delayMs: Long
    ): Future[TransactionStatus] =
        Future.failed(
          UnsupportedOperationException("Ogmios cannot poll for the status of a transaction")
        )

    /** Fails before it sends anything: the inherited form submits first and fails at the poll, so a
      * caller that retries would pay twice. Use [[submit]]. spec
      * [kupmios.ogmios.no-submit-and-poll]
      */
    override def submitAndPoll(
        transaction: Transaction,
        maxAttempts: Int,
        delayMs: Long
    ): Future[Either[SubmitError, TransactionHash]] =
        Future.failed(
          UnsupportedOperationException(
            "Ogmios cannot confirm a transaction; use submit, or KupmiosProvider.submitAndPoll"
          )
        )

    override def submit(transaction: Transaction): Future[Either[SubmitError, TransactionHash]] = {
        val params = OgmiosJson.submitParams(transaction.toCbor)
        OgmiosProvider
            .call(baseUrl, backend, "submitTransaction", Some(params))
            .map[Either[SubmitError, TransactionHash]] {
                case Right(result) =>
                    Right(OgmiosJson.readSubmitted(result)) // [kupmios.ogmios.submit-ok]
                case Left(error) =>
                    Left(OgmiosJson.readSubmitError(error)) // [kupmios.ogmios.submit-rejected]
            }
            .recover { case NonFatal(e) => // spec [kupmios.ogmios.submit-transport]
                Left(
                  NetworkSubmitError.ConnectionError(
                    s"Ogmios submit failed: ${NodeServices.describe(e)}",
                    Some(e)
                  )
                )
            }
    }

    override def findUtxos(query: UtxoQuery): Future[Either[UtxoQueryError, Utxos]] =
        OgmiosProvider.unsupportedLeaf(query) match
            case Some(source) =>
                Future.successful(
                  Left(
                    UtxoQueryError.NotSupported(
                      query,
                      s"Ogmios serves the sources FromInputs and FromAddress, not $source"
                    )
                  )
                )
            case None => NodeServices.evalQuery(query, evalSource(_, query))

    private def query(method: String, params: Option[Json]): Future[Json] =
        OgmiosProvider.query(baseUrl, backend, method, params)

    /** The sides of an `Or` go to the node one after the other. An `And` asks the node for one
      * side, the `FromInputs` side when there is one, and keeps the outputs that match the other
      * side: a query by address is a scan of the UTxO set. `original` is the query of the caller,
      * which an error reports. spec [kupmios.ogmios.sequential-batches]
      * [kupmios.ogmios.and-one-side] [kupmios.ogmios.and-match]
      */
    private def evalSource(
        source: UtxoSource,
        original: UtxoQuery
    ): Future[Either[UtxoQueryError, Utxos]] = source match
        case UtxoSource.FromAddress(address) => fetchByAddress(address, original)
        case UtxoSource.FromInputs(inputs)   => fetchByInputs(inputs)
        case UtxoSource.Or(left, right) =>
            for
                l <- evalSource(left, original)
                r <- evalSource(right, original)
            yield UtxoQuery.combine(l, r)(_ ++ _)
        case UtxoSource.And(left, right) =>
            val (fetched, checked) = right match
                case _: UtxoSource.FromInputs => (right, left)
                case _                        => (left, right)
            evalSource(fetched, original).map(
              _.map(_.filter((input, output) => UtxoSource.matches(checked, input, output)))
            )
        case other => // unsupportedLeaf rejected every other source before the evaluation
            throw IllegalStateException(s"Source not served by Ogmios: $other")

    private def fetchByAddress(
        address: Address,
        original: UtxoQuery
    ): Future[Either[UtxoQueryError, Utxos]] =
        NodeServices.encodeAddress(address, original) match
            case Right(text) => fetchUtxos(OgmiosJson.utxoByAddresses(Seq(text)))
            case Left(error) => Future.successful(Left(error))

    /** At most [[OgmiosProvider.maxReferencesPerRequest]] references go in one request, and the
      * next request goes out after the answer to the previous one. A failed batch ends the query.
      * spec [kupmios.ogmios.sequential-batches]
      */
    private def fetchByInputs(
        inputs: Set[TransactionInput]
    ): Future[Either[UtxoQueryError, Utxos]] =
        inputs.toSeq
            .grouped(OgmiosProvider.maxReferencesPerRequest)
            .foldLeft[Future[Either[UtxoQueryError, Utxos]]](Future.successful(Right(Map.empty))) {
                (previous, batch) =>
                    previous.flatMap {
                        case Right(all) =>
                            fetchUtxos(OgmiosJson.utxoByReferences(batch)).map(_.map(all ++ _))
                        case failed => Future.successful(failed)
                    }
            }

    /** spec [kupmios.ogmios.query-transport] */
    private def fetchUtxos(params: Json): Future[Either[UtxoQueryError, Utxos]] =
        query("queryLedgerState/utxo", Some(params))
            .map(result => Right(OgmiosJson.readUtxos(result)))
            .recover { case NonFatal(e) =>
                Left(UtxoQueryError.NetworkError(NodeServices.describe(e), Some(e)))
            }
}

object OgmiosProvider {

    /** The most output references that one `queryLedgerState/utxo` request carries. */
    private val maxReferencesPerRequest = 500

    /** Connect to the Ogmios at `baseUrl`, with the default HTTP backend of the platform.
      *
      * Reads the protocol parameters, the Shelley genesis and the era summaries, so that
      * `cardanoInfo` is available at once. spec [kupmios.api.ogmios-factory]
      *
      * @param baseUrl
      *   the URL of Ogmios, such as `http://localhost:1337`
      */
    @targetName("createUsing") // the JVM name, so that `create(baseUrl, ec)` has its own
    def create(baseUrl: String)(using ec: ExecutionContext): Future[OgmiosProvider] =
        create(baseUrl, ec)

    /** As `create(baseUrl)`, with the `ExecutionContext` as an ordinary parameter. */
    def create(baseUrl: String, ec: ExecutionContext): Future[OgmiosProvider] =
        create(baseUrl, BlockfrostProviderPlatform.defaultBackend, ec)

    /** As `create(baseUrl)`, over `backend`. */
    @targetName("createUsing")
    def create(baseUrl: String, backend: Backend[Future])(using
        ec: ExecutionContext
    ): Future[OgmiosProvider] = create(baseUrl, backend, ec)

    /** As `create(baseUrl, backend)`, with the `ExecutionContext` as an ordinary parameter. */
    def create(
        baseUrl: String,
        backend: Backend[Future],
        ec: ExecutionContext
    ): Future[OgmiosProvider] = {
        given ExecutionContext = ec
        val base = NodeServices.trimTrailingSlash(baseUrl)
        def read(method: String, params: Option[Json]) = query(base, backend, method, params)
        val parameters = read("queryLedgerState/protocolParameters", None)
        val genesis =
            read("queryNetwork/genesisConfiguration", Some(OgmiosJson.shelleyGenesisParams))
        val eraSummaries = read("queryLedgerState/eraSummaries", None)
        for
            parameters <- parameters
            genesis <- genesis
            eraSummaries <- eraSummaries
        yield {
            val info = CardanoInfo(
              ProtocolParams.readOgmios(parameters),
              OgmiosJson.readNetwork(genesis),
              OgmiosJson.readSlotConfig(genesis, eraSummaries)
            )
            new OgmiosProvider(base, backend, info)
        }
    }

    /** The first leaf source of `query` that this provider does not serve. */
    private def unsupportedLeaf(query: UtxoQuery): Option[UtxoSource] = query match
        case simple: UtxoQuery.Simple => unsupportedLeaf(simple.source)
        case or: UtxoQuery.Or         => unsupportedLeaf(or.left).orElse(unsupportedLeaf(or.right))

    private def unsupportedLeaf(source: UtxoSource): Option[UtxoSource] = source match
        case _: UtxoSource.FromInputs | _: UtxoSource.FromAddress => None
        case UtxoSource.Or(left, right)  => unsupportedLeaf(left).orElse(unsupportedLeaf(right))
        case UtxoSource.And(left, right) => unsupportedLeaf(left).orElse(unsupportedLeaf(right))
        case other                       => Some(other)

    /** Send one JSON-RPC request as an HTTP POST. spec [kupmios.ogmios.http-post]
      *
      * The `result` of the answer is `Right`, its `error` is `Left`, whatever the HTTP status is:
      * Ogmios may answer a rejected transaction with a status other than 200. A failed `Future` is
      * a request that failed, or an answer that is neither a result nor an error.
      */
    private def call(
        baseUrl: String,
        backend: Backend[Future],
        method: String,
        params: Option[Json]
    )(using ec: ExecutionContext): Future[Either[Json, Json]] =
        basicRequest
            .post(uri"$baseUrl")
            .contentType("application/json")
            .body(OgmiosJson.request(method, params))
            .send(backend)
            .map { response =>
                val body = response.body.fold(identity, identity)
                try OgmiosJson.readReply(body)
                catch
                    case NonFatal(e) =>
                        throw RuntimeException(
                          s"Ogmios $method: HTTP ${response.code.code}, no JSON-RPC reply: ${body.take(200)}",
                          e
                        )
            }

    /** A request whose JSON-RPC error is a failure. */
    private def query(
        baseUrl: String,
        backend: Backend[Future],
        method: String,
        params: Option[Json]
    )(using ec: ExecutionContext): Future[Json] =
        call(baseUrl, backend, method, params).map {
            case Right(result) => result
            case Left(error) =>
                throw RuntimeException(s"Ogmios $method failed: ${Json.write(error)}")
        }
}
