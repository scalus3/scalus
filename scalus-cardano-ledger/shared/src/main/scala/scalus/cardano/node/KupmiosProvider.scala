package scalus.cardano.node

import scalus.cardano.ledger.*
import scalus.uplc.builtin.{platform, ByteString, Data}

import scala.concurrent.{ExecutionContext, Future}
import scala.util.control.NonFatal

/** A [[BlockchainProvider]] over an Ogmios and a Kupo.
  *
  * The protocol parameters, the tip and the submission go to Ogmios. A UTxO query asks Kupo for the
  * unspent outputs that match its sources, then asks the node, through Ogmios, for those output
  * references. The node is the source of every output that the query returns: an output that Kupo
  * lists and the node does not hold is dropped, an output whose data at the node does not match the
  * source of the query is dropped, and an output that the node holds and Kupo has not indexed yet
  * is missing. Read it with `FromInputs` when you need it at once.
  *
  * A datum from Kupo is checked against its hash. `checkTransaction` is the one answer that comes
  * from Kupo alone. It needs a Kupo that indexes the outputs of the transaction and does not prune
  * spent outputs.
  *
  * It holds no HTTP code. The `cardanoInfo` and the `executionContext` are those of `ogmios`. spec
  * [kupmios.api.compose] [kupmios.api.shared-info]
  */
final class KupmiosProvider(ogmios: OgmiosProvider, kupo: KupoClient) extends BlockchainProvider {

    private given ExecutionContext = ogmios.executionContext

    override def cardanoInfo: CardanoInfo = ogmios.cardanoInfo

    override def executionContext: ExecutionContext = ogmios.executionContext

    // spec [kupmios.delegate]
    override def fetchLatestParams: Future[ProtocolParams] = ogmios.fetchLatestParams

    override def currentSlot: Future[SlotNo] = ogmios.currentSlot

    override def submit(transaction: Transaction): Future[Either[SubmitError, TransactionHash]] =
        ogmios.submit(transaction)

    /** The datum from Kupo, checked against its hash: Kupo cannot hand over a wrong datum. spec
      * [kupmios.datum] [kupmios.datum-verified]
      *
      * The hash is of the bytes that Kupo sent, as the ledger hashes the bytes of a witness: a new
      * encoding of the decoded `Data` can differ from them.
      */
    override def getDatum(datumHash: DataHash): Future[Option[Data]] =
        kupo.datumCbor(datumHash)
            .map(_.map { cbor =>
                val hash: DataHash = Hash(platform.blake2b_256(ByteString.unsafeFromArray(cbor)))
                if hash != datumHash then
                    throw IllegalStateException(
                      s"Kupo answered for the datum hash ${datumHash.toHex} with a datum of hash ${hash.toHex}"
                    )
                Data.fromCbor(cbor)
            })

    /** Confirmed when Kupo holds an output of the transaction, spent or not. spec
      * [kupmios.tx-status.query] [kupmios.tx-status.result] [kupmios.tx-status.no-pending]
      */
    override def checkTransaction(txHash: TransactionHash): Future[TransactionStatus] =
        kupo.matches(s"*@${txHash.toHex}", unspentOnly = false).map { found =>
            if found.matches.nonEmpty then TransactionStatus.Confirmed
            else TransactionStatus.NotFound
        }

    /** spec [kupmios.poll.loop] [kupmios.poll.delay] [kupmios.poll.last-status]
      * [kupmios.poll.failed-call]
      */
    override def pollForConfirmation(
        txHash: TransactionHash,
        maxAttempts: Int,
        delayMs: Long
    ): Future[TransactionStatus] = {
        def poll(attempt: Int, last: TransactionStatus): Future[TransactionStatus] =
            if attempt >= maxAttempts then Future.successful(last)
            else
                checkTransaction(txHash)
                    // a failed call counts as one call with the status NotFound
                    .recover { case NonFatal(_) => TransactionStatus.NotFound }
                    .flatMap {
                        case TransactionStatus.Confirmed =>
                            Future.successful(TransactionStatus.Confirmed)
                        case other =>
                            // no wait after the last call
                            if attempt + 1 >= maxAttempts then Future.successful(other)
                            else
                                BlockfrostProviderPlatform
                                    .delayFuture(delayMs)
                                    .flatMap(_ => poll(attempt + 1, other))
                    }
        poll(0, TransactionStatus.NotFound)
    }

    /** Finds the outputs of `query`: Kupo proposes the references, the node holds the outputs, and
      * an output stays only when the node's data matches the source of the query.
      *
      * `FromInputs` needs no Kupo match, alone or as a side of an `And`. Kupo does not index the
      * genesis outputs of a devnet, so they are found with `FromInputs`.
      */
    override def findUtxos(query: UtxoQuery): Future[Either[UtxoQueryError, Utxos]] =
        // spec [kupmios.filter-after-confirm]: the filter and the pagination apply to the outputs
        // that `confirmed` returns
        NodeServices.evalQuery(query, confirmed(_, query))

    /** The outputs that the node holds among the candidates of `source`, and that match `source` on
      * the data of the node.
      */
    private def confirmed(
        source: UtxoSource,
        original: UtxoQuery
    ): Future[Either[UtxoQueryError, Utxos]] =
        candidates(source, original).flatMap {
            case Left(error) => Future.successful(Left(error))
            // spec [kupmios.empty-short-circuit]
            case Right(found) if found.isEmpty => Future.successful(Right(Map.empty))
            // spec [kupmios.node-is-source] [kupmios.node-output-data] [kupmios.batch]: the node
            // answers with its own outputs, in requests of at most 500 references
            case Right(found) =>
                ogmios
                    .findUtxos(UtxoQuery(UtxoSource.FromInputs(found)))
                    // spec [kupmios.node-matches-source] [kupmios.match-on-node-data]: the node
                    // confirms that a reference exists; its own data decides that it answers
                    // `source`
                    .map(
                      _.map(_.filter((input, output) => UtxoSource.matches(source, input, output)))
                    )
        }

    /** The output references that may answer `source`: from Kupo, or from the source itself for
      * `FromInputs`. A candidate is only a proposal; [[confirmed]] judges it on the node's data.
      * spec [kupmios.find-then-confirm] [kupmios.inputs-direct] [kupmios.combine-or]
      * [kupmios.combine-and] [kupmios.and-inputs-direct]
      */
    private def candidates(
        source: UtxoSource,
        original: UtxoQuery
    ): Future[Either[UtxoQueryError, Set[TransactionInput]]] = source match
        case UtxoSource.FromInputs(inputs) => Future.successful(Right(inputs))
        case UtxoSource.FromAddress(address) =>
            NodeServices.encodeAddress(address, original) match
                case Right(text) => unspent(text)
                case Left(error) => Future.successful(Left(error))
        case UtxoSource.FromPaymentCredential(credential) =>
            val hash = credential match
                case Credential.KeyHash(hash)    => hash.toHex
                case Credential.ScriptHash(hash) => hash.toHex
            unspent(s"$hash/*")
        case UtxoSource.FromAsset(policyId, assetName) =>
            unspent(s"${policyId.toHex}.${assetName.bytes.toHex}")
        case UtxoSource.FromTransaction(transactionId) => unspent(s"*@${transactionId.toHex}")
        case UtxoSource.Or(left, right) =>
            candidates(left, original)
                .zip(candidates(right, original))
                .map(UtxoQuery.combine(_, _)(_ ++ _))
        // the inputs bound the result of an And, and the node checks the other side
        case UtxoSource.And(inputs: UtxoSource.FromInputs, _) => candidates(inputs, original)
        case UtxoSource.And(_, inputs: UtxoSource.FromInputs) => candidates(inputs, original)
        case UtxoSource.And(left, right) =>
            candidates(left, original)
                .zip(candidates(right, original))
                .map(UtxoQuery.combine(_, _)((l, r) => l.intersect(r)))

    /** The references of the unspent matches of `pattern`. spec [kupmios.query-transport] */
    private def unspent(pattern: String): Future[Either[UtxoQueryError, Set[TransactionInput]]] =
        kupo.matches(pattern, unspentOnly = true)
            .map(found => Right(found.matches.map(_.input).toSet))
            .recover { case NonFatal(e) =>
                Left(UtxoQueryError.NetworkError(NodeServices.describe(e), Some(e)))
            }
}
