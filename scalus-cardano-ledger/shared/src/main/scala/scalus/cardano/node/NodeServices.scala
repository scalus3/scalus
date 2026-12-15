package scalus.cardano.node

import scalus.cardano.address.Address
import scalus.cardano.ledger.*
import scalus.uplc.builtin.ByteString

import scala.concurrent.{ExecutionContext, Future}
import scala.util.Try

/** What [[OgmiosProvider]], [[KupoClient]] and [[KupmiosProvider]] share. */
private[node] object NodeServices {

    /** A trailing `/` of a base URL would double up in the URL of a request. */
    def trimTrailingSlash(baseUrl: String): String = baseUrl.stripSuffix("/")

    /** An address as Ogmios and Kupo write it: bech32, or base58 for a Byron address. */
    def readAddress(text: String): Address =
        Try(Address.fromBech32Lenient(text)).getOrElse(Address.fromString(text))

    /** The text of `address` for a request, or the error of a query for an address that has none.
      * `original` is the query of the caller, which the error reports.
      */
    def encodeAddress(address: Address, original: UtxoQuery): Either[UtxoQueryError, String] =
        address.encode.toEither.left.map(_ =>
            UtxoQueryError.NotSupported(original, "The address cannot be encoded")
        )

    /** The protocol version the scripts of the chain's state read at: the latest Scalus knows. The
      * node accepted every script the chain holds, so this version rejects none of them.
      */
    val chainStateVersion: ProtocolVersion = ProtocolVersion.dijkstraPV

    /** The text of a failure, for an error message. */
    def describe(e: Throwable): String = Option(e.getMessage).getOrElse(e.toString)

    /** The script of `language`, as Ogmios and Kupo name it, from its CBOR. `native` reads a native
      * script, whose form differs between the two services.
      */
    def readScript(language: String, cbor: => ByteString, native: => Script): Script =
        language match
            case "native"    => native
            case "plutus:v1" => Script.PlutusV1(cbor)
            case "plutus:v2" => Script.PlutusV2(cbor)
            case "plutus:v3" => Script.PlutusV3(cbor)
            case "plutus:v4" => Script.PlutusV4(cbor)
            case other       => throw IllegalArgumentException(s"unknown script language: $other")

    /** Evaluate `query` with `fetch` for each source, then apply the filter and the pagination of
      * the query to what `fetch` returned. The two sides of an `Or` query are fetched one after the
      * other. spec [kupmios.filter-after-confirm] [kupmios.ogmios.sequential-batches]
      */
    def evalQuery(
        query: UtxoQuery,
        fetch: UtxoSource => Future[Either[UtxoQueryError, Utxos]]
    )(using ExecutionContext): Future[Either[UtxoQueryError, Utxos]] = query match
        case simple: UtxoQuery.Simple =>
            fetch(simple.source).map(_.map { candidates =>
                val filtered = simple.filter.fold(candidates)(f =>
                    candidates.filter(UtxoQuery.evalFilter(f, _))
                )
                UtxoQuery.applyPagination(
                  filtered,
                  simple.limit,
                  simple.offset,
                  simple.minRequiredTotalAmount
                )
            })
        case UtxoQuery.Or(left, right, limit, offset, minTotal) =>
            for
                l <- evalQuery(UtxoQuery.propagate(left, limit, minTotal), fetch)
                r <- evalQuery(UtxoQuery.propagate(right, limit, minTotal), fetch)
            yield UtxoQuery
                .combine(l, r)(_ ++ _)
                .map(UtxoQuery.applyPagination(_, limit, offset, minTotal))
}
