package scalus.cardano.node

import scalus.cardano.address.Network
import scalus.cardano.ledger.*
import scalus.json.Json
import scalus.uplc.builtin.ByteString
import scalus.utils.Hex.hexToBytes

import java.time.Instant
import scala.util.Try

/** The JSON of Ogmios v7 that [[OgmiosProvider]] reads and writes.
  *
  * Every codec goes through the [[Json]] tree. A key that an answer lacks throws, so a malformed
  * answer fails the request that asked for it. spec [kupmios.json.tree]
  */
private[node] object OgmiosJson {

    // ── Requests ───────────────────────────────────────────────────────────

    /** The JSON-RPC 2.0 request of `method`. spec [kupmios.ogmios.http-post] */
    def request(method: String, params: Option[Json]): String = {
        val envelope = Json.obj("jsonrpc" -> "2.0", "method" -> method)
        params.foreach(envelope("params") = _)
        Json.write(envelope)
    }

    def shelleyGenesisParams: Json = Json.obj("era" -> "shelley")

    def utxoByAddresses(addresses: Seq[String]): Json =
        Json.obj("addresses" -> Json.arr(addresses.map(Json(_))*))

    def utxoByReferences(inputs: Seq[TransactionInput]): Json = Json.obj(
      "outputReferences" -> Json.arr(
        inputs.map(i =>
            Json.obj("transaction" -> Json.obj("id" -> i.transactionId.toHex), "index" -> i.index)
        )*
      )
    )

    def submitParams(transactionCbor: Array[Byte]): Json =
        Json.obj("transaction" -> Json.obj("cbor" -> ByteString.fromArray(transactionCbor).toHex))

    // ── Answers ────────────────────────────────────────────────────────────

    /** The `result` of a JSON-RPC answer as `Right`, its `error` as `Left`. Fails on a text that is
      * neither.
      */
    def readReply(body: String): Either[Json, Json] = {
        val reply = Json.read(body)
        reply.get("error") match
            case Some(error) => Left(error)
            case None        => Right(reply("result"))
    }

    /** The slot of the `result` of `queryLedgerState/tip`. The tip is `"origin"` before the first
      * block.
      */
    def readTipSlot(result: Json): SlotNo =
        result.strOpt match
            case Some(_) => 0L
            case None    => result("slot").num.toLongExact

    /** spec [kupmios.ogmios.network] */
    def readNetwork(genesis: Json): Network =
        genesis("network").str match
            case "mainnet" => Network.Mainnet
            case "testnet" => Network.Testnet
            case other => throw IllegalArgumentException(s"unknown network in the genesis: $other")

    /** The slot arithmetic of the last era, with the zero time of the network from the genesis.
      * spec [kupmios.ogmios.slot-config]
      */
    def readSlotConfig(genesis: Json, eraSummaries: Json): SlotConfig = {
        val startTime = genesis("startTime").str
        // The schema makes the `Z` optional, and Instant.parse needs it
        val startMillis = Instant
            .parse(if startTime.endsWith("Z") then startTime else startTime + "Z")
            .toEpochMilli
        val era = eraSummaries.arr.last
        val start = era("start")
        val parameters = era("parameters")
        SlotConfig(
          zeroTime = startMillis + (start("time")("seconds").num * 1000).toLongExact,
          zeroSlot = start("slot").num.toLongExact,
          slotLength = parameters("slotLength")("milliseconds").num.toLongExact,
          epochLength = parameters("epochLength").num.toLongExact,
          zeroEpoch = start("epoch").num.toLongExact
        )
    }

    def readUtxos(result: Json): Utxos =
        result.arr.iterator.map { entry =>
            val input = TransactionInput(
              TransactionHash.fromHex(entry("transaction")("id").str),
              entry("index").num.toIntExact
            )
            input -> readOutput(entry)
        }.toMap

    private def readOutput(entry: Json): TransactionOutput = {
        // `datum` is the inline datum in base16 CBOR; `datumHash` alone is a hash
        val datum = entry.get("datum").map(d => DatumOption.Inline.fromCbor(d.str.hexToBytes))
        val datumHash =
            entry.get("datumHash").map(h => DatumOption.Hash(Hash(ByteString.fromHex(h.str))))
        TransactionOutput(
          address = NodeServices.readAddress(entry("address").str),
          value = readValue(entry("value")),
          datumOption = datum.orElse(datumHash),
          scriptRef = entry.get("script").map(s => ScriptRef(readScript(s)))
        )
    }

    private def readValue(value: Json): Value = {
        val lovelace = value("ada")("lovelace").num.toLongExact
        val assets = value.obj.iterator.collect {
            case (policy, names) if policy != "ada" =>
                ScriptHash.fromHex(policy) -> names.obj.iterator.map { (name, quantity) =>
                    AssetName(ByteString.fromHex(name)) -> quantity.num.toLongExact
                }.toMap
        }.toMap
        Value.assets(assets, Coin(lovelace))
    }

    /** spec [kupmios.ogmios.native-script] */
    private def readScript(script: Json): Script = {
        NodeServices.readScript(
          script("language").str,
          ByteString.fromHex(script("cbor").str),
          script.get("cbor") match
              case Some(cbor) =>
                  Script.Native.fromCbor(cbor.str.hexToBytes, NodeServices.chainStateVersion)
              case None => Script.Native(Timelock.readOgmios(script("json")))
        )
    }

    /** spec [kupmios.ogmios.submit-ok] */
    def readSubmitted(result: Json): TransactionHash =
        TransactionHash.fromHex(result("transaction")("id").str)

    /** The `error` of a rejected `submitTransaction`. spec [kupmios.ogmios.submit-rejected]
      *
      * The codes that name one of the classified cases map to it. Any other error is a
      * [[NodeSubmitError.ValidationError]] that carries the Ogmios code as its `errorCode`.
      */
    def readSubmitError(error: Json): NodeSubmitError = {
        // an error object without a code or a message is still a rejection
        val code = error.get("code").flatMap(c => Try(c.num.toIntExact).toOption)
        val message = error.get("message").flatMap(m => Try(m.str).toOption).getOrElse("")
        code match
            case Some(3117) => // best effort, as the case documents: a rejection stays a rejection
                val inputs = Try(error("data")("unknownOutputReferences").arr.map { ref =>
                    TransactionInput(
                      TransactionHash.fromHex(ref("transaction")("id").str),
                      ref("index").num.toIntExact
                    )
                }.toSet).getOrElse(Set.empty)
                NodeSubmitError.UtxoNotAvailable(message, inputs)
            case Some(3118) => NodeSubmitError.TransactionExpired(message)
            case Some(3123) => NodeSubmitError.ValueNotConserved(message)
            case _          =>
                // any other code: append the justification in `data.error` (code 3997 carries it), if any
                val reason = Try(error("data")("error").str).toOption
                NodeSubmitError.ValidationError(
                  reason.fold(message)(r => s"$message $r"),
                  code.map(_.toString)
                )
    }
}
