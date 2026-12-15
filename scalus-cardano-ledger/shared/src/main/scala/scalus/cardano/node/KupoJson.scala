package scalus.cardano.node

import scalus.cardano.ledger.*
import scalus.json.Json
import scalus.uplc.builtin.ByteString
import scalus.utils.Hex.hexToBytes

/** The JSON of Kupo v2.12.0 that [[KupoClient]] reads.
  *
  * Every codec goes through the [[Json]] tree. A key that an answer lacks throws, so a malformed
  * answer fails the request that asked for it. spec [kupmios.json.tree]
  */
private[node] object KupoJson {

    def readMatches(body: String): Seq[KupoMatch] =
        Json.read(body).arr.iterator.map(readMatch).toSeq

    /** The CBOR bytes of the `datum` of a `GET /datums/{hash}` answer, as Kupo sent them, `None`
      * for `null`. spec [kupmios.kupo.datum-null]
      */
    def readDatumCbor(body: String): Option[Array[Byte]] = {
        val json = Json.read(body)
        if json.isNull then None else Some(json("datum").str.hexToBytes)
    }

    /** The script of a `GET /scripts/{hash}` answer, `None` for `null`. */
    def readScript(body: String): Option[Script] = {
        val json = Json.read(body)
        if json.isNull then None
        else
            val bytes = json("script").str.hexToBytes
            Some(
              NodeServices.readScript(
                json("language").str,
                ByteString.fromArray(bytes),
                Script.Native.fromCbor(bytes, NodeServices.chainStateVersion)
              )
            )
    }

    def readHealth(body: String): KupoHealth = {
        val json = Json.read(body)
        def slot(key: String): Option[SlotNo] =
            if json(key).isNull then None else Some(json(key).num.toLongExact)
        KupoHealth(
          json("connection_status").str == "connected",
          slot("most_recent_checkpoint"),
          slot("most_recent_node_tip")
        )
    }

    private def readMatch(json: Json): KupoMatch = KupoMatch(
      TransactionInput(
        TransactionHash.fromHex(json("transaction_id").str),
        json("output_index").num.toIntExact
      ),
      NodeServices.readAddress(json("address").str),
      readValue(json("value")),
      optional(json("datum_hash"))(h => Hash(ByteString.fromHex(h.str))),
      // absent when the output has no datum
      json.get("datum_type").flatMap(optional(_)(readDatumType)),
      optional(json("script_hash"))(h => ScriptHash.fromHex(h.str)),
      readPoint(json("created_at")),
      json("transaction_index").num.toIntExact,
      optional(json("spent_at"))(readPoint)
    )

    private def optional[A](json: Json)(read: Json => A): Option[A] =
        if json.isNull then None else Some(read(json))

    private def readPoint(json: Json): KupoPoint =
        KupoPoint(json("slot_no").num.toLongExact, BlockHash.fromHex(json("header_hash").str))

    private def readDatumType(json: Json): KupoDatumType = json.str match
        case "hash"   => KupoDatumType.Hash
        case "inline" => KupoDatumType.Inline
        case other    => throw IllegalArgumentException(s"unknown datum_type: $other")

    /** `assets` is keyed by `{policy}` or `{policy}.{asset-name}`. */
    private def readValue(json: Json): Value = {
        val assets = json.get("assets").toSeq.flatMap(_.obj.iterator).map { (key, quantity) =>
            val (policy, name) = key.span(_ != '.')
            (ScriptHash.fromHex(policy), name.drop(1), quantity.num.toLongExact)
        }
        val byPolicy = assets.groupBy(_._1).map { (policy, entries) =>
            policy -> entries
                .map((_, name, quantity) => AssetName(ByteString.fromHex(name)) -> quantity)
                .toMap
        }
        Value.assets(byPolicy, Coin(json("coins").num.toLongExact))
    }
}
