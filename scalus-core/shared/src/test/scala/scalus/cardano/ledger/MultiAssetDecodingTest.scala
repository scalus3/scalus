package scalus.cardano.ledger

import io.bullet.borer.Cbor
import org.scalatest.funsuite.AnyFunSuite
import scalus.uplc.builtin.ByteString

import scala.util.Try

/** The assets of an output and of a mint decode as `decodeMultiAsset` in cardano-ledger
  * (Mary/Value.hs) reads them. Below protocol version 9 it drops zero amounts and policies without
  * assets, and a repeated key keeps its last value; from 9 each of these fails; from 12 an empty
  * map of policies fails too. At every version it fails on assets too big for its compact form.
  */
class MultiAssetDecodingTest extends AnyFunSuite with TransactionBodyCbor {
    private val v8 = ProtocolVersion.valentinePV
    private val v9 = ProtocolVersion.conwayPV
    private val v11 = ProtocolVersion.vanRossemPV
    private val v12 = ProtocolVersion.dijkstraPV

    private def policy(byte: String): PolicyId = Hash(ByteString.fromHex(byte * 28))
    private def asset(name: String): AssetName = AssetName(ByteString.fromHex(name))
    private val p1 = policy("01")
    private val p2 = policy("02")
    private val a = asset("61")
    private val b = asset("62")

    private def cborMap(entries: (Item, Item)*): Item = { w =>
        w.writeMapHeader(entries.size)
        entries.foreach((k, v) => { k(w); v(w) })
    }
    private def assets(entries: (AssetName, Long)*): Item =
        cborMap(entries.map((name, amount) => value(name) -> value(amount))*)
    private def policies(entries: (PolicyId, Item)*): Item =
        cborMap(entries.map((id, assets) => value(id) -> assets)*)

    /** An enterprise address of a key hash */
    private val address = value(ByteString.fromHex("61" + "01" * 28))

    /** The assets of an output whose value is `[1000000, multiAsset]` */
    private def output(pv: ProtocolVersion, multiAsset: Item): Try[MultiAsset] = {
        val bytes =
            cbor(cborArray(address, cborArray(value(Coin(1000000)), multiAsset)))
        given OriginalCborByteArray = OriginalCborByteArray(bytes)
        given ProtocolVersion = pv
        Cbor.decode(bytes).to[TransactionOutput].valueTry.map(_.value.assets)
    }

    private def mint(pv: ProtocolVersion, multiAsset: Item): Try[MultiAsset] =
        optionalMint(pv, multiAsset).map(_.get)

    private def optionalMint(pv: ProtocolVersion, multiAsset: Item): Try[Option[MultiAsset]] =
        body(pv)(
          0 -> cborArray(),
          1 -> cborArray(),
          2 -> value(Coin(0)),
          9 -> multiAsset
        ).map(_.mint)

    private val readers = Seq(output, mint)

    /** Each malformed map, why it fails from version 9, and how it decodes below it */
    private val malformed = Seq(
      (
        policies(p1 -> assets(a -> 1L, b -> 0L)),
        "MultiAsset cannot contain zeros",
        MultiAsset.asset(p1, a, 1L)
      ),
      (
        policies(p1 -> assets(a -> 1L), p2 -> assets()),
        "Empty Assets are not allowed",
        MultiAsset.asset(p1, a, 1L)
      ),
      (
        policies(p1 -> assets(a -> 1L, a -> 2L)),
        "Repeated map key",
        MultiAsset.asset(p1, a, 2L)
      ),
      (
        policies(p1 -> assets(a -> 1L), p1 -> assets(b -> 2L)),
        "Repeated map key",
        MultiAsset.asset(p1, b, 2L)
      )
    )

    test("a zero amount, a policy without assets and a repeated key fail from version 9") {
        for
            read <- readers
            pv <- Seq(v9, v11, v12)
            (item, reason, _) <- malformed
        do assertRejected(read(pv, item), reason)
    }

    test("below version 9 they are dropped, and a repeated key keeps its last value") {
        for
            read <- readers
            (item, _, expected) <- malformed
        do assert(read(v8, item).get == expected)
    }

    test("an output with an empty map of policies fails from version 12 only") {
        for pv <- Seq(v8, v9, v11) do assert(output(pv, policies()).get.isEmpty)
        assertRejected(output(v12, policies()), "Empty Assets are not allowed")
    }

    test("below version 9 a mint that is empty, or has only zero amounts, decodes as no mint") {
        for item <- Seq(policies(), policies(p1 -> assets(a -> 0L))) do
            assert(optionalMint(v8, item).get.isEmpty)
            for pv <- Seq(ProtocolVersion.allegraPV, v9) do assert(optionalMint(pv, item).isFailure)
    }

    test("a repeated input in a UTxO map fails from version 9") {
        val input = value(TransactionInput(Hash(ByteString.fromHex("01" * 32)), 0))
        def out(coin: Long) = cborArray(address, value(Coin(coin)))
        val bytes = cbor(cborMap(input -> out(1), input -> out(2)))
        def read(pv: ProtocolVersion) =
            Cbor.decode(bytes).to(using Utxos.mapDecoder(pv)).valueTry
        assert(read(v8).get.values.map(_.value.coin.value).toSeq == Seq(2L))
        assertRejected(read(v9), "Repeated map key")
    }

    test("assets too big for the ledger's compact form fail at every version") {
        // 44 bytes per asset and 28 per policy, of at most 65535
        def ofSize(n: Int) = policies(
          p1 -> assets((1 to n).map(i => asset(f"$i%04x") -> 1L)*)
        )
        for
            read <- readers
            pv <- Seq(v8, v9, v12)
        do
            assert(read(pv, ofSize(1488)).get.assets(p1).size == 1488)
            assertRejected(read(pv, ofSize(1489)), "MultiAsset is too big to compact")
    }
}
