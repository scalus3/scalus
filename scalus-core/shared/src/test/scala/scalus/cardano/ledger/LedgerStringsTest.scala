package scalus.cardano.ledger

import io.bullet.borer.{Cbor, Decoder, Encoder}
import org.scalacheck.Arbitrary
import org.scalatest.funsuite.AnyFunSuite
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import scalus.serialization.cbor.Cbor as ScalusCbor
import scalus.uplc.builtin.{ByteString, Data}

/** The ledger types read byte and text strings as cardano-ledger does (`decodeBytes` and
  * `decodeString` in cardano-ledger-binary, Decoding/Decoder.hs): only of a definite length below
  * protocol version 12, and in chunks as well from 12. Metadata and Plutus data take both forms at
  * every version, and text must be UTF-8.
  */
class LedgerStringsTest
    extends AnyFunSuite,
      ScalaCheckPropertyChecks,
      ArbitraryInstances,
      TransactionBodyCbor {

    private val pv11 = ProtocolVersion.vanRossemPV
    private val pv12 = ProtocolVersion.dijkstraPV

    private def decodeAt[A](bytes: Array[Byte], pv: ProtocolVersion)(using
        decoder: (OriginalCborByteArray, ProtocolVersion) ?=> Decoder[A]
    ) = Cbor
        .decode(bytes)
        .to[A](using decoder(using OriginalCborByteArray(bytes), pv))
        .valueTry

    /** For each string of a definite length in `cbor`, `cbor` with that string as the only chunk of
      * one of an indefinite length. A string in a string of bytes is not looked at.
      */
    private def chunked(cbor: Array[Byte]): Seq[Array[Byte]] = {
        val variants = Seq.newBuilder[Array[Byte]]
        var pos = 0
        while pos < cbor.length do
            val major = (cbor(pos) & 0xff) >> 5
            val info = cbor(pos) & 0x1f
            val argSize = if info < 24 || info == 31 then 0 else 1 << (info - 24)
            val arg =
                if argSize == 0 then info.toLong
                else BigInt(1, cbor.slice(pos + 1, pos + 1 + argSize)).toLong
            val head = pos + 1 + argSize
            if major == 2 || major == 3 then
                assert(info != 31, "the item has a string of an indefinite length already")
                val end = head + arg.toInt
                val start = if major == 2 then 0x5f else 0x7f
                variants += (cbor.take(pos) :+ start.toByte) ++ cbor.slice(pos, end) ++
                    (0xff.toByte +: cbor.drop(end))
                pos = end
            else pos = head
        variants.result()
    }

    /** Every string of `cbor` decodes in chunks from protocol version 12 only */
    private def assertChunksFrom12[A](cbor: Array[Byte])(using
        (OriginalCborByteArray, ProtocolVersion) ?=> Decoder[A]
    ): Unit = {
        assert(decodeAt[A](cbor, pv11).isSuccess, hex(cbor))
        val at12 = decodeAt[A](cbor, pv12)
        for variant <- chunked(cbor) do
            assertRejected(decodeAt[A](variant, ProtocolVersion.conwayPV), "indefinite length")
            assertRejected(decodeAt[A](variant, pv11), "indefinite length")
            // some values of protocol version 11 do not decode at 12 in either form
            if at12.isSuccess then
                val chunks = decodeAt[A](variant, pv12)
                assert(chunks.isSuccess, s"${chunks.failed} ${hex(variant)}")
    }

    private def chunksFrom12[A: Arbitrary: Encoder](using
        (OriginalCborByteArray, ProtocolVersion) ?=> Decoder[A]
    ): Unit = forAll { (a: A) => assertChunksFrom12[A](ScalusCbor.encode(a)) }

    test("the strings of a TransactionBody")(chunksFrom12[TransactionBody])
    test("the strings of a TransactionOutput")(chunksFrom12[TransactionOutput])
    test("the strings of a Value")(chunksFrom12[Value])
    test("the strings of a Script")(chunksFrom12[Script])
    test("the strings of a Timelock")(chunksFrom12[Timelock])

    private val hash28 = value(ByteString.fromHex("01" * 28))
    private val hash32 = value(ByteString.fromHex("02" * 32))
    private val signature = value(ByteString.fromHex("03" * 64))
    private val script = value(ByteString.fromHex("46010000220010"))

    test("the strings of an output, of each field") {
        val address = value(ByteString.fromHex("61" + "01" * 28))
        val assets =
            value(MultiAsset.asset(ScriptHash.fromHex("01" * 28), AssetName.fromString("a"), 1))
        val amount = cborArray(value(1), assets)
        val datum = value[DatumOption](DatumOption.Inline(Data.I(1)))
        val scriptRef = value(ScriptRef(Script.PlutusV1(ByteString.fromHex("46010000220010"))))
        val outputs = Seq(
          cbor(cborArray(address, amount, hash32)),
          bodyBytes(Seq(0 -> address, 1 -> amount, 2 -> cborArray(value(0), hash32))),
          bodyBytes(Seq(0 -> address, 1 -> amount, 2 -> datum, 3 -> scriptRef))
        )
        assert(outputs.map(chunked(_).size) == Seq(4, 4, 5))
        for output <- outputs do
            assertChunksFrom12[TransactionOutput](output)
            // the chain may hold an output of protocol version 12
            for variant <- chunked(output) do
                val decoder = Decoder(TransactionOutput.readFromAnyEra(_))
                assert(Cbor.decode(variant).to(using decoder).valueTry.isSuccess, hex(variant))
    }

    test("the strings of a witness set, except those of Plutus data") {
        val nativeScript = value[Timelock](Timelock.Signature(AddrKeyHash.fromHex("01" * 28)))
        val fields = Seq(
          0 -> cborArray(cborArray(hash32, signature)),
          1 -> cborArray(nativeScript),
          2 -> cborArray(cborArray(hash32, signature, hash32, value(ByteString.fromHex("a0")))),
          3 -> cborArray(script),
          6 -> cborArray(script),
          7 -> cborArray(script)
        )
        for field <- fields do assertChunksFrom12[TransactionWitnessSet](bodyBytes(Seq(field)))

        val data = value[Data](Data.B(ByteString.fromHex("01")))
        // the redeemer map { [0, 0]: [data, [1000, 1000]] }
        val redeemers = ByteString.fromHex("a105a182000082410182" + "1903e8" * 2).bytes
        for
            witnessSet <- Seq(bodyBytes(Seq(4 -> cborArray(data))), redeemers)
            pv <- Seq(pv11, pv12)
        do
            val variants = chunked(witnessSet)
            assert(variants.size == 1)
            assert(
              decodeAt[TransactionWitnessSet](variants.head, pv).isSuccess,
              (hex(witnessSet), pv)
            )
    }

    test("the strings of auxiliary data, except those of metadata") {
        val nativeScript = value[Timelock](Timelock.Signature(AddrKeyHash.fromHex("01" * 28)))
        def alonzo(field: (Int, Item)) =
            ByteString.fromHex("d90103").bytes ++ bodyBytes(Seq(field))
        for field <- Seq(
              1 -> cborArray(nativeScript),
              2 -> cborArray(script),
              3 -> cborArray(script),
              4 -> cborArray(script)
            )
        do assertChunksFrom12[AuxiliaryData](alonzo(field))

        val metadata =
            bodyBytes(Seq(1 -> value(ByteString.fromHex("01")), 2 -> value("a")))
        val variants = chunked(metadata)
        assert(variants.size == 2)
        for variant <- variants; pv <- Seq(pv11, pv12) do
            assert(decodeAt[AuxiliaryData](variant, pv).isSuccess, hex(variant))
    }

    test("the strings of a block header") {
        forAll { (block: Block) =>
            val empty = block.copy(
              transactionBodies = IndexedSeq.empty,
              transactionWitnessSets = IndexedSeq.empty,
              auxiliaryDataSet = Map.empty,
              invalidTransactions = IndexedSeq.empty
            )
            assertChunksFrom12[Block](ScalusCbor.encode(empty))
        }
    }

    test("text is UTF-8 in each chunk, and no chunk holds chunks") {
        val hash = "5820" + "02" * 32
        def decodes(text: String): Seq[Boolean] = {
            def decode[A: Decoder](hex: String) =
                Cbor.decode(ByteString.fromHex(hex).bytes).to[A].valueTry.isSuccess
            Seq(
              decode[Metadatum](text),
              decode[Relay]("8202" + text),
              decode[Relay]("8301f6" + text),
              decode[Anchor]("82" + text + hash),
              decode[PoolMetadata]("82" + text + hash)
            )
        }
        for text <- Seq("6161", "62c3a9", "7f61616162ff", "7f62c3a96161ff") do
            assert(decodes(text).forall(identity), s"$text: ${decodes(text)}")
        for text <- Seq(
              "61c3", // a truncated character
              "62c328", // a wrong second byte
              "63eda080", // a surrogate
              "7f61c361a9ff", // a character split between chunks
              "7f7f6161ff6162ff", // a chunk of chunks
              "7f41616162ff" // a chunk of bytes
            )
        do assert(!decodes(text).exists(identity), s"$text: ${decodes(text)}")
        assert(
          Cbor.decode(ByteString.fromHex("827f61616162ff" + hash).bytes)
              .to[Anchor]
              .value
              .url == "ab"
        )
    }
}
