package scalus.cardano.ledger

import io.bullet.borer.{Cbor, Decoder, Encoder}
import org.scalacheck.Arbitrary
import org.scalatest.funsuite.AnyFunSuite
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import scalus.serialization.cbor.Cbor as ScalusCbor
import scalus.uplc.builtin.ByteString

/** The ledger types decode from arrays and maps of an indefinite length, as in cardano-ledger
  * (`decodeRecordNamed`, `decodeRecordSum` and `decodeMap` in cardano-ledger-binary,
  * Decoding/Decoder.hs), and a record holds exactly its elements in both forms.
  */
class IndefiniteLengthTest
    extends AnyFunSuite,
      ScalaCheckPropertyChecks,
      ArbitraryInstances,
      TransactionBodyCbor {
    private given ProtocolVersion = ProtocolVersion.conwayPV

    /** `cbor`, one array or map, tagged or not, with its outermost container in the
      * indefinite-length form. The containers in it stay as they are: up to protocol version 11 the
      * ledger refuses this form for some records, such as a governance action id
      */
    private def indefinite(cbor: Array[Byte]): Array[Byte] = {
        def headSize(pos: Int): Int = {
            val info = cbor(pos) & 0x1f
            if info < 24 || info == 31 then 1 else 1 + (1 << (info - 24))
        }
        def major(pos: Int): Int = (cbor(pos) & 0xff) >> 5
        val start = if major(0) == 6 then headSize(0) else 0
        assert(major(start) == 4 || major(start) == 5, hex(cbor))
        if (cbor(start) & 0x1f) == 31 then cbor
        else
            val head = (if major(start) == 4 then 0x9f else 0xbf).toByte
            (cbor.take(start) :+ head) ++ cbor.drop(start + headSize(start)) :+ 0xff.toByte
    }

    private def decodesIndefinite[A: Arbitrary: Encoder](using
        OriginalCborByteArray ?=> Decoder[A]
    ): Unit =
        forAll { (a: A) =>
            val bytes = indefinite(ScalusCbor.encode(a))
            given OriginalCborByteArray = OriginalCborByteArray(bytes)
            assert(Cbor.decode(bytes).to[A].value == a, hex(bytes))
        }

    test("TransactionOutput")(decodesIndefinite[TransactionOutput])
    test("DatumOption")(decodesIndefinite[DatumOption])
    test("GovAction")(decodesIndefinite[GovAction])
    test("DRep")(decodesIndefinite[DRep])
    test("Relay")(decodesIndefinite[Relay])
    test("PoolVotingThresholds")(decodesIndefinite[PoolVotingThresholds])
    test("DRepVotingThresholds")(decodesIndefinite[DRepVotingThresholds])
    test("NonNegativeInterval")(decodesIndefinite[NonNegativeInterval])
    test("UnitInterval")(decodesIndefinite[UnitInterval])
    test("ProtocolParamUpdate")(decodesIndefinite[ProtocolParamUpdate])
    test("Certificate")(decodesIndefinite[Certificate])
    test("Block")(decodesIndefinite[Block])

    test("a value with assets decodes in the indefinite form from protocol version 12") {
        // Up to protocol version 11 the ledger decodes the pair with `RecD` (Mary/Value.hs), which
        // looks for the break before the elements (`decodeCount`, Decoding/Coders.hs). From 12 it
        // uses `decodeRecordNamed`, which takes both forms.
        val assets = value(MultiAsset.asset(ScriptHash.fromHex("01" * 28), AssetName.empty, 1))
        def decode(item: Item, pv: ProtocolVersion) = {
            given ProtocolVersion = pv
            given OriginalCborByteArray = OriginalCborByteArray(cbor(item))
            // so that a failure is the decoder's own, not that of bytes it left unread
            Cbor.decode(cbor(item)).withPrefixOnly.to[Value].valueTry
        }
        val definite = cborArray(value(1), assets)
        val indefinite = indefiniteArray(value(1), assets)
        for pv <- Seq(ProtocolVersion.conwayPV, ProtocolVersion.vanRossemPV) do
            assert(decode(definite, pv).isSuccess, pv)
            assert(decode(indefinite, pv).isFailure, pv)
        val pv12 = ProtocolVersion.dijkstraPV
        assert(decode(indefinite, pv12).get == decode(definite, pv12).get)
        for array <- Seq[Seq[Item] => Item](cborArray(_*), indefiniteArray(_*)) do
            assert(decode(array(Seq(value(1))), pv12).isFailure)
            assert(decode(array(Seq(value(1), assets, value(1))), pv12).isFailure)
    }

    test("an output of any era decodes with a value in the indefinite form") {
        // the chain state may hold an output made at protocol version 12
        val address = value(ByteString.fromHex("61" + "01" * 28))
        val assets = value(MultiAsset.asset(ScriptHash.fromHex("01" * 28), AssetName.empty, 1))
        def decode(output: Item) = {
            given OriginalCborByteArray = OriginalCborByteArray(cbor(output))
            Cbor.decode(cbor(output)).to(using Decoder(TransactionOutput.readFromAnyEra(_))).value
        }
        val indefinite = decode(cborArray(address, indefiniteArray(value(1), assets)))
        assert(indefinite == decode(cborArray(address, cborArray(value(1), assets))))
    }

    test("a record with an element too many or too few fails in both forms") {
        def decode[A](item: Item)(using OriginalCborByteArray ?=> Decoder[A]) = {
            val bytes = cbor(item)
            given OriginalCborByteArray = OriginalCborByteArray(bytes)
            // so that a failure is the decoder's own, not that of bytes it left unread
            Cbor.decode(bytes).withPrefixOnly.to[A].valueTry
        }
        val keyHash = value(ByteString.fromHex("01" * 28))
        val address = value(ByteString.fromHex("61" + "01" * 28))
        val dataHash = value(ByteString.fromHex("02" * 32))
        val one = value(1)
        for array <- Seq[Seq[Item] => Item](cborArray(_*), indefiniteArray(_*)) do
            assert(decode[DRep](array(Seq(value(0), keyHash))).isSuccess)
            assert(decode[DRep](array(Seq(value(0), keyHash, one))).isFailure)
            assert(decode[DRep](array(Seq(value(0)))).isFailure)
            assert(decode[DRep](array(Seq(value(2)))).get == DRep.AlwaysAbstain)
            assert(decode[DRep](array(Seq(value(2), one))).isFailure)
            assert(decode[GovAction](array(Seq(value(6)))).get == GovAction.InfoAction)
            assert(decode[GovAction](array(Seq(value(6), one))).isFailure)
            assert(decode[Relay](array(Seq(value(2), value("a.example")))).isSuccess)
            assert(decode[Relay](array(Seq(value(2), value("a.example"), one))).isFailure)
            assert(decode[TransactionOutput](array(Seq(address, one))).isSuccess)
            assert(decode[TransactionOutput](array(Seq(address, one, dataHash))).isSuccess)
            assert(decode[TransactionOutput](array(Seq(address, one, dataHash, one))).isFailure)
            assert(decode[TransactionOutput](array(Seq(address))).isFailure)
    }

    test("an output map with an unknown or a repeated key fails in both forms") {
        val address = 0 -> value(ByteString.fromHex("61" + "01" * 28))
        val amount = 1 -> value(1)
        def decode(fields: (Int, Item)*)(indefinite: Boolean) = {
            val bytes = bodyBytes(fields, indefinite)
            given OriginalCborByteArray = OriginalCborByteArray(bytes)
            Cbor.decode(bytes).to[TransactionOutput].valueTry
        }
        for indefinite <- Seq(false, true) do
            assert(decode(address, amount)(indefinite).isSuccess)
            assertRejected(decode(address, amount, 4 -> value(1))(indefinite), "Unknown key 4")
            assertRejected(decode(address, amount, amount)(indefinite), "Repeated key 1")
    }

    test("a string of an indefinite length holds only chunks of a definite length") {
        // decodeBytesIndefLen and decodeStringIndefLen in cardano-ledger-binary, Decoding/Decoder.hs
        def decode[A: Decoder](hex: String) =
            Cbor.decode(ByteString.fromHex(hex).bytes).to[A].valueTry
        val bytes = ByteString.fromHex("0102")
        assert(decode[ByteString]("5f41014102ff").get == bytes)
        assert(decode[Metadatum]("5f41014102ff").get == Metadatum.Bytes(bytes))
        assert(decode[Metadatum]("7f61616162ff").get == Metadatum.Text("ab"))
        for nested <- Seq("5f5f4101ff4102ff", "5f41015f4102ffff", "5f5fffff") do
            assert(decode[ByteString](nested).isFailure, nested)
            assert(decode[Metadatum](nested).isFailure, nested)
        for nested <- Seq("7f7f6161ff6162ff", "7f61617f6162ffff", "7f7fffff") do
            assert(decode[Metadatum](nested).isFailure, nested)
    }
}
