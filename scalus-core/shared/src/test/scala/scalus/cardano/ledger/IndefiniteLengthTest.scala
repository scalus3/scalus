package scalus.cardano.ledger

import io.bullet.borer.{Cbor, Decoder, Encoder}
import org.scalacheck.Arbitrary
import org.scalatest.funsuite.AnyFunSuite
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import scalus.serialization.cbor.Cbor as ScalusCbor
import scalus.uplc.builtin.ByteString

import java.io.ByteArrayOutputStream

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

    /** `cbor`, one item, with every array and map in the indefinite-length form */
    private def indefinite(cbor: Array[Byte]): Array[Byte] = {
        val out = new ByteArrayOutputStream
        var pos = 0
        def copy(n: Int): Unit = {
            out.write(cbor, pos, n)
            pos += n
        }
        def item(): Unit = {
            val major = (cbor(pos) & 0xff) >> 5
            val info = cbor(pos) & 0x1f
            if info == 31 then
                // already indefinite, as the lists of a datum: its items up to the break
                copy(1)
                while (cbor(pos) & 0xff) != 0xff do item()
                copy(1)
            else definite(major, info)
        }
        def definite(major: Int, info: Int): Unit = {
            val headSize = if info < 24 then 1 else 1 + (1 << (info - 24))
            val argument =
                if info < 24 then BigInt(info) else BigInt(1, cbor.slice(pos + 1, pos + headSize))
            def container(start: Int, items: BigInt): Unit = {
                pos += headSize
                out.write(start)
                for _ <- BigInt(0) until items do item()
                out.write(0xff)
            }
            major match
                case 2 | 3 => copy(headSize + argument.toInt)
                case 4     => container(0x9f, argument)
                case 5     => container(0xbf, argument * 2)
                case 6 =>
                    copy(headSize)
                    item()
                case _ => copy(headSize)
        }
        item()
        assert(pos == cbor.length)
        out.toByteArray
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
    test("Value")(decodesIndefinite[Value])
    test("DatumOption")(decodesIndefinite[DatumOption])
    test("GovAction")(decodesIndefinite[GovAction])
    test("DRep")(decodesIndefinite[DRep])
    test("Relay")(decodesIndefinite[Relay])
    test("PoolVotingThresholds")(decodesIndefinite[PoolVotingThresholds])
    test("DRepVotingThresholds")(decodesIndefinite[DRepVotingThresholds])
    test("NonNegativeInterval")(decodesIndefinite[NonNegativeInterval])
    test("UnitInterval")(decodesIndefinite[UnitInterval])
    test("ProtocolParamUpdate")(decodesIndefinite[ProtocolParamUpdate])
    test("AuxiliaryData")(decodesIndefinite[AuxiliaryData])
    test("Certificate")(decodesIndefinite[Certificate])
    test("Block") {
        // KeepRaw and Sized compare the bytes they were read from too, which differ between the
        // forms: compare the bodies as the encoder writes their values
        def bodies(block: Block) =
            block.transactionBodies.map(b => hex(ScalusCbor.encode(b.value)))
        forAll { (block: Block) =>
            val bytes = indefinite(ScalusCbor.encode(block))
            given OriginalCborByteArray = OriginalCborByteArray(bytes)
            val decoded = Cbor.decode(bytes).to[Block].value
            assert(decoded.header == block.header)
            assert(bodies(decoded) == bodies(block))
            assert(decoded.transactionWitnessSets.size == block.transactionWitnessSets.size)
            assert(decoded.auxiliaryDataSet.keySet == block.auxiliaryDataSet.keySet)
            assert(decoded.invalidTransactions == block.invalidTransactions)
        }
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
}
