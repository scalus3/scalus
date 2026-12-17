package scalus.cardano.ledger

import io.bullet.borer.{Cbor, Encoder, Tag, Writer}
import org.scalatest.Assertions
import scalus.uplc.builtin.ByteString

import scala.util.Try

/** Transaction bodies written in CBOR by hand, so that a test can write what the encoder never
  * writes: an indefinite length, a set without its tag, a repeated key.
  */
trait TransactionBodyCbor extends Assertions {

    /** Writes one CBOR item */
    type Item = Writer => Unit

    private final class Raw(val write: Item)
    private given Encoder[Raw] = (w, raw) => { raw.write(w); w }

    def cbor(write: Item): Array[Byte] = Cbor.encode(Raw(write)).toByteArray

    def value[A: Encoder](a: A): Item = _.write(a)

    def cborArray(items: Item*): Item = { w =>
        w.writeArrayOpen(items.size)
        items.foreach(_(w))
        w.writeArrayClose()
    }

    def indefiniteArray(items: Item*): Item = { w =>
        w.writeArrayStart()
        items.foreach(_(w))
        w.writeBreak()
    }

    /** `items` as a set: a definite array with tag 258 */
    def tagged(items: Item*): Item = w => cborArray(items*)(w.writeTag(Tag.Other(258)))

    /** A body of `fields`, in their order, as a map of a definite or an indefinite length */
    def bodyBytes(fields: Seq[(Int, Item)], indefinite: Boolean = false): Array[Byte] =
        cbor { w =>
            if indefinite then w.writeMapStart() else w.writeMapHeader(fields.size)
            fields.foreach((key, write) => write(w.writeInt(key)))
            if indefinite then w.writeBreak()
        }

    def decode(bytes: Array[Byte], pv: ProtocolVersion): Try[TransactionBody] = {
        given OriginalCborByteArray = OriginalCborByteArray(bytes)
        given ProtocolVersion = pv
        Cbor.decode(bytes).to[TransactionBody].valueTry
    }

    /** Decodes `bytes` and keeps them, as a transaction keeps its body */
    def decodeKeepRaw(bytes: Array[Byte], pv: ProtocolVersion): Try[KeepRaw[TransactionBody]] = {
        given OriginalCborByteArray = OriginalCborByteArray(bytes)
        given ProtocolVersion = pv
        Cbor.decode(bytes).to[KeepRaw[TransactionBody]].valueTry
    }

    def body(pv: ProtocolVersion, indefinite: Boolean = false)(
        fields: (Int, Item)*
    ): Try[TransactionBody] = decode(bodyBytes(fields, indefinite), pv)

    /** Asserts that decoding failed, and that `reason` is among the messages of the failure. */
    def assertRejected(result: Try[?], reason: String): Unit = {
        assert(result.isFailure, s"decoded: $result")
        val messages = Iterator
            .iterate(result.failed.get)(_.getCause)
            .takeWhile(_ != null)
            .map(e => String.valueOf(e.getMessage))
            .toList
        assert(messages.exists(_.contains(reason)), messages)
    }

    def hex(bytes: Array[Byte]): String = ByteString.unsafeFromArray(bytes).toHex
}
