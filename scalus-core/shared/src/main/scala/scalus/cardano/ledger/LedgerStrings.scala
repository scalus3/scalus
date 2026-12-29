package scalus.cardano.ledger

import io.bullet.borer.{DataItem, Reader}
import scalus.uplc.builtin.ByteString
import scalus.utils.Utf8

import java.nio.charset.StandardCharsets

/** Reads byte and text strings as cardano-ledger does (`decodeBytes`, `decodeByteArray` and
  * `decodeString` in cardano-ledger-binary, Decoding/Decoder.hs).
  *
  * Below protocol version 12 a string must have a definite length. From 12 it may also have an
  * indefinite one, made of chunks of a definite length. Metadata and Plutus data are the exception:
  * they take both forms at every version.
  *
  * The decoders of types such as `Hash` or `Certificate` do not know the protocol version and take
  * both forms. So the decoders that know it refuse the indefinite form for the types they hold:
  * with [[requireDefinite]] for a string they read next, or with [[definite]] for a whole item. A
  * certificate or an input decoded on its own, which the node never does, takes both forms.
  */
private[cardano] object LedgerStrings {

    private val message =
        "A string of an indefinite length is not supported until protocol version 12"

    private def takesIndefinite(using pv: ProtocolVersion): Boolean =
        pv >= ProtocolVersion.dijkstraPV

    /** Fails if the next item is a string whose form the protocol version does not have. */
    def requireDefinite(r: Reader)(using ProtocolVersion): Unit =
        if !takesIndefinite && (r.hasBytesStart || r.hasTextStart) then r.validationFailure(message)

    /** Reads a byte string of the form that the protocol version has. */
    def readBytes(r: Reader)(using ProtocolVersion): ByteString = {
        requireDefinite(r)
        r.read[ByteString]()
    }

    /** Reads an item with `read`, and fails if it holds a string whose form the protocol version
      * does not have. The item must hold no metadata and no Plutus data, other than in a string.
      */
    def definite[A](r: Reader)(read: => A)(using
        original: OriginalCborByteArray,
        pv: ProtocolVersion
    ): A =
        if takesIndefinite then read
        else
            // `dataItem()` updates the cursor, see the `KeepRaw` decoder
            r.dataItem()
            val start = r.cursor
            val value = read
            val end = if r.dataItem() == DataItem.EndOfInput then r.input.cursor else r.cursor
            if hasIndefiniteString(original, start, end) then r.validationFailure(message)
            value

    /** Whether the well-formed CBOR in `cbor` from `start` to `end` has a string of an indefinite
      * length. It goes from head to head and does not look into the strings.
      */
    private def hasIndefiniteString(cbor: Array[Byte], start: Long, end: Long): Boolean = {
        val limit = math.min(end, cbor.length.toLong)
        var pos = start
        var found = false
        while !found && pos < limit do
            val head = cbor(pos.toInt) & 0xff
            val isString = (head >> 5) == 2 || (head >> 5) == 3
            val info = head & 0x1f
            pos += 1
            if info == 31 then found = isString
            else
                var argument = info.toLong
                if info >= 24 then
                    argument = 0
                    val argumentEnd = pos + (1 << (info - 24))
                    while pos < argumentEnd do
                        if pos < limit then argument = (argument << 8) | (cbor(pos.toInt) & 0xff)
                        pos += 1
                if isString then pos += argument
        found
    }

    /** Reads a text of a definite length, or of an indefinite one, whose chunks must all have a
      * definite length. The text, and each chunk on its own, must be UTF-8: borer's `readString`
      * replaces invalid bytes by U+FFFD, and also takes a chunk of an indefinite length.
      */
    def readText(r: Reader): String = {
        def readDefinite(): String = {
            if !r.hasSizedTextBytes then r.unexpectedDataItem(expected = "Bounded Text")
            val bytes = r.readSizedTextBytes[Array[Byte]]()
            if !Utf8.isWellFormed(bytes) then r.validationFailure("Text is not valid UTF-8")
            new String(bytes, StandardCharsets.UTF_8)
        }
        if r.tryReadTextStart() then
            val text = new StringBuilder
            while !r.tryReadBreak() do text ++= readDefinite()
            text.result()
        else readDefinite()
    }
}
