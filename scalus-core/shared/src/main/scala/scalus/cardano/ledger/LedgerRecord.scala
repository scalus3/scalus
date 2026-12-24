package scalus.cardano.ledger

import io.bullet.borer.Reader

/** Reads a record that starts with an integer tag, as the ledger's `decodeRecordSum` reads it
  * (cardano-ledger-binary, Decoding/Decoder.hs): the array may have a definite or an indefinite
  * length, and must hold exactly the elements of the tag's record.
  */
private[ledger] object LedgerRecord {

    /** @param readElements
      *   gets the tag, reads the elements after it, and returns the size of the record, the tag
      *   included, with its value
      */
    def readSum[A](r: Reader, typeName: String)(readElements: Int => (Int, A)): A = {
        val length = if r.tryReadArrayStart() then -1L else r.readArrayHeader()
        val (size, value) = readElements(r.readInt())
        if length >= 0 && length != size then
            r.validationFailure(s"Expected $size elements for $typeName, got $length")
        r.readArrayClose(length < 0, value)
    }
}
