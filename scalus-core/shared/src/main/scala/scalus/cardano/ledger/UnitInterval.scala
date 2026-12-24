package scalus.cardano.ledger

import io.bullet.borer.*
import upickle.{readwriter, ReadWriter}
import scalus.cardano.ledger.internal.RationalToDouble
import scalus.uplc.builtin.{BuiltinList, Data, FromData, ToData}
import scalus.uplc.builtin.Builtins.{iData, listData, unIData, unListData}

/** Represents a unit interval (a number between 0 and 1) in the Cardano blockchain.
  *
  * A unit interval is represented as a fraction with a numerator and denominator, where numerator
  * <= denominator and denominator > 0.
  *
  * @param numerator
  *   The numerator of the fraction
  * @param denominator
  *   The denominator of the fraction
  */
case class UnitInterval(numerator: Long, denominator: Long) {
    // Validate constraints
    require(denominator > 0, "Denominator must be positive")
    require(numerator <= denominator, "Numerator must be less than or equal to denominator")
    require(numerator >= 0, "Numerator must be non-negative")

    /** Returns the nearest double to this fraction, rounding ties to even. */
    def toDouble: Double = RationalToDouble(numerator, denominator)

    /** Reduces to lowest terms. Mirrors `NonNegativeInterval.reduce`, so the two sibling types
      * share one notion of reduction instead of each carrying its own gcd.
      */
    def reduce: UnitInterval = {
        val g = NonNegativeInterval.gcdOf(numerator, denominator)
        UnitInterval(numerator / g, denominator / g)
    }
}

object UnitInterval {

    /** Creates a UnitInterval from a double value. Uses a precision of 1,000,000 for the
      * conversion.
      *
      * @param value
      *   A double between 0 and 1
      * @return
      *   The corresponding UnitInterval
      */
    def fromDouble(value: Double): UnitInterval = {
        require(value >= 0 && value <= 1, s"Value must be between 0 and 1, got $value")

        val precision = 1000000L
        val numerator = Math.round(value * precision)

        UnitInterval(numerator, precision)
    }

    /** A predefined UnitInterval representing 0.5 (1/2).
      */
    val half: UnitInterval = UnitInterval(1, 2)

    /** A predefined UnitInterval representing 0 (0/1).
      */
    val zero: UnitInterval = UnitInterval(0, 1)

    /** A predefined UnitInterval representing 1 (1/1).
      */
    val one: UnitInterval = UnitInterval(1, 1)

    /** CBOR Encoder for UnitInterval. Encodes as a tagged array [numerator, denominator] with tag
      * 30.
      */
    given Encoder[UnitInterval] = (w: Writer, value: UnitInterval) =>
        w.writeTag(Tag.Other(30))
            .writeArrayOpen(2)
            .writeLong(value.numerator)
            .writeLong(value.denominator)
            .writeArrayClose()

    /** CBOR Decoder for UnitInterval. Decodes from a tagged array [numerator, denominator] with tag
      * 30.
      */
    given Decoder[UnitInterval] = (r: Reader) => {
        r.readTag(Tag.Other(30)) // Read and discard tag 30
        val unbounded = r.readArrayOpen(2)
        val numerator = r.readLong()
        val denominator = r.readLong()
        r.readArrayClose(unbounded, UnitInterval(numerator, denominator))
    }

    given ReadWriter[UnitInterval] =
        readwriter[Double].bimap[UnitInterval](
          interval => interval.toDouble,
          double => UnitInterval.fromDouble(double)
        )

    /** ToData instance for UnitInterval. Encodes as array [numerator, denominator] in Plutus Data.
      * Note: The tag (30) is NOT included in the Plutus Data representation, only the array
      * structure.
      */
    given ToData[UnitInterval] = (interval: UnitInterval) => {
        // Reduced to lowest terms, because the ledger's is. Its `toPlutusData` is
        // `(num :% denom) -> List [I num, I denom]` (Plutus/ToPlutusData.hs:78) over a GHC
        // `Ratio`, and `%` always yields lowest terms, so the chain never shows an unreduced
        // pair. Emitting the numerator and denominator verbatim meant a proposal carrying,
        // say, 6/10 gave a Scalus-evaluated script different Data than the chain.
        // Only the Plutus encoding normalises; the CBOR codec still round-trips byte for byte.
        val reduced = interval.reduce
        listData(
          BuiltinList.from(
            List(
              iData(reduced.numerator),
              iData(reduced.denominator)
            )
          )
        )
    }

    /** FromData instance for UnitInterval. Decodes from array [numerator, denominator] in Plutus
      * Data. Note: The tag (30) is NOT included in the Plutus Data representation, only the array
      * structure.
      */
    given FromData[UnitInterval] = (data: Data) => {
        val list = unListData(data)
        UnitInterval(
          unIData(list.head).toLong,
          unIData(list.tail.head).toLong
        )
    }
}
