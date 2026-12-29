package scalus.cardano.ledger

import io.bullet.borer.{Decoder, Encoder, Reader, Writer}
import monocle.Lens
import org.typelevel.paiges.Doc
import scalus.cardano.address.Address
import scalus.cardano.ledger.TransactionOutput.{Babbage, Shelley}
import scalus.utils.{Pretty, Style}

/** Represents a transaction output in Cardano. Both Shelley-era and Babbage-era output formats are
  * supported.
  */
sealed trait TransactionOutput {
    def address: Address

    def value: Value

    def datumOption: Option[DatumOption]

    def scriptRef: Option[ScriptRef]

    /** Creates a copy of this TransactionOutput with a new value */
    def withValue(amount: Value): TransactionOutput

    /** Resolve datum from output - either inline or by looking up hash in transaction witness set.
      *
      * @param tx
      *   The transaction containing the witness set with plutus data
      * @return
      *   The resolved datum data, or None if no datum is present or if the hash is not found
      */
    def resolveDatum(tx: Transaction): Option[scalus.uplc.builtin.Data] =
        datumOption match
            case Some(DatumOption.Hash(hash)) =>
                tx.witnessSet.plutusData.value.toSortedMap.get(hash).map(_.value)
            case Some(DatumOption.Inline(data)) => Some(data)
            case None                           => None

    /** Get inline datum if present, None otherwise */
    def inlineDatum: Option[scalus.uplc.builtin.Data] =
        datumOption match
            case Some(DatumOption.Inline(data)) => Some(data)
            case _                              => None

    /** Get inline datum, throwing if not present */
    def requireInlineDatum: scalus.uplc.builtin.Data =
        inlineDatum.getOrElse(
          throw IllegalStateException(
            s"Inline datum required but not present. Output: address=${address.encode.getOrElse("?")} value=$value"
          )
        )
}

object TransactionOutputAddress:
    def unapply(transactionOutput: TransactionOutput): Some[Address] = Some(
      transactionOutput.address
    )

object TransactionOutputValue:
    def unapply(transactionOutput: TransactionOutput): Some[Value] = Some(transactionOutput.value)

object TransactionOutputDatumOption:
    def unapply(transactionOutput: TransactionOutput): Option[DatumOption] =
        transactionOutput.datumOption

object TransactionOutputScriptRef:
    def unapply(transactionOutput: TransactionOutput): Option[ScriptRef] =
        transactionOutput.scriptRef

object TransactionOutput:
    // Note: I think this will erase the distinction between Shelley and Babbage on using `Set`.
    // I don't think the compiler knows that this takes Shelley -> Shelley and Babbage -> Babbage.
    // Is there a better way?
    val valueLens: Lens[TransactionOutput, Value] = {
        val get: TransactionOutput => Value = _.value
        val set: Value => TransactionOutput => TransactionOutput =
            v => {
                case s: Shelley => s.copy(value = v)
                case b: Babbage => b.copy(value = v)
            }
        Lens(get)(set)
    }

    def unapply(
        transactionOutput: TransactionOutput
    ): (Address, Value, Option[DatumOption], Option[ScriptRef]) = (
      transactionOutput.address,
      transactionOutput.value,
      transactionOutput.datumOption,
      transactionOutput.scriptRef
    )

    /** Shelley-era transaction output format */
    final case class Shelley(
        override val address: Address,
        override val value: Value,
        datumHash: Option[DataHash] = None
    ) extends TransactionOutput {
        def datumOption: Option[DatumOption] = datumHash.map(DatumOption.Hash(_))

        override def scriptRef: Option[ScriptRef] = None

        override def withValue(amount: Value): TransactionOutput = copy(value = amount)
    }

    /** Babbage-era transaction output format with extended features */
    final case class Babbage(
        override val address: Address,
        override val value: Value,
        override val datumOption: Option[DatumOption] = None,
        override val scriptRef: Option[ScriptRef] = None
    ) extends TransactionOutput {
        override def withValue(amount: Value): TransactionOutput = copy(value = amount)
    }

    /** Creates a Shelley-era transaction output with the specified address and value.
      *
      * @param address
      *   the destination address for this output
      * @param value
      *   the value (ADA and native tokens) contained in this output
      * @return
      *   a new Shelley transaction output with no datum hash
      */
    def apply(address: Address, value: Value): TransactionOutput = Shelley(address, value, None)

    /** Creates a Shelley-era transaction output with the specified address, value, and optional
      * datum hash.
      *
      * @param address
      *   the destination address for this output
      * @param value
      *   the value (ADA and native tokens) contained in this output
      * @param datumHash
      *   datum hash associated with this output
      * @return
      *   a new Shelley transaction output
      */
    def apply(
        address: Address,
        value: Value,
        datumHash: DataHash
    ): TransactionOutput = Shelley(address, value, Some(datumHash))

    /** Creates a Babbage-era transaction output with the specified address, value, and optional
      * datum.
      *
      * @param address
      *   the destination address for this output
      * @param value
      *   the value (ADA and native tokens) contained in this output
      * @param datumOption
      *   datum associated with this output
      * @return
      *   a new Babbage transaction output with no script reference
      */
    def apply(
        address: Address,
        value: Value,
        datumOption: DatumOption
    ): TransactionOutput = Babbage(address, value, Some(datumOption), None)

    /** Creates a Babbage-era transaction output with an inline datum.
      *
      * This is a convenience method equivalent to using `DatumOption.Inline(inlineDatum)`.
      *
      * @param address
      *   the destination address for this output
      * @param value
      *   the value (ADA and native tokens) contained in this output
      * @param inlineDatum
      *   the datum to embed inline in this output
      * @return
      *   a new Babbage transaction output with the inline datum
      */
    def apply(
        address: Address,
        value: Value,
        inlineDatum: scalus.uplc.builtin.Data
    ): TransactionOutput = Babbage(address, value, Some(DatumOption.Inline(inlineDatum)), None)

    /** Creates a Babbage-era transaction output with all optional parameters.
      *
      * @param address
      *   the destination address for this output
      * @param value
      *   the value (ADA and native tokens) contained in this output
      * @param datumOption
      *   optional datum associated with this output
      * @param scriptRef
      *   optional script reference
      * @return
      *   a new Babbage transaction output
      */
    def apply(
        address: Address,
        value: Value,
        datumOption: Option[DatumOption],
        scriptRef: Option[ScriptRef]
    ): TransactionOutput = Babbage(address, value, datumOption, scriptRef)

    /** CBOR encoder for TransactionOutput */
    given Encoder[TransactionOutput] with
        def write(w: Writer, value: TransactionOutput): Writer = value match
            case TransactionOutput.Shelley(address, value, datumHashOpt) =>
                val size = if datumHashOpt.isDefined then 3 else 2
                w.writeArrayHeader(size)

                // Write address
                w.write(address)

                // Write value
                w.write(value)

                // Write optional datum hash
                datumHashOpt.foreach { hash =>
                    w.write(hash)
                }

                w

            case TransactionOutput.Babbage(address, val1, datumOpt, scriptRefOpt) =>
                // Calculate map size based on optional fields
                val size = 2 +
                    (if datumOpt.isDefined then 1 else 0) +
                    (if scriptRefOpt.isDefined then 1 else 0)

                w.writeMapHeader(size)

                // Write address (key 0)
                w.writeInt(0)
                w.write(address)

                // Write value (key 1)
                w.writeInt(1)
                w.write(val1)

                // Write optional datum (key 2)
                datumOpt.foreach { datum =>
                    w.writeInt(2)
                    w.write(datum)
                }

                // Write optional script reference (key 3)
                scriptRefOpt.foreach { script =>
                    w.writeInt(3)
                    w.write(script)
                }

                w

    /** CBOR decoder for TransactionOutput, as the ledger reads one at the protocol version, which
      * decides how a pointer address reads (see `Address.fromBytes`) and which scripts a reference
      * script may be (see [[Script.decoder]]).
      */
    given decoder(using ProtocolVersion): Decoder[TransactionOutput] =
        Decoder(r => TransactionOutput.read(r))

    /** The given decoder of Scalus 1.5, kept under its name for compiled code. It reads at protocol
      * version 9.
      */
    @deprecated("use TransactionOutput.decoder, which takes the protocol version", "1.5.0")
    object given_Decoder_TransactionOutput extends Decoder[TransactionOutput]:
        def read(r: Reader): TransactionOutput =
            TransactionOutput.read(r)(using ProtocolVersion.conwayPV)

    /** Reads an output as the ledger does at protocol version `pv`, which decides how a pointer
      * address reads (see `Address.fromBytes`) and which scripts a reference script may be.
      */
    private[ledger] def read(r: Reader)(using pv: ProtocolVersion): TransactionOutput =
        read(r, assetsVersion = pv)

    /** Reads an output that the chain may hold from any era: at the latest protocol version, but
      * its assets as before Conway, when they could have zero amounts and policies without assets.
      */
    private[ledger] def readFromAnyEra(r: Reader): TransactionOutput =
        read(r, assetsVersion = ProtocolVersion.valentinePV)(using ProtocolVersion.dijkstraPV)

    private def read(r: Reader, assetsVersion: ProtocolVersion)(using
        ProtocolVersion
    ): TransactionOutput =
        // Check the data item type to determine the format
        if r.hasArrayHeader || r.hasArrayStart then readShelleyOutput(r, assetsVersion)
        else if r.hasMapHeader || r.hasMapStart then readBabbageOutput(r, assetsVersion)
        else r.validationFailure("Expected Array or Map for TransactionOutput")

    /** Helper method to read Shelley-era output from CBOR */
    private def readShelleyOutput(r: Reader, assetsVersion: ProtocolVersion)(using
        ProtocolVersion
    ): TransactionOutput.Shelley =
        val size = if r.tryReadArrayStart() then -1L else r.readArrayHeader()

        if size != -1 && (size < 2 || size > 3) then
            r.validationFailure(s"Expected 2 or 3 elements for ShelleyTransactionOutput, got $size")

        val address = Address.read(r)
        val value = Value.read(r, assetsVersion)

        val datumHash =
            if size == 2 || (size == -1 && r.tryReadBreak()) then None
            else
                LedgerStrings.requireDefinite(r)
                val hash = r.read[DataHash]()
                if size == -1 && !r.tryReadBreak() then
                    r.validationFailure(
                      "Expected 2 or 3 elements for ShelleyTransactionOutput, got more"
                    )
                Some(hash)

        TransactionOutput.Shelley(address, value, datumHash)

    /** Helper method to read Babbage-era output from CBOR */
    private def readBabbageOutput(r: Reader, assetsVersion: ProtocolVersion)(using
        ProtocolVersion
    ): TransactionOutput.Babbage =
        var address: Option[Address] = None
        var value: Option[Value] = None
        var datumOption: Option[DatumOption] = None
        var scriptRef: Option[ScriptRef] = None

        LedgerMap.readFields(r, "BabbageTransactionOutput") {
            case 0 =>
                address = Some(Address.read(r))
                true
            case 1 =>
                value = Some(Value.read(r, assetsVersion))
                true
            case 2 =>
                datumOption = Some(DatumOption.read(r))
                true
            case 3 =>
                scriptRef = Some(r.read[ScriptRef]())
                true
            case _ => false
        }

        // Address and value are required
        if address.isEmpty then
            r.validationFailure(
              "Missing required field 'address' (key 0) in BabbageTransactionOutput"
            )

        if value.isEmpty then
            r.validationFailure(
              "Missing required field 'value' (key 1) in BabbageTransactionOutput"
            )

        TransactionOutput.Babbage(
          address.get,
          value.get,
          datumOption,
          scriptRef
        )

    import Doc.*

    /** Pretty prints TransactionOutput with address, value, and datum info */
    given Pretty[TransactionOutput] with
        def pretty(a: TransactionOutput, style: Style): Doc =
            val addressDoc = Pretty[Address].pretty(a.address, style)
            val valueDoc = Pretty[Value].pretty(a.value, style)
            val datumDoc = a.datumOption.fold(empty)(d =>
                line + text("datum:") & Pretty[DatumOption].pretty(d, style)
            )
            val scriptDoc = a.scriptRef.fold(empty)(ref =>
                line + text("scriptRef:") & Pretty[ScriptRef].pretty(ref, style)
            )
            (addressDoc / valueDoc + datumDoc + scriptDoc).grouped

    extension (o: TransactionOutput) {

        /** Check if output has a datum with the specified hash */
        def hasDatumHash(hash: DataHash): Boolean =
            o.datumOption.exists(_.dataHash == hash)
    }

/** Alias for [[TransactionOutput]] */
type Output = TransactionOutput

/** Alias for [[TransactionOutput]] */
val Output = TransactionOutput
