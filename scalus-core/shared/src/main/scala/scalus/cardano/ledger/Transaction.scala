package scalus.cardano.ledger

import io.bullet.borer.*
import io.bullet.borer.NullOptions.given
import io.bullet.borer.derivation.ArrayBasedCodecs.*
import org.typelevel.paiges.Doc
import scalus.uplc.builtin.{platform, ByteString}
import scalus.serialization.cbor.Cbor
import scalus.utils.{Pretty, Style}

/** Represents a complete transaction in Cardano */
case class Transaction(
    /** The transaction body */
    body: KeepRaw[TransactionBody],

    /** Witness set containing signatures and scripts */
    witnessSetRaw: KeepRaw[TransactionWitnessSet],

    /** Is the transaction valid? */
    isValid: Boolean,

    /** Optional auxiliary data */
    auxiliaryData: Option[KeepRaw[AuxiliaryData]]
) {

    /** The transaction hash (blake2b-256 of the serialized body) */
    @transient lazy val id: TransactionHash = Hash(
      platform.blake2b_256(ByteString.unsafeFromArray(body.raw))
    )

    /** The unwrapped witness set */
    def witnessSet: TransactionWitnessSet = witnessSetRaw.value

    /** The transaction's validity interval (start slot and TTL) */
    def validityInterval: ValidityInterval =
        ValidityInterval(body.value.validityStartSlot, body.value.ttl)

    /** Returns UTXOs that would be created by this transaction.
      *
      * Returns a map of TransactionInput -> TransactionOutput for all outputs, allowing them to be
      * used as inputs in subsequent chained transactions.
      */
    def utxos: Utxos =
        body.value.outputs.view.zipWithIndex.map { case (output, idx) =>
            TransactionInput(id, idx) -> output.value
        }.toMap

    /** Returns the CBOR encoding of this transaction.
      *
      * A transaction decoded with [[Transaction.fromCbor]] and not changed since encodes to the
      * bytes it was decoded from, so a 3-element transaction without the `isValid` flag stays 3
      * elements. Any other transaction, including one returned by `copy`, `withBody` or
      * `withWitness`, encodes as `[body, witnesses, isValid, auxiliary data]`.
      */
    def toCbor: Array[Byte] = Cbor.encode(this)

    /** Returns CBOR encoding for transaction size/fee calculation.
      *
      * This encoding omits the `isValid` field for backward compatibility with Mary era, matching
      * Cardano ledger's `toCBORForSizeComputation` function.
      *
      * @see
      *   Cardano.Ledger.Alonzo.Tx.toCBORForSizeComputation
      */
    def toCborForFeeCalculation: Array[Byte] =
        Cbor.encode(this)(using Transaction.feeCalculationEncoder)

    /** Returns a copy with the body replaced */
    def withBody(b: TransactionBody): Transaction =
        copy(body = KeepRaw(b))

    /** Returns a copy with the body transformed by the given function */
    def withBody(f: TransactionBody => TransactionBody): Transaction =
        copy(body = KeepRaw(f(body.value)))

    /** Returns a copy with the witness set replaced */
    def withWitness(ws: TransactionWitnessSet): Transaction =
        copy(witnessSetRaw = KeepRaw(ws))

    /** Returns a copy with the witness set transformed by the given function */
    def withWitness(f: TransactionWitnessSet => TransactionWitnessSet): Transaction =
        copy(witnessSetRaw = KeepRaw(f(witnessSet)))
}

object Transaction {

    /** Create a transaction with the given body and empty witness set, assuming valid and no
      * auxiliary data
      */
    def apply(body: TransactionBody): Transaction =
        Transaction(KeepRaw(body), KeepRaw(TransactionWitnessSet.empty), true, None)

    /** Create a transaction with the given body and witness set, assuming valid and no auxiliary
      * data
      */
    def apply(body: TransactionBody, witnessSet: TransactionWitnessSet): Transaction =
        Transaction(KeepRaw(body), KeepRaw(witnessSet), true, None)

    /** Create a transaction with the given body, witness set, and auxiliary data, assuming valid */
    def apply(
        body: TransactionBody,
        witnessSet: TransactionWitnessSet,
        auxiliaryData: AuxiliaryData
    ): Transaction =
        Transaction(
          KeepRaw(body),
          KeepRaw(witnessSet),
          isValid = true,
          auxiliaryData = Some(KeepRaw(auxiliaryData))
        )

    /** An empty transaction */
    def empty: Transaction = Transaction(
      TransactionBody(TaggedSortedSet.empty, IndexedSeq.empty, Coin.zero),
      TransactionWitnessSet.empty,
    )

    /** Decodes a transaction, `[body, witnesses, isValid, auxiliary data]` or, without the flag,
      * `[body, witnesses, auxiliary data]`.
      *
      * The result keeps `bytes`, so [[Transaction.toCbor]] returns them until the transaction is
      * changed.
      */
    def fromCbor(
        bytes: Array[Byte]
    )(using pv: ProtocolVersion = ProtocolVersion.conwayPV): Transaction = {
        given OriginalCborByteArray = OriginalCborByteArray(bytes)
        Cbor.decode[Transaction](bytes)
    }

    /** A decoded transaction, which encodes back to the bytes it was decoded from.
      *
      * `copy` builds a plain [[Transaction]], so a changed transaction drops these bytes and is
      * encoded again from its parts.
      */
    private final class Decoded(
        body: KeepRaw[TransactionBody],
        witnessSetRaw: KeepRaw[TransactionWitnessSet],
        isValid: Boolean,
        auxiliaryData: Option[KeepRaw[AuxiliaryData]],
        val bytes: Array[Byte]
    ) extends Transaction(body, witnessSetRaw, isValid, auxiliaryData)

    private val partsEncoder: Encoder[Transaction] = Encoder.derived

    /** CBOR codec for Transaction */
    given Encoder[Transaction] = Encoder { (w, tx) =>
        tx match
            case decoded: Decoded =>
                w.output.writeBytes(decoded.bytes)
                w
            case _ => partsEncoder.write(w, tx)
    }

    /** Decodes a submitted transaction as cardano-ledger does: its `AlonzoTx` decoder from Alonzo
      * to Conway, and `decodeDijkstraTopTxInMempool` from protocol version 12.
      *
      * Since cardano-ledger-alonzo 1.16.0.0 (cardano-node 11.1.3) the `isValid` flag is optional,
      * so that a transaction built for an era before Alonzo can be submitted later: when the
      * element after the witnesses is a CBOR bool it is the flag, otherwise it is the auxiliary
      * data, `isValid` is true, and the record has 3 elements instead of 4. As in the ledger, the
      * length is checked after the elements are read.
      *
      * From protocol version 12 the flag may only be `true`: `false` fails, as the block producer
      * alone marks a transaction invalid (see [[fromBlockCbor]]).
      */
    given decoder(using OriginalCborByteArray, ProtocolVersion): Decoder[Transaction] =
        Decoder { r =>
            // `dataItem()` updates the cursor, see the `KeepRaw` decoder
            r.dataItem()
            val start = r.cursor
            val length: Long =
                if r.hasArrayHeader then r.readArrayHeader()
                else if r.hasArrayStart then
                    r.readArrayStart()
                    -1L
                else r.unexpectedDataItem("Array for decoding an instance of `Transaction`")
            val body = r.read[KeepRaw[TransactionBody]]()
            val witnessSet = r.read[KeepRaw[TransactionWitnessSet]]()
            val flagSupplied = r.hasBoolean
            val isValid = if flagSupplied then r.readBoolean() else true
            if !isValid && summon[ProtocolVersion] >= ProtocolVersion.dijkstraPV then
                r.validationFailure("Value `false` not allowed for `isPhase2Valid`")
            val auxiliaryData = r.read[Option[KeepRaw[AuxiliaryData]]]()
            val expected = if flagSupplied then 4L else 3L
            if length < 0 then
                if !r.tryReadBreak() then
                    r.validationFailure("Excess terms in the array of a `Transaction`")
            else if length != expected then
                r.validationFailure(
                  s"A `Transaction` with${if flagSupplied then "" else "out"} the isValid flag " +
                      s"has $expected elements, got $length"
                )
            val di = r.dataItem()
            val end = if di == DataItem.EndOfInput then r.input.cursor else r.cursor
            val bytes = summon[OriginalCborByteArray].slice(start.toInt, end.toInt)
            Decoded(body, witnessSet, isValid, auxiliaryData, bytes)
        }

    /** Decodes a transaction in the form of a block body from protocol version 12,
      * `[body, witnesses, auxiliary data / nil, isValid]`, as cardano-ledger's
      * `decodeDijkstraTopTxInBlock`: the `isValid` flag comes last, is mandatory and may be
      * `false`, as the block producer sets it.
      *
      * The transaction keeps the bytes of its body, witness set and auxiliary data, but not those
      * of the block form: [[Transaction.toCbor]] writes it in the form of a submitted transaction,
      * `[body, witnesses, isValid, auxiliary data]`, which [[fromCbor]] reads back if `isValid` is
      * true.
      *
      * @throws io.bullet.borer.Borer.Error
      *   if the bytes are not such a transaction, or `protocolVersion` is below 12, which has no
      *   transactions of this form
      */
    def fromBlockCbor(bytes: Array[Byte], protocolVersion: ProtocolVersion): Transaction = {
        given OriginalCborByteArray = OriginalCborByteArray(bytes)
        given ProtocolVersion = protocolVersion
        Cbor.decode(bytes)(using blockDecoder)
    }

    /** The decoder of [[fromBlockCbor]]. */
    private[ledger] def blockDecoder(using
        OriginalCborByteArray,
        ProtocolVersion
    ): Decoder[Transaction] =
        Decoder { r =>
            if summon[ProtocolVersion] < ProtocolVersion.dijkstraPV then
                r.validationFailure(
                  "A transaction of a block has its isValid flag last only from protocol version 12"
                )
            val unbounded = r.readArrayOpen(4)
            val body = r.read[KeepRaw[TransactionBody]]()
            val witnessSet = r.read[KeepRaw[TransactionWitnessSet]]()
            val auxiliaryData = r.read[Option[KeepRaw[AuxiliaryData]]]()
            val isValid = r.readBoolean()
            r.readArrayClose(unbounded, Transaction(body, witnessSet, isValid, auxiliaryData))
        }

    /** Encoder for fee calculation (omits isValid field for Mary-era compatibility) */
    private def feeCalculationEncoder: Encoder[Transaction] = Encoder { (w, tx) =>
        w.writeArrayHeader(3)
        w.output.writeBytes(tx.body.raw)
        w.output.writeBytes(tx.witnessSetRaw.raw)
        tx.auxiliaryData match
            case Some(auxData) => w.output.writeBytes(auxData.raw)
            case None          => w.writeNull()
        w
    }

    import Doc.*
    import Pretty.{bulletList, formatAda, lit}

    /** Pretty prints Transaction with inlined body and witness fields */
    given Pretty[Transaction] with
        def pretty(a: Transaction, style: Style): Doc =
            val body = a.body.value
            val ws = a.witnessSet

            val fields = List.newBuilder[Doc]

            // Transaction id
            fields += text("id:") & lit(text(a.id.toHex), style)

            // Inputs
            val inputDocs = body.inputs.toSeq.map(Pretty[TransactionInput].pretty(_, style)).toList
            if inputDocs.nonEmpty then fields += bulletList("inputs", inputDocs)

            // Reference inputs
            val refInputDocs =
                body.referenceInputs.toSeq.map(Pretty[TransactionInput].pretty(_, style)).toList
            if refInputDocs.nonEmpty then fields += bulletList("referenceInputs", refInputDocs)

            // Outputs
            if body.outputs.nonEmpty then
                fields += text("outputs:") / stack(body.outputs.zipWithIndex.map { case (o, idx) =>
                    (text(s"[$idx]") & Pretty[TransactionOutput].pretty(o.value, style)).hang(2)
                }).indent(2)

            // Fee
            fields += text("fee:") & Pretty[Coin].pretty(body.fee, style)

            // TTL and validity
            body.ttl.foreach(t => fields += text(s"ttl: $t"))
            body.validityStartSlot.foreach(s => fields += text(s"validityStart: $s"))

            // Mint
            body.mint.foreach(m => fields += text("mint:") & Pretty[MultiAsset].pretty(m, style))

            // Certificates
            val certDocs = body.certificates.toSeq.map(Pretty[Certificate].pretty(_, style)).toList
            if certDocs.nonEmpty then fields += bulletList("certificates", certDocs)

            // Withdrawals
            body.withdrawals.foreach { w =>
                val entries = w.withdrawals.toList.map { case (ra, coin) =>
                    val addrStr = ra.address.toBech32.getOrElse(ra.address.toHex)
                    text(addrStr) + text(" -> ") + text(formatAda(coin.value))
                }
                if entries.nonEmpty then
                    fields += text("withdrawals:") / stack(entries.map(text("- ") + _)).indent(2)
            }

            // Auxiliary data hash
            body.auxiliaryDataHash.foreach(h => fields += text(s"auxiliaryDataHash: ${h.toHex}"))

            // Script data hash
            body.scriptDataHash.foreach(h => fields += text(s"scriptDataHash: ${h.toHex}"))

            // Collateral
            val collateralDocs =
                body.collateralInputs.toSeq.map(Pretty[TransactionInput].pretty(_, style)).toList
            if collateralDocs.nonEmpty then fields += bulletList("collateral", collateralDocs)

            // Required signers
            val reqSignerDocs = body.requiredSigners.toSeq.map(h => text(h.toHex)).toList
            if reqSignerDocs.nonEmpty then fields += bulletList("requiredSigners", reqSignerDocs)

            // Network ID
            body.networkId.foreach(id => fields += text(s"networkId: $id"))

            // Collateral return
            body.collateralReturnOutput.foreach { out =>
                fields += text("collateralReturn:") & Pretty[TransactionOutput].pretty(
                  out.value,
                  style
                )
            }

            // Total collateral
            body.totalCollateral.foreach(c =>
                fields += text(s"totalCollateral: ${formatAda(c.value)}")
            )

            // Voting procedures
            body.votingProcedures.foreach { vp =>
                val entries = vp.procedures.toList.flatMap { case (voter, actions) =>
                    actions.toList.map { case (govActionId, procedure) =>
                        val voterStr = voter match
                            case Voter.ConstitutionalCommitteeHotKey(kh) =>
                                s"CommitteeHotKey(${kh.toHex.take(16)}...)"
                            case Voter.ConstitutionalCommitteeHotScript(sh) =>
                                s"CommitteeHotScript(${sh.toHex.take(16)}...)"
                            case Voter.DRepKey(kh)        => s"DRepKey(${kh.toHex.take(16)}...)"
                            case Voter.DRepScript(sh)     => s"DRepScript(${sh.toHex.take(16)}...)"
                            case Voter.StakingPoolKey(kh) => s"PoolKey(${kh.toHex.take(16)}...)"
                        val actionStr =
                            s"${govActionId.transactionId.toHex.take(16)}...#${govActionId.govActionIndex}"
                        text(s"$voterStr on $actionStr: ${procedure.vote}")
                    }
                }
                if entries.nonEmpty then
                    fields += text("votingProcedures:") / stack(entries.map(text("- ") + _))
                        .indent(2)
            }

            // Proposal procedures
            if body.proposalProcedures.toSeq.nonEmpty then
                val entries = body.proposalProcedures.toSeq.toList.map { p =>
                    text(s"deposit=${formatAda(p.deposit.value)}, action=${p.govAction}")
                }
                fields += text("proposalProcedures:") / stack(entries.map(text("- ") + _)).indent(2)

            // Current treasury value
            body.currentTreasuryValue.foreach { c =>
                fields += text(s"currentTreasuryValue: ${formatAda(c.value)}")
            }

            // Donation
            body.donation.foreach(c => fields += text(s"donation: ${formatAda(c.value)}"))

            // VKey witnesses (just hashes)
            val vkeyDocs = ws.vkeyWitnesses.toSeq.map(Pretty[VKeyWitness].pretty(_, style)).toList
            if vkeyDocs.nonEmpty then fields += bulletList("vkeys", vkeyDocs)

            // Scripts (hashes)
            val scriptDocs =
                ws.nativeScripts.toMap.values.map(Pretty[Script.Native].pretty(_, style)).toList ++
                    ws.plutusV1Scripts.toMap.values
                        .map(Pretty[Script.PlutusV1].pretty(_, style))
                        .toList ++
                    ws.plutusV2Scripts.toMap.values
                        .map(Pretty[Script.PlutusV2].pretty(_, style))
                        .toList ++
                    ws.plutusV3Scripts.toMap.values
                        .map(Pretty[Script.PlutusV3].pretty(_, style))
                        .toList ++
                    ws.plutusV4Scripts.toMap.values
                        .map(Pretty[Script.PlutusV4].pretty(_, style))
                        .toList
            if scriptDocs.nonEmpty then fields += bulletList("scripts", scriptDocs)

            // Redeemers (with full data)
            ws.redeemers.foreach { r =>
                val redeemerDocs = r.value.toSeq.map(Pretty[Redeemer].pretty(_, style)).toList
                if redeemerDocs.nonEmpty then fields += bulletList("redeemers", redeemerDocs)
            }

            // Plutus data
            if ws.plutusData.value.toMap.nonEmpty then
                val dataDocs = ws.plutusData.value.toMap.values
                    .map(kr => Pretty[scalus.uplc.builtin.Data].pretty(kr.value, style))
                    .toList
                fields += bulletList("datums", dataDocs)

            // Valid flag (only show if false)
            if !a.isValid then fields += text("valid: false")

            text("Transaction(") / stack(fields.result()).indent(2) / char(')')
}
