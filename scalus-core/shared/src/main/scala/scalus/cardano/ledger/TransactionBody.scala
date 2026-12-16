package scalus.cardano.ledger

import io.bullet.borer.*
import org.typelevel.paiges.Doc
import scalus.utils.{Pretty, Style}

case class TransactionBody(
    /** Transaction inputs to spend */
    inputs: TaggedSortedSet[TransactionInput],

    /** Transaction outputs to create */
    outputs: IndexedSeq[Sized[TransactionOutput]],

    /** Transaction fee */
    fee: Coin,

    /** Time-to-live (TTL) - transaction is invalid after this slot */
    ttl: Option[Long] = None,

    /** Certificates for delegation, stake operations, etc. */
    certificates: TaggedOrderedStrictSet[Certificate] = TaggedOrderedStrictSet.empty,

    /** Withdrawals from reward accounts */
    withdrawals: Option[Withdrawals] = None,

    /** Auxiliary data hash */
    auxiliaryDataHash: Option[AuxiliaryDataHash] = None,

    /** Transaction validity start (transaction is invalid before this slot) */
    validityStartSlot: Option[Long] = None,

    /** Minting operations */
    mint: Option[Mint] = None,

    /** Script data hash */
    scriptDataHash: Option[ScriptDataHash] = None,

    /** Collateral inputs */
    collateralInputs: TaggedSortedSet[TransactionInput] = TaggedSortedSet.empty,

    /** Required signers */
    requiredSigners: TaggedSortedSet[AddrKeyHash] = TaggedSortedSet.empty,

    /** Network ID */
    networkId: Option[Int] = None,

    /** Collateral return output */
    collateralReturnOutput: Option[Sized[TransactionOutput]] = None,

    /** Total collateral */
    totalCollateral: Option[Coin] = None,

    /** Reference inputs */
    referenceInputs: TaggedSortedSet[TransactionInput] = TaggedSortedSet.empty,

    /** Voting procedures */
    votingProcedures: Option[VotingProcedures] = None,

    /** Proposal procedures */
    proposalProcedures: TaggedOrderedSet[ProposalProcedure] = TaggedOrderedSet.empty,

    /** Current treasury value (key 21) */
    currentTreasuryValue: Option[Coin] = None,

    /** Treasury donation (key 22): positive, or `None` for no donation. The ledger cannot represent
      * a zero donation, so `Some(Coin.zero)` fails, as a negative donation does.
      */
    donation: Option[Coin] = None
):
    /** Validate optional withdrawals */
    require(
      withdrawals.forall(_.withdrawals.nonEmpty),
      "If withdrawals are present, they must be non-empty"
    )

    /** The ledger's donation is a `Coin` where zero means none, and key 22 is a positive coin */
    require(
      donation.forall(_.value > 0),
      "A treasury donation must be positive; use None for no donation"
    )

    /** Validate network ID if present */
    require(
      networkId.forall(id => id == 0 || id == 1),
      "Network ID must be 0 (testnet) or 1 (mainnet)"
    )

object TransactionBody:
    // Needed to resolve ambiguity between Encoder[TaggedSet] and Encoder[IndexedSeq]
    // we override it with explicit import which is higher priority in given resolution
//    import TaggedSet.given

    /** CBOR encoder for TransactionBody */
    given Encoder[TransactionBody] with
        def write(w: Writer, value: TransactionBody): Writer =
            // Count the number of fields to write
            var mapSize = 3 // inputs, outputs, fee are required

            if value.ttl.isDefined then mapSize += 1
            if value.certificates.toSeq.nonEmpty then mapSize += 1
            if value.withdrawals.isDefined then mapSize += 1
            if value.auxiliaryDataHash.isDefined then mapSize += 1
            if value.validityStartSlot.isDefined then mapSize += 1
            if value.mint.isDefined then mapSize += 1
            if value.scriptDataHash.isDefined then mapSize += 1
            if value.collateralInputs.toSet.nonEmpty then mapSize += 1
            if value.requiredSigners.toSet.nonEmpty then mapSize += 1
            if value.networkId.isDefined then mapSize += 1
            if value.collateralReturnOutput.isDefined then mapSize += 1
            if value.totalCollateral.isDefined then mapSize += 1
            if value.referenceInputs.toSet.nonEmpty then mapSize += 1
            if value.votingProcedures.isDefined then mapSize += 1
            if value.proposalProcedures.toSeq.nonEmpty then mapSize += 1
            if value.currentTreasuryValue.isDefined then mapSize += 1
            // key 22 is written only for a non-zero donation, below
            if value.donation.exists(_.nonZero) then mapSize += 1

            w.writeMapHeader(mapSize)

            // Required fields

            // Inputs (key 0)
            w.writeInt(0)
            w.write(value.inputs)

            // Outputs (key 1)
            w.writeInt(1)
            w.write(value.outputs)

            // Fee (key 2)
            w.writeInt(2)
            w.write(value.fee)

            // Optional fields

            // TTL (key 3)
            value.ttl.foreach { ttl =>
                w.writeInt(3)
                w.writeLong(ttl)
            }

            // Certificates (key 4)
            if value.certificates.toSeq.nonEmpty then
                w.writeInt(4)
                w.write(value.certificates)

            // Withdrawals (key 5)
            value.withdrawals.foreach { withdrawals =>
                w.writeInt(5)
                w.write(withdrawals)
            }

            // Auxiliary data hash (key 7)
            value.auxiliaryDataHash.foreach { hash =>
                w.writeInt(7)
                w.write(hash)
            }

            // Validity start slot (key 8)
            value.validityStartSlot.foreach { slot =>
                w.writeInt(8)
                w.writeLong(slot)
            }

            // Mint (key 9)
            value.mint.foreach { mint =>
                w.writeInt(9)
                w.write(mint)
            }

            // Script data hash (key 11)
            value.scriptDataHash.foreach { hash =>
                w.writeInt(11)
                w.write(hash)
            }

            // Collateral inputs (key 13)
            if value.collateralInputs.toSet.nonEmpty then
                w.writeInt(13)
                w.write(value.collateralInputs)

            if value.requiredSigners.toSet.nonEmpty then
                // Required signers (key 14)
                w.writeInt(14)
                w.write(value.requiredSigners)

            // Network ID (key 15)
            value.networkId.foreach { id =>
                w.writeInt(15)
                w.writeInt(id)
            }

            // Collateral return output (key 16)
            value.collateralReturnOutput.foreach { output =>
                w.writeInt(16)
                w.write(output)
            }

            // Total collateral (key 17)
            value.totalCollateral.foreach { coin =>
                w.writeInt(17)
                w.write(coin)
            }

            // Reference inputs (key 18)
            if value.referenceInputs.toSet.nonEmpty then
                w.writeInt(18)
                w.write(value.referenceInputs)

            // Voting procedures (key 19)
            value.votingProcedures.foreach { procedures =>
                w.writeInt(19)
                w.write(procedures)
            }

            // Proposal procedures (key 20)
            if value.proposalProcedures.toSeq.nonEmpty then
                w.writeInt(20)
                w.write(value.proposalProcedures)

            // Current treasury value (key 21)
            value.currentTreasuryValue.foreach { coin =>
                w.writeInt(21)
                w.write(coin)
            }

            // Treasury donation (key 22). A zero donation is omitted, as the ledger's encoder omits
            // it (`Omit (== mempty)`, Conway/TxBody.hs:617) and its decoder refuses `22: 0`.
            value.donation.foreach { coin =>
                if coin.nonZero then
                    w.writeInt(22)
                    w.write(coin)
            }

            w

    /** CBOR decoder for TransactionBody, as the ledger decodes a body (`SparseKeyed` in
      * Conway/TxBody.hs, `DijkstraTxBodyRaw` in Dijkstra/TxBody.hs):
      *
      *   - the map may have a definite or an indefinite length; a repeated key and an unknown key
      *     fail, and so does a body without inputs (key 0), outputs (key 1) or fee (key 2);
      *   - the input set may be empty, as the CDDL's `set<transaction_input>`: the UTXO rule
      *     rejects such a transaction, not the decoder. From protocol version 9 a repeated input
      *     fails;
      *   - from protocol version 9 empty proposal procedures (key 20) fail;
      *   - from protocol version 12 sub-transactions (key 23) fail as not supported; below it, key
      *     23 is unknown.
      */
    given (using OriginalCborByteArray, ProtocolVersion): Decoder[TransactionBody] with
        def read(r: Reader): TransactionBody =
            val pv = summon[ProtocolVersion]
            // Outputs and the collateral return read their addresses at this protocol version
            given Decoder[TransactionOutput] = TransactionOutput.read(_)

            var inputs: Option[TaggedSortedSet[TransactionInput]] = None
            var outputs: Option[IndexedSeq[Sized[TransactionOutput]]] = None
            var fee: Option[Coin] = None
            var ttl: Option[Long] = None
            var certificates = TaggedOrderedStrictSet.empty[Certificate]
            var withdrawals: Option[Withdrawals] = None
            var auxiliaryDataHash: Option[AuxiliaryDataHash] = None
            var validityStartSlot: Option[Long] = None
            var mint: Option[Mint] = None
            var scriptDataHash: Option[ScriptDataHash] = None
            var collateralInputs = TaggedSortedSet.empty[TransactionInput]
            var requiredSigners = TaggedSortedSet.empty[AddrKeyHash]
            var networkId: Option[Int] = None
            var collateralReturnOutput: Option[Sized[TransactionOutput]] = None
            var totalCollateral: Option[Coin] = None
            var referenceInputs = TaggedSortedSet.empty[TransactionInput]
            var votingProcedures: Option[VotingProcedures] = None
            var proposalProcedures = TaggedOrderedSet.empty[ProposalProcedure]
            var currentTreasuryValue: Option[Coin] = None
            var donation: Option[Coin] = None

            // The sets and maps below reject a repeated element or key from protocol version 9, as
            // the ledger's `decodeSet`, `decodeMap` and `decodeOSet` do.
            LedgerMap.readFields(r, "TransactionBody") {
                case 0 => // Inputs, which may be empty
                    inputs =
                        Some(TaggedSortedSet.readDistinct[TransactionInput](r, nonEmpty = false))
                    true
                case 1 => // Outputs
                    outputs = Some(r.read[IndexedSeq[Sized[TransactionOutput]]]())
                    true
                case 2 => // Fee
                    fee = Some(r.read[Coin]())
                    true
                case 3 => // TTL
                    if r.hasOverLong then ttl = Some(r.readOverLong())
                    else ttl = Some(r.readLong())
                    true
                case 4 => // Certificates
                    certificates = r.read[TaggedOrderedStrictSet[Certificate]]()
                    true
                case 5 => // Withdrawals
                    withdrawals = Some(Withdrawals.read(r))
                    true
                case 7 => // Auxiliary data hash
                    auxiliaryDataHash = Some(r.read[AuxiliaryDataHash]())
                    true
                case 8 => // Validity start slot
                    validityStartSlot = Some(r.readLong())
                    true
                case 9 => // Mint
                    mint = Some(r.read[Mint]())
                    true
                case 11 => // Script data hash
                    scriptDataHash = Some(r.read[ScriptDataHash]())
                    true
                case 13 => // Collateral inputs
                    collateralInputs = TaggedSortedSet.readDistinct[TransactionInput](r)
                    true
                case 14 => // Required signers
                    requiredSigners = TaggedSortedSet.readDistinct[AddrKeyHash](r)
                    true
                case 15 => // Network ID
                    val id = r.readInt()
                    if id != 0 && id != 1 then
                        r.validationFailure(s"Network ID must be 0 or 1, got $id")
                    networkId = Some(id)
                    true
                case 16 => // Collateral return output
                    collateralReturnOutput = Some(r.read[Sized[TransactionOutput]]())
                    true
                case 17 => // Total collateral
                    totalCollateral = Some(r.read[Coin]())
                    true
                case 18 => // Reference inputs
                    referenceInputs = TaggedSortedSet.readDistinct[TransactionInput](r)
                    true
                case 19 => // Voting procedures
                    votingProcedures = Some(r.read[VotingProcedures]())
                    true
                case 20 => // Proposal procedures
                    // An `OSet` in the ledger, whose `decodeOSet` always rejects a repeat. The
                    // Conway body rejects an empty one.
                    val procedures = TaggedOrderedSet.readTagged[ProposalProcedure](r)
                    if procedures.isEmpty && pv >= ProtocolVersion.conwayPV then
                        r.validationFailure("Proposal procedures (key 20) must be non-empty")
                    proposalProcedures =
                        TaggedOrderedSet.from(TaggedOrderedSet.checkDuplicates(procedures))
                    true
                case 21 => // Current treasury value
                    currentTreasuryValue = Some(r.read[Coin]())
                    true
                case 22 => // Treasury donation
                    val value = r.read[Coin]()
                    if value == Coin.zero then r.validationFailure("Donation cannot be zero")
                    donation = Some(value)
                    true
                case 23 if pv >= ProtocolVersion.dijkstraPV => // Sub-transactions
                    r.validationFailure(
                      "Sub-transactions (key 23 of TransactionBody) are not supported"
                    )
                case _ => false
            }

            val missing = Seq(
              Option.when(inputs.isEmpty)("inputs (key 0)"),
              Option.when(outputs.isEmpty)("outputs (key 1)"),
              Option.when(fee.isEmpty)("fee (key 2)")
            ).flatten
            if missing.nonEmpty then
                r.validationFailure(s"TransactionBody has no ${missing.mkString(", ")}")

            TransactionBody(
              inputs = inputs.get,
              outputs = outputs.get,
              fee = fee.get,
              ttl = ttl,
              certificates = certificates,
              withdrawals = withdrawals,
              auxiliaryDataHash = auxiliaryDataHash,
              validityStartSlot = validityStartSlot,
              mint = mint,
              scriptDataHash = scriptDataHash,
              collateralInputs = collateralInputs,
              requiredSigners = requiredSigners,
              networkId = networkId,
              collateralReturnOutput = collateralReturnOutput,
              totalCollateral = totalCollateral,
              referenceInputs = referenceInputs,
              votingProcedures = votingProcedures,
              proposalProcedures = proposalProcedures,
              currentTreasuryValue = currentTreasuryValue,
              donation = donation
            )

    import Doc.*
    import Pretty.formatAda

    /** Pretty prints TransactionBody with multi-line structured output */
    given Pretty[TransactionBody] with
        def pretty(a: TransactionBody, style: Style): Doc =
            def inputDoc(i: TransactionInput) = Pretty[TransactionInput].pretty(i, style)
            def outputDoc(o: TransactionOutput) = Pretty[TransactionOutput].pretty(o, style)
            def certDoc(c: Certificate) = Pretty[Certificate].pretty(c, style)

            val inputsDoc = Pretty.bulletList("inputs", a.inputs.toSet.toList.map(inputDoc))

            val outputsDoc =
                if a.outputs.nonEmpty then
                    text("outputs:") / stack(a.outputs.zipWithIndex.map { case (o, idx) =>
                        (text(s"[$idx]") & outputDoc(o.value)).hang(2)
                    }).indent(2)
                else empty

            val feeDoc = text("fee:") & Pretty[Coin].pretty(a.fee, style)

            val ttlDoc = a.ttl.fold(empty)(t => line + text(s"ttl: $t"))
            val validityStartDoc =
                a.validityStartSlot.fold(empty)(s => line + text(s"validityStart: $s"))
            val mintDoc =
                a.mint.fold(empty)(m => line + text("mint:") & Pretty[MultiAsset].pretty(m, style))

            val certificatesDoc =
                Pretty.bulletList("certificates", a.certificates.toSeq.toList.map(certDoc))
            val certificatesPrefixed =
                if a.certificates.toSeq.nonEmpty then line + certificatesDoc else empty

            val withdrawalsDoc = a.withdrawals.fold(empty) { w =>
                val entries = w.withdrawals.toList.map { case (ra, coin) =>
                    val addrStr = ra.address.toBech32.getOrElse(ra.address.toHex)
                    text(addrStr) + text(" -> ") + text(formatAda(coin.value))
                }
                if entries.nonEmpty then
                    line + text("withdrawals:") / stack(entries.map(text("- ") + _)).indent(2)
                else empty
            }

            val auxiliaryDataHashDoc =
                a.auxiliaryDataHash.fold(empty)(h => line + text(s"auxiliaryDataHash: ${h.toHex}"))

            val scriptDataHashDoc =
                a.scriptDataHash.fold(empty)(h => line + text(s"scriptDataHash: ${h.toHex}"))

            val refInputsDoc =
                Pretty.bulletList("referenceInputs", a.referenceInputs.toSet.toList.map(inputDoc))

            val collateralDoc =
                Pretty.bulletList("collateral", a.collateralInputs.toSet.toList.map(inputDoc))

            val refInputsPrefixed =
                if a.referenceInputs.toSet.nonEmpty then line + refInputsDoc else empty
            val collateralPrefixed =
                if a.collateralInputs.toSet.nonEmpty then line + collateralDoc else empty

            val requiredSignersDoc =
                if a.requiredSigners.toSet.nonEmpty then
                    line + Pretty.bulletList(
                      "requiredSigners",
                      a.requiredSigners.toSet.toList.map(h => text(h.toHex))
                    )
                else empty

            val networkIdDoc = a.networkId.fold(empty)(id => line + text(s"networkId: $id"))

            val collateralReturnDoc = a.collateralReturnOutput.fold(empty) { out =>
                line + text("collateralReturn:") & outputDoc(out.value)
            }

            val totalCollateralDoc = a.totalCollateral.fold(empty) { c =>
                line + text(s"totalCollateral: ${formatAda(c.value)}")
            }

            val votingProceduresDoc = a.votingProcedures.fold(empty) { vp =>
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
                    line + text("votingProcedures:") / stack(entries.map(text("- ") + _)).indent(2)
                else empty
            }

            val proposalProceduresDoc =
                if a.proposalProcedures.toSeq.nonEmpty then
                    val entries = a.proposalProcedures.toSeq.toList.map { p =>
                        text(s"deposit=${formatAda(p.deposit.value)}, action=${p.govAction}")
                    }
                    line + text("proposalProcedures:") / stack(entries.map(text("- ") + _))
                        .indent(2)
                else empty

            val currentTreasuryValueDoc = a.currentTreasuryValue.fold(empty) { c =>
                line + text(s"currentTreasuryValue: ${formatAda(c.value)}")
            }

            val donationDoc = a.donation.fold(empty) { c =>
                line + text(s"donation: ${formatAda(c.value)}")
            }

            (inputsDoc / outputsDoc / feeDoc + ttlDoc + validityStartDoc + mintDoc +
                certificatesPrefixed + withdrawalsDoc + auxiliaryDataHashDoc + scriptDataHashDoc +
                refInputsPrefixed + collateralPrefixed + requiredSignersDoc + networkIdDoc +
                collateralReturnDoc + totalCollateralDoc + votingProceduresDoc +
                proposalProceduresDoc + currentTreasuryValueDoc + donationDoc).grouped
