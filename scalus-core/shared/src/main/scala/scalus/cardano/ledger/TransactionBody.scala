package scalus.cardano.ledger

import io.bullet.borer.*
import org.typelevel.paiges.Doc
import scalus.uplc.builtin.Data
import scalus.utils.{Pretty, Style}

import scala.annotation.nowarn
import scala.collection.immutable.SortedMap

/** The body of a transaction.
  *
  * Key 14 is [[guards]]. Its key hashes are also [[keyHashGuards]] and the deprecated
  * [[requiredSigners]], a sorted mirror. Every way to create a body keeps the mirror: `apply`,
  * `copy` and `fromProduct` are written by hand, and the constructor checks it. They follow one
  * rule: `guards` decides; a `requiredSigners` given alone is a legacy write, which sets the key
  * hashes; when both are given they must agree.
  *
  * The fields of protocol version 12, `guards` and keys 24 to 27, come after the fields of Scalus
  * 1.5, whose constructor, `apply` and `copy` stay as deprecated overloads for compiled code.
  */
case class TransactionBody private[ledger] (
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

    /** The key hashes of [[guards]], sorted: the required signers of a Conway body. A mirror of
      * `guards`, never a second source: see [[TransactionBody]].
      */
    @deprecated("use guards, or keyHashGuards to read the key hashes", "1.5.0")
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
    donation: Option[Coin] = None,

    /** The guards (key 14), in order. A key hash requires its signature, and from protocol version
      * 12 a script hash requires its script to run. Guard redeemers count their indexes in this
      * order, and a V4 script sees it. Below protocol version 12 the guards are key hashes: the
      * required signers.
      */
    guards: TaggedOrderedStrictSet[Credential] = TaggedOrderedStrictSet.empty,

    /** The guards that this transaction requires of its top-level transaction (key 24, from
      * protocol version 12), each with the datum of its script: a Plutus script guard needs one, a
      * key hash or a native script guard none. The top-level transaction must have each of them
      * among its [[guards]].
      */
    requiredTopLevelGuards: SortedMap[Credential, Option[Data]] = SortedMap.empty,

    /** The coin deposited into each account (key 25, from protocol version 12). The deposits are
      * produced value, and the ledger credits them to the accounts.
      */
    directDeposits: SortedMap[RewardAccount, Coin] = SortedMap.empty,

    /** The interval that the balance of each account must lie in when the transaction is applied
      * (key 26, from protocol version 12).
      */
    accountBalanceIntervals: SortedMap[RewardAccount, AccountBalanceInterval] = SortedMap.empty,

    /** The interval that the balance of each account must lie in before the transaction and its
      * sub-transactions are applied (key 27, from protocol version 12).
      */
    startingAccountBalanceIntervals: SortedMap[RewardAccount, AccountBalanceInterval] =
        SortedMap.empty
):
    /** The key hashes of [[guards]], sorted: the signatures that the guards require, as the
      * ledger's `reqSignerHashesTxBodyG`. A V1–V3 script sees them as `txInfoSignatories`.
      */
    @nowarn("msg=requiredSigners")
    def keyHashGuards: TaggedSortedSet[AddrKeyHash] = requiredSigners

    // The last line of the mirror: Java code and reflection reach this constructor, and can pass
    // a sequence with a repeat as guards, which the ledger rejects
    require(
      guards.toSeq.distinct.size == guards.toSeq.size,
      "guards must not repeat a credential"
    )
    require(
      keyHashGuards.toSet == TransactionBody.keyHashesOf(guards).toSet,
      "requiredSigners must be the key hashes of guards: create a TransactionBody with apply or copy"
    )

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

    /** A copy of this body. Of `requiredSigners` and `guards`:
      *
      *   - with `requiredSigners` unchanged, `guards` decides;
      *   - with only `requiredSigners` changed, it is the new set of key hashes. Without a script
      *     guard the key-hash guards become that set, sorted, as the required signers of a Conway
      *     body; with one, the guards keep their order, without the key hashes removed, and the new
      *     key hashes come last, sorted;
      *   - with both changed, they must agree, and `guards` decides.
      */
    def copy(
        inputs: TaggedSortedSet[TransactionInput] = this.inputs,
        outputs: IndexedSeq[Sized[TransactionOutput]] = this.outputs,
        fee: Coin = this.fee,
        ttl: Option[Long] = this.ttl,
        certificates: TaggedOrderedStrictSet[Certificate] = this.certificates,
        withdrawals: Option[Withdrawals] = this.withdrawals,
        auxiliaryDataHash: Option[AuxiliaryDataHash] = this.auxiliaryDataHash,
        validityStartSlot: Option[Long] = this.validityStartSlot,
        mint: Option[Mint] = this.mint,
        scriptDataHash: Option[ScriptDataHash] = this.scriptDataHash,
        collateralInputs: TaggedSortedSet[TransactionInput] = this.collateralInputs,
        requiredSigners: TaggedSortedSet[AddrKeyHash] = this.keyHashGuards,
        networkId: Option[Int] = this.networkId,
        collateralReturnOutput: Option[Sized[TransactionOutput]] = this.collateralReturnOutput,
        totalCollateral: Option[Coin] = this.totalCollateral,
        referenceInputs: TaggedSortedSet[TransactionInput] = this.referenceInputs,
        votingProcedures: Option[VotingProcedures] = this.votingProcedures,
        proposalProcedures: TaggedOrderedSet[ProposalProcedure] = this.proposalProcedures,
        currentTreasuryValue: Option[Coin] = this.currentTreasuryValue,
        donation: Option[Coin] = this.donation,
        guards: TaggedOrderedStrictSet[Credential] = this.guards,
        requiredTopLevelGuards: SortedMap[Credential, Option[Data]] = this.requiredTopLevelGuards,
        directDeposits: SortedMap[RewardAccount, Coin] = this.directDeposits,
        accountBalanceIntervals: SortedMap[RewardAccount, AccountBalanceInterval] =
            this.accountBalanceIntervals,
        startingAccountBalanceIntervals: SortedMap[RewardAccount, AccountBalanceInterval] =
            this.startingAccountBalanceIntervals
    ): TransactionBody =
        val resolved = TransactionBody.guardsOfCopy(this, requiredSigners, guards)
        new TransactionBody(
          inputs,
          outputs,
          fee,
          ttl,
          certificates,
          withdrawals,
          auxiliaryDataHash,
          validityStartSlot,
          mint,
          scriptDataHash,
          collateralInputs,
          TransactionBody.keyHashesOf(resolved),
          networkId,
          collateralReturnOutput,
          totalCollateral,
          referenceInputs,
          votingProcedures,
          proposalProcedures,
          currentTreasuryValue,
          donation,
          resolved,
          requiredTopLevelGuards,
          directDeposits,
          accountBalanceIntervals,
          startingAccountBalanceIntervals
        )

    /** A copy of this body with `guards`: `copy(guards = guards)`, for Java and Kotlin */
    def withGuards(guards: TaggedOrderedStrictSet[Credential]): TransactionBody =
        copy(guards = guards)

    /** A copy of this body with `requiredTopLevelGuards`, for Java and Kotlin */
    def withRequiredTopLevelGuards(
        requiredTopLevelGuards: SortedMap[Credential, Option[Data]]
    ): TransactionBody = copy(requiredTopLevelGuards = requiredTopLevelGuards)

    /** A copy of this body with `directDeposits`, for Java and Kotlin */
    def withDirectDeposits(directDeposits: SortedMap[RewardAccount, Coin]): TransactionBody =
        copy(directDeposits = directDeposits)

    /** A copy of this body with `accountBalanceIntervals`, for Java and Kotlin */
    def withAccountBalanceIntervals(
        accountBalanceIntervals: SortedMap[RewardAccount, AccountBalanceInterval]
    ): TransactionBody = copy(accountBalanceIntervals = accountBalanceIntervals)

    /** A copy of this body with `startingAccountBalanceIntervals`, for Java and Kotlin */
    def withStartingAccountBalanceIntervals(
        startingAccountBalanceIntervals: SortedMap[RewardAccount, AccountBalanceInterval]
    ): TransactionBody = copy(startingAccountBalanceIntervals = startingAccountBalanceIntervals)

    /** The constructor of Scalus 1.5, kept for compiled code: `requiredSigners` gives the guards,
      * and the other fields of protocol version 12 are empty
      */
    @deprecated("use TransactionBody.apply", "1.5.0")
    def this(
        inputs: TaggedSortedSet[TransactionInput],
        outputs: IndexedSeq[Sized[TransactionOutput]],
        fee: Coin,
        ttl: Option[Long],
        certificates: TaggedOrderedStrictSet[Certificate],
        withdrawals: Option[Withdrawals],
        auxiliaryDataHash: Option[AuxiliaryDataHash],
        validityStartSlot: Option[Long],
        mint: Option[Mint],
        scriptDataHash: Option[ScriptDataHash],
        collateralInputs: TaggedSortedSet[TransactionInput],
        requiredSigners: TaggedSortedSet[AddrKeyHash],
        networkId: Option[Int],
        collateralReturnOutput: Option[Sized[TransactionOutput]],
        totalCollateral: Option[Coin],
        referenceInputs: TaggedSortedSet[TransactionInput],
        votingProcedures: Option[VotingProcedures],
        proposalProcedures: TaggedOrderedSet[ProposalProcedure],
        currentTreasuryValue: Option[Coin],
        donation: Option[Coin]
    ) = this(
      inputs,
      outputs,
      fee,
      ttl,
      certificates,
      withdrawals,
      auxiliaryDataHash,
      validityStartSlot,
      mint,
      scriptDataHash,
      collateralInputs,
      TransactionBody.keyHashesOf(TransactionBody.guardsOf(requiredSigners)),
      networkId,
      collateralReturnOutput,
      totalCollateral,
      referenceInputs,
      votingProcedures,
      proposalProcedures,
      currentTreasuryValue,
      donation,
      TransactionBody.guardsOf(requiredSigners),
      SortedMap.empty[Credential, Option[Data]],
      SortedMap.empty[RewardAccount, Coin],
      SortedMap.empty[RewardAccount, AccountBalanceInterval],
      SortedMap.empty[RewardAccount, AccountBalanceInterval]
    )

    /** The `copy` of Scalus 1.5, kept for compiled code: it keeps the guards and the other fields
      * of protocol version 12 of this body, and follows the rule of `copy` for `requiredSigners`
      */
    @deprecated("use copy with named arguments", "1.5.0")
    def copy(
        inputs: TaggedSortedSet[TransactionInput],
        outputs: IndexedSeq[Sized[TransactionOutput]],
        fee: Coin,
        ttl: Option[Long],
        certificates: TaggedOrderedStrictSet[Certificate],
        withdrawals: Option[Withdrawals],
        auxiliaryDataHash: Option[AuxiliaryDataHash],
        validityStartSlot: Option[Long],
        mint: Option[Mint],
        scriptDataHash: Option[ScriptDataHash],
        collateralInputs: TaggedSortedSet[TransactionInput],
        requiredSigners: TaggedSortedSet[AddrKeyHash],
        networkId: Option[Int],
        collateralReturnOutput: Option[Sized[TransactionOutput]],
        totalCollateral: Option[Coin],
        referenceInputs: TaggedSortedSet[TransactionInput],
        votingProcedures: Option[VotingProcedures],
        proposalProcedures: TaggedOrderedSet[ProposalProcedure],
        currentTreasuryValue: Option[Coin],
        donation: Option[Coin]
    ): TransactionBody = copy(
      inputs,
      outputs,
      fee,
      ttl,
      certificates,
      withdrawals,
      auxiliaryDataHash,
      validityStartSlot,
      mint,
      scriptDataHash,
      collateralInputs,
      requiredSigners,
      networkId,
      collateralReturnOutput,
      totalCollateral,
      referenceInputs,
      votingProcedures,
      proposalProcedures,
      currentTreasuryValue,
      donation,
      guards,
      requiredTopLevelGuards,
      directDeposits,
      accountBalanceIntervals,
      startingAccountBalanceIntervals
    )

object TransactionBody:
    /** A new body. Of `requiredSigners` and `guards`, `guards` decides when `requiredSigners` is
      * empty, and `requiredSigners` when `guards` is empty: the key-hash guards are then
      * `requiredSigners`, sorted. When both are set they must agree.
      */
    def apply(
        inputs: TaggedSortedSet[TransactionInput],
        outputs: IndexedSeq[Sized[TransactionOutput]],
        fee: Coin,
        ttl: Option[Long] = None,
        certificates: TaggedOrderedStrictSet[Certificate] =
            TaggedOrderedStrictSet.empty[Certificate],
        withdrawals: Option[Withdrawals] = None,
        auxiliaryDataHash: Option[AuxiliaryDataHash] = None,
        validityStartSlot: Option[Long] = None,
        mint: Option[Mint] = None,
        scriptDataHash: Option[ScriptDataHash] = None,
        collateralInputs: TaggedSortedSet[TransactionInput] =
            TaggedSortedSet.empty[TransactionInput],
        requiredSigners: TaggedSortedSet[AddrKeyHash] = TaggedSortedSet.empty[AddrKeyHash],
        networkId: Option[Int] = None,
        collateralReturnOutput: Option[Sized[TransactionOutput]] = None,
        totalCollateral: Option[Coin] = None,
        referenceInputs: TaggedSortedSet[TransactionInput] =
            TaggedSortedSet.empty[TransactionInput],
        votingProcedures: Option[VotingProcedures] = None,
        proposalProcedures: TaggedOrderedSet[ProposalProcedure] =
            TaggedOrderedSet.empty[ProposalProcedure],
        currentTreasuryValue: Option[Coin] = None,
        donation: Option[Coin] = None,
        guards: TaggedOrderedStrictSet[Credential] = TaggedOrderedStrictSet.empty[Credential],
        requiredTopLevelGuards: SortedMap[Credential, Option[Data]] =
            SortedMap.empty[Credential, Option[Data]],
        directDeposits: SortedMap[RewardAccount, Coin] = SortedMap.empty[RewardAccount, Coin],
        accountBalanceIntervals: SortedMap[RewardAccount, AccountBalanceInterval] =
            SortedMap.empty[RewardAccount, AccountBalanceInterval],
        startingAccountBalanceIntervals: SortedMap[RewardAccount, AccountBalanceInterval] =
            SortedMap.empty[RewardAccount, AccountBalanceInterval]
    ): TransactionBody =
        val resolved = guardsOfNew(requiredSigners, guards)
        new TransactionBody(
          inputs,
          outputs,
          fee,
          ttl,
          certificates,
          withdrawals,
          auxiliaryDataHash,
          validityStartSlot,
          mint,
          scriptDataHash,
          collateralInputs,
          TransactionBody.keyHashesOf(resolved),
          networkId,
          collateralReturnOutput,
          totalCollateral,
          referenceInputs,
          votingProcedures,
          proposalProcedures,
          currentTreasuryValue,
          donation,
          resolved,
          requiredTopLevelGuards,
          directDeposits,
          accountBalanceIntervals,
          startingAccountBalanceIntervals
        )

    /** The `apply` of Scalus 1.5, kept for compiled code: `requiredSigners` gives the guards, and
      * the other fields of protocol version 12 are empty
      */
    @deprecated("use apply with named arguments", "1.5.0")
    def apply(
        inputs: TaggedSortedSet[TransactionInput],
        outputs: IndexedSeq[Sized[TransactionOutput]],
        fee: Coin,
        ttl: Option[Long],
        certificates: TaggedOrderedStrictSet[Certificate],
        withdrawals: Option[Withdrawals],
        auxiliaryDataHash: Option[AuxiliaryDataHash],
        validityStartSlot: Option[Long],
        mint: Option[Mint],
        scriptDataHash: Option[ScriptDataHash],
        collateralInputs: TaggedSortedSet[TransactionInput],
        requiredSigners: TaggedSortedSet[AddrKeyHash],
        networkId: Option[Int],
        collateralReturnOutput: Option[Sized[TransactionOutput]],
        totalCollateral: Option[Coin],
        referenceInputs: TaggedSortedSet[TransactionInput],
        votingProcedures: Option[VotingProcedures],
        proposalProcedures: TaggedOrderedSet[ProposalProcedure],
        currentTreasuryValue: Option[Coin],
        donation: Option[Coin]
    ): TransactionBody = apply(
      inputs,
      outputs,
      fee,
      ttl,
      certificates,
      withdrawals,
      auxiliaryDataHash,
      validityStartSlot,
      mint,
      scriptDataHash,
      collateralInputs,
      requiredSigners,
      networkId,
      collateralReturnOutput,
      totalCollateral,
      referenceInputs,
      votingProcedures,
      proposalProcedures,
      currentTreasuryValue,
      donation,
      TaggedOrderedStrictSet.empty
    )

    /** Builds a body from its 25 fields, or from the 20 of Scalus 1.5, without the fields of
      * protocol version 12: code compiled against Scalus 1.5 gives 20. It follows the rule of
      * `apply`.
      */
    def fromProduct(p: Product): TransactionBody = {
        def field[A](i: Int): A = p.productElement(i).asInstanceOf[A]
        // A field of protocol version 12, absent from a product of Scalus 1.5
        def newField[A](i: Int, absent: A): A = if p.productArity == 20 then absent else field(i)
        apply(
          field(0),
          field(1),
          field(2),
          field(3),
          field(4),
          field(5),
          field(6),
          field(7),
          field(8),
          field(9),
          field(10),
          field(11),
          field(12),
          field(13),
          field(14),
          field(15),
          field(16),
          field(17),
          field(18),
          field(19),
          newField(20, TaggedOrderedStrictSet.empty[Credential]),
          newField(21, SortedMap.empty[Credential, Option[Data]]),
          newField(22, SortedMap.empty[RewardAccount, Coin]),
          newField(23, SortedMap.empty[RewardAccount, AccountBalanceInterval]),
          newField(24, SortedMap.empty[RewardAccount, AccountBalanceInterval])
        )
    }

    /** The key hashes of `guards`, sorted */
    private def keyHashesOf(
        guards: TaggedOrderedStrictSet[Credential]
    ): TaggedSortedSet[AddrKeyHash] =
        TaggedSortedSet.from(guards.toSeq.collect { case Credential.KeyHash(hash) => hash })

    /** The key-hash guards of `signers`, sorted, as a Conway body encodes its required signers */
    private def guardsOf(
        signers: TaggedSortedSet[AddrKeyHash]
    ): TaggedOrderedStrictSet[Credential] =
        ordered(signers.toSeq.sorted[AddrKeyHash].map(Credential.KeyHash(_)))

    /** `guards` as a set; empty, unlike `TaggedOrderedStrictSet.from` */
    private def ordered(guards: Seq[Credential]): TaggedOrderedStrictSet[Credential] =
        if guards.isEmpty then TaggedOrderedStrictSet.empty
        else TaggedOrderedStrictSet.from(guards)

    private val disagree = "requiredSigners and guards disagree: set only guards"

    /** The guards of a new body, by the rule of `apply` */
    private def guardsOfNew(
        requiredSigners: TaggedSortedSet[AddrKeyHash],
        guards: TaggedOrderedStrictSet[Credential]
    ): TaggedOrderedStrictSet[Credential] =
        if requiredSigners.toSet.isEmpty then guards
        else if guards.toSeq.isEmpty then guardsOf(requiredSigners)
        else
            require(requiredSigners.toSet == keyHashesOf(guards).toSet, disagree)
            guards

    /** The guards of a copy of `body`, by the rule of `copy` */
    private def guardsOfCopy(
        body: TransactionBody,
        requiredSigners: TaggedSortedSet[AddrKeyHash],
        guards: TaggedOrderedStrictSet[Credential]
    ): TaggedOrderedStrictSet[Credential] =
        val signersChanged = requiredSigners.toSet != body.keyHashGuards.toSet
        val guardsChanged = guards.toSeq != body.guards.toSeq
        if !signersChanged then guards
        else if guardsChanged then
            require(requiredSigners.toSet == keyHashesOf(guards).toSet, disagree)
            guards
        else if guards.toSeq.forall(_.isKeyHash) then guardsOf(requiredSigners)
        else
            val kept = guards.toSeq.filter {
                case Credential.KeyHash(hash) => requiredSigners.toSet.contains(hash)
                case Credential.ScriptHash(_) => true
            }
            val added = requiredSigners.toSeq
                .sorted[AddrKeyHash]
                .map(Credential.KeyHash(_))
                .filterNot(kept.contains)
            ordered(kept ++ added)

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
            if value.guards.toSeq.nonEmpty then mapSize += 1
            if value.networkId.isDefined then mapSize += 1
            if value.collateralReturnOutput.isDefined then mapSize += 1
            if value.totalCollateral.isDefined then mapSize += 1
            if value.referenceInputs.toSet.nonEmpty then mapSize += 1
            if value.votingProcedures.isDefined then mapSize += 1
            if value.proposalProcedures.toSeq.nonEmpty then mapSize += 1
            if value.currentTreasuryValue.isDefined then mapSize += 1
            // key 22 is written only for a non-zero donation, below
            if value.donation.exists(_.nonZero) then mapSize += 1
            if value.requiredTopLevelGuards.nonEmpty then mapSize += 1
            if value.directDeposits.nonEmpty then mapSize += 1
            if value.accountBalanceIntervals.nonEmpty then mapSize += 1
            if value.startingAccountBalanceIntervals.nonEmpty then mapSize += 1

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

            // Guards (key 14), in order. When every guard is a key hash, the key-hash form, which
            // Conway reads as its required signers; otherwise the credential form of protocol
            // version 12.
            if value.guards.toSeq.nonEmpty then
                w.writeInt(14)
                val keyHashes = value.guards.toSeq.collect { case Credential.KeyHash(hash) => hash }
                if keyHashes.size == value.guards.toSeq.size then
                    TaggedOrderedStrictSet.writeTagged(w, keyHashes)
                else w.write(value.guards)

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

            // Keys 24 to 27, of protocol version 12. Each is a map, written when it is not empty, in
            // the order of its keys, as the ledger's `encodeMap`; a guard without a datum has null.
            if value.requiredTopLevelGuards.nonEmpty then
                w.writeInt(24)
                w.writeMapHeader(value.requiredTopLevelGuards.size)
                value.requiredTopLevelGuards.foreach { (guard, datum) =>
                    w.write(guard)
                    datum match
                        case Some(data) => w.write(data)
                        case None       => w.writeNull()
                }

            if value.directDeposits.nonEmpty then
                w.writeInt(25)
                w.write(value.directDeposits)

            if value.accountBalanceIntervals.nonEmpty then
                w.writeInt(26)
                w.write(value.accountBalanceIntervals)

            if value.startingAccountBalanceIntervals.nonEmpty then
                w.writeInt(27)
                w.write(value.startingAccountBalanceIntervals)

            w

    /** CBOR decoder for TransactionBody, as the ledger decodes a body (`SparseKeyed` in
      * Conway/TxBody.hs, `DijkstraTxBodyRaw` in Dijkstra/TxBody.hs):
      *
      *   - the map may have a definite or an indefinite length; a repeated key and an unknown key
      *     fail, and so does a body without inputs (key 0), outputs (key 1) or fee (key 2);
      *   - the input set may be empty, as the CDDL's `set<transaction_input>`: the UTXO rule
      *     rejects such a transaction, not the decoder. From protocol version 9 a repeated input
      *     fails;
      *   - the guards (key 14) keep their wire order. From protocol version 12 they may be
      *     credentials; see `readGuards`;
      *   - from protocol version 9 empty proposal procedures (key 20) fail;
      *   - from protocol version 12 sub-transactions (key 23) fail as not supported; below it, key
      *     23 is unknown;
      *   - keys 24 to 27 are maps from protocol version 12; below it they are unknown. Each must
      *     not be empty, and a repeated key fails.
      */
    given (using OriginalCborByteArray, ProtocolVersion): Decoder[TransactionBody] with
        def read(r: Reader): TransactionBody = LedgerStrings.definite(r)(readBody(r))

        private def readBody(r: Reader): TransactionBody =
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
            var guards = TaggedOrderedStrictSet.empty[Credential]
            var networkId: Option[Int] = None
            var collateralReturnOutput: Option[Sized[TransactionOutput]] = None
            var totalCollateral: Option[Coin] = None
            var referenceInputs = TaggedSortedSet.empty[TransactionInput]
            var votingProcedures: Option[VotingProcedures] = None
            var proposalProcedures = TaggedOrderedSet.empty[ProposalProcedure]
            var currentTreasuryValue: Option[Coin] = None
            var donation: Option[Coin] = None
            var requiredTopLevelGuards = SortedMap.empty[Credential, Option[Data]]
            var directDeposits = SortedMap.empty[RewardAccount, Coin]
            var accountBalanceIntervals = SortedMap.empty[RewardAccount, AccountBalanceInterval]
            var startingAccountBalanceIntervals =
                SortedMap.empty[RewardAccount, AccountBalanceInterval]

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
                    val assets = MultiAsset.read(r)
                    // From Mary to Babbage a mint may be empty, also once its zero amounts are dropped
                    mint =
                        if assets.isEmpty && pv >= ProtocolVersion.maryPV &&
                            pv < ProtocolVersion.conwayPV
                        then None
                        else Some(Mint(assets))
                    true
                case 11 => // Script data hash
                    scriptDataHash = Some(r.read[ScriptDataHash]())
                    true
                case 13 => // Collateral inputs
                    collateralInputs = TaggedSortedSet.readDistinct[TransactionInput](r)
                    true
                case 14 => // Guards
                    guards = readGuards(r)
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
                case 24 if pv >= ProtocolVersion.dijkstraPV => // Required top-level guards
                    given Decoder[Option[Data]] = Decoder { r =>
                        if r.tryReadNull() then None else Some(r.read[Data]())
                    }
                    requiredTopLevelGuards = readNonEmptyMap[Credential, Option[Data]](
                      r,
                      "Required top-level guards",
                      24
                    )
                    true
                case 25 if pv >= ProtocolVersion.dijkstraPV => // Direct deposits
                    directDeposits = readNonEmptyMap[RewardAccount, Coin](r, "Direct deposits", 25)
                    true
                case 26 if pv >= ProtocolVersion.dijkstraPV => // Account balance intervals
                    accountBalanceIntervals =
                        readNonEmptyMap[RewardAccount, AccountBalanceInterval](
                          r,
                          "Account balance intervals",
                          26
                        )
                    true
                case 27 if pv >= ProtocolVersion.dijkstraPV => // Starting account balance intervals
                    startingAccountBalanceIntervals =
                        readNonEmptyMap[RewardAccount, AccountBalanceInterval](
                          r,
                          "Starting account balance intervals",
                          27
                        )
                    true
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
              networkId = networkId,
              collateralReturnOutput = collateralReturnOutput,
              totalCollateral = totalCollateral,
              referenceInputs = referenceInputs,
              votingProcedures = votingProcedures,
              proposalProcedures = proposalProcedures,
              currentTreasuryValue = currentTreasuryValue,
              donation = donation,
              guards = guards,
              requiredTopLevelGuards = requiredTopLevelGuards,
              directDeposits = directDeposits,
              accountBalanceIntervals = accountBalanceIntervals,
              startingAccountBalanceIntervals = startingAccountBalanceIntervals
            )

    /** Reads a map of keys 24 to 27, as the ledger does: a repeated key fails, and so does an empty
      * map
      */
    private def readNonEmptyMap[K: Decoder: Ordering, V: Decoder](
        r: Reader,
        name: String,
        key: Int
    ): SortedMap[K, V] =
        val map = LedgerMap.readDistinct[K, V](r)
        if map.isEmpty then
            r.validationFailure(s"$name (key $key of TransactionBody) must be non-empty")
        SortedMap.from(map)

    /** Reads the guards (key 14) as the ledger's `decodeGuards` (Dijkstra/TxBody.hs), in wire
      * order. Below protocol version 12 they are key hashes, the required signers. From version 12
      * the first element decides: an array starts the credential form, anything else the key-hash
      * form, and every element must take that form.
      *
      * From protocol version 9 empty guards fail, and so does a repeated guard. Below it a repeat
      * merges, as in Babbage's `decodeSet`.
      */
    private def readGuards(r: Reader)(using
        pv: ProtocolVersion
    ): TaggedOrderedStrictSet[Credential] =
        var credentialForm: Option[Boolean] = None
        val guard: Decoder[Credential] = Decoder { r =>
            val credentials = credentialForm.getOrElse {
                val form =
                    pv >= ProtocolVersion.dijkstraPV && (r.hasArrayHeader || r.hasArrayStart)
                credentialForm = Some(form)
                form
            }
            if credentials then r.read[Credential]()
            else Credential.KeyHash(r.read[AddrKeyHash]())
        }
        val elements = TaggedOrderedStrictSet.readTagged(r)(using guard)
        val distinct = elements.distinct
        if pv >= ProtocolVersion.conwayPV then
            if elements.isEmpty then
                r.validationFailure("Guards (key 14 of TransactionBody) must be non-empty")
            if distinct.size != elements.size then
                r.validationFailure(
                  s"Final number of elements: ${distinct.size}" +
                      s" does not match the total count that was decoded: ${elements.size}"
                )
        ordered(distinct)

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

            val guardsDoc =
                if a.guards.toSeq.nonEmpty then
                    line + Pretty.bulletList(
                      "guards",
                      a.guards.toSeq.toList.map(Pretty[Credential].pretty(_, style))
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

            def accountDoc(account: RewardAccount) =
                text(account.address.toBech32.getOrElse(account.address.toHex))
            def accountsDoc[V](label: String, entries: SortedMap[RewardAccount, V])(
                valueDoc: V => Doc
            ) =
                if entries.nonEmpty then
                    line + Pretty.bulletList(
                      label,
                      entries.toList.map((account, v) =>
                          accountDoc(account) + text(" -> ") + valueDoc(v)
                      )
                    )
                else empty

            val requiredTopLevelGuardsDoc =
                if a.requiredTopLevelGuards.nonEmpty then
                    line + Pretty.bulletList(
                      "requiredTopLevelGuards",
                      a.requiredTopLevelGuards.toList.map { (guard, datum) =>
                          val guardDoc = Pretty[Credential].pretty(guard, style)
                          datum.fold(guardDoc)(d =>
                              guardDoc + text(" -> ") + Pretty[Data].pretty(d, style)
                          )
                      }
                    )
                else empty
            val directDepositsDoc =
                accountsDoc("directDeposits", a.directDeposits)(c => text(formatAda(c.value)))
            val intervalDoc = (i: AccountBalanceInterval) =>
                Pretty[AccountBalanceInterval].pretty(i, style)
            val accountBalanceIntervalsDoc =
                accountsDoc("accountBalanceIntervals", a.accountBalanceIntervals)(intervalDoc)
            val startingAccountBalanceIntervalsDoc =
                accountsDoc("startingAccountBalanceIntervals", a.startingAccountBalanceIntervals)(
                  intervalDoc
                )

            (inputsDoc / outputsDoc / feeDoc + ttlDoc + validityStartDoc + mintDoc +
                certificatesPrefixed + withdrawalsDoc + auxiliaryDataHashDoc + scriptDataHashDoc +
                refInputsPrefixed + collateralPrefixed + guardsDoc + networkIdDoc +
                collateralReturnDoc + totalCollateralDoc + votingProceduresDoc +
                proposalProceduresDoc + currentTreasuryValueDoc + donationDoc +
                requiredTopLevelGuardsDoc + directDepositsDoc + accountBalanceIntervalsDoc +
                startingAccountBalanceIntervalsDoc).grouped
