package scalus.cardano.ledger

import io.bullet.borer.{Decoder, Encoder, Reader, Writer}

import scala.collection.immutable.{Map, Set as ScalaSet}
import io.bullet.borer.NullOptions.given

/** Represents a governance action in the Cardano blockchain.
  *
  * Governance actions are proposals submitted to the blockchain for voting. Different types of
  * actions exist for different governance activities.
  */
enum GovAction {

    /** An action to change protocol parameters.
      *
      * @param prevActionId
      *   Optional ID of a previous action this one depends on
      * @param protocolParamUpdate
      *   The proposed parameter updates
      * @param policyHash
      *   Optional policy hash for a constitution script
      */
    case ParameterChange(
        prevActionId: Option[GovActionId],
        protocolParamUpdate: ProtocolParamUpdate,
        policyHash: Option[PolicyHash]
    )

    /** An action to initiate a hard fork.
      *
      * @param prevActionId
      *   Optional ID of a previous action this one depends on
      * @param protocolVersion
      *   The new protocol version to fork to
      */
    case HardForkInitiation(
        prevActionId: Option[GovActionId],
        protocolVersion: ProtocolVersion
    )

    /** An action to withdraw funds from the treasury.
      *
      * @param prevActionId
      *   Optional ID of a previous action this one depends on
      * @param withdrawals
      *   Map of reward accounts to withdrawal amounts
      * @param policyHash
      *   Optional policy hash for a treasury withdrawal policy
      */
    case TreasuryWithdrawals(
        withdrawals: Map[RewardAccount, Coin],
        policyHash: Option[PolicyHash]
    )

    /** An action to express no confidence in the current constitutional committee.
      *
      * @param prevActionId
      *   Optional ID of a previous action this one depends on
      */
    case NoConfidence(
        prevActionId: Option[GovActionId]
    )

    /** An action to update the constitutional committee.
      *
      * @param prevActionId
      *   Optional ID of a previous action this one depends on
      * @param removedMembers
      *   Set of committee members to remove
      * @param addedMembers
      *   Map of new committee members to their terms (epoch numbers)
      * @param threshold
      *   Voting threshold for the committee
      */
    case UpdateCommittee(
        prevActionId: Option[GovActionId],
        removedMembers: ScalaSet[Credential],
        addedMembers: Map[Credential, Long],
        threshold: UnitInterval
    )

    /** An action to establish a new constitution.
      *
      * @param prevActionId
      *   Optional ID of a previous action this one depends on
      * @param constitution
      *   The new constitution
      */
    case NewConstitution(
        prevActionId: Option[GovActionId],
        constitution: Constitution
    )

    /** An informational action. This can be used for non-binding votes or information sharing.
      */
    case InfoAction

    def scriptHashOption: Option[ScriptHash] = this match
        case parameterChange: GovAction.ParameterChange => parameterChange.policyHash
        case treasuryWithdrawals: GovAction.TreasuryWithdrawals =>
            treasuryWithdrawals.policyHash
        case _ => None
}

object GovAction {

    // No Ordering[GovAction] on purpose. One used to exist, comparing only `_.ordinal`, which
    // made any two actions sharing a constructor compare equal: `compare(a, b) == 0` without
    // `a == b`. That breaks the Ordering contract, and a SortedSet would have silently dropped
    // distinct proposals. It existed only to let Ordering[ProposalProcedure] compile, and that
    // in turn became unused once `proposalProcedures` moved to the insertion-ordered
    // TaggedOrderedSet; both are now deleted. A sound ordering would need Ordering instances
    // for ProtocolParamUpdate, Constitution and the rest of the nested tree, and nothing sorts
    // governance actions - the ledger keeps them in submitter order.

    /** CBOR Encoder for GovAction. Encodes as a tagged structure based on the action type.
      */
    given Encoder[GovAction] = new Encoder[GovAction] {
        def write(w: Writer, value: GovAction): Writer = value match {
            case GovAction.ParameterChange(prevActionId, protocolParamUpdate, policyHash) =>
                w.writeArrayOpen(4)
                    .writeInt(0) // Tag for ParameterChange
                    .write(prevActionId)
                    .write(protocolParamUpdate)
                    .write(policyHash)
                    .writeArrayClose()

            case GovAction.HardForkInitiation(prevActionId, protocolVersion) =>
                w.writeArrayOpen(3)
                    .writeInt(1) // Tag for HardForkInitiation
                    .write(prevActionId)
                    .write(protocolVersion)
                    .writeArrayClose()

            case GovAction.TreasuryWithdrawals(withdrawals, policyHash) =>
                w.writeArrayOpen(3)
                    .writeInt(2) // Tag for TreasuryWithdrawals
                    .write(withdrawals)
                    .write(policyHash)
                    .writeArrayClose()

            case GovAction.NoConfidence(prevActionId) =>
                w.writeArrayOpen(2)
                    .writeInt(3) // Tag for NoConfidence
                    .write(prevActionId)
                    .writeArrayClose()

            case GovAction.UpdateCommittee(prevActionId, removedMembers, addedMembers, threshold) =>
                w.writeArrayOpen(5)
                    .writeInt(4) // Tag for UpdateCommittee
                    .write(prevActionId)
                    // Sorted by the ledger's Ord Credential, because the ledger holds this as a
                    // `Set (Credential ColdCommitteeRole)` (Procedures.hs:844) and so serialises
                    // it ascending. Writing Scala Set iteration order instead produced bytes the
                    // node would never emit, changing the transaction body and its GovActionId.
                    .write(TaggedOrderedSet.from(removedMembers.toSeq.sorted))
                    .write(addedMembers)
                    .write(threshold)
                    .writeArrayClose()

            case GovAction.NewConstitution(prevActionId, constitution) =>
                w.writeArrayOpen(3)
                    .writeInt(5) // Tag for NewConstitution
                    .write(prevActionId)
                    .write(constitution)
                    .writeArrayClose()

            case GovAction.InfoAction =>
                w.writeArrayOpen(1)
                    .writeInt(6) // Tag for InfoAction
                    .writeArrayClose()
        }
    }

    /** The highest major protocol version a `HardForkInitiation` may name, as the node decodes it.
      *
      * The ledger reads that version with `decodeProtVer @ConwayEra`
      * (Conway/Governance/Procedures.hs), which fails above `succVersion (natVersion @(ProtVerHigh
      * era))` (cardano-ledger-core BaseTypes.hs). `ProtVerHigh ConwayEra = 11`
      * (Internal/Definition/Era.hs), so the bound is 12, as in `major_protocol_version = 0 .. 12`
      * (conway.cddl). Only the major is checked. Raise it when Scalus decodes Dijkstra-era
      * transactions.
      *
      * Other `ProtocolVersion`s, in a block header or in protocol parameters, keep the unchecked
      * codec: the ledger decodes them with plain `decCBOR`.
      */
    private[ledger] val MaxHardForkMajor: Int = MajorProtocolVersion.vanRossemPV.version + 1

    /** CBOR Decoder for GovAction. Decodes from a tagged structure based on the action type.
      */
    given Decoder[GovAction] = new Decoder[GovAction] {
        def read(r: Reader): GovAction = {
            LedgerRecord.readSum(r, "GovAction") {
                case 0 => // ParameterChange
                    val prevActionId = r.read[Option[GovActionId]]()
                    val protocolParamUpdate = r.read[ProtocolParamUpdate]()
                    val policyHash = r.read[Option[PolicyHash]]()
                    (4, GovAction.ParameterChange(prevActionId, protocolParamUpdate, policyHash))

                case 1 => // HardForkInitiation
                    val prevActionId = r.read[Option[GovActionId]]()
                    val protocolVersion = r.read[ProtocolVersion]()
                    if protocolVersion.major > MaxHardForkMajor then
                        r.validationFailure(
                          s"Protocol version ${protocolVersion.major} exceeds the maximum " +
                              s"expected version of $MaxHardForkMajor"
                        )
                    (3, GovAction.HardForkInitiation(prevActionId, protocolVersion))

                case 2 => // TreasuryWithdrawals
                    val withdrawals = LedgerMap.readDistinct[RewardAccount, Coin](r)
                    val policyHash = r.read[Option[PolicyHash]]()
                    (3, GovAction.TreasuryWithdrawals(withdrawals, policyHash))

                case 3 => // NoConfidence
                    val prevActionId = r.read[Option[GovActionId]]()
                    (2, GovAction.NoConfidence(prevActionId))

                case 4 => // UpdateCommittee
                    val prevActionId = r.read[Option[GovActionId]]()
                    // `set<committee_cold_credential>` (conway.cddl:749): Conway encodes sets
                    // with the optional 258 tag. A plain Set decoder rejects the tag outright,
                    // so read it tag-aware; readTagged accepts both tagged and untagged input.
                    // The ledger's `decodeSet` rejects a repeated member from protocol version 9,
                    // but accepts an empty set, so this is not a `TaggedOrderedStrictSet`.
                    val removedMembers = TaggedOrderedSet
                        .checkDuplicates(TaggedOrderedSet.readTagged[Credential](r))
                        .toSet
                    val addedMembers = LedgerMap.readDistinct[Credential, Long](r)
                    val threshold = r.read[UnitInterval]()
                    (
                      5,
                      GovAction.UpdateCommittee(
                        prevActionId,
                        removedMembers,
                        addedMembers,
                        threshold
                      )
                    )

                case 5 => // NewConstitution
                    val prevActionId = r.read[Option[GovActionId]]()
                    val constitution = r.read[Constitution]()
                    (3, GovAction.NewConstitution(prevActionId, constitution))
                case 6 => (1, GovAction.InfoAction)

                case tag =>
                    throw new IllegalArgumentException(s"Invalid GovAction tag: $tag")
            }
        }
    }
}
