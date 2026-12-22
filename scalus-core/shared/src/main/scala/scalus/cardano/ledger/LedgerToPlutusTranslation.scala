package scalus.cardano.ledger

import scalus.uplc.builtin.Data.toData
import scalus.uplc.builtin.{ByteString, Data}
import scalus.cardano.address
import scalus.cardano.address.*
import scalus.cardano.address.StakePayload.Stake
import scalus.cardano.ledger.*
import scalus.cardano.onchain.plutus.*
import scalus.cardano.onchain.plutus.v1.{DCert, ScriptPurpose, StakingCredential}
import scalus.cardano.onchain.plutus.v2.OutputDatum
import scalus.cardano.onchain.plutus.v3.GovernanceActionId
import scalus.cardano.onchain.plutus.prelude.{asScalus, AssocMap, List, SortedMap}
import scalus.cardano.onchain.plutus.prelude

import scala.math.BigInt

/** Advanced interoperability layer for scalus.cardano.ledger domain model.
  *
  * This object provides conversion functions and utilities for working with native Scalus types
  * instead of external library dependencies. It handles:
  *
  *   - Data conversion between Plutus Data and Scalus Data
  *   - Transaction information construction for all Plutus versions
  *   - Script context building and script purpose resolution
  *   - Cost model translation and machine parameter setup
  *   - Address, credential, and certificate type conversions
  *   - Multi-asset value handling and ordering
  *   - Governance-related type conversions (Conway era)
  *
  * All functions maintain compatibility with Cardano's CDDL specifications and preserve the
  * deterministic ordering required for script validation.
  */
object LedgerToPlutusTranslation {

    /** Convert scalus.cardano.ledger.Credential to scalus.ledger.api.v1.Credential.
      *
      * This function bridges the gap between the domain model representation and the Plutus script
      * context representation of credentials.
      */
    def getCredential(cred: Credential): v1.Credential = {
        cred match
            case Credential.KeyHash(hash) =>
                v1.Credential.PubKeyCredential(v1.PubKeyHash(hash))
            case Credential.ScriptHash(hash) =>
                v1.Credential.ScriptCredential(hash)
    }

    /** Convert scalus.cardano.ledger.Credential to v1.StakingCredential.
      *
      * Staking credentials are used for delegation and reward operations. This conversion wraps the
      * credential in the appropriate staking context.
      */
    def getStakingCredential(cred: Credential): v1.StakingCredential = {
        v1.StakingCredential.StakingHash(getCredential(cred))
    }

    /** Converts [[RewardAccount]] to Plutus [[scalus.cardano.onchain.plutus.v1.Credential]]
      */
    def getRewardAccount(rewardAccount: RewardAccount): v1.Credential = {
        rewardAccount.address.payload match {
            case StakePayload.Stake(hash)  => v1.Credential.PubKeyCredential(v1.PubKeyHash(hash))
            case StakePayload.Script(hash) => v1.Credential.ScriptCredential(hash)
        }
    }

    /** Convert scalus.cardano.address.Address to Plutus Address format.
      *
      * This function converts between the comprehensive address representation used in the domain
      * model and the simplified address representation used in Plutus script contexts.
      *
      * Note: Returns v1.Address which is also used by v2 and v3 (v3.Address is re-exported from
      * v1). This single implementation works for all Plutus versions since the Address type is
      * unchanged.
      */
    def getAddress(address: Address): v1.Address = {
        address match
            case shelleyAddr: ShelleyAddress =>
                val paymentCred = shelleyAddr.payment match
                    case ShelleyPaymentPart.Key(hash) =>
                        v1.Credential.PubKeyCredential(v1.PubKeyHash(hash))
                    case ShelleyPaymentPart.Script(hash) =>
                        v1.Credential.ScriptCredential(hash)

                val stakingCred = shelleyAddr.delegation match
                    case ShelleyDelegationPart.Key(hash) =>
                        prelude.Option.Some(
                          v1.StakingCredential.StakingHash(
                            v1.Credential.PubKeyCredential(v1.PubKeyHash(hash))
                          )
                        )
                    case ShelleyDelegationPart.Script(hash) =>
                        prelude.Option.Some(
                          v1.StakingCredential.StakingHash(
                            v1.Credential.ScriptCredential(hash)
                          )
                        )
                    case ShelleyDelegationPart.Pointer(pointer) =>
                        // The ledger does translate pointer addresses, in every Plutus version:
                        // `transStakeReference (StakeRefPtr (Ptr slot txIx certIx))
                        //    = Just (PV1.StakingPtr slot txIx certIx)`
                        // (libs/cardano-ledger-core/.../Plutus/TxInfo.hs:133-137, byte-identical
                        // at the deployed mainnet tag). V1/V2 reach it via transAddr
                        // (Babbage/TxInfo.hs:153) and V3 via Babbage.transTxOutV2
                        // (Conway/TxInfo.hs:454, :500).
                        prelude.Option.Some(
                          v1.StakingCredential.StakingPtr(
                            BigInt(pointer.slot.slot),
                            BigInt(pointer.txIdx),
                            BigInt(pointer.certIdx)
                          )
                        )
                    case ShelleyDelegationPart.Null =>
                        prelude.Option.None

                v1.Address(paymentCred, stakingCred)

            // ByronTxOutInContext (eras/babbage/impl/src/Cardano/Ledger/Babbage/TxInfo.hs:122, 151)
            case _: ByronAddress =>
                throw new IllegalArgumentException(
                  "ByronTxOutInContext: Byron addresses not supported in script contexts"
                )

            case _: StakeAddress =>
                throw new IllegalArgumentException(
                  "Stake addresses not supported as payment addresses"
                )
    }

    /** Create TxOutRef for Plutus V1 from transaction input.
      *
      * TxOutRef identifies a specific output in a transaction by its ID and index.
      */
    def getTxOutRefV1(input: TransactionInput): v1.TxOutRef = {
        v1.TxOutRef(v1.TxId(input.transactionId), input.index)
    }

    /** Create TxOutRef for Plutus V2 from transaction input.
      *
      * TxOutRef identifies a specific output in a transaction by its ID and index.
      */
    def getTxOutRefV2(input: TransactionInput): v2.TxOutRef = {
        v2.TxOutRef(v2.TxId(input.transactionId), input.index)
    }

    /** Create TxOutRef for Plutus V3 from transaction input.
      *
      * TxOutRef identifies a specific output in a transaction by its ID and index.
      */
    def getTxOutRefV3(input: TransactionInput): v3.TxOutRef = {
        v3.TxOutRef(v3.TxId(input.transactionId), input.index)
    }

    /** Create TxInInfo for Plutus V1 from transaction input and UTxO set.
      *
      * TxInInfo combines the transaction input reference with the resolved output being spent,
      * providing complete information for script validation.
      */
    def getTxInInfoV1(
        input: TransactionInput,
        utxos: Map[TransactionInput, TransactionOutput]
    ): v1.TxInInfo = {
        val output =
            utxos.getOrElse(
              input,
              throw new IllegalStateException(
                s"TranslationLogicMissingInput: input UTxO not found: $input"
              )
            )

        val txOutRef = v1.TxOutRef(v1.TxId(input.transactionId), input.index)

        val txOut = output match
            case TransactionOutput.Shelley(address, value, datumHash) =>
                val addr = getAddress(address)
                val val1 = getValue(value)
                val optDatumHash = datumHash
                    .map(hash => prelude.Option.Some(hash))
                    .getOrElse(prelude.Option.None)
                v1.TxOut(addr, val1, optDatumHash)

            case TransactionOutput.Babbage(address, value, datumOption, _) =>
                val addr = getAddress(address)
                val val1 = getValue(value)
                val optDatumHash = datumOption match
                    case Some(DatumOption.Hash(hash)) =>
                        prelude.Option.Some(hash)
                    case _ => prelude.Option.None
                v1.TxOut(addr, val1, optDatumHash)

        v1.TxInInfo(txOutRef, txOut)
    }

    /** Create TxInInfo for Plutus V2 from transaction input and UTxO set.
      *
      * V2 TxInInfo includes additional information like inline datums and reference scripts that
      * were introduced in the Babbage era.
      */
    def getTxInInfoV2(
        input: TransactionInput,
        utxos: Map[TransactionInput, TransactionOutput]
    ): v2.TxInInfo = {
        val output =
            utxos.getOrElse(
              input,
              throw new IllegalStateException(
                s"TranslationLogicMissingInput: input UTxO not found: $input"
              )
            )

        val txOutRef = getTxOutRefV2(input)

        val txOut = output match
            case TransactionOutput.Shelley(address, value, datumHash) =>
                val addr = getAddress(address)
                val val2 = getValue(value)
                val outputDatum = datumHash match
                    case Some(hash) => OutputDatum.OutputDatumHash(hash)
                    case None       => OutputDatum.NoOutputDatum
                v2.TxOut(addr, val2, outputDatum, prelude.Option.None)

            case TransactionOutput.Babbage(address, value, datumOption, scriptRef) =>
                val addr = getAddress(address)
                val val2 = getValue(value)
                val outputDatum = datumOption match
                    case Some(DatumOption.Hash(hash))   => OutputDatum.OutputDatumHash(hash)
                    case Some(DatumOption.Inline(data)) => OutputDatum.OutputDatum(data)
                    case None                           => OutputDatum.NoOutputDatum
                val refScript = scriptRef
                    .map(script => prelude.Option.Some(script.script.scriptHash))
                    .getOrElse(prelude.Option.None)
                v2.TxOut(addr, val2, outputDatum, refScript)

        v2.TxInInfo(txOutRef, txOut)
    }

    // Ledger Coin translation retains the ADA entry even when its quantity is zero.
    private def getAdaEntry(coin: Coin) =
        v1.Value.adaPolicyId -> prelude.List.singleton(
          v1.Value.adaTokenName -> BigInt(coin.value)
        )

    /** Convert scalus.cardano.ledger.Value to scalus.ledger.api.v1.Value.
      *
      * This function converts the domain model value representation to the Plutus script context
      * value format, which uses nested association maps for multi-asset representation.
      */
    def getValue(value: Value): v1.Value = {
        val assetEntries = prelude.List.from(
          value.assets.assets.view.map { case (policyId, assets) =>
              val assetList = prelude.List.from(assets.view.map { (assetName, amount) =>
                  assetName.bytes -> BigInt(amount)
              })
              policyId -> assetList
          }
        )
        // Caller-supplied ledger maps can carry a different ordering.
        val sortedAssetEntries = v1.Value.fromList(assetEntries).toSortedMap.toList.map {
            case (policyId, assets) => policyId -> assets.toList
        }
        v1.Value.unsafeFromList(prelude.List.Cons(getAdaEntry(value.coin), sortedAssetEntries))
    }

    /** Convert multi-asset values for minting context.
      *
      * Minting contexts require special handling to ensure ADA is always included in the value map,
      * even when no ADA is being minted.
      */
    def getMintValueV1V2(mint: Option[Mint]): v1.Value = {
        // Always include ADA entry with zero value for minting
        val assets = mint.getOrElse(MultiAsset.empty)
        val adaEntry = Seq(
          ByteString.empty -> prelude.List
              .singleton(ByteString.empty, BigInt(0))
        )
        val allEntries = adaEntry ++ assets.assets.view.map { case (policyId, assets) =>
            val assetMap = prelude.List.from(assets.view.map: (assetName, amount) =>
                assetName.bytes -> BigInt(amount))
            policyId -> assetMap
        }
        v1.Value.unsafeFromList(prelude.List.from(allEntries))
    }

    /** Convert multi-asset values for minting context.
      *
      * In Plutus V3, minting value can not contain zero ADA entry, so we handle it differently.
      */
    def getMintValueV3(mint: Option[Mint]): v1.Value = {
        val assets = mint.getOrElse(MultiAsset.empty)
        val allEntries = assets.assets.view.map { case (policyId, assets) =>
            val assetMap = prelude.List.from(assets.view.map: (assetName, amount) =>
                assetName.bytes -> BigInt(amount))
            policyId -> assetMap
        }
        v1.Value.unsafeFromList(prelude.List.from(allEntries))
    }

    /** Create TxOut for Plutus V1 script contexts.
      */
    def getTxOutV1(output: Sized[TransactionOutput]): v1.TxOut = {
        output.value match
            case TransactionOutput.Shelley(address, value, datumHash) =>
                val addr = getAddress(address)
                val val1 = getValue(value)
                val optDatumHash = datumHash
                    .map(hash => prelude.Option.Some(hash))
                    .getOrElse(prelude.Option.None)
                v1.TxOut(addr, val1, optDatumHash)

            case TransactionOutput.Babbage(address, value, datumOption, _) =>
                val addr = getAddress(address)
                val val1 = getValue(value)
                val optDatumHash = datumOption match
                    case Some(DatumOption.Hash(hash)) =>
                        prelude.Option.Some(hash)
                    case _ => prelude.Option.None
                v1.TxOut(addr, val1, optDatumHash)
    }

    /** Create TxOut for Plutus V2 script contexts.
      */
    def getTxOutV2(output: Sized[TransactionOutput]): v2.TxOut = {
        output.value match
            case TransactionOutput.Shelley(address, value, datumHash) =>
                val addr = getAddress(address)
                val val2 = getValue(value)
                val outputDatum = datumHash match
                    case Some(hash) => OutputDatum.OutputDatumHash(hash)
                    case None       => OutputDatum.NoOutputDatum
                v2.TxOut(addr, val2, outputDatum, prelude.Option.None)

            case TransactionOutput.Babbage(address, value, datumOption, scriptRef) =>
                val addr = getAddress(address)
                val val2 = getValue(value)
                val outputDatum = datumOption match
                    case Some(DatumOption.Hash(hash))   => OutputDatum.OutputDatumHash(hash)
                    case Some(DatumOption.Inline(data)) => OutputDatum.OutputDatum(data)
                    case None                           => OutputDatum.NoOutputDatum
                val refScript = scriptRef
                    .map(script => prelude.Option.Some(script.script.scriptHash))
                    .getOrElse(prelude.Option.None)
                v2.TxOut(addr, val2, outputDatum, refScript)
    }

    /** Create validity interval for transaction from slot configuration.
      *
      * This function converts slot-based validity ranges to POSIX time intervals as required by
      * Plutus script contexts.
      *
      * The upper bound is always **exclusive**. Conway's `transValidityInterval` uses
      * `strictUpperBound` for both the open-lower and closed shapes, and is not gated on the
      * protocol version (`Conway/TxInfo.hs:798-810`). Only the older Alonzo/Babbage translation
      * used an inclusive `PV1.to` for the open-lower shape (`Alonzo/Plutus/TxInfo.hs:260-270`).
      * Scalus supports protocol version 10 and above, so that branch is unreachable and has been
      * removed.
      *
      * @param protocolVersion
      *   no longer affects the result; retained for source and binary compatibility.
      */
    def getInterval(
        validityStartSlot: Option[Long],
        ttl: Option[Long],
        slotConfig: SlotConfig,
        protocolVersion: MajorProtocolVersion
    ): v1.Interval = {
        (validityStartSlot, ttl) match
            case (None, None) => v1.Interval.always
            case (None, Some(validTo)) =>
                val upper =
                    v1.IntervalBound.finiteExclusive(BigInt(slotConfig.slotToTime(validTo)))
                v1.Interval(v1.IntervalBound.negInf, upper)
            case (Some(validFrom), None) =>
                v1.Interval(
                  v1.IntervalBound.finiteInclusive(BigInt(slotConfig.slotToTime(validFrom))),
                  v1.IntervalBound.posInf
                )
            case (Some(validFrom), Some(validTo)) =>
                val lower =
                    v1.IntervalBound.finiteInclusive(BigInt(slotConfig.slotToTime(validFrom)))
                val upper =
                    v1.IntervalBound.finiteExclusive(BigInt(slotConfig.slotToTime(validTo)))
                v1.Interval(lower, upper)
    }

    /** Withdrawals in the **ledger's** own order.
      *
      * `body.withdrawals` is a `SortedMap[RewardAccount, Coin]` under `Ordering[RewardAccount]`,
      * which mirrors the ledger's derived `Ord AccountAddress`: `(Network, Script < Key, hash)`. It
      * is therefore iterated as-is, with no re-sort.
      *
      * This is the order of two distinct things:
      *   - the V3 `txInfoWdrl` map, built by `transMap transAccountAddress`
      *     (`Conway/TxInfo.hs:514`, `:549-551`);
      *   - the container a `Withdrawing`/`Rewarding` redeemer index is resolved against, via
      *     `Map.elemAt` on `Map AccountAddress Coin` (`Conway/TxBody.hs:672-673`).
      *
      * It is deliberately **not** the order V1/V2 receive for the withdrawals field itself; see
      * [[getWithdrawals]].
      */
    private def ledgerOrderedWithdrawals(
        withdrawals: Option[Withdrawals]
    ): IndexedSeq[(v1.Credential, BigInt)] =
        withdrawals
            .map(_.withdrawals.toIndexedSeq.map { (rewardAccount, coin) =>
                getRewardAccount(rewardAccount) -> BigInt(coin.value)
            })
            .getOrElse(IndexedSeq.empty)

    /** Withdrawals in **Plutus** order, which is what the V1 and V2 withdrawals field receives.
      *
      * V1/V2 do not deliver the ledger's order here. The ledger builds a
      * `Map PV1.StakingCredential Integer` keyed by the *Plutus* type and then `Map.toList`s it
      * (`Alonzo/Plutus/TxInfo.hs:301-309`), so the order is the derived `Ord StakingCredential`:
      * `PubKeyCredential` before `ScriptCredential`, then hash ascending.
      *
      * That is the **opposite** constructor order to V3, because the two eras key withdrawals by
      * different types - `plutus-ledger-api`'s `Credential` is
      * `PubKeyCredential | ScriptCredential` while the ledger's is `ScriptHashObj | KeyHashObj`. Do
      * not "unify" these two helpers.
      */
    def getWithdrawals(
        withdrawals: Option[Withdrawals]
    ): prelude.List[(v1.StakingCredential, BigInt)] = {
        // Plutus `Ord Credential`: PubKeyCredential (constructor 0) before ScriptCredential (1).
        val plutusOrder: Ordering[(v1.Credential, BigInt)] = Ordering.by {
            case (v1.Credential.PubKeyCredential(pkh), _)  => (0, pkh.hash)
            case (v1.Credential.ScriptCredential(hash), _) => (1, hash)
        }
        prelude.List.from(
          ledgerOrderedWithdrawals(withdrawals)
              .sorted(using plutusOrder)
              .map((cred, coin) => v1.StakingCredential.StakingHash(cred) -> coin)
        )
    }

    /** Convert Certificate to DCert for Plutus V1/V2 script contexts.
      *
      * V1/V2 script contexts use a simplified certificate representation that only includes
      * pre-Conway era certificates. Conway-era governance certificates are not supported and will
      * cause a translation error, which is correct behavior according to the Cardano Ledger
      * specification.
      *
      * This function follows the same logic as `transTxCertV1V2` and `transTxCertCommon` in the
      * Cardano Ledger Haskell implementation.
      */
    def getDCert(cert: Certificate): v1.DCert = {
        cert match
            // Pre-Conway era certificates that are supported in V1/V2
            case Certificate.RegCert(credential, _) =>
                v1.DCert.DelegRegKey(getStakingCredential(credential))
            case Certificate.UnregCert(credential, _) =>
                v1.DCert.DelegDeRegKey(getStakingCredential(credential))
            case Certificate.StakeDelegation(credential, poolKeyHash) =>
                v1.DCert.DelegDelegate(
                  getStakingCredential(credential),
                  v1.PubKeyHash(poolKeyHash)
                )
            case Certificate.PoolRegistration(poolKeyHash, vrfKeyHash, _, _, _, _, _, _, _, _) =>
                v1.DCert.PoolRegister(
                  v1.PubKeyHash(poolKeyHash),
                  v1.PubKeyHash(vrfKeyHash)
                )
            case Certificate.PoolRetirement(poolKeyHash, epochNo) =>
                v1.DCert.PoolRetire(
                  v1.PubKeyHash(poolKeyHash),
                  BigInt(epochNo)
                )

            // Conway-era governance certificates are not supported in Plutus V1/V2:
            // CertificateNotSupported (eras/conway/impl/src/Cardano/Ledger/Conway/TxInfo.hs:390-397)
            case cert @ (_: Certificate.VoteDelegCert | _: Certificate.StakeVoteDelegCert |
                _: Certificate.StakeRegDelegCert | _: Certificate.VoteRegDelegCert |
                _: Certificate.StakeVoteRegDelegCert | _: Certificate.AuthCommitteeHotCert |
                _: Certificate.ResignCommitteeColdCert | _: Certificate.RegDRepCert |
                _: Certificate.UnregDRepCert | _: Certificate.UpdateDRepCert) =>
                throw new IllegalArgumentException(
                  s"CertificateNotSupported: ${cert.productPrefix} not supported in Plutus V1/V2 contexts. Use Plutus V3."
                )
    }

    /** Convert Certificate to TxCert for Plutus V3 script contexts.
      *
      * V3 script contexts include full support for Conway era governance features and updated
      * certificate types.
      */
    def getTxCertV3(cert: Certificate): v3.TxCert = {
        cert match
            case Certificate.AuthCommitteeHotCert(coldCredential, hotCredential) =>
                v3.TxCert.AuthHotCommittee(
                  getCredential(coldCredential),
                  getCredential(hotCredential)
                )
            case Certificate.PoolRegistration(poolKeyHash, vrfKeyHash, _, _, _, _, _, _, _, _) =>
                v3.TxCert.PoolRegister(
                  v1.PubKeyHash(poolKeyHash),
                  v1.PubKeyHash(vrfKeyHash)
                )
            case Certificate.PoolRetirement(poolKeyHash, epochNo) =>
                v3.TxCert.PoolRetire(
                  v1.PubKeyHash(poolKeyHash),
                  BigInt(epochNo)
                )
            case Certificate.RegCert(credential, coin) =>
                v3.TxCert.RegStaking(
                  getCredential(credential),
                  coin.map(c => BigInt(c.value)).asScalus
                )
            case Certificate.RegDRepCert(credential, coin, _) =>
                v3.TxCert.RegDRep(getCredential(credential), BigInt(coin.value))
            case Certificate.ResignCommitteeColdCert(coldCredential, _) =>
                v3.TxCert.ResignColdCommittee(getCredential(coldCredential))
            case Certificate.StakeDelegation(credential, poolKeyHash) =>
                v3.TxCert.DelegStaking(
                  getCredential(credential),
                  v3.Delegatee.Stake(v1.PubKeyHash(poolKeyHash))
                )
            case Certificate.StakeRegDelegCert(credential, poolKeyHash, coin) =>
                v3.TxCert.RegDeleg(
                  getCredential(credential),
                  v3.Delegatee.Stake(v1.PubKeyHash(poolKeyHash)),
                  BigInt(coin.value)
                )
            case Certificate.StakeVoteDelegCert(credential, poolKeyHash, drep) =>
                v3.TxCert.DelegStaking(
                  getCredential(credential),
                  v3.Delegatee.StakeVote(
                    v1.PubKeyHash(poolKeyHash),
                    getDRep(drep)
                  )
                )
            case Certificate.StakeVoteRegDelegCert(credential, poolKeyHash, drep, coin) =>
                v3.TxCert.RegDeleg(
                  getCredential(credential),
                  v3.Delegatee.StakeVote(
                    v1.PubKeyHash(poolKeyHash),
                    getDRep(drep)
                  ),
                  BigInt(coin.value)
                )
            case Certificate.UnregCert(credential, coin) =>
                v3.TxCert.UnRegStaking(
                  getCredential(credential),
                  coin.map(c => BigInt(c.value)).asScalus
                )
            case Certificate.UnregDRepCert(credential, coin) =>
                v3.TxCert.UnRegDRep(getCredential(credential), BigInt(coin.value))
            case Certificate.UpdateDRepCert(credential, _) =>
                v3.TxCert.UpdateDRep(getCredential(credential))
            case Certificate.VoteDelegCert(credential, drep) =>
                v3.TxCert.DelegStaking(
                  getCredential(credential),
                  v3.Delegatee.Vote(getDRep(drep))
                )
            case Certificate.VoteRegDelegCert(credential, drep, coin) =>
                v3.TxCert.RegDeleg(
                  getCredential(credential),
                  v3.Delegatee.Vote(getDRep(drep)),
                  BigInt(coin.value)
                )
    }

    /** Convert DRep to Plutus V3 DRep representation.
      */
    private def getDRep(drep: DRep): v3.DRep = {
        drep match
            case DRep.KeyHash(keyHash) =>
                v3.DRep.DRep(v1.Credential.PubKeyCredential(v1.PubKeyHash(keyHash)))
            case DRep.ScriptHash(scriptHash) =>
                v3.DRep.DRep(v1.Credential.ScriptCredential(scriptHash))
            case DRep.AlwaysAbstain =>
                v3.DRep.AlwaysAbstain
            case DRep.AlwaysNoConfidence =>
                v3.DRep.AlwaysNoConfidence
    }

    /** Build TxInfo for Plutus V1 script contexts.
      *
      * This function constructs the complete transaction information structure required by V1
      * Plutus scripts, including all inputs, outputs, certificates, and other transaction data in
      * the correct format and order.
      */
    def getTxInfoV1(
        tx: Transaction,
        utxos: Map[TransactionInput, TransactionOutput],
        slotConfig: SlotConfig,
        protocolVersion: MajorProtocolVersion
    ): v1.TxInfo = {
        guardConwayFeaturesForPlutusV1V2(tx)
        guardDijkstraFeaturesForPlutusV1V2V3(tx)
        validatePlutusV1OnInlineDatumsAndByronAddresses(tx, utxos)

        val body = tx.body.value
        val datums = tx.witnessSet.plutusData.value.toSortedMap.view.mapValues(_.value)

        v1.TxInfo(
          inputs = prelude.List
              .from(body.inputs.toSet.view.map(getTxInInfoV1(_, utxos))),
          outputs = prelude.List.from(body.outputs.view.map(getTxOutV1)),
          fee = v1.Value.unsafeFromList(prelude.List.singleton(getAdaEntry(body.fee))),
          mint = getMintValueV1V2(body.mint),
          dcert = prelude.List
              .from(body.certificates.toSeq.view.map(getDCert)),
          withdrawals = getWithdrawals(body.withdrawals),
          validRange = getInterval(body.validityStartSlot, body.ttl, slotConfig, protocolVersion),
          signatories = prelude.List.from(
            body.keyHashGuards.toSet.view
                .map(hash => v1.PubKeyHash(hash))
          ),
          data = prelude.List.from(datums),
          id = v1.TxId(tx.id)
        )
    }

    /** Build TxInfo for Plutus V2 script contexts.
      *
      * V2 TxInfo includes additional fields like reference inputs and an associative map structure
      * for redeemers and data.
      */
    def getTxInfoV2(
        tx: Transaction,
        utxos: Map[TransactionInput, TransactionOutput],
        slotConfig: SlotConfig,
        protocolVersion: MajorProtocolVersion
    ): v2.TxInfo = {
        guardConwayFeaturesForPlutusV1V2(tx)
        guardDijkstraFeaturesForPlutusV1V2V3(tx)

        val body = tx.body.value
        val datums = tx.witnessSet.plutusData.value.toSortedMap.view.mapValues(_.value)
        val redeemers =
            tx.witnessSet.redeemers.map(_.value.toIndexedSeq).getOrElse(IndexedSeq.empty)

        v2.TxInfo(
          inputs = prelude.List
              .from(body.inputs.toSet.view.map(getTxInInfoV2(_, utxos))),
          referenceInputs = prelude.List
              .from(body.referenceInputs.toSet.view.map(getTxInInfoV2(_, utxos))),
          outputs = prelude.List.from(body.outputs.view.map(getTxOutV2)),
          fee = v1.Value.unsafeFromList(prelude.List.singleton(getAdaEntry(body.fee))),
          mint = getMintValueV1V2(body.mint),
          dcert = prelude.List
              .from(body.certificates.toSeq.view.map(getDCert)),
          // Already in Plutus order (see getWithdrawals); preserve it rather than re-sorting.
          withdrawals = SortedMap.unsafeFromList(getWithdrawals(body.withdrawals)),
          validRange = getInterval(body.validityStartSlot, body.ttl, slotConfig, protocolVersion),
          signatories = prelude.List.from(
            body.keyHashGuards.toSet.view
                .map(hash => v1.PubKeyHash(hash))
          ),
          // Assoc list, not a sorted map: redeemer keys are positional, ordered by
          // (constructor, AsIx), so no content-based Ord can track them. `redeemers.sorted` uses
          // Ordering[Redeemer] = (tag.ordinal, index), whose tag ordinals match
          // ConwayPlutusPurpose exactly, so this IS the ledger's order.
          redeemers = AssocMap.unsafeFromList(
            prelude.List.from(redeemers.sorted.map { redeemer =>
                val purpose = getScriptPurposeV2(tx, redeemer)
                purpose -> redeemer.data
            })
          ),
          data = SortedMap.fromList(prelude.List.from(datums)),
          id = v1.TxId(tx.id)
        )
    }

    /** Build TxInInfo for Plutus V3 script contexts.
      */
    def getTxInInfoV3(
        input: TransactionInput,
        utxos: Map[TransactionInput, TransactionOutput]
    ): v3.TxInInfo = {
        val txInInfoV2 = getTxInInfoV2(input, utxos)
        v3.TxInInfo(
          outRef = v3.TxOutRef(v3.TxId(txInInfoV2.outRef.id.hash), txInInfoV2.outRef.idx),
          resolved = txInInfoV2.resolved
        )
    }

    /** Build TxInfo for Plutus V3 script contexts.
      *
      * V3 TxInfo includes full Conway governance support with votes, proposal procedures, and
      * treasury operations.
      */
    def getTxInfoV3(
        tx: Transaction,
        utxos: Map[TransactionInput, TransactionOutput],
        slotConfig: SlotConfig,
        protocolVersion: MajorProtocolVersion
    ): v3.TxInfo = {
        guardDijkstraFeaturesForPlutusV1V2V3(tx)
        val body = tx.body.value
        // then the validity interval, the inputs and the reference inputs, and after them the
        // overlap check, as the Conway PlutusV3 TxInfo does (C/TxInfo.hs:480-493), spec [TX-1]
        val validRange = getInterval(body.validityStartSlot, body.ttl, slotConfig, protocolVersion)
        val inputs = prelude.List.from(body.inputs.toSet.view.map(getTxInInfoV3(_, utxos)))
        val referenceInputs =
            prelude.List.from(body.referenceInputs.toSet.view.map(getTxInInfoV3(_, utxos)))
        guardReferenceInputsDisjointForPlutusV3(tx, protocolVersion)

        val datums = tx.witnessSet.plutusData.value.toSortedMap.view.mapValues(_.value)
        val redeemers =
            tx.witnessSet.redeemers.map(_.value.toIndexedSeq).getOrElse(IndexedSeq.empty)

        v3.TxInfo(
          inputs = inputs,
          referenceInputs = referenceInputs,
          outputs = prelude.List.from(body.outputs.view.map(getTxOutV2)),
          fee = body.fee.value,
          mint = getMintValueV3(body.mint),
          certificates = prelude.List
              .from(body.certificates.toSeq.view.map(getTxCertV3)),
          // Delivered in LEDGER order, unlike V1/V2: `transMap transAccountAddress`
          // (Conway/TxInfo.hs:514, :549-551). Already ordered, so preserve it.
          withdrawals = SortedMap.unsafeFromList(
            prelude.List.from(
              ledgerOrderedWithdrawals(body.withdrawals)
            )
          ),
          validRange = validRange,
          signatories = prelude.List.from(
            body.keyHashGuards.toSet.view
                .map(hash => v1.PubKeyHash(hash))
          ),
          // Assoc list, not a sorted map: redeemer keys are positional, ordered by
          // (constructor, AsIx), so no content-based Ord can track them. `redeemers.sorted` uses
          // Ordering[Redeemer] = (tag.ordinal, index), whose tag ordinals match
          // ConwayPlutusPurpose exactly, so this IS the ledger's order.
          redeemers = AssocMap.unsafeFromList(
            prelude.List.from(redeemers.sorted.map { redeemer =>
                val purpose = getScriptPurposeV3(tx, redeemer)
                purpose -> redeemer.data
            })
          ),
          data = SortedMap.fromList(prelude.List.from(datums)),
          id = v3.TxId(tx.id),
          votes = getVotingProcedures(body.votingProcedures),
          proposalProcedures = prelude.List.from(
            body.proposalProcedures.toSeq.view.map(getProposalProcedureV3)
          ),
          currentTreasuryAmount = body.currentTreasuryValue
              .map(coin => prelude.Option.Some(BigInt(coin.value)))
              .getOrElse(prelude.Option.None),
          // A zero donation is no donation: the ledger maps `Coin 0` to Nothing
          // (Conway/TxInfo.hs:539-542), and `guardConwayFeaturesForPlutusV1V2` lets it through.
          treasuryDonation = body.donation
              .filter(_.nonZero)
              .map(coin => prelude.Option.Some(BigInt(coin.value)))
              .getOrElse(prelude.Option.None)
        )
    }

    /** Get script purpose for Plutus V1/V2 contexts from redeemer.
      *
      * A redeemer that points to nothing fails with `RedeemerPointerPointsToNothing`
      * (eras/babbage/impl/src/Cardano/Ledger/Babbage/TxInfo.hs:201), and a Voting or Proposing
      * redeemer with `PlutusPurposeNotSupported` (eras/conway/impl/src/Cardano/Ledger/Conway/
      * TxInfo.hs:734); each message starts with that constructor, spec [FL-10].
      */
    def getScriptPurposeV1(tx: Transaction, redeemer: Redeemer): v1.ScriptPurpose = {
        val body = tx.body.value
        val index = redeemer.index

        redeemer.tag match
            case RedeemerTag.Spend =>
                val inputs = body.inputs.toSeq
                if inputs.isDefinedAt(index) then
                    val input = inputs(index)
                    v1.ScriptPurpose.Spending(
                      v1.TxOutRef(
                        v1.TxId(input.transactionId),
                        input.index
                      )
                    )
                else throw pointsToNothing("Input", index)

            case RedeemerTag.Mint =>
                val policyIds =
                    body.mint
                        .map(_.assets.keys.toArray)
                        .getOrElse(Array.empty[ByteString])
                if policyIds.isDefinedAt(index) then v1.ScriptPurpose.Minting(policyIds(index))
                else throw pointsToNothing("Policy ID", index)

            case RedeemerTag.Cert =>
                val certs = body.certificates.toSeq
                if certs.isDefinedAt(index) then v1.ScriptPurpose.Certifying(getDCert(certs(index)))
                else throw pointsToNothing("Certificate", index)

            case RedeemerTag.Reward =>
                // Index source: `Map.elemAt` on `Map AccountAddress Coin`, i.e. LEDGER order,
                // even though the V1/V2 withdrawals *field* is delivered in Plutus order.
                val withdrawals = ledgerOrderedWithdrawals(body.withdrawals)
                if withdrawals.isDefinedAt(index) then
                    v1.ScriptPurpose.Rewarding(
                      v1.StakingCredential.StakingHash(withdrawals(index)._1)
                    )
                else throw pointsToNothing("Withdrawal", index)

            case _ =>
                throw new IllegalStateException(
                  s"PlutusPurposeNotSupported: unsupported redeemer tag ${redeemer.tag} in PlutusV1/V2"
                )
    }

    /** `RedeemerPointerPointsToNothing`: the redeemer of `index` names no `what` of the tx. */
    private def pointsToNothing(what: String, index: Int): IllegalStateException =
        new IllegalStateException(s"RedeemerPointerPointsToNothing: $what not found: $index")

    def getScriptPurposeV2(tx: Transaction, redeemer: Redeemer): v1.ScriptPurpose = {
        getScriptPurposeV1(tx, redeemer)
    }

    /** Get script purpose for Plutus V3 contexts from redeemer.
      *
      * V3 script purposes include governance-related purposes like proposing and voting that
      * weren't available in earlier versions.
      */
    def getScriptPurposeV3(tx: Transaction, redeemer: Redeemer): v3.ScriptPurpose = {
        val body = tx.body.value
        val index = redeemer.index

        redeemer.tag match
            case RedeemerTag.Spend =>
                val inputs = body.inputs.toSeq
                if inputs.isDefinedAt(index) then
                    val input = inputs(index)
                    v3.ScriptPurpose.Spending(getTxOutRefV3(input))
                else throw pointsToNothing("Input", index)

            case RedeemerTag.Mint =>
                val policyIds =
                    body.mint
                        .map(_.assets.keys.toArray[ByteString])
                        .getOrElse(Array.empty[ByteString])
                if policyIds.isDefinedAt(index) then v3.ScriptPurpose.Minting(policyIds(index))
                else throw pointsToNothing("Policy ID", index)

            case RedeemerTag.Cert =>
                val certs = body.certificates.toSeq
                if certs.isDefinedAt(index) then
                    v3.ScriptPurpose.Certifying(index, getTxCertV3(certs(index)))
                else throw pointsToNothing("Certificate", index)

            case RedeemerTag.Reward =>
                // Index source: `Map.elemAt` on `Map AccountAddress Coin` (Conway/TxBody.hs:672).
                val withdrawals = ledgerOrderedWithdrawals(body.withdrawals)
                if withdrawals.isDefinedAt(index) then
                    v3.ScriptPurpose.Rewarding(withdrawals(index)._1)
                else throw pointsToNothing("Withdrawal", index)

            case RedeemerTag.Proposing =>
                val proposals = body.proposalProcedures.toSeq
                if proposals.isDefinedAt(index) then
                    v3.ScriptPurpose.Proposing(index, getProposalProcedureV3(proposals(index)))
                else throw pointsToNothing("Proposal", index)

            case RedeemerTag.Voting =>
                // Index source: the ledger resolves a Voting index with `fromIndex` into
                // `votingProceduresTxBodyL`, i.e. `Map.elemAt` on `Map Voter _`
                // (Conway/TxBody.hs:676-677), so the position is in `Ord Voter` order.
                // `procedures` is already a SortedMap under that ordering; sorting it by
                // toString here named the wrong voter.
                val voting = body.votingProcedures.map(_.procedures.toSeq).getOrElse(Seq.empty)
                if voting.isDefinedAt(index) then
                    v3.ScriptPurpose.Voting(getVoterV3(voting(index)._1))
                else throw pointsToNothing("Voter", index)

            case RedeemerTag.Guarding =>
                // `transPlutusPurposeV3` has no guarding purpose (Conway/TxInfo.hs)
                throw new IllegalStateException(
                  s"PlutusPurposeNotSupported: unsupported redeemer tag ${redeemer.tag} in PlutusV3"
                )
    }

    /** Get script info for Plutus V3 contexts.
      *
      * ScriptInfo provides context-specific information about the script being executed, including
      * relevant data like datums for spending scripts.
      */
    def getScriptInfoV3(tx: Transaction, redeemer: Redeemer, datum: Option[Data]): v3.ScriptInfo = {
        getScriptPurposeV3(tx, redeemer) match
            case v3.ScriptPurpose.Spending(ref) =>
                v3.ScriptInfo.SpendingScript(ref, datum.asScalus)
            case v3.ScriptPurpose.Minting(policyId) =>
                v3.ScriptInfo.MintingScript(policyId)
            case v3.ScriptPurpose.Certifying(index, cert) =>
                v3.ScriptInfo.CertifyingScript(index, cert)
            case v3.ScriptPurpose.Rewarding(cred) =>
                v3.ScriptInfo.RewardingScript(cred)
            case v3.ScriptPurpose.Proposing(index, proposal) =>
                v3.ScriptInfo.ProposingScript(index, proposal)
            case v3.ScriptPurpose.Voting(voter) =>
                v3.ScriptInfo.VotingScript(voter)
    }

    /** Convert proposal procedure for V3 script contexts.
      */
    def getProposalProcedureV3(proposal: ProposalProcedure): v3.ProposalProcedure = {
        v3.ProposalProcedure(
          proposal.deposit.value,
          getRewardAccount(proposal.rewardAccount),
          getGovernanceActionV3(proposal.govAction)
        )
    }

    /** Convert governance action for V3 script contexts.
      */
    def getGovernanceActionV3(action: GovAction): v3.GovernanceAction = {
        action match
            case GovAction.ParameterChange(previousActionId, changedParameters, policy) =>
                v3.GovernanceAction.ParameterChange(
                  id = previousActionId
                      .map(id => prelude.Option.Some(getGovActionId(id)))
                      .getOrElse(prelude.Option.None),
                  parameters = changedParameters.toData,
                  constitutionScript = policy
                      .map(p => prelude.Option.Some(p))
                      .getOrElse(prelude.Option.None)
                )
            case GovAction.HardForkInitiation(previousActionId, protocolVersion) =>
                v3.GovernanceAction.HardForkInitiation(
                  id = previousActionId
                      .map(id => prelude.Option.Some(getGovActionId(id)))
                      .getOrElse(prelude.Option.None),
                  protocolVersion = getProtocolVersion(protocolVersion)
                )
            case GovAction.TreasuryWithdrawals(withdrawals, policy) =>
                val wdwls = withdrawals.map { case (account, coin) =>
                    getRewardAccount(account) -> BigInt(coin.value)
                }.toSeq
                v3.GovernanceAction.TreasuryWithdrawals(
                  withdrawals = SortedMap.fromList(prelude.List.from(wdwls)),
                  constitutionScript = policy
                      .map(p => prelude.Option.Some(p))
                      .getOrElse(prelude.Option.None)
                )
            case GovAction.NoConfidence(previousActionId) =>
                v3.GovernanceAction.NoConfidence(
                  id = previousActionId
                      .map(id => prelude.Option.Some(getGovActionId(id)))
                      .getOrElse(prelude.Option.None)
                )
            case GovAction.UpdateCommittee(
                  previousActionId,
                  membersToRemove,
                  membersToAdd,
                  newQuorum
                ) =>
                v3.GovernanceAction.UpdateCommittee(
                  id = previousActionId
                      .map(id => prelude.Option.Some(getGovActionId(id)))
                      .getOrElse(prelude.Option.None),
                  // The ledger lists its `Set (Credential ColdCommitteeRole)` with `Set.toList`,
                  // ascending in its `Ord Credential`, which `Ordering[Credential]` mirrors.
                  removedMembers = prelude.List
                      .from(membersToRemove.toSeq.sorted.map(getCredential)),
                  addedMembers = SortedMap.fromList(
                    prelude.List.from(membersToAdd.map { case (cred, epoch) =>
                        getCredential(cred) -> BigInt(epoch)
                    }.toSeq)
                  ),
                  // `transBoundedRational` goes through a Haskell `Ratio`, so a script always sees
                  // the quorum in lowest terms, however the transaction encodes it.
                  newQuorum = {
                      val quorum = newQuorum.reduce
                      scalus.cardano.onchain.plutus.prelude
                          .Rational(BigInt(quorum.numerator), BigInt(quorum.denominator))
                  }
                )
            case GovAction.NewConstitution(previousActionId, constitution) =>
                v3.GovernanceAction.NewConstitution(
                  id = previousActionId.map(getGovActionId).asScalus,
                  constitution = v3.Constitution(constitution.scriptHash.asScalus)
                )
            case GovAction.InfoAction => v3.GovernanceAction.InfoAction
    }

    /** Convert protocol version for V3 script contexts.
      */
    def getProtocolVersion(version: ProtocolVersion): v3.ProtocolVersion = {
        v3.ProtocolVersion(version.major, version.minor)
    }

    /** Convert governance action ID for V3 script contexts.
      */
    def getGovActionId(id: GovActionId): v3.GovernanceActionId = {
        v3.GovernanceActionId(
          v3.TxId(id.transactionId),
          id.govActionIndex
        )
    }

    /** Convert voter for V3 script contexts.
      */
    def getVoterV3(voter: Voter): v3.Voter = {
        voter match
            case Voter.ConstitutionalCommitteeHotKey(keyHash) =>
                v3.Voter.CommitteeVoter(v1.Credential.PubKeyCredential(v1.PubKeyHash(keyHash)))
            case Voter.ConstitutionalCommitteeHotScript(scriptHash) =>
                v3.Voter.CommitteeVoter(v1.Credential.ScriptCredential(scriptHash))
            case Voter.DRepKey(keyHash) =>
                v3.Voter.DRepVoter(
                  v1.Credential.PubKeyCredential(v1.PubKeyHash(keyHash))
                )
            case Voter.DRepScript(scriptHash) =>
                v3.Voter.DRepVoter(v1.Credential.ScriptCredential(scriptHash))
            case Voter.StakingPoolKey(keyHash) =>
                v3.Voter.StakePoolVoter(v1.PubKeyHash(keyHash))
    }

    /** Convert voting procedures for V3 script contexts.
      *
      * Delivered order: the ledger builds this with `transMap transVoter (transMap ...)`
      * (`Conway/TxInfo.hs:701-704`), i.e. `Map.toList` over `Map Voter (Map GovActionId _)`. So the
      * outer order is the ledger's derived `Ord Voter` (`Procedures.hs:338-342`: constructors
      * Committee < DRep < StakePool, and within each the credential Script < Key) and the inner
      * order is `Ord GovActionId` (transaction id, then the index numerically).
      *
      * `vp.procedures` is already a `SortedMap` under exactly those orders (`Voter.scala:94`,
      * `GovActionId.scala:30`), so it is iterated as-is. Do not re-sort it.
      */
    def getVotingProcedures(
        votingProcs: Option[VotingProcedures]
    ): SortedMap[v3.Voter, SortedMap[GovernanceActionId, v3.Vote]] = {
        votingProcs match
            case None => SortedMap.empty
            case Some(vp) =>
                SortedMap.unsafeFromList(
                  prelude.List.from(
                    vp.procedures.toSeq.map { case (voter, procedures) =>
                        getVoterV3(voter) -> SortedMap.unsafeFromList(
                          prelude.List.from(
                            procedures.toSeq.map { case (govActionId, procedure) =>
                                getGovActionId(govActionId) -> getVoteV3(procedure)
                            }
                          )
                        )
                    }
                  )
                )
    }

    /** Convert vote for V3 script contexts.
      */
    def getVoteV3(procedure: VotingProcedure): v3.Vote = {
        procedure.vote match
            case Vote.Yes     => v3.Vote.Yes
            case Vote.No      => v3.Vote.No
            case Vote.Abstain => v3.Vote.Abstain
    }

    /** Create a complete V1 script context from transaction and redeemer.
      */
    def getScriptContextV1(
        redeemer: Redeemer,
        tx: Transaction,
        utxos: Map[TransactionInput, TransactionOutput],
        slotConfig: SlotConfig,
        protocolVersion: MajorProtocolVersion
    ): v1.ScriptContext = {
        val purpose = getScriptPurposeV1(tx, redeemer)
        val txInfo = getTxInfoV1(tx, utxos, slotConfig, protocolVersion)
        v1.ScriptContext(txInfo, purpose)
    }

    /** Create a complete V2 script context from transaction and redeemer.
      */
    def getScriptContextV2(
        redeemer: Redeemer,
        tx: Transaction,
        utxos: Map[TransactionInput, TransactionOutput],
        slotConfig: SlotConfig,
        protocolVersion: MajorProtocolVersion
    ): v2.ScriptContext = {
        val purpose = getScriptPurposeV2(tx, redeemer)
        val txInfo = getTxInfoV2(tx, utxos, slotConfig, protocolVersion)
        v2.ScriptContext(txInfo, purpose)
    }

    /** Create a complete V3 script context from transaction, redeemer, and datum.
      */
    def getScriptContextV3(
        redeemer: Redeemer,
        datum: Option[Data],
        tx: Transaction,
        utxos: Map[TransactionInput, TransactionOutput],
        slotConfig: SlotConfig,
        protocolVersion: MajorProtocolVersion
    ): v3.ScriptContext = {
        val scriptInfo = getScriptInfoV3(tx, redeemer, datum)
        val txInfo = getTxInfoV3(tx, utxos, slotConfig, protocolVersion)
        v3.ScriptContext(txInfo, redeemer.data, scriptInfo)
    }

    /** Guard against Conway-era features in Plutus V1/V2 contexts.
      *
      * This function checks for the presence of Conway-era governance features in transactions
      * intended for Plutus V1/V2 script contexts. If any such features are found, an exception is
      * thrown to prevent incorrect context construction. Each message starts with the ledger
      * `ConwayContextError` constructor, in the order of `guardConwayFeaturesForPlutusV1V2`
      * (eras/conway/impl/src/Cardano/Ledger/Conway/TxInfo.hs:360-381), spec [FL-10].
      */
    private def guardConwayFeaturesForPlutusV1V2(tx: Transaction): Unit = {
        val body = tx.body.value
        body.votingProcedures match
            case Some(vp) if vp.procedures.nonEmpty =>
                throw new IllegalArgumentException(
                  s"VotingProceduresFieldNotSupported: VotingProcedures field not supported in Plutus V1/V2: ${vp.procedures}"
                )
            case _ =>

        if body.proposalProcedures.toSeq.nonEmpty then
            throw new IllegalArgumentException(
              s"ProposalProceduresFieldNotSupported: ProposalProcedures field not supported in Plutus V1/V2: ${body.proposalProcedures}"
            )

        body.donation match
            case Some(coin) if coin.value != 0 =>
                throw new IllegalArgumentException(
                  s"TreasuryDonationFieldNotSupported: Donation field not supported in Plutus V1/V2: $coin"
                )
            case _ =>

        body.currentTreasuryValue match
            case Some(treasury) =>
                throw new IllegalArgumentException(
                  s"CurrentTreasuryFieldNotSupported: CurrentTreasuryValue field not supported in Plutus V1/V2: $treasury"
                )
            case None =>
    }

    /** Fails when a V1, V2 or V3 context would hide a field of protocol version 12 from the script:
      * keys 25, 26, 27 and 24, then the script-hash guards. Key-hash guards pass: the script sees
      * them as `txInfoSignatories`. The fields are empty below protocol version 12.
      *
      * It's `guardDijkstraFeaturesForPlutusV1toV3` in cardano-ledger
      * (eras/dijkstra/impl/src/Cardano/Ledger/Dijkstra/TxInfo.hs), and the message starts with the
      * `DijkstraContextError` constructor, in the order of that function.
      */
    private def guardDijkstraFeaturesForPlutusV1V2V3(tx: Transaction): Unit = {
        val body = tx.body.value
        def reject(constructor: String, field: String, value: Any): Nothing =
            throw new IllegalArgumentException(
              s"$constructor: $field not supported in Plutus V1/V2/V3: $value"
            )

        if body.directDeposits.nonEmpty then
            reject("DirectDepositsNotSupported", "Direct deposits", body.directDeposits)
        if body.accountBalanceIntervals.nonEmpty then
            reject(
              "AccountBalanceIntervalsNotSupported",
              "Account balance intervals",
              body.accountBalanceIntervals
            )
        if body.startingAccountBalanceIntervals.nonEmpty then
            reject(
              "StartingAccountBalanceIntervalsNotSupported",
              "Starting account balance intervals",
              body.startingAccountBalanceIntervals
            )
        if body.requiredTopLevelGuards.nonEmpty then
            reject(
              "RequiredTopLevelGuardsNotSupported",
              "Required top-level guards",
              body.requiredTopLevelGuards.keys.mkString(", ")
            )
        val scriptHashes = body.guards.toSeq.collect { case Credential.ScriptHash(hash) => hash }
        if scriptHashes.nonEmpty then
            reject("GuardScriptHashesNotSupported", "Script guards", scriptHashes.mkString(", "))
    }

    /** Fails when a PlutusV3 context would see a UTxO in both the inputs and the reference inputs
      * at protocol version 11 or later, spec [TX-1].
      *
      * It's `ReferenceInputsNotDisjointFromInputs` in cardano-ledger
      * (eras/conway/impl/src/Cardano/Ledger/Conway/TxInfo.hs:488-493). The ledger raises it as a
      * `CollectErrors` failure of UTXOS, whatever `isValid` says, so the tx is rejected and no
      * collateral is taken. The message names every common input, spec [TX-1a]. From PV 11 the UTXO
      * rule accepts the overlap, so a PlutusV2 or native script tx with it is valid; at PV 9 and 10
      * the UTXO rule rejects it (`BabbageNonDisjointRefInputs`).
      */
    private def guardReferenceInputsDisjointForPlutusV3(
        tx: Transaction,
        protocolVersion: MajorProtocolVersion
    ): Unit =
        if protocolVersion >= MajorProtocolVersion.vanRossemPV then
            val body = tx.body.value
            val common = body.inputs.toSet.intersect(body.referenceInputs.toSet)
            if common.nonEmpty then
                throw new IllegalArgumentException(
                  "ReferenceInputsNotDisjointFromInputs: a PlutusV3 script context at protocol " +
                      s"version ${protocolVersion.version} cannot see a UTxO in both the inputs " +
                      s"and the reference inputs: ${common.toSeq.sorted.mkString(", ")}"
                )

    /** Validate that no inline datums or Byron addresses are used in Plutus V1 contexts.
      *
      * Plutus V1 does not support inline datums or Byron addresses. As the Conway `PlutusV1` TxInfo
      * does (eras/conway/impl/src/Cardano/Ledger/Conway/TxInfo.hs:405-412), it checks the inputs,
      * then the reference inputs, then the outputs, and fails on the first output that
      * `transTxOutV1` rejects (:315-321): `InlineDatumsNotSupported` before `ByronTxOutInContext`.
      * The message starts with that constructor, spec [FL-10]. Conway raises neither
      * `ReferenceInputsNotSupported` nor `ReferenceScriptsNotSupported`, the Babbage checks.
      */
    private def validatePlutusV1OnInlineDatumsAndByronAddresses(
        tx: Transaction,
        utxos: Utxos
    ): Unit = {
        val body = tx.body.value

        def resolved(input: TransactionInput, kind: String): (String, TransactionOutput) =
            utxos.get(input) match
                case Some(output) => (s"$kind $input", output)
                // This check allows to be an order independent in the sequence of validation rules
                case None =>
                    throw new IllegalStateException(
                      s"$kind UTxO not found for TxInfo V1 construction: $input"
                    )

        val sources =
            body.inputs.toSeq.view.map(resolved(_, "Input")) ++
                body.referenceInputs.toSeq.view.map(resolved(_, "Reference Input")) ++
                body.outputs.view.zipWithIndex.map((output, index) =>
                    (s"Output $index", output.value)
                )

        for (source, output) <- sources do
            if output.datumOption.exists(_.isInstanceOf[DatumOption.Inline]) then
                throw new IllegalStateException(
                  s"InlineDatumsNotSupported: Plutus V1 does not support inline datums: $source"
                )
            if output.address.isInstanceOf[ByronAddress] then
                throw new IllegalStateException(
                  s"ByronTxOutInContext: Plutus V1 does not support Byron addresses: $source"
                )
    }
}
