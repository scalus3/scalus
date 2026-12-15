package scalus.cardano.ledger
package rules

import scalus.cardano.address.Network

// It's the Shelley/Conway POOL rule predicate checks in cardano-ledger
object StakePoolCertificatesValidator extends STS.Validator {
    override final type Error = TransactionException.StakePoolException |
        TransactionException.PoolMetadataHashTooBigException

    private case class ValidationState(
        network: Network,
        minPoolCost: Coin,
        currentEpoch: Long,
        maxRetirementEpoch: Long,
        existingPools: Set[PoolKeyHash],
        notRegistered: Set[PoolKeyHash] = Set.empty,
        rewardAccountMismatches: Set[(PoolKeyHash, Network, Network)] = Set.empty,
        costTooLow: Map[PoolKeyHash, (Coin, Coin)] = Map.empty,
        invalidRetirementEpochs: Map[PoolKeyHash, (Long, Long, Long)] = Map.empty,
        metadataHashesTooBig: Map[PoolKeyHash, Int] = Map.empty
    ) {
        def hasErrors: Boolean =
            notRegistered.nonEmpty ||
                rewardAccountMismatches.nonEmpty ||
                costTooLow.nonEmpty ||
                invalidRetirementEpochs.nonEmpty

        def handlePoolRegistration(
            operator: AddrKeyHash,
            cost: Coin,
            rewardAccount: RewardAccount,
            metadata: Option[PoolMetadata]
        ): ValidationState = {
            val poolId = PoolKeyHash.fromByteString(operator)
            // A new pool is registered at once, so a later certificate of the tx can retire it,
            // as Haskell POOL checks against the pools after the earlier certificates.
            val registered = copy(existingPools = existingPools + poolId)

            val withNetworkCheck =
                if rewardAccount.address.network != network then
                    registered.copy(rewardAccountMismatches =
                        rewardAccountMismatches + ((poolId, rewardAccount.address.network, network))
                    )
                else registered

            // spec [TX-2]: PoolMedataHashTooBig, S/Rules/Pool.hs:249-254. The ledger compares the
            // byte size of the hash with `hashSize HASH`, 32 for Blake2b-256. The check is gated on
            // `restrictPoolMetadataHash pv = pv > 4.0` (S/SoftForks.hs:17-20), always true in Conway.
            val withMetadataCheck = metadata match
                case Some(md) if md.metadataHash.size > maxMetadataHashSize =>
                    withNetworkCheck.copy(metadataHashesTooBig =
                        withNetworkCheck.metadataHashesTooBig.updated(poolId, md.metadataHash.size)
                    )
                case _ => withNetworkCheck

            if cost < minPoolCost then
                withMetadataCheck.copy(costTooLow =
                    withMetadataCheck.costTooLow.updated(poolId, minPoolCost -> cost)
                )
            else withMetadataCheck
        }

        def handlePoolRetirement(poolId: PoolKeyHash, epochNo: Long): ValidationState =
            if !existingPools.contains(poolId) then copy(notRegistered = notRegistered + poolId)
            else if epochNo <= currentEpoch then
                copy(invalidRetirementEpochs =
                    invalidRetirementEpochs.updated(
                      poolId,
                      (epochNo, currentEpoch, maxRetirementEpoch)
                    )
                )
            else if epochNo > maxRetirementEpoch then
                copy(invalidRetirementEpochs =
                    invalidRetirementEpochs.updated(
                      poolId,
                      (epochNo, currentEpoch, maxRetirementEpoch)
                    )
                )
            else this

        infix def processCertificate(cert: Certificate): ValidationState = cert match
            case Certificate.PoolRegistration(
                  operator,
                  _,
                  _,
                  cost,
                  _,
                  rewardAccount,
                  _,
                  _,
                  metadata,
                  _
                ) =>
                handlePoolRegistration(operator, cost, rewardAccount, metadata)
            case Certificate.PoolRetirement(poolId, epochNo) =>
                handlePoolRetirement(poolId, epochNo)
            case _ => this
    }

    /** `hashSize HASH` in cardano-ledger: a Blake2b-256 hash is 32 bytes. */
    private val maxMetadataHashSize = 32

    /** A phase-2-invalid tx skips this check: Conway LEDGER runs CERTS only when `isValid` is true,
      * spec [SC-3f].
      */
    override def validate(context: Context, state: State, event: Event): Result = {
        val certificates = event.body.value.certificates.toSeq
        if certificates.isEmpty || !event.isValid then success
        else {
            val protocolParams = context.env.params
            val currentEpoch: Long = context.slotConfig.epochOf(context.env.slot)

            val initialState = ValidationState(
              network = context.env.network,
              minPoolCost = Coin(protocolParams.minPoolCost),
              currentEpoch = currentEpoch,
              maxRetirementEpoch = currentEpoch + protocolParams.poolRetireMaxEpoch,
              existingPools = state.certState.pstate.stakePools.keySet
                  ++ state.certState.pstate.futureStakePoolParams.keySet
            )

            val finalState = certificates.foldLeft(initialState)(_ processCertificate _)

            // The ledger reports every failure; Scalus reports one exception, the bundled pool
            // failures first.
            if finalState.hasErrors then
                failure(
                  TransactionException.StakePoolException(
                    event.id,
                    finalState.notRegistered,
                    finalState.rewardAccountMismatches,
                    finalState.costTooLow,
                    finalState.invalidRetirementEpochs
                  )
                )
            else if finalState.metadataHashesTooBig.nonEmpty then
                failure(
                  TransactionException.PoolMetadataHashTooBigException(
                    event.id,
                    finalState.metadataHashesTooBig,
                    maxMetadataHashSize
                  )
                )
            else success
        }
    }
}
