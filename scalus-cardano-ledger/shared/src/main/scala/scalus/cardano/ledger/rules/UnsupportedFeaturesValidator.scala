package scalus.cardano.ledger
package rules

import scalus.cardano.ledger.utils.{AllNeededScriptHashes, AllResolvedScripts}

/** Rejects a tx that uses a feature of protocol version 12 whose ledger rules Scalus does not have
  * yet, so that the emulator never accepts a tx that the ledger rejects.
  *
  * It has no counterpart in cardano-ledger. Each case goes away with the rules of its feature, see
  * docs/design/plutus4/plan.md:
  *
  *   - Plutus-script guards: step 10. Without this rule the emulator would need their redeemers but
  *     could not run them;
  *   - keys 25 to 27 and the BLS key of a pool registration: step 15.
  *
  * Below protocol version 12 [[DecodableTransactionValidator]] rejects all of them.
  */
object UnsupportedFeaturesValidator extends STS.Validator {
    override final type Error = TransactionException.BadInputsUTxOException |
        TransactionException.BadReferenceInputsUTxOException |
        TransactionException.UnsupportedFeaturesException

    override def validate(context: Context, state: State, event: Event): Result = {
        if context.env.params.protocolVersion < ProtocolVersion.dijkstraPV then return success

        for
            plutusScriptHashes <- AllResolvedScripts.allResolvedPlutusScriptHashes(
              event,
              state.utxos,
              context.env.params.protocolVersion.toMajor
            )
            // a guard whose script the tx does not provide fails MissingOrExtraScriptHashesValidator
            plutusGuards = AllNeededScriptHashes
                .allNeededGuardsScriptHashesView(event)
                .filter(plutusScriptHashes.contains)
                .map(hash => s"Plutus script guard $hash (key 14)")
                .toSeq
            features = plutusGuards ++ unsupportedFeatures(event)
            _ <-
                if features.isEmpty then success
                else failure(TransactionException.UnsupportedFeaturesException(event.id, features))
        yield ()
    }

    /** Keys 25 to 27 and the BLS keys of `tx`, described for an error message. The ledger decodes
      * them only from protocol version 12.
      */
    private[rules] def unsupportedFeatures(tx: Transaction): Seq[String] = {
        val body = tx.body.value
        val keys = Seq(
          body.directDeposits.nonEmpty -> "direct deposits (key 25)",
          body.accountBalanceIntervals.nonEmpty -> "account balance intervals (key 26)",
          body.startingAccountBalanceIntervals.nonEmpty ->
              "starting account balance intervals (key 27)"
        ).collect { case (true, key) => key }
        val blsKeys = body.certificates.toSeq.collect {
            case pool: Certificate.PoolRegistration if pool.blsKey.isDefined =>
                s"BLS key of pool ${pool.operator}"
        }
        keys ++ blsKeys
    }
}
