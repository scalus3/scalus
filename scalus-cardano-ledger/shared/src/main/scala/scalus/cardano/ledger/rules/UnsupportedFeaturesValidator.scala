package scalus.cardano.ledger
package rules

/** Rejects a tx that uses a feature of protocol version 12 whose ledger rules Scalus does not have
  * yet, so that the emulator never accepts a tx that the ledger rejects.
  *
  * It has no counterpart in cardano-ledger. Each case goes away with the rules of its feature, see
  * docs/design/plutus4/plan.md:
  *
  *   - script-hash guards: native scripts later in step 4, Plutus scripts in step 10;
  *   - required top-level guards (key 24): later in step 4, `MissingRequiredGuards` and
  *     `MalformedGuardDatums`;
  *   - keys 25 to 27 and the BLS key of a pool registration: step 15.
  *
  * Below protocol version 12 [[DecodableTransactionValidator]] rejects all of them.
  */
object UnsupportedFeaturesValidator extends STS.Validator {
    override final type Error = TransactionException.UnsupportedFeaturesException

    override def validate(context: Context, state: State, event: Event): Result = {
        if context.env.params.protocolVersion < ProtocolVersion.dijkstraPV then return success

        val features = dijkstraFeatures(event)
        if features.isEmpty then success
        else failure(TransactionException.UnsupportedFeaturesException(event.id, features))
    }

    /** The parts of `tx` that the ledger decodes only from protocol version 12 and that
      * [[UnsupportedFeaturesValidator]] does not support, described for an error message.
      */
    private[rules] def dijkstraFeatures(tx: Transaction): Seq[String] = {
        val body = tx.body.value
        val scriptGuards = body.guards.toSeq.collect { case Credential.ScriptHash(hash) =>
            s"script guard $hash (key 14)"
        }
        val keys = Seq(
          body.requiredTopLevelGuards.nonEmpty -> "required top-level guards (key 24)",
          body.directDeposits.nonEmpty -> "direct deposits (key 25)",
          body.accountBalanceIntervals.nonEmpty -> "account balance intervals (key 26)",
          body.startingAccountBalanceIntervals.nonEmpty ->
              "starting account balance intervals (key 27)"
        ).collect { case (true, key) => key }
        val blsKeys = body.certificates.toSeq.collect {
            case pool: Certificate.PoolRegistration if pool.blsKey.isDefined =>
                s"BLS key of pool ${pool.operator}"
        }
        scriptGuards ++ keys ++ blsKeys
    }
}
