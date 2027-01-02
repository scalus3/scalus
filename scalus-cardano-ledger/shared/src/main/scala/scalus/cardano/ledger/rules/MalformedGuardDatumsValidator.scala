package scalus.cardano.ledger
package rules

import scalus.cardano.ledger.utils.AllResolvedScripts

/** A required top-level guard (key 24) has a datum exactly when it is a Plutus script.
  *
  * It's `validateGuardDatums` in cardano-ledger (Dijkstra/Rules/Utxow.hs). A script that the tx
  * does not provide is not checked: it can be of either kind. Below protocol version 12 a tx with
  * key 24 does not decode, see [[DecodableTransactionValidator]].
  */
object MalformedGuardDatumsValidator extends STS.Validator {
    override final type Error = TransactionException.BadInputsUTxOException |
        TransactionException.BadReferenceInputsUTxOException |
        TransactionException.MalformedGuardDatumsException

    override def validate(context: Context, state: State, event: Event): Result = {
        val required = event.body.value.requiredTopLevelGuards
        if required.isEmpty then return success

        for
            scripts <- AllResolvedScripts.allResolvedScriptsMap(
              event,
              state.utxos,
              context.env.params.protocolVersion.toMajor
            )
            malformed = required.collect {
                case (guard, datum) if needsDatum(guard, scripts).exists(_ != datum.isDefined) =>
                    guard
            }.toSet
            _ <-
                if malformed.isEmpty then success
                else
                    failure(
                      TransactionException.MalformedGuardDatumsException(event.id, malformed)
                    )
        yield ()
    }

    /** Whether `guard` must have a datum; `None` when the tx does not provide its script. */
    private def needsDatum(
        guard: Credential,
        scripts: Map[ScriptHash, Script]
    ): Option[Boolean] = guard match
        case Credential.KeyHash(_) => Some(false)
        case Credential.ScriptHash(hash) =>
            scripts.get(hash).map {
                case _: Script.Native => false
                case _: PlutusScript  => true
            }
}
