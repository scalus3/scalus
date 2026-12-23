package scalus.cardano.ledger
package rules

/** Every required top-level guard (key 24) must be one of the guards (key 14).
  *
  * It's the `MissingRequiredGuards` check of `dijkstraUtxowTransition` in cardano-ledger
  * (Dijkstra/Rules/Utxow.hs), without the guards that sub-transactions require: Scalus has no
  * sub-transactions yet. Below protocol version 12 a tx with key 24 does not decode, see
  * [[DecodableTransactionValidator]].
  */
object MissingRequiredGuardsValidator extends STS.Validator {
    override final type Error = TransactionException.MissingRequiredGuardsException

    override def validate(context: Context, state: State, event: Event): Result = {
        val body = event.body.value
        val missing = body.requiredTopLevelGuards.keySet.toSet -- body.guards.toSeq
        if missing.isEmpty then success
        else failure(TransactionException.MissingRequiredGuardsException(event.id, missing))
    }
}
