package scalus.cardano.ledger
package rules

import scalus.cardano.ledger.utils.{AllNeededScriptHashes, AllResolvedScripts}

// It's validateFailedBabbageScripts in cardano-ledger, with validateDijkstraNativeScript of
// Dijkstra/Tx.hs from protocol version 12
object NativeScriptsValidator extends STS.Validator {
    override final type Error = TransactionException.BadInputsUTxOException |
        TransactionException.BadReferenceInputsUTxOException |
        TransactionException.NativeScriptsException

    override def validate(context: Context, state: State, event: Event): Result = {
        val transactionId = event.id
        val validityInterval = event.validityInterval
        val utxo = state.utxos

        for
            allNeededScriptHashes <- AllNeededScriptHashes.allNeededScriptHashes(
              event,
              utxo
            )

            allProvidedReferenceNativeScripts <- AllResolvedScripts
                .allProvidedReferenceNativeScripts(
                  event,
                  utxo,
                  context.env.params.protocolVersion.toMajor
                )

            allWitnessesNativeScripts = AllResolvedScripts.allWitnessesNativeScripts(event)

            validatorKeys = extractValidatorKeys(event)

            guards = guardsOf(context, event)

            invalidWitnessesNativeScriptHashes = findInvalidNativeScriptHashes(
              allWitnessesNativeScripts,
              allNeededScriptHashes,
              validatorKeys,
              validityInterval,
              guards
            )

            invalidProvidedReferenceNativeScriptHashes = findInvalidNativeScriptHashes(
              allProvidedReferenceNativeScripts,
              allNeededScriptHashes,
              validatorKeys,
              validityInterval,
              guards
            )

            _ <-
                if invalidWitnessesNativeScriptHashes.nonEmpty ||
                    invalidProvidedReferenceNativeScriptHashes.nonEmpty
                then
                    failure(
                      TransactionException.NativeScriptsException(
                        transactionId,
                        invalidWitnessesNativeScriptHashes,
                        invalidProvidedReferenceNativeScriptHashes
                      )
                    )
                else success
        yield ()
    }

    private def extractValidatorKeys(
        event: Event
    ): Set[AddrKeyHash] = event.witnessSet.vkeyWitnesses.toSet.map(_.vkeyHash)

    /** The guards that a `RequireGuard` is checked against. Below protocol version 12 there are
      * none: a tx can still use such a script there by reference, from an output of the initial
      * state of the emulator, and it must not hold.
      */
    private def guardsOf(context: Context, event: Event): Set[Credential] =
        if context.env.params.protocolVersion < ProtocolVersion.dijkstraPV then Set.empty
        else event.body.value.guards.toSeq.toSet

    private def findInvalidNativeScriptHashes(
        nativeScripts: Set[Script.Native],
        neededScriptHashes: Set[ScriptHash],
        validatorKeys: Set[AddrKeyHash],
        validityInterval: ValidityInterval,
        guards: Set[Credential]
    ): Set[ScriptHash] = {
        for
            nativeScript <- nativeScripts if neededScriptHashes.contains(nativeScript.scriptHash) &&
                !nativeScript.script.evaluate(validatorKeys, validityInterval, guards)
        yield nativeScript.scriptHash
    }
}
