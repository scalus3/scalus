package scalus.cardano.ledger
package utils

import scala.collection.View
import scala.util.boundary
import scala.util.boundary.break

/** The reference scripts that a transaction can use without a witness.
  *
  * From protocol version 12 they include the reference scripts of the outputs the transaction
  * creates (CIP-0172). The functions with a `protocolVersion` follow that; those without one return
  * only the scripts of the inputs and the reference inputs, which is all of them below version 12.
  */
object AllProvidedReferenceScripts {
    def allProvidedReferenceScriptsMap(
        transaction: Transaction,
        utxos: Utxos
    ): Either[
      TransactionException.BadInputsUTxOException |
          TransactionException.BadReferenceInputsUTxOException,
      Map[ScriptHash, Script]
    ] = {
        allProvidedReferenceScriptsView(transaction, utxos).map(
          _.map(script => script.scriptHash -> script).toMap
        )
    }

    /** Returns the reference scripts of the union of the inputs and the reference inputs of a
      * transaction, duplicates kept, as `getReferenceScriptsNonDistinct` in cardano-ledger.
      *
      * A script carried by two UTxOs occurs twice, and a UTxO that is both spent and referenced
      * occurs once. The min fee measures this sequence, as `txNonDistinctRefScriptsSize` does.
      *
      * @param transaction
      *   the transaction to analyze
      * @param utxos
      *   the UTxO set containing the referenced outputs
      * @return
      *   Either a `BadInputsUTxOException` or `BadReferenceInputsUTxOException` if any input is
      *   missing from the UTxO set, or a sequence containing all reference scripts (with duplicates
      *   preserved)
      */
    def allProvidedReferenceScriptsNonDistinctSeq(
        transaction: Transaction,
        utxos: Utxos
    ): Either[
      TransactionException.BadInputsUTxOException |
          TransactionException.BadReferenceInputsUTxOException,
      Seq[Script]
    ] = {
        val body = transaction.body.value
        if !body.inputs.toSeq.forall(utxos.contains) then
            Left(TransactionException.BadInputsUTxOException(transaction.id))
        else if !body.referenceInputs.toSeq.forall(utxos.contains) then
            Left(TransactionException.BadReferenceInputsUTxOException(transaction.id))
        else Right(nonDistinctReferenceScripts(transaction, utxos))
    }

    /** The reference scripts of the union of the inputs and the reference inputs of a transaction,
      * duplicates kept, as `getReferenceScriptsNonDistinct` in cardano-ledger. An input missing
      * from `utxos` adds nothing.
      */
    private[ledger] def nonDistinctReferenceScripts(
        transaction: Transaction,
        utxos: Utxos
    ): Seq[Script] = {
        val body = transaction.body.value
        (body.inputs.toSet ++ body.referenceInputs.toSet).toSeq
            .flatMap(utxos.get)
            .flatMap(_.scriptRef)
            .map(_.script)
    }

    def allProvidedReferenceScripts(
        transaction: Transaction,
        utxos: Utxos
    ): Either[
      TransactionException.BadInputsUTxOException |
          TransactionException.BadReferenceInputsUTxOException,
      Set[Script]
    ] = {
        allProvidedReferenceScriptsView(transaction, utxos).map(_.toSet)
    }

    def allProvidedReferenceScriptHashes(
        transaction: Transaction,
        utxos: Utxos
    ): Either[
      TransactionException.BadInputsUTxOException |
          TransactionException.BadReferenceInputsUTxOException,
      Set[ScriptHash]
    ] = {
        allProvidedReferenceScriptHashesView(transaction, utxos).map(_.toSet)
    }

    def allProvidedReferenceScriptHashesView(
        transaction: Transaction,
        utxos: Utxos
    ): Either[
      TransactionException.BadInputsUTxOException |
          TransactionException.BadReferenceInputsUTxOException,
      View[ScriptHash]
    ] = {
        allProvidedReferenceScriptsView(transaction, utxos).map(_.map(_.scriptHash))
    }

    def allProvidedReferencePlutusScriptsMap(
        transaction: Transaction,
        utxos: Utxos
    ): Either[
      TransactionException.BadInputsUTxOException |
          TransactionException.BadReferenceInputsUTxOException,
      Map[ScriptHash, PlutusScript]
    ] = {
        allProvidedReferencePlutusScriptsView(transaction, utxos).map(
          _.map(script => script.scriptHash -> script).toMap
        )
    }

    def allProvidedReferencePlutusScripts(
        transaction: Transaction,
        utxos: Utxos
    ): Either[
      TransactionException.BadInputsUTxOException |
          TransactionException.BadReferenceInputsUTxOException,
      Set[PlutusScript]
    ] = {
        allProvidedReferencePlutusScriptsView(transaction, utxos).map(_.toSet)
    }

    def allProvidedReferencePlutusScriptsView(
        transaction: Transaction,
        utxos: Utxos
    ): Either[
      TransactionException.BadInputsUTxOException |
          TransactionException.BadReferenceInputsUTxOException,
      View[PlutusScript]
    ] = {
        allProvidedReferenceScriptsView(transaction, utxos).map(_.flatMap {
            case plutusScript: PlutusScript => Some(plutusScript)
            case _                          => None
        })
    }

    def allProvidedReferencePlutusScriptHashes(
        transaction: Transaction,
        utxos: Utxos
    ): Either[
      TransactionException.BadInputsUTxOException |
          TransactionException.BadReferenceInputsUTxOException,
      Set[ScriptHash]
    ] = {
        allProvidedReferencePlutusScriptHashesView(transaction, utxos).map(_.toSet)
    }

    def allProvidedReferencePlutusScriptHashesView(
        transaction: Transaction,
        utxos: Utxos
    ): Either[
      TransactionException.BadInputsUTxOException |
          TransactionException.BadReferenceInputsUTxOException,
      View[ScriptHash]
    ] = {
        allProvidedReferencePlutusScriptsView(transaction, utxos).map(_.map(_.scriptHash))
    }

    def allProvidedReferenceNativeScriptsMap(
        transaction: Transaction,
        utxos: Utxos
    ): Either[
      TransactionException.BadInputsUTxOException |
          TransactionException.BadReferenceInputsUTxOException,
      Map[ScriptHash, Script.Native]
    ] = {
        allProvidedReferenceNativeScriptsView(transaction, utxos).map(
          _.map(script => script.scriptHash -> script).toMap
        )
    }

    def allProvidedReferenceNativeScripts(
        transaction: Transaction,
        utxos: Utxos
    ): Either[
      TransactionException.BadInputsUTxOException |
          TransactionException.BadReferenceInputsUTxOException,
      Set[Script.Native]
    ] = {
        allProvidedReferenceNativeScriptsView(transaction, utxos).map(_.toSet)
    }

    def allProvidedReferenceNativeScriptsView(
        transaction: Transaction,
        utxos: Utxos
    ): Either[
      TransactionException.BadInputsUTxOException |
          TransactionException.BadReferenceInputsUTxOException,
      View[Script.Native]
    ] = {
        allProvidedReferenceScriptsView(transaction, utxos).map(_.flatMap {
            case timelock: Script.Native => Some(timelock)
            case _                       => None
        })
    }

    def allProvidedReferenceNativeScriptHashes(
        transaction: Transaction,
        utxos: Utxos
    ): Either[
      TransactionException.BadInputsUTxOException |
          TransactionException.BadReferenceInputsUTxOException,
      Set[ScriptHash]
    ] = {
        allProvidedReferenceNativeScriptHashesView(transaction, utxos).map(_.toSet)
    }

    def allProvidedReferenceNativeScriptHashesView(
        transaction: Transaction,
        utxos: Utxos
    ): Either[
      TransactionException.BadInputsUTxOException |
          TransactionException.BadReferenceInputsUTxOException,
      View[ScriptHash]
    ] = {
        allProvidedReferenceNativeScriptsView(transaction, utxos).map(_.map(_.scriptHash))
    }

    def allProvidedReferenceScriptsView(
        transaction: Transaction,
        utxos: Utxos
    ): Either[
      TransactionException.BadInputsUTxOException |
          TransactionException.BadReferenceInputsUTxOException,
      View[Script]
    ] = {
        for
            allProvidedInputsReferenceScripts <- allProvidedInputsReferenceScripts(
              transaction,
              utxos
            )
            allProvidedReferenceInputsReferenceScripts <-
                allProvidedReferenceInputsReferenceScripts(
                  transaction,
                  utxos
                )
        yield allProvidedInputsReferenceScripts.view ++
            allProvidedReferenceInputsReferenceScripts.view
    }

    /** The reference scripts provided to `transaction` at `protocolVersion`, as
      * `getBabbageScriptsProvided` and, from version 12, `getDijkstraScriptsProvided` in
      * cardano-ledger, without the witnesses.
      *
      * The min fee and the limit on the size of reference scripts do not count the scripts of the
      * created outputs at any version: see [[allProvidedReferenceScriptsNonDistinctSeq]].
      */
    def allProvidedReferenceScriptsView(
        transaction: Transaction,
        utxos: Utxos,
        protocolVersion: MajorProtocolVersion
    ): Either[
      TransactionException.BadInputsUTxOException |
          TransactionException.BadReferenceInputsUTxOException,
      View[Script]
    ] =
        allProvidedReferenceScriptsView(transaction, utxos).map { scripts =>
            if protocolVersion < MajorProtocolVersion.dijkstraPV then scripts
            else scripts ++ createdOutputsReferenceScripts(transaction)
        }

    def allProvidedReferenceScriptHashes(
        transaction: Transaction,
        utxos: Utxos,
        protocolVersion: MajorProtocolVersion
    ): Either[
      TransactionException.BadInputsUTxOException |
          TransactionException.BadReferenceInputsUTxOException,
      Set[ScriptHash]
    ] =
        allProvidedReferenceScriptsView(transaction, utxos, protocolVersion)
            .map(_.map(_.scriptHash).toSet)

    def allProvidedReferenceNativeScripts(
        transaction: Transaction,
        utxos: Utxos,
        protocolVersion: MajorProtocolVersion
    ): Either[
      TransactionException.BadInputsUTxOException |
          TransactionException.BadReferenceInputsUTxOException,
      Set[Script.Native]
    ] =
        allProvidedReferenceScriptsView(transaction, utxos, protocolVersion)
            .map(_.collect { case script: Script.Native => script }.toSet)

    /** The reference scripts of the outputs `transaction` creates, as
      * `getRefScriptsFromCreatedTxOuts` in cardano-ledger. The collateral return is one of them
      * whether or not the output is created: its script is part of the transaction.
      */
    private def createdOutputsReferenceScripts(transaction: Transaction): View[Script] = {
        val body = transaction.body.value
        (body.outputs.view ++ body.collateralReturnOutput).flatMap(_.value.scriptRef).map(_.script)
    }

    def allProvidedInputsReferenceScriptsMap(
        transaction: Transaction,
        utxos: Utxos
    ): Either[TransactionException.BadInputsUTxOException, Map[ScriptHash, Script]] = {
        allProvidedInputsReferenceScripts(transaction, utxos).map(
          _.map(script => script.scriptHash -> script).toMap
        )
    }

    def allProvidedInputsReferenceScripts(
        transaction: Transaction,
        utxos: Utxos
    ): Either[TransactionException.BadInputsUTxOException, Set[Script]] = {
        providedReferenceScripts(
          transaction.id,
          transaction.body.value.inputs.toSet,
          utxos,
          TransactionException.BadInputsUTxOException(_)
        )
    }

    def allProvidedInputsReferenceScriptHashes(
        transaction: Transaction,
        utxos: Utxos
    ): Either[TransactionException.BadInputsUTxOException, Set[ScriptHash]] = {
        allProvidedInputsReferenceScriptHashesView(transaction, utxos).map(_.toSet)
    }

    def allProvidedInputsReferenceScriptHashesView(
        transaction: Transaction,
        utxos: Utxos
    ): Either[TransactionException.BadInputsUTxOException, View[ScriptHash]] = {
        allProvidedInputsReferenceScripts(
          transaction,
          utxos
        ).map(_.view.map(_.scriptHash))
    }

    def allProvidedReferenceInputsReferenceScriptsMap(
        transaction: Transaction,
        utxos: Utxos
    ): Either[TransactionException.BadReferenceInputsUTxOException, Map[ScriptHash, Script]] = {
        allProvidedReferenceInputsReferenceScripts(transaction, utxos).map(
          _.map(script => script.scriptHash -> script).toMap
        )
    }

    def allProvidedReferenceInputsReferenceScripts(
        transaction: Transaction,
        utxos: Utxos
    ): Either[TransactionException.BadReferenceInputsUTxOException, Set[Script]] = {
        providedReferenceScripts(
          transaction.id,
          transaction.body.value.referenceInputs.toSet,
          utxos,
          TransactionException.BadReferenceInputsUTxOException(_)
        )
    }

    def allProvidedReferenceInputsReferenceScriptHashes(
        transaction: Transaction,
        utxos: Utxos
    ): Either[TransactionException.BadReferenceInputsUTxOException, Set[ScriptHash]] = {
        allProvidedReferenceInputsReferenceScriptHashesView(transaction, utxos).map(_.toSet)
    }

    def allProvidedReferenceInputsReferenceScriptHashesView(
        transaction: Transaction,
        utxos: Utxos
    ): Either[TransactionException.BadReferenceInputsUTxOException, View[ScriptHash]] = {
        allProvidedReferenceInputsReferenceScripts(
          transaction,
          utxos
        ).map(_.view.map(_.scriptHash))
    }

    private def providedReferenceScripts[
        ExceptionT <: TransactionException.BadInputsUTxOException |
            TransactionException.BadReferenceInputsUTxOException
    ](
        transactionId: TransactionHash,
        inputs: Set[TransactionInput],
        utxos: Utxos,
        missingUTxOException: TransactionHash => ExceptionT
    ): Either[ExceptionT, Set[Script]] = boundary {
        val result = for
            input <- inputs
            script <- utxos.get(input) match
                case Some(output) => output.scriptRef.map(_.script)
                // This check allows to be an order independent in the sequence of validation rules
                case None => break(Left(missingUTxOException(transactionId)))
        yield script
        Right(result)
    }
}
