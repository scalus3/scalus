package scalus.cardano.ledger
package rules

import scala.annotation.tailrec

/** Rejects a tx that the ledger cannot decode at the protocol version of the environment, though
  * the model holds it.
  *
  * The decoders reject these forms, but a tx built in memory does not pass through them:
  *
  *   - from protocol version 12, a stake registration or deregistration without a deposit
  *     (`DijkstraTxCert`: "Certificates without deposits are no longer supported");
  *   - below protocol version 12, the forms that Dijkstra introduced: a script-hash guard, keys 24
  *     to 27 of the body, the BLS key of a pool registration and a `RequireGuard` in a native
  *     script that the tx carries, whether or not the script runs.
  *
  * The `isValid` flag is not checked here: from protocol version 12 only the mempool form of a tx
  * rejects `false`, and a tx of a block can have it. See [[IsValidFlagOnSubmit]].
  */
object DecodableTransactionValidator extends STS.Validator {
    override final type Error = TransactionException.UndecodableTransactionException

    override def validate(context: Context, state: State, event: Event): Result = {
        val protocolVersion = context.env.params.protocolVersion
        val reasons =
            if protocolVersion >= ProtocolVersion.dijkstraPV then
                event.body.value.certificates.toSeq.collect {
                    case Certificate.RegCert(credential, None) =>
                        s"stake registration of $credential without a deposit"
                    case Certificate.UnregCert(credential, None) =>
                        s"stake deregistration of $credential without a deposit"
                }
            else
                guardFeatures(event) ++ UnsupportedFeaturesValidator.unsupportedFeatures(event) ++
                    requireGuards(event)
        if reasons.isEmpty then success
        else
            failure(
              TransactionException.UndecodableTransactionException(
                event.id,
                protocolVersion,
                reasons
              )
            )
    }

    /** The script-hash guards and the required top-level guards of `tx`. */
    private def guardFeatures(tx: Transaction): Seq[String] = {
        val body = tx.body.value
        val scriptGuards = body.guards.toSeq.collect { case Credential.ScriptHash(hash) =>
            s"script guard $hash (key 14)"
        }
        scriptGuards ++
            Option.when(body.requiredTopLevelGuards.nonEmpty)("required top-level guards (key 24)")
    }

    /** The native scripts with a `RequireGuard` that `tx` carries, by the place that holds them. */
    private def requireGuards(tx: Transaction): Seq[String] = {
        val body = tx.body.value
        val witnesses = tx.witnessSet.nativeScripts.toMap.values.map(_.script)
        val references = (body.outputs.view ++ body.collateralReturnOutput)
            .flatMap(_.value.scriptRef)
            .map(_.script)
            .collect { case Script.Native(timelock) => timelock }
        val auxiliary = tx.auxiliaryData.toSeq.flatMap(_.value.getNativeScripts)
        for
            (place, scripts) <- Seq(
              "a witness" -> witnesses,
              "a reference script of an output" -> references,
              "the auxiliary data" -> auxiliary
            )
            script <- scripts
            if hasRequireGuard(List(script))
        yield s"RequireGuard in native script ${script.scriptHash} of $place"
    }

    /** Whether one of `scripts`, or a script inside them, is a `RequireGuard`. The scripts still to
      * visit are on the heap, so the depth of a script does not matter.
      */
    @tailrec
    private def hasRequireGuard(scripts: List[Timelock]): Boolean = scripts match
        case Nil                            => false
        case Timelock.RequireGuard(_) :: _  => true
        case Timelock.AllOf(inner) :: rest  => hasRequireGuard(inner.toList ::: rest)
        case Timelock.AnyOf(inner) :: rest  => hasRequireGuard(inner.toList ::: rest)
        case Timelock.MOf(_, inner) :: rest => hasRequireGuard(inner.toList ::: rest)
        case _ :: rest                      => hasRequireGuard(rest)
}

/** The check of the `isValid` flag that the mempool form of a tx adds, for a tx that enters the
  * mempool of the emulator: on a submit, and when the mempool is rebuilt.
  *
  * It's `decodeDijkstraTopTxInMempool` in cardano-ledger (Dijkstra/Tx.hs): from protocol version 12
  * a submitted tx with `isValid = false` fails to decode, because only the block producer marks a
  * tx invalid. It is not one of [[DefaultValidators]], as those check the txs of a block too.
  */
private[cardano] object IsValidFlagOnSubmit {
    def check(
        tx: Transaction,
        protocolVersion: ProtocolVersion
    ): Either[TransactionException.UndecodableTransactionException, Unit] =
        if tx.isValid || protocolVersion < ProtocolVersion.dijkstraPV then Right(())
        else
            Left(
              TransactionException.UndecodableTransactionException(
                tx.id,
                protocolVersion,
                Seq("isValid = false in a submitted transaction")
              )
            )
}
