package scalus.cardano.ledger
package rules

/** Rejects a tx that the ledger cannot decode at the protocol version of the environment, though
  * the model holds it.
  *
  * The decoders reject these forms, but a tx built in memory does not pass through them:
  *
  *   - from protocol version 12, a stake registration or deregistration without a deposit
  *     (`DijkstraTxCert`: "Certificates without deposits are no longer supported");
  *   - below protocol version 12, the forms that Dijkstra introduced: a script-hash guard, keys 24
  *     to 27 of the body and the BLS key of a pool registration.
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
            else UnsupportedFeaturesValidator.dijkstraFeatures(event)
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
}

/** The check of the `isValid` flag that the mempool form of a tx adds, for a tx submitted to the
  * emulator.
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
