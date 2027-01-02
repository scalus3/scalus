package scalus.compat

import scalus.cardano.ledger.*

import scala.deriving.Mirror

/** A caller of `TransactionBody` compiled against scalus 1.5.0, the last release before guards: it
  * reads and writes `requiredSigners` as code written for that release does. `scalusCompatTest`
  * runs it against the classes of this build.
  */
object Scalus150TransactionBodyCaller {
    def requiredSigners(body: TransactionBody): Set[AddrKeyHash] = body.requiredSigners.toSet

    def copyRequiredSigners(body: TransactionBody, signers: Set[AddrKeyHash]): TransactionBody =
        body.copy(requiredSigners = TaggedSortedSet.from(signers))

    def addRequiredSigner(body: TransactionBody, signer: AddrKeyHash): TransactionBody =
        body.copy(requiredSigners = TaggedSortedSet.from(body.requiredSigners.toSet + signer))

    /** `apply` with its defaults, as most code calls it */
    def applyNamed(body: TransactionBody, signers: Set[AddrKeyHash]): TransactionBody =
        TransactionBody(
          inputs = body.inputs,
          outputs = body.outputs,
          fee = body.fee,
          requiredSigners = TaggedSortedSet.from(signers)
        )

    /** `apply` with all 20 arguments */
    def applyAll(body: TransactionBody, signers: Set[AddrKeyHash]): TransactionBody =
        TransactionBody(
          body.inputs,
          body.outputs,
          body.fee,
          body.ttl,
          body.certificates,
          body.withdrawals,
          body.auxiliaryDataHash,
          body.validityStartSlot,
          body.mint,
          body.scriptDataHash,
          body.collateralInputs,
          TaggedSortedSet.from(signers),
          body.networkId,
          body.collateralReturnOutput,
          body.totalCollateral,
          body.referenceInputs,
          body.votingProcedures,
          body.proposalProcedures,
          body.currentTreasuryValue,
          body.donation
        )

    def construct(body: TransactionBody, signers: Set[AddrKeyHash]): TransactionBody =
        new TransactionBody(
          body.inputs,
          body.outputs,
          body.fee,
          body.ttl,
          body.certificates,
          body.withdrawals,
          body.auxiliaryDataHash,
          body.validityStartSlot,
          body.mint,
          body.scriptDataHash,
          body.collateralInputs,
          TaggedSortedSet.from(signers),
          body.networkId,
          body.collateralReturnOutput,
          body.totalCollateral,
          body.referenceInputs,
          body.votingProcedures,
          body.proposalProcedures,
          body.currentTreasuryValue,
          body.donation
        )

    /** A Mirror-based derivation, which builds a body from the 20 fields it knows */
    def fromProduct(body: TransactionBody, signers: Set[AddrKeyHash]): TransactionBody =
        summon[Mirror.ProductOf[TransactionBody]].fromProduct(
          (
            body.inputs,
            body.outputs,
            body.fee,
            body.ttl,
            body.certificates,
            body.withdrawals,
            body.auxiliaryDataHash,
            body.validityStartSlot,
            body.mint,
            body.scriptDataHash,
            body.collateralInputs,
            TaggedSortedSet.from(signers),
            body.networkId,
            body.collateralReturnOutput,
            body.totalCollateral,
            body.referenceInputs,
            body.votingProcedures,
            body.proposalProcedures,
            body.currentTreasuryValue,
            body.donation
          )
        )
}
