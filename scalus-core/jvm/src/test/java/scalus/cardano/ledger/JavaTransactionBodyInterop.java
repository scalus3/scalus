package scalus.cardano.ledger;

import scala.collection.immutable.IndexedSeq;

/** Changes the guards of a transaction body from real Java, for TransactionBodyJvmTest. */
public final class JavaTransactionBodyInterop {
    private JavaTransactionBodyInterop() {}

    /** Changes the guards without passing requiredSigners. */
    public static TransactionBody withGuards(TransactionBody body, IndexedSeq<Credential> guards) {
        return body.withGuards(guards);
    }

    /**
     * Passes every field back with new guards, as Java code calls copy: requiredSigners unchanged,
     * so the guards decide.
     */
    @SuppressWarnings("deprecation")
    public static TransactionBody copyWithGuards(
            TransactionBody body, IndexedSeq<Credential> guards) {
        return body.copy(
                body.inputs(),
                body.outputs(),
                body.fee(),
                body.ttl(),
                body.certificates(),
                body.withdrawals(),
                body.auxiliaryDataHash(),
                body.validityStartSlot(),
                body.mint(),
                body.scriptDataHash(),
                body.collateralInputs(),
                body.requiredSigners(),
                body.networkId(),
                body.collateralReturnOutput(),
                body.totalCollateral(),
                body.referenceInputs(),
                body.votingProcedures(),
                body.proposalProcedures(),
                body.currentTreasuryValue(),
                body.donation(),
                guards);
    }
}
