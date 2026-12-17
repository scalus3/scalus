package scalus.cardano.ledger;

import scala.Option;
import scala.collection.immutable.IndexedSeq;
import scala.collection.immutable.SortedMap;
import scalus.uplc.builtin.Data;

/**
 * Changes the guards and the other fields of protocol version 12 of a transaction body from real
 * Java, for TransactionBodyJvmTest.
 */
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
                guards,
                body.requiredTopLevelGuards(),
                body.directDeposits(),
                body.accountBalanceIntervals(),
                body.startingAccountBalanceIntervals());
    }

    /** The four forms of an interval, through the static forwarders of their cases. */
    public static AccountBalanceInterval[] intervals(Coin lower, Coin upper) {
        return new AccountBalanceInterval[] {
            AccountBalanceInterval.lowerBound(lower),
            AccountBalanceInterval.upperBound(upper),
            AccountBalanceInterval.bothBounds(lower, upper),
            AccountBalanceInterval.exact(lower)
        };
    }

    /** Sets keys 24 to 27 with their `with` methods. */
    public static TransactionBody withKeys24To27(
            TransactionBody body,
            SortedMap<Credential, Option<Data>> requiredTopLevelGuards,
            SortedMap<RewardAccount, Coin> directDeposits,
            SortedMap<RewardAccount, AccountBalanceInterval> accountBalanceIntervals,
            SortedMap<RewardAccount, AccountBalanceInterval> startingAccountBalanceIntervals) {
        return body.withRequiredTopLevelGuards(requiredTopLevelGuards)
                .withDirectDeposits(directDeposits)
                .withAccountBalanceIntervals(accountBalanceIntervals)
                .withStartingAccountBalanceIntervals(startingAccountBalanceIntervals);
    }
}
