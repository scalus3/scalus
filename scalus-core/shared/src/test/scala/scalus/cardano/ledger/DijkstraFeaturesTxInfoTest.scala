package scalus.cardano.ledger

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.address.*
import scalus.uplc.builtin.ByteString

import scala.collection.immutable.SortedMap

/** The V1, V2 and V3 TxInfo of a tx with the body fields of protocol version 12:
  * `guardDijkstraFeaturesForPlutusV1toV3` in cardano-ledger (Dijkstra/TxInfo.hs).
  */
class DijkstraFeaturesTxInfoTest extends AnyFunSuite {

    private val keyA = AddrKeyHash.fromHex("0a" * 28)
    private val keyB = AddrKeyHash.fromHex("0b" * 28)
    private val script = ScriptHash.fromHex("05" * 28)
    private val account =
        RewardAccount(StakeAddress(Network.Mainnet, StakePayload.Stake(Hash(keyA))))

    private val input =
        TransactionInput(TransactionHash.fromByteString(ByteString.fromHex("01" * 32)), 0)
    private val utxos: Utxos = Map(
      input -> TransactionOutput(
        ShelleyAddress(Network.Mainnet, ShelleyPaymentPart.Key(keyA), ShelleyDelegationPart.Null),
        Value.ada(10)
      )
    )
    private val plain = TransactionBody(TaggedSortedSet(input), IndexedSeq.empty, Coin.zero)

    private def guards(credentials: Credential*) = plain.withGuards(
      TaggedOrderedStrictSet.from(credentials)
    )

    private val directDeposits = plain.withDirectDeposits(SortedMap(account -> Coin(1)))
    private val intervals = SortedMap(account -> AccountBalanceInterval.Exact(Coin(1)))

    private val translations: Seq[(String, TransactionBody => Any)] = {
        val pv = MajorProtocolVersion.dijkstraPV
        val slots = SlotConfig.mainnet
        import LedgerToPlutusTranslation.*
        Seq(
          "V1" -> (b => getTxInfoV1(Transaction(b), utxos, slots, pv)),
          "V2" -> (b => getTxInfoV2(Transaction(b), utxos, slots, pv)),
          "V3" -> (b => getTxInfoV3(Transaction(b), utxos, slots, pv))
        )
    }

    private val rejected = Seq(
      "DirectDepositsNotSupported" -> directDeposits,
      "AccountBalanceIntervalsNotSupported" -> plain.withAccountBalanceIntervals(intervals),
      "StartingAccountBalanceIntervalsNotSupported" ->
          plain.withStartingAccountBalanceIntervals(intervals),
      "RequiredTopLevelGuardsNotSupported" ->
          plain.withRequiredTopLevelGuards(SortedMap(Credential.KeyHash(keyA) -> None)),
      "GuardScriptHashesNotSupported" ->
          guards(Credential.KeyHash(keyA), Credential.ScriptHash(script))
    )

    for (version, translate) <- translations; (constructor, body) <- rejected do
        test(s"the $version TxInfo fails with $constructor") {
            val error = intercept[IllegalArgumentException](translate(body))
            assert(error.getMessage.startsWith(s"$constructor: "), error.getMessage)
        }

    test("the first failure is the one of the ledger's order") {
        val all = directDeposits.copy(
          accountBalanceIntervals = intervals,
          startingAccountBalanceIntervals = intervals,
          requiredTopLevelGuards = SortedMap(Credential.KeyHash(keyA) -> None),
          guards = TaggedOrderedStrictSet.from(Seq(Credential.ScriptHash(script)))
        )
        // each step drops the field that failed
        val steps = Seq[(String, TransactionBody => TransactionBody)](
          "DirectDepositsNotSupported" -> (_.copy(directDeposits = SortedMap.empty)),
          "AccountBalanceIntervalsNotSupported" ->
              (_.copy(accountBalanceIntervals = SortedMap.empty)),
          "StartingAccountBalanceIntervalsNotSupported" ->
              (_.copy(startingAccountBalanceIntervals = SortedMap.empty)),
          "RequiredTopLevelGuardsNotSupported" ->
              (_.copy(requiredTopLevelGuards = SortedMap.empty)),
          "GuardScriptHashesNotSupported" -> identity
        )
        for (version, translate) <- translations do
            steps.foldLeft(all) { case (body, (constructor, drop)) =>
                val error = intercept[IllegalArgumentException](translate(body))
                assert(error.getMessage.startsWith(s"$constructor: "), s"$version: $error")
                drop(body)
            }
    }

    test("key-hash guards are the signatories, sorted") {
        val body = guards(Credential.KeyHash(keyB), Credential.KeyHash(keyA))
        val info = LedgerToPlutusTranslation.getTxInfoV3(
          Transaction(body),
          utxos,
          SlotConfig.mainnet,
          MajorProtocolVersion.dijkstraPV
        )
        assert(info.signatories.asScala.map(_.hash) == Seq(keyA, keyB))
    }
}
