package scalus.cardano.node

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.address.{Address, Network, StakeAddress, StakePayload}
import scalus.cardano.ledger.*
import scalus.cardano.ledger.TransactionException.*
import scalus.cardano.ledger.TransactionWitnessSet.given
import scalus.cardano.node.emulator.{ChainConfig, DropReason, TxStatus}
import scalus.cardano.node.stream.ChainPoint
import scalus.cardano.txbuilder.TxBuilder
import scalus.testing.kit.Party.Alice
import scalus.uplc.Term
import scalus.uplc.builtin.{ByteString, Data}

import scala.collection.immutable.SortedMap

/** The transactions that the emulator rejects because the ledger cannot decode them at the protocol
  * version, or because Scalus does not have their rules yet: step 4 of docs/design/plutus4/plan.md.
  */
class DijkstraRejectionsTest extends AnyFunSuite, DijkstraEmulatorFixture {

    private val native = Script.Native(Timelock.AllOf(IndexedSeq.empty))
    private val account =
        RewardAccount(StakeAddress(Network.Mainnet, StakePayload.Stake(Alice.account.stakeKeyHash)))
    private val intervals = SortedMap(account -> AccountBalanceInterval.LowerBound(Coin(0)))
    private val pool = Certificate.PoolRegistration(
      operator = AddrKeyHash.fromHex("0a" * 28),
      vrfKeyHash = VrfKeyHash.fromHex("0b" * 32),
      pledge = Coin.zero,
      cost = Coin.ada(500),
      margin = UnitInterval.zero,
      rewardAccount = account,
      poolOwners = Set.empty,
      relays = IndexedSeq.empty,
      poolMetadata = None,
      blsKey = Some(
        BlsKey(ByteString.fromHex("01" * 192), ByteString.fromHex("02" * 96))
      )
    )

    private def withCertificates(certificates: Certificate*)(body: TransactionBody) =
        body.copy(certificates = TaggedOrderedStrictSet.from(certificates))

    private def undecodable(version: ProtocolVersion, tx: Transaction): Seq[String] =
        failures(version, tx).collect { case e: UndecodableTransactionException =>
            assert(e.protocolVersion == version)
            e.reasons
        }.flatten

    /** As [[undecodable]], for a tx that need not fail. */
    private def undecodableOf(version: ProtocolVersion, tx: Transaction): Seq[String] =
        emulator(version)
            .ledgerFailures(tx)
            .collect { case e: UndecodableTransactionException => e.reasons }
            .flatten

    private def unsupported(version: ProtocolVersion, tx: Transaction): Seq[String] =
        failures(version, tx).collect { case e: UnsupportedFeaturesException =>
            e.features
        }.flatten

    /** The forms that Dijkstra introduced, by a part of their message. */
    private val dijkstraForms: Seq[(String, TransactionBody => TransactionBody)] = Seq(
      "script guard" -> (_.withGuards(
        TaggedOrderedStrictSet.from(Seq(Credential.ScriptHash(native.scriptHash)))
      )),
      "key 24" -> (_.withRequiredTopLevelGuards(SortedMap(stakeKey -> None))),
      "key 25" -> (_.withDirectDeposits(SortedMap(account -> Coin(1)))),
      "key 26" -> (_.withAccountBalanceIntervals(intervals)),
      "key 27" -> (_.withStartingAccountBalanceIntervals(intervals)),
      "BLS key" -> withCertificates(pool)
    )

    for version <- Seq(v11, v12) do
        test(s"a payment is accepted at protocol version ${version.major}") {
            val e = emulator(version)
            val tx = payment(version)
            assert(e.ledgerFailures(tx).isEmpty)
            assert(e.submitSync(tx) == Right(tx.id))
        }

    for (name, form) <- dijkstraForms do
        test(s"$name: undecodable at protocol version 11") {
            val at11 = changed(payment(v11))(form)
            assert(undecodable(v11, at11).exists(_.contains(name)))
            assert(unsupported(v11, at11).isEmpty)
        }

    // DijkstraGuardRulesTest covers the guards at 12
    for (name, form) <- dijkstraForms if !Set("script guard", "key 24")(name) do
        test(s"$name: not supported at protocol version 12") {
            val at12 = changed(payment(v12))(form)
            assert(unsupported(v12, at12).exists(_.contains(name)))
            assert(undecodable(v12, at12).isEmpty)
        }

    test("the emulator reports an unsupported feature by its rule name") {
        val tx = changed(payment(v12))(_.withAccountBalanceIntervals(intervals))
        emulator(v12).submitSync(tx) match
            case Left(error) => assert(error.rule.contains("UnsupportedFeatures"), error)
            case Right(_)    => fail("accepted")
    }

    test("isValid = false is rejected on submission from protocol version 12") {
        val tx = payment(v12).copy(isValid = false)
        assert(undecodable(v12, tx).exists(_.contains("isValid = false")))
        // below it the flag decodes, and a tx without a failing script fails another rule
        assert(undecodable(v11, payment(v11).copy(isValid = false)).isEmpty)
        // a tx of a block can have the flag, so the shared rules do not reject it
        val context = rules.Context.testMainnet()
        val at12 = context.copy(env = context.env.copy(params = params(v12)))
        assert(
          rules.DecodableTransactionValidator.validate(at12, rules.State(), tx) == Right(())
        )
    }

    test(
      "a native script with RequireGuard is undecodable at protocol version 11, wherever it is"
    ) {
        val signature = Timelock.Signature(Alice.addrKeyHash)
        val guard = Timelock.RequireGuard(stakeKey)
        // Alice signs, so every one of them but the last holds without the guard
        val scripts = Seq(
          Timelock.AnyOf(IndexedSeq(signature, guard)),
          Timelock.MOf(1, IndexedSeq(signature, Timelock.AllOf(IndexedSeq(guard)))),
          guard
        )
        def withRef(script: Timelock)(output: Sized[TransactionOutput]) =
            Sized(
              Output(
                output.value.address,
                output.value.value,
                None,
                Some(ScriptRef(Script.Native(script)))
              ): TransactionOutput
            )
        def places(tx: Transaction, script: Timelock): Seq[(String, Transaction)] = {
            val auxiliary = AuxiliaryData.AlonzoFormat(nativeScripts = IndexedSeq(script))
            Seq(
              "a witness" -> tx.withWitness(
                _.copy(nativeScripts =
                    TaggedSortedMap.from[ScriptHash, Script.Native](Seq(Script.Native(script)))
                )
              ),
              "a reference script" -> changed(tx)(b =>
                  b.copy(outputs = withRef(script)(b.outputs.head) +: b.outputs.tail)
              ),
              "a reference script" -> changed(tx)(b =>
                  b.copy(collateralReturnOutput = Some(withRef(script)(b.outputs.head)))
              ),
              "the auxiliary data" -> tx.copy(auxiliaryData = Some(KeepRaw(auxiliary)))
            )
        }
        for
            script <- scripts
            (place, tx) <- places(payment(v11), script)
        do
            assert(
              undecodable(v11, tx).exists(r => r.contains("RequireGuard") && r.contains(place)),
              s"$script in $place"
            )
        // without the guard, or from protocol version 12, the same forms decode
        for (_, tx) <- places(payment(v11), signature) do assert(undecodableOf(v11, tx).isEmpty)
        for (_, tx) <- places(payment(v12), scripts.head) do assert(undecodableOf(v12, tx).isEmpty)
    }

    test("a tx of a block with isValid = false does not return to the mempool at version 12") {
        val failing = Script.PlutusV3(Term.Error().plutusV3.cborByteString)
        val locked = Utxo(
          scriptInput,
          Output(
            Address(Network.Mainnet, Credential.ScriptHash(failing.scriptHash)),
            Value.ada(10),
            DatumOption.Inline(Data.unit)
          )
        )
        def run(version: ProtocolVersion, config: ChainConfig): (Emulator, Transaction) = {
            val context = rules.Context.testMainnet()
            val funds = emulator(version).utxos.filter(_._2.address == alice)
            val e = Emulator.withState(
              EmulatorInitialState.empty.withUtxos(funds + (locked.input -> locked.output)),
              context.copy(env = context.env.copy(params = params(version))),
              config
            )
            val tx = TxBuilder
                .withConstMaxBudgetEvaluator(
                  CardanoInfo.mainnet.copy(protocolParams = params(version))
                )
                .spend(locked, Data.unit, failing)
                .complete(funds, alice)
                .sign(Alice.signer)
                .transaction
                .copy(isValid = false)
            val forged = e.produceBlock(ChainPoint.origin, Seq(tx))
            assert(forged.isRight, forged)
            assert(e.rollback(1).isRight)
            (e, tx)
        }
        for config <- Seq(ChainConfig.manual, ChainConfig.instant) do
            val (e, tx) = run(v12, config)
            assert(e.mempoolTxs.isEmpty)
            assert(e.appliedTxLog.isEmpty)
            e.txStatus(tx.id) match
                case TxStatus.Dropped(DropReason.Invalid(error)) =>
                    assert(error.rule.contains("UndecodableTransaction"), error)
                case other => fail(s"$other")
        // below it the flag decodes, so the tx returns
        val (e, tx) = run(v11, ChainConfig.manual)
        assert(e.mempoolTxs == Seq(tx))
        assert(e.txStatus(tx.id) == TxStatus.Pending)
    }

    test("a stake certificate without a deposit is rejected from protocol version 12") {
        for certificate <- Seq(
              Certificate.RegCert(stakeKey, None),
              Certificate.UnregCert(stakeKey, None)
            )
        do
            val form = withCertificates(certificate)
            assert(
              undecodable(v12, changed(payment(v12))(form)).exists(_.contains("without a deposit"))
            )
            assert(undecodable(v11, changed(payment(v11))(form)).isEmpty)
    }

    test("a V3 script does not run in a tx with a feature its context cannot show") {
        val e = emulator(v12)
        val spend = builder(v12)
            .spend(Utxo(scriptInput, e.utxos(scriptInput)), Data.unit, alwaysOk)
            .complete(e.utxos.filter(_._2.address == alice), alice)
            .sign(Alice.signer)
            .transaction
        assert(e.ledgerFailures(spend).isEmpty)
        val expected = Seq(
          "script guard" -> "GuardScriptHashesNotSupported",
          "key 24" -> "RequiredTopLevelGuardsNotSupported",
          "key 25" -> "DirectDepositsNotSupported",
          "key 26" -> "AccountBalanceIntervalsNotSupported",
          "key 27" -> "StartingAccountBalanceIntervalsNotSupported"
        )
        val forms = dijkstraForms.toMap
        for (name, constructor) <- expected do
            val messages = failures(v12, changed(spend)(forms(name))).collect {
                case CollectErrorsException(_, errors) =>
                    errors.collect { case CollectError.BadTranslation(message) => message }
            }.flatten
            assert(messages.exists(_.startsWith(s"$constructor: ")), s"$name: $messages")
    }
}
