package scalus.cardano.node

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.address.{Address, Network}
import scalus.cardano.ledger.*
import scalus.cardano.ledger.TransactionException.*
import scalus.cardano.ledger.TransactionWitnessSet.given
import scalus.cardano.ledger.utils.{AllProvidedReferenceScripts, AllResolvedScripts}
import scalus.cardano.txbuilder.{Datum, ScriptSource, ThreeArgumentPlutusScriptWitness}
import scalus.testing.kit.Party.Alice
import scalus.uplc.{PlutusV1, PlutusV2, Term}
import scalus.uplc.builtin.Data
import scalus.uplc.builtin.Builtins.{blake2b_256, serialiseData}

/** The reference scripts of the outputs a transaction creates, step 4 (c) of
  * docs/design/plutus4/plan.md. The cases follow "Reference scripts in outputs (CIP-0172)" of
  * cardano-ledger (Dijkstra/Imp/UtxowSpec.hs), without those of sub-transactions.
  */
class DijkstraOutputReferenceScriptsTest extends AnyFunSuite, DijkstraEmulatorFixture {

    private type Change = TransactionBody => TransactionBody

    private val holds = Script.Native(Timelock.AllOf(IndexedSeq.empty))
    private val fails = Script.Native(Timelock.AnyOf(IndexedSeq.empty))
    private val alwaysFails = Script.PlutusV3(Term.Error().plutusV3.cborByteString)

    private val lockedInput = Input(genesis, 20)
    private val referenceInput = Input(genesis, 21)

    private def addressOf(script: Script): Address =
        Address(Network.Mainnet, Credential.ScriptHash(script.scriptHash))
    private def lockedBy(script: Script): Utxos =
        Map(lockedInput -> Output(addressOf(script), Value.ada(10)))
    private def carrying(script: Script, value: Value): TransactionOutput =
        Output(alice, value, None, Some(ScriptRef(script)))

    private val spendingLocked: Change = body =>
        val change = body.outputs.last.value
        body.copy(
          inputs = TaggedSortedSet.from(body.inputs.toSet + lockedInput),
          outputs = body.outputs.init :+ Sized(change.withValue(change.value + Value.ada(10)))
        )

    /** The first output, not the change, with `script` as its reference script. */
    private def inOutput(script: Script): Change = body =>
        body.copy(outputs =
            Sized(carrying(script, body.outputs.head.value.value)) +: body.outputs.tail
        )

    /** A collateral return with `script` as its reference script, beside one collateral input of
      * 1000 ada.
      */
    private def inCollateralReturn(script: Script): Change = body =>
        body.copy(
          collateralInputs = TaggedSortedSet.from(Seq(Input(genesis, 4))),
          collateralReturnOutput = Some(Sized(carrying(script, Value.ada(990)))),
          totalCollateral = Some(Coin.ada(10))
        )

    private def names(
        version: ProtocolVersion,
        tx: Transaction,
        utxos: Utxos
    ): Seq[String] = failures(version, tx, utxos).flatMap(TransactionException.ledgerNames)

    private def accepted(tx: Transaction, utxos: Utxos): Unit = {
        val e = emulator(v12, utxos)
        assert(e.ledgerFailures(tx) == Seq.empty)
        assert(e.submitSync(tx) == Right(tx.id))
    }

    /** The two outputs whose reference script a tx can use, by name. */
    private val places: Seq[(String, Script => Change)] =
        Seq("an output" -> inOutput, "the collateral return" -> inCollateralReturn)

    for (place, in) <- places do {
        test(s"a tx can use a native script of $place, from protocol version 12") {
            val utxos = lockedBy(holds)
            def tx(version: ProtocolVersion) =
                changed(payment(version))(spendingLocked.andThen(in(holds)))
            assert(
              names(v12, changed(payment(v12))(spendingLocked), utxos) ==
                  Seq("MissingScriptWitnessesUTXOW")
            )
            accepted(tx(v12), utxos)
            assert(names(v11, tx(v11), utxos) == Seq("MissingScriptWitnessesUTXOW"))
        }

        test(s"a native-script guard can be a script of $place") {
            val guards = TaggedOrderedStrictSet.from(Seq(Credential.ScriptHash(holds.scriptHash)))
            val guarded: Change = _.withGuards(guards)
            assert(
              names(v12, changed(payment(v12))(guarded), Map.empty) ==
                  Seq("MissingScriptWitnessesUTXOW")
            )
            accepted(changed(payment(v12))(guarded.andThen(in(holds))), Map.empty)
        }

        test(s"a native script of $place that fails rejects the tx") {
            val tx = changed(payment(v12))(spendingLocked.andThen(in(fails)))
            assert(names(v12, tx, lockedBy(fails)) == Seq("ScriptWitnessNotValidatingUTXOW"))
        }

        test(s"a script of $place is extraneous in the witnesses") {
            val tx = changed(payment(v12))(spendingLocked.andThen(in(holds)))
                .withWitness(
                  _.copy(nativeScripts =
                      TaggedSortedMap.from[ScriptHash, Script.Native](Seq(holds))
                  )
                )
            val all = failures(v12, tx, lockedBy(holds))
            assert(
              all.flatMap(TransactionException.ledgerNames) == Seq("ExtraneousScriptWitnessesUTXOW")
            )
            assert(all.collect { case e: MissingOrExtraScriptHashesException =>
                e.extraScriptHashes
            } == Seq(Set(holds.scriptHash)))
        }

        for script <- Seq[PlutusScript](
              PlutusV1.alwaysOk.script,
              PlutusV2.alwaysOk.script,
              alwaysOk
            )
        do
            test(s"a tx can use a ${script.language} script of $place, from protocol version 12") {
                val utxos = plutusLocked(script)
                accepted(plutusSpend(v12, script, in(script)), utxos)
                val below = names(v11, plutusSpend(v11, script, in(script)), utxos)
                assert(below.contains("MissingScriptWitnessesUTXOW"), below)
            }

        test(s"a Plutus script of $place that fails is evaluated") {
            val tx = plutusSpend(v12, alwaysOk, in(alwaysFails))
            // the same tx, but the input is locked by the failing script
            assert(names(v12, tx, plutusLocked(alwaysFails)) == Seq("ValidationTagMismatch"))
        }
    }

    test("a script of an output can also be provided by a reference input") {
        val referencing: Change =
            _.copy(referenceInputs = TaggedSortedSet.from(Seq(referenceInput)))
        accepted(
          changed(payment(v12))(spendingLocked.andThen(inOutput(holds)).andThen(referencing)),
          lockedBy(holds) + (referenceInput -> carrying(holds, Value.ada(10)))
        )
    }

    test("the scripts of the outputs are provided from protocol version 12, and cost no fee") {
        val tx = payment(v12).withBody(inOutput(holds).andThen(inCollateralReturn(alwaysOk)))
        val utxos = emulator(v12).utxos
        val both = Set[Script](holds, alwaysOk)
        def provided(version: ProtocolVersion) =
            AllProvidedReferenceScripts
                .allProvidedReferenceScriptsView(tx, utxos, version.toMajor)
                .map(_.toSet)
        assert(provided(v12) == Right(both))
        assert(provided(v11) == Right(Set.empty))
        assert(
          AllProvidedReferenceScripts.allProvidedReferenceScripts(tx, utxos) == Right(Set.empty)
        )
        assert(
          AllResolvedScripts.allResolvedPlutusScriptHashes(tx, utxos, v12.toMajor) ==
              Right(Set(alwaysOk.scriptHash))
        )
        // as txNonDistinctRefScriptsSize: the inputs and the reference inputs only
        assert(
          AllProvidedReferenceScripts.allProvidedReferenceScriptsNonDistinctSeq(tx, utxos) ==
              Right(Seq.empty)
        )
    }

    private val datumHash: DataHash = Hash(blake2b_256(serialiseData(Data.unit)))
    private def plutusLocked(script: PlutusScript): Utxos =
        Map(lockedInput -> Output(addressOf(script), Value.ada(10), DatumOption.Hash(datumHash)))

    /** A tx that spends [[lockedInput]], locked by `script`, with no script in its witnesses. */
    private def plutusSpend(
        version: ProtocolVersion,
        script: PlutusScript,
        change: Change
    ): Transaction = {
        val e = emulator(version, plutusLocked(script))
        val witness = ThreeArgumentPlutusScriptWitness(
          ScriptSource.PlutusScriptValue(script),
          (_: Transaction) => Data.unit,
          Datum.DatumValue(Data.unit)
        )
        val built = builder(version)
            .spend(Utxo(lockedInput, e.utxos(lockedInput)), witness)
            .payTo(alice, Value.ada(5))
            .complete(e.utxos.filter(_._2.address == alice), alice)
            .sign(Alice.signer)
            .transaction
        changed(built)(change).withWitness(
          _.copy(
            plutusV1Scripts = TaggedSortedStrictMap.empty,
            plutusV2Scripts = TaggedSortedStrictMap.empty,
            plutusV3Scripts = TaggedSortedStrictMap.empty
          )
        )
    }
}
