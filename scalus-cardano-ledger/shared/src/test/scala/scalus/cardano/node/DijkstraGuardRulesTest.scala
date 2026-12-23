package scalus.cardano.node

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.address.{Address, Network}
import scalus.cardano.ledger.*
import scalus.cardano.ledger.TransactionException.*
import scalus.cardano.ledger.TransactionWitnessSet.given
import scalus.testing.kit.Party.{Alice, Bob}
import scalus.uplc.builtin.Data

import scala.collection.immutable.SortedMap

/** The rules of key-hash and native-script guards, step 4 (b) of docs/design/plutus4/plan.md. The
  * cases follow "RequireGuard native scripts" and "Required top-level guards" of cardano-ledger
  * (Dijkstra/Imp/UtxowSpec.hs), without those of sub-transactions.
  */
class DijkstraGuardRulesTest extends AnyFunSuite, DijkstraEmulatorFixture {

    private val aliceKey: Credential = Credential.KeyHash(Alice.addrKeyHash)
    private val bobKey: Credential = Credential.KeyHash(Bob.addrKeyHash)
    private val holds = Timelock.AllOf(IndexedSeq.empty)
    private val fails = Timelock.AnyOf(IndexedSeq.empty)
    private val datum: Option[Data] = Some(Data.unit)

    private def credential(script: Timelock): Credential =
        Credential.ScriptHash(Script.Native(script).scriptHash)

    /** An output locked by `lock` and one with `script` as its reference script. */
    private val lockedInput = Input(genesis, 20)
    private val referenceInput = Input(genesis, 21)
    private def lockedBy(lock: Timelock): Utxos = Map(
      lockedInput -> Output(Address(Network.Mainnet, credential(lock)), Value.ada(10))
    )
    private def referenceTo(script: Script): Utxos = Map(
      referenceInput -> Output(alice, Value.ada(10), None, Some(ScriptRef(script)))
    )

    private def withGuards(guards: Credential*)(body: TransactionBody): TransactionBody =
        body.withGuards(TaggedOrderedStrictSet.from(guards))

    private def requiring(guards: (Credential, Option[Data])*)(
        body: TransactionBody
    ): TransactionBody = body.withRequiredTopLevelGuards(SortedMap(guards*))

    private def spendingLocked(body: TransactionBody): TransactionBody = {
        val change = body.outputs.last.value
        body.copy(
          inputs = TaggedSortedSet.from(body.inputs.toSet + lockedInput),
          outputs = body.outputs.init :+ Sized(change.withValue(change.value + Value.ada(10)))
        )
    }

    private def referencing(body: TransactionBody): TransactionBody =
        body.copy(referenceInputs = TaggedSortedSet.from(Seq(referenceInput)))

    private def witnessedBy(scripts: Timelock*)(tx: Transaction): Transaction =
        tx.withWitness(
          _.copy(nativeScripts =
              TaggedSortedMap.from[ScriptHash, Script.Native](scripts.map(Script.Native(_)))
          )
        )

    /** A payment at 12 with a change of its body and native scripts in its witnesses. */
    private def tx(scripts: Timelock*)(f: TransactionBody => TransactionBody): Transaction =
        witnessedBy(scripts*)(changed(payment(v12))(f))

    private def names(tx: Transaction, utxos: Utxos = Map.empty): Seq[String] =
        failures(v12, tx, utxos).flatMap(TransactionException.ledgerNames)

    private def accepted(tx: Transaction, utxos: Utxos = Map.empty): Unit = {
        val e = emulator(v12, utxos)
        assert(e.ledgerFailures(tx) == Seq.empty)
        assert(e.submitSync(tx) == Right(tx.id))
    }

    test("an input locked by RequireGuard of a key needs the guard, and the guard its signature") {
        val lock = Timelock.RequireGuard(aliceKey)
        val utxos = lockedBy(lock)
        // Alice signs, but a signature is not a guard
        assert(names(tx(lock)(spendingLocked), utxos) == Seq("ScriptWitnessNotValidatingUTXOW"))
        accepted(tx(lock)(b => withGuards(aliceKey)(spendingLocked(b))), utxos)

        val bobs = Timelock.RequireGuard(bobKey)
        assert(
          names(tx(bobs)(b => withGuards(bobKey)(spendingLocked(b))), lockedBy(bobs)) ==
              Seq("MissingVKeyWitnessesUTXOW")
        )
    }

    test("a native-script guard needs its script, in the witnesses or by reference") {
        val lock = Timelock.RequireGuard(credential(holds))
        val utxos = lockedBy(lock)
        val guarded = withGuards(credential(holds)).compose(spendingLocked)
        val missing = failures(v12, tx(lock)(guarded), utxos)
        assert(
          missing.flatMap(TransactionException.ledgerNames) == Seq("MissingScriptWitnessesUTXOW")
        )
        assert(missing.collect { case e: MissingOrExtraScriptHashesException =>
            e.missingGuardsScriptHashes
        } == Seq(Set(Script.Native(holds).scriptHash)))
        accepted(tx(lock, holds)(guarded), utxos)
        accepted(
          tx(lock)(guarded.andThen(referencing)),
          utxos ++ referenceTo(Script.Native(holds))
        )
    }

    test("a native-script guard that fails rejects the tx") {
        val failing = withGuards(credential(fails))
        assert(names(tx(fails)(failing)) == Seq("ScriptWitnessNotValidatingUTXOW"))
        assert(
          names(tx()(failing.andThen(referencing)), referenceTo(Script.Native(fails))) ==
              Seq("ScriptWitnessNotValidatingUTXOW")
        )
    }

    test("a guard that nothing requires is accepted") {
        accepted(tx()(withGuards(aliceKey)))
        accepted(tx(holds)(withGuards(aliceKey, credential(holds))))
    }

    test("a native-script guard can require another guard") {
        val guard = Timelock.RequireGuard(aliceKey)
        val lock = Timelock.RequireGuard(credential(guard))
        val utxos = lockedBy(lock)
        assert(
          names(
            tx(lock, guard)(b => withGuards(credential(guard))(spendingLocked(b))),
            utxos
          ) == Seq("ScriptWitnessNotValidatingUTXOW")
        )
        accepted(
          tx(lock, guard)(b => withGuards(credential(guard), aliceKey)(spendingLocked(b))),
          utxos
        )
    }

    test("a required top-level guard must be one of the guards") {
        val missing = failures(
          v12,
          tx()(
            requiring(aliceKey -> None, bobKey -> None)
                .andThen(withGuards(aliceKey))
          )
        )
        assert(missing.flatMap(TransactionException.ledgerNames) == Seq("MissingRequiredGuards"))
        assert(missing.collect { case e: MissingRequiredGuardsException =>
            e.missingGuards
        } == Seq(Set(bobKey)))
        accepted(tx()(requiring(aliceKey -> None).andThen(withGuards(aliceKey))))
    }

    test("a required key-hash or native-script guard must not have a datum") {
        val native = credential(holds)
        val both = withGuards(aliceKey, native)
        val malformed = failures(v12, tx(holds)(both.andThen(requiring(aliceKey -> datum))))
        assert(malformed.flatMap(TransactionException.ledgerNames) == Seq("MalformedGuardDatums"))
        assert(malformed.collect { case e: MalformedGuardDatumsException =>
            e.malformedGuards
        } == Seq(Set(aliceKey)))
        assert(
          names(tx(holds)(both.andThen(requiring(native -> datum)))) == Seq("MalformedGuardDatums")
        )
        accepted(tx(holds)(both.andThen(requiring(aliceKey -> None, native -> None))))
    }

    test("a Plutus-script guard is not supported, and its datum and redeemer are checked") {
        val guard: Credential = Credential.ScriptHash(alwaysOk.scriptHash)
        val utxos = referenceTo(alwaysOk)
        def guarded(datum: Option[Data]) =
            tx()(
              referencing.andThen(withGuards(aliceKey, guard)).andThen(requiring(guard -> datum))
            )
        val withDatum = names(guarded(datum), utxos)
        assert(withDatum.contains("UnsupportedFeatures"))
        assert(!withDatum.contains("MalformedGuardDatums"))
        assert(names(guarded(None), utxos).contains("MalformedGuardDatums"))

        // the index of the redeemer counts the key-hash guard before the script
        val redeemers = failures(v12, guarded(datum), utxos).collect {
            case e: ExactSetOfRedeemersException => e
        }
        assert(redeemers.map(_.missingRedeemers) == Seq(Set((RedeemerTag.Guarding, 1))))
        assert(redeemers.map(_.extraRedeemers) == Seq(Set.empty))
    }

    test("a V3 script does not run in a tx with a native-script guard") {
        val e = emulator(v12)
        val spend = builder(v12)
            .spend(Utxo(scriptInput, e.utxos(scriptInput)), Data.unit, alwaysOk)
            .complete(e.utxos.filter(_._2.address == alice), alice)
            .sign(Alice.signer)
            .transaction
        val guarded = witnessedBy(holds)(changed(spend)(withGuards(credential(holds))))
        assert(names(guarded) == Seq("CollectErrors"))
        // a key-hash guard is a signatory of a V3 context
        accepted(changed(spend)(withGuards(aliceKey)))
    }

    test("RequireGuard does not hold below protocol version 12, with the script by reference") {
        val lock = Timelock.RequireGuard(aliceKey)
        val utxos = lockedBy(lock) ++ referenceTo(Script.Native(lock))
        val body = spendingLocked.andThen(referencing).andThen(withGuards(aliceKey))
        accepted(tx()(body), utxos)
        assert(
          failures(v11, changed(payment(v11))(body), utxos)
              .flatMap(TransactionException.ledgerNames) == Seq("ScriptWitnessNotValidatingUTXOW")
        )
    }
}
