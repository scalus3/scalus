package scalus.cardano.node

import io.bullet.borer.Cbor
import org.scalatest.funsuite.AnyFunSuite
import scalus.uplc.builtin.{Builtins, ByteString, Data}
import scalus.cardano.address.{Network, ShelleyAddress, ShelleyDelegationPart, ShelleyPaymentPart}
import scalus.cardano.ledger.*
import scalus.cardano.ledger.rules.Context
import scalus.cardano.txbuilder.{Datum, ScriptSource, ThreeArgumentPlutusScriptWitness, TxBuilder}
import scalus.testing.kit.Party.{Alice, Bob}
import scalus.uplc.PlutusV3

import scala.annotation.nowarn
import scala.collection.immutable.SortedMap

/** The JVM and the JavaScript `Emulator` are two source files claiming to run the same ledger rules
  * over the same state machine. This suite is what makes that claim mechanical: it lives in the
  * shared test source set, so `scalusCardanoLedgerJVM/test` and `scalusCardanoLedgerJS/test` each
  * run it against their own platform's `Emulator`, and a divergence fails one of them.
  *
  * It therefore uses only what both platforms expose:
  *   - no `scalus.utils.await` (JVM-only), so every submission goes through `submitSync` and every
  *     transaction is built with the synchronous `TxBuilder.complete(utxos, sponsor)` overload;
  *   - only the factory arities both companions offer (the JVM one spells them as overloads for
  *     Java, the JavaScript one as default arguments).
  *
  * Every assertion pins a concrete value rather than comparing two emulators to each other, so each
  * platform checks identical facts even though the two runs never meet.
  */
class EmulatorParityTest extends AnyFunSuite {

    given testEnv: CardanoInfo = CardanoInfo.mainnet

    private val genesisHash: TransactionHash =
        TransactionHash.fromByteString(ByteString.fromHex("0" * 64))

    private val alice = Alice.address(Network.Mainnet)
    private val bob = Bob.address(Network.Mainnet)

    private def genesisUtxos(values: Value*): Utxos =
        values.zipWithIndex.map { case (value, index) =>
            Input(genesisHash, index) -> Output(alice, value)
        }.toMap

    /** An emulator over `utxos` with the default rule set - the configuration a caller gets from
      * `Emulator(initialUtxos)` on either platform.
      */
    private def emulatorOver(utxos: Utxos): Emulator = Emulator(initialUtxos = utxos)

    private def payment(utxos: Utxos, amount: Value): Transaction =
        TxBuilder(testEnv)
            .payTo(bob, amount)
            .complete(utxos, alice)
            .sign(Alice.signer)
            .transaction

    /** [[EmulatorBase.getDatum]]'s answer, without `scalus.utils.await` (JVM-only). The emulator
      * answers out of memory with an already-completed `Future`, so its value is there to read.
      */
    private def datumOf(emulator: Emulator, hash: DataHash): Option[Data] =
        emulator
            .getDatum(hash)
            .value
            .getOrElse(fail("the emulator answers synchronously"))
            .get

    private def paymentWithInlineDatum(utxos: Utxos, amount: Value, datum: Data): Transaction =
        TxBuilder(testEnv)
            .payTo(bob, amount, (_: Transaction) => datum)
            .complete(utxos, alice)
            .sign(Alice.signer)
            .transaction

    test("a valid transaction is applied, and the log, index and hash set agree about it") {
        val initialUtxos = genesisUtxos(Value.ada(100))
        val emulator = emulatorOver(initialUtxos)
        emulator.setSlot(42L)

        assert(emulator.appliedTxLog.isEmpty, "the log starts empty")
        assert(emulator.appliedTxIndex.isEmpty, "the index starts empty")
        assert(emulator.appliedTxs.isEmpty, "the hash set starts empty")

        val tx = payment(initialUtxos, Value.ada(10))
        assert(emulator.submitSync(tx) == Right(tx.id))

        val log = emulator.appliedTxLog
        assert(log.size == 1, s"expected exactly one applied transaction, got ${log.size}")
        val applied = log.head
        assert(applied.tx.id == tx.id)
        assert(applied.slot == 42L, "the record carries the slot the emulator was at")
        assert(applied.spent == initialUtxos, "the record resolves the inputs the tx consumed")

        // The three views of the applied set are derived from one another, so they cannot disagree.
        assert(emulator.appliedTxIndex == Map(tx.id -> applied))
        assert(emulator.appliedTxs == Set(tx.id))
        assert(emulator.hasTx(tx.id))
        assert(emulator.getTransaction(tx.id).contains(tx))
        assert(emulator.getAppliedTx(tx.id).contains(applied))
        assert(!emulator.hasTx(genesisHash), "an unknown hash is not applied")
        assert(emulator.getTransaction(genesisHash).isEmpty)

        // The ledger moved: the genesis input is consumed and the tx's own outputs replace it.
        assert(!emulator.utxos.contains(Input(genesisHash, 0)))
        assert(
          emulator.utxos.keySet.forall(_.transactionId == tx.id),
          "every remaining UTxO comes from the applied transaction"
        )
        assert(
          emulator.utxos.values.exists(o => o.address == bob && o.value == Value.ada(10)),
          "Bob was paid exactly 10 ADA"
        )
    }

    test("a double spend is rejected, names the same rule, and leaves the ledger untouched") {
        val initialUtxos = genesisUtxos(Value.ada(100))
        val emulator = emulatorOver(initialUtxos)

        val first = payment(initialUtxos, Value.ada(10))
        // A different amount, so a different transaction id - but built against the same UTxO set,
        // so it spends the very input `first` just consumed.
        val second = payment(initialUtxos, Value.ada(20))
        assert(first.id != second.id, "the two transactions must be distinct")
        assert(
          first.body.value.inputs == second.body.value.inputs,
          "precondition: both spend the same input"
        )

        assert(emulator.submitSync(first) == Right(first.id))
        val utxosAfterFirst = emulator.utxos

        val rejection = emulator.submitSync(second)
        assert(rejection.isLeft, s"the second spend of the same input must be rejected: $rejection")
        val error = rejection.left.getOrElse(fail("expected a Left"))
        assert(
          error.rule == "UtxoNotAvailable",
          s"a rejection names the condition that produced it, got '${error.rule}'"
        )

        // A rejected transaction leaves nothing behind.
        assert(emulator.utxos == utxosAfterFirst, "the UTxO set is unchanged by a rejection")
        assert(emulator.appliedTxs == Set(first.id))
        assert(emulator.appliedTxLog.map(_.txHash) == Seq(first.id))
        assert(emulator.appliedTxIndex.keySet == Set(first.id))
        assert(!emulator.hasTx(second.id))
    }

    test("applying a transaction captures its datums, and clearAppliedTxs keeps them") {
        val initialUtxos = genesisUtxos(Value.ada(100))
        val emulator = emulatorOver(initialUtxos)

        val datum = Data.I(7)
        val tx = paymentWithInlineDatum(initialUtxos, Value.ada(10), datum)
        assert(emulator.submitSync(tx) == Right(tx.id))

        val datumHash = DataHash.fromByteString(datum.dataHash)
        assert(emulator.datums.get(datumHash).contains(datum), "the inline datum is retained")
        assert(emulator.datums == EmulatorBase.extractDatums(tx))

        val utxosBefore = emulator.utxos
        val datumsBefore = emulator.datums

        // clearAppliedTxs is deprecated (emulator-chain spec [DE-5]); this test pins what it does.
        emulator.clearAppliedTxs(): @nowarn("msg=clearAppliedTxs")

        // Bookkeeping is cleared...
        assert(emulator.appliedTxLog.isEmpty)
        assert(emulator.appliedTxIndex.isEmpty)
        assert(emulator.appliedTxs.isEmpty)
        assert(!emulator.hasTx(tx.id))
        assert(emulator.getTransaction(tx.id).isEmpty)
        // ...but the ledger, including the datum store, is not.
        assert(emulator.utxos == utxosBefore, "clearAppliedTxs does not touch the UTxO set")
        assert(emulator.datums == datumsBefore, "clearAppliedTxs does not touch the datum store")
    }

    test("slot control: setSlot and tick move the slot, and stamp the applied record") {
        val initialUtxos = genesisUtxos(Value.ada(100), Value.ada(200))
        val emulator = emulatorOver(initialUtxos)

        assert(emulator.currentSlotSync == 0L, "a fresh emulator starts at the testMainnet slot")
        emulator.setSlot(100L)
        assert(emulator.currentSlotSync == 100L)
        emulator.tick(5L)
        assert(emulator.currentSlotSync == 105L)

        val tx = payment(initialUtxos, Value.ada(10))
        assert(emulator.submitSync(tx) == Right(tx.id))
        assert(emulator.appliedTxLog.head.slot == 105L)

        // Moving the slot preserves the rest of the context, which the emulator reports through
        // `cardanoInfo` - a `Context(...)` rebuild rather than a `copy` would drop it.
        assert(emulator.cardanoInfo.network == Network.Mainnet)
        assert(emulator.evaluatorMode == Context.testMainnet().evaluatorMode)
    }

    test("a snapshot carries the whole state over, and then evolves independently") {
        val initialUtxos = genesisUtxos(Value.ada(100), Value.ada(200))
        val emulator = emulatorOver(initialUtxos)
        emulator.setSlot(11L)
        val first = paymentWithInlineDatum(initialUtxos, Value.ada(10), Data.I(1))
        assert(emulator.submitSync(first) == Right(first.id))

        val copy = emulator.snapshot()

        assert(copy.utxos == emulator.utxos, "the snapshot starts from the same UTxO set")
        assert(copy.certState == emulator.certState)
        assert(copy.datums == emulator.datums)
        assert(copy.appliedTxLog == emulator.appliedTxLog)
        assert(copy.appliedTxIndex == emulator.appliedTxIndex)
        assert(copy.appliedTxs == emulator.appliedTxs)
        assert(copy.currentSlotSync == 11L, "the snapshot keeps the slot")

        // Advancing the original leaves the snapshot where it was.
        emulator.setSlot(99L)
        val second = payment(emulator.utxos, Value.ada(5))
        assert(emulator.submitSync(second) == Right(second.id))

        assert(copy.currentSlotSync == 11L, "the snapshot's slot is its own")
        assert(copy.appliedTxs == Set(first.id), "the snapshot did not see the later transaction")
        assert(emulator.appliedTxs == Set(first.id, second.id))
        assert(copy.utxos != emulator.utxos)
    }

    test("initial state: registered stake credentials show up in the stake distribution") {
        val stakeCredential = Credential.KeyHash(Bob.addrKeyHash)
        val emulator = Emulator.withRegisteredStakeCredentials(
          genesisUtxos(Value.ada(500)),
          Map(stakeCredential -> Coin(1_000_000L))
        )

        val entry = emulator.stakeDistribution
            .find(_.credential == stakeCredential)
            .getOrElse(fail("the pre-registered credential is missing from the distribution"))
        assert(entry.rewards == Coin(1_000_000L))
        assert(entry.pool.isEmpty, "registered, but delegating to no pool")
        assert(emulator.getDelegation(stakeCredential).rewards == Coin(1_000_000L))
        assert(emulator.getDelegation(stakeCredential).poolId.isEmpty)
        assert(
          emulator.certState.dstate.accounts
              .get(stakeCredential)
              .map(_.balance)
              .contains(Coin(1_000_000L)),
          "the reward balance lives in the cert state, not beside it"
        )
    }

    test("addRewards adds to a registered account's balance and nothing else") {
        // spec [SC-10]: an epoch reward payout
        val stakeCredential = Credential.KeyHash(Bob.addrKeyHash)
        val emulator = Emulator.withRegisteredStakeCredentials(
          genesisUtxos(Value.ada(500)),
          Map(stakeCredential -> Coin(1_000_000L))
        )
        val before = emulator.certState.dstate.accounts(stakeCredential)
        emulator.addRewards(stakeCredential, Coin(250L))
        assert(
          emulator.certState.dstate.accounts(stakeCredential) ==
              before.copy(balance = Coin(1_000_250L))
        )

        val unregistered = Credential.KeyHash(Alice.addrKeyHash)
        intercept[IllegalArgumentException](emulator.addRewards(unregistered, Coin(1L)))
        assert(!emulator.certState.dstate.accounts.contains(unregistered))
        intercept[IllegalArgumentException](emulator.addRewards(stakeCredential, Coin(-1L)))
    }

    test("withAddresses funds each address with the same value") {
        val emulator = Emulator.withAddresses(Seq(alice, bob), Value.ada(250))
        assert(emulator.utxos.size == 2)
        assert(emulator.utxos.values.map(_.address).toSet == Set(alice, bob))
        assert(emulator.utxos.values.forall(_.value == Value.ada(250)))
        assert(emulator.appliedTxLog.isEmpty, "seeding is not a transaction")
    }

    test("addUtxo and removeUtxo edit the ledger directly on both platforms") {
        val emulator = emulatorOver(genesisUtxos(Value.ada(100)))
        val added = Input(TransactionHash.fromByteString(ByteString.fromHex("1" * 64)), 7)

        emulator.addUtxo(added, Output(bob, Value.ada(42)))
        assert(emulator.utxos.get(added).map(_.value).contains(Value.ada(42)))
        assert(emulator.appliedTxLog.isEmpty, "a direct edit is not a transaction")

        // Overwrites rather than duplicating.
        emulator.addUtxo(added, Output(bob, Value.ada(43)))
        assert(emulator.utxos.get(added).map(_.value).contains(Value.ada(43)))

        emulator.removeUtxo(added)
        assert(!emulator.utxos.contains(added))
        emulator.removeUtxo(added) // a second removal is a no-op, not a failure
        assert(emulator.utxos.size == 1, "the genesis UTxO is untouched")
    }

    test("a datum held inline by a seeded or added UTxO is one getDatum answers for") {
        val datum = Data.I(77)
        val hash = DataHash.fromByteString(datum.dataHash)
        val scriptUtxo =
            Input(genesisHash, 9) -> Output(bob, Value.ada(5), DatumOption.Inline(datum))

        // Seeded at construction: the datum store is not built from the applied-tx log alone.
        val seeded = emulatorOver(genesisUtxos(Value.ada(100)) + scriptUtxo)
        assert(datumOf(seeded, hash).contains(datum), "a seeded inline datum is indexed")

        // And the same for one added after construction.
        val added = emulatorOver(genesisUtxos(Value.ada(100)))
        assert(datumOf(added, hash).isEmpty, "precondition: the emulator has not seen it yet")
        added.addUtxo(scriptUtxo._1, scriptUtxo._2)
        assert(datumOf(added, hash).contains(datum), "an added inline datum is indexed")

        // Spending the output does not un-see the datum, which is how a node behaves.
        added.removeUtxo(scriptUtxo._1)
        assert(datumOf(added, hash).contains(datum), "the datum store keeps what it has seen")
    }

    test("re-applying a transaction appends to the log while the index keeps one entry") {
        val initialUtxos = genesisUtxos(Value.ada(100))
        val emulator = emulatorOver(initialUtxos)
        val tx = payment(initialUtxos, Value.ada(10))
        assert(emulator.submitSync(tx) == Right(tx.id))

        // Put the consumed input back, which is the only way to get the ledger rules to accept the
        // same transaction twice.
        for (input, output) <- initialUtxos do emulator.addUtxo(input, output)
        assert(emulator.submitSync(tx) == Right(tx.id), "the input is available again")

        assert(emulator.appliedTxLog.size == 2, "the log records one entry per application")
        assert(emulator.appliedTxIndex.size == 1, "the index is keyed by hash")
        assert(emulator.appliedTxs == Set(tx.id))
        assert(
          emulator.appliedTxLog.map(_.txHash).toSet == emulator.appliedTxs,
          "the log and the hash set hold the same hashes, however many times each was applied"
        )
    }

    test("an emulator restored from an applied-tx log rebuilds its index, set and datums") {
        val initialUtxos = genesisUtxos(Value.ada(100))
        val emulator = emulatorOver(initialUtxos)
        val tx = paymentWithInlineDatum(initialUtxos, Value.ada(10), Data.I(3))
        assert(emulator.submitSync(tx) == Right(tx.id))

        // The constructor takes only the log; the index, the hash set and the datum store are all
        // derived from it, so a restored emulator cannot disagree with the one it was built from.
        val restored = Emulator(
          initialUtxos = emulator.utxos,
          initialAppliedTxLog = emulator.appliedTxLog.toVector
        )
        assert(restored.appliedTxIndex == emulator.appliedTxIndex)
        assert(restored.appliedTxs == emulator.appliedTxs)
        assert(restored.datums == emulator.datums)
        assert(restored.getAppliedTx(tx.id).map(_.slot).contains(0L))
    }

    // spec 13.3: the treasury sits in the env, as of the last epoch boundary
    private val epoch: Long = 500
    private val slotInEpoch: SlotNo = testEnv.slotConfig.firstSlotOfEpoch(epoch) + 10

    private def emulatorWithTreasury(treasury: Coin): Emulator = {
        val context = Context.testMainnet(slotInEpoch)
        Emulator(
          initialUtxos = genesisUtxos(Value.ada(100), Value.ada(100), Value.ada(100)),
          initialContext = context.copy(env = context.env.copy(treasury = treasury))
        )
    }

    private def donate(emulator: Emulator, amount: Coin, statedTreasury: Coin): Transaction =
        TxBuilder(testEnv)
            .donateToTreasury(amount)
            .setCurrentTreasuryValue(statedTreasury)
            .complete(emulator.utxos, alice)
            .sign(Alice.signer)
            .transaction

    test("donations within an epoch see the treasury of its start, and the boundary adds them") {
        // spec 13.3 example table, [SC-7], [SC-7a], [SC-7d], [SC-7f]
        val emulator = emulatorWithTreasury(Coin(1000))

        val first = donate(emulator, Coin(5), Coin(1000))
        assert(emulator.submitSync(first) == Right(first.id))
        assert(emulator.treasury == Coin(1000))

        val second = donate(emulator, Coin(7), Coin(1000))
        assert(emulator.submitSync(second) == Right(second.id))
        assert(emulator.treasury == Coin(1000))

        val stale = donate(emulator, Coin(3), Coin(1005))
        assert(emulator.submitSync(stale).left.map(_.rule) == Left("TreasuryValueMismatch"))
        assert(emulator.treasury == Coin(1000))
        assert(emulator.donation == Coin(12))

        emulator.setSlot(testEnv.slotConfig.firstSlotOfEpoch(epoch + 1))
        assert(emulator.treasury == Coin(1012))
        assert(emulator.donation == Coin.zero)
    }

    /** Submits a payment that references one UTxO with a reference script of `size` bytes. */
    private def submitWithRefScript(size: Int): Either[String, TransactionHash] = {
        val script = Script.PlutusV3(ByteString.fromArray(Array.fill(size)(0.toByte)))
        val refUtxo = Utxo(
          Input(genesisHash, 1),
          TransactionOutput(alice, Value.ada(100), None, Some(ScriptRef(script)))
        )
        val utxos = genesisUtxos(Value.ada(100)) + refUtxo.toTuple
        val emulator = emulatorOver(utxos)
        val tx = TxBuilder(testEnv)
            .references(refUtxo)
            .payTo(bob, Value.ada(1))
            .complete(genesisUtxos(Value.ada(100)), alice)
            .sign(Alice.signer)
            .transaction
        emulator.submitSync(tx).left.map(_.rule)
    }

    test("a tx whose reference scripts exceed 200 KiB is rejected") {
        // spec [SC-24]
        assert(submitWithRefScript(200 * 1024).isRight)
        assert(submitWithRefScript(200 * 1024 + 1) == Left("TxRefScriptsSizeTooBig"))
    }

    test("a slot change within an epoch leaves the donations pending") {
        // spec [SC-7a]: only an epoch boundary moves the donations
        val emulator = emulatorWithTreasury(Coin(1000))
        val tx = donate(emulator, Coin(5), Coin(1000))
        assert(emulator.submitSync(tx) == Right(tx.id))

        emulator.tick(100)
        assert(emulator.treasury == Coin(1000))
        assert(emulator.donation == Coin(5))
    }

    test("tick across epoch boundaries moves the donations into the treasury once") {
        // spec [SC-7a], [SC-7f]: every slot advance, not only setSlot. From the second boundary
        // on, each moves only the deltaT of the reward update, ledger-rules spec [RW-12]
        def donated(): Emulator = {
            val emulator = emulatorWithTreasury(Coin(1000))
            val tx = donate(emulator, Coin(5), Coin(1000))
            assert(emulator.submitSync(tx) == Right(tx.id))
            emulator
        }
        val epochLength = testEnv.slotConfig.epochLength
        val stepped = donated()
        stepped.tick(epochLength)
        assert(stepped.treasury == Coin(1005))
        for k <- 2 to 3 do
            val expected = stepped.treasury + stepped.pendingRewards.fold(Coin.zero)(_.deltaT)
            stepped.tick(epochLength)
            assert(stepped.treasury == expected, s"boundary $k")

        val jumped = donated()
        jumped.tick(epochLength * 3)
        assert(jumped.treasury == stepped.treasury)
        assert(jumped.donation == Coin.zero)
    }

    test("a move to an earlier epoch leaves the treasury and the donations as they are") {
        // spec [SC-7a]: only a boundary crossed forwards moves the donations
        val emulator = emulatorWithTreasury(Coin(1000))
        val tx = donate(emulator, Coin(5), Coin(1000))
        assert(emulator.submitSync(tx) == Right(tx.id))

        emulator.setSlot(testEnv.slotConfig.firstSlotOfEpoch(epoch - 1))
        assert(emulator.treasury == Coin(1000))
        assert(emulator.donation == Coin(5))
    }

    test("a donation made after a move back moves into the treasury once, at the next boundary") {
        // spec [SC-7a], [SC-7f]: each boundary crossed forwards moves the donations, then resets
        // them. The genesis ran the boundary of `epoch` already, so going forward to `epoch` runs
        // none, and the donation moves at `epoch + 1`, ledger-rules spec D66
        val emulator = emulatorWithTreasury(Coin(1000))
        emulator.setSlot(testEnv.slotConfig.firstSlotOfEpoch(epoch - 1))
        val tx = donate(emulator, Coin(5), Coin(1000))
        assert(emulator.submitSync(tx) == Right(tx.id))

        emulator.setSlot(testEnv.slotConfig.firstSlotOfEpoch(epoch))
        assert(emulator.treasury == Coin(1000))
        assert(emulator.donation == Coin(5))

        emulator.setSlot(testEnv.slotConfig.firstSlotOfEpoch(epoch + 1))
        assert(emulator.treasury == Coin(1005))
        assert(emulator.donation == Coin.zero)

        // ledger-rules spec [RW-12]: no stake, so the boundary adds only the deltaT computed at
        // `epoch + 1`, not the donation again
        val deltaT = emulator.pendingRewards.fold(Coin.zero)(_.deltaT)
        emulator.setSlot(testEnv.slotConfig.firstSlotOfEpoch(epoch + 2))
        assert(emulator.treasury == Coin(1005) + deltaT)
    }

    test("a snapshot keeps the fees, the donations and the treasury") {
        // spec [SC-7c]: snapshot() used to drop fees and donation
        val emulator = emulatorWithTreasury(Coin(1000))
        val tx = donate(emulator, Coin(5), Coin(1000))
        assert(emulator.submitSync(tx) == Right(tx.id))

        val copy = emulator.snapshot()
        assert(copy.fees == tx.body.value.fee)
        assert(copy.donation == Coin(5))
        assert(copy.treasury == Coin(1000))
    }

    test("an inline datum keeps its original bytes through submit and query") {
        // spec [SC-13], probe 6: d879811a0000000a came back as d8799f0aff
        val probeBytes = ByteString.fromHex("d879811a0000000a").bytes
        val datum = DatumOption.Inline.fromCbor(probeBytes)
        val utxos = genesisUtxos(Value.ada(100))
        val emulator = emulatorOver(utxos)
        val tx = TxBuilder(testEnv)
            .output(TransactionOutput.Babbage(bob, Value.ada(10), Some(datum)))
            .complete(utxos, alice)
            .sign(Alice.signer)
            .transaction
        assert(ByteString.unsafeFromArray(tx.toCbor).toHex.contains("d81848d879811a0000000a"))
        assert(emulator.submitSync(tx) == Right(tx.id))

        val stored = emulator
            .findUtxosSync(UtxoQuery(UtxoSource.FromTransaction(tx.id)))
            .values
            .flatMap(_.datumOption)
        assert(stored.toSeq == Seq(datum), "Inline compares the bytes, spec [SC-13g]")
    }

    test("a native reference script keeps its original bytes through submit and query") {
        // `RequireTimeAfter 10` with the slot in 5 bytes, which re-encodes as 82040a
        val native = Script.Native.fromCbor(
          ByteString.fromHex("82041a0000000a").bytes,
          ProtocolVersion.conwayPV
        )
        val utxos = genesisUtxos(Value.ada(100))
        val emulator = emulatorOver(utxos)
        val built = TxBuilder(testEnv)
            .output(TransactionOutput.Babbage(bob, Value.ada(10), None, Some(ScriptRef(native))))
            .complete(utxos, alice)
            .sign(Alice.signer)
            .transaction
        val tx = Transaction.fromCbor(built.toCbor)
        assert(ByteString.unsafeFromArray(tx.toCbor).toHex.contains("d81849820082041a0000000a"))
        assert(emulator.submitSync(tx) == Right(tx.id))

        val stored = emulator
            .findUtxosSync(UtxoQuery(UtxoSource.FromTransaction(tx.id)))
            .values
            .flatMap(_.scriptRef)
            .map(_.script)
        assert(stored.toSeq == Seq(native), "Native compares the bytes")
    }

    test("getDatum finds a submitted inline datum by the hash of its original bytes") {
        // spec [SC-13j]
        val probeBytes = ByteString.fromHex("d879811a0000000a").bytes
        val datum = DatumOption.Inline.fromCbor(probeBytes)
        val utxos = genesisUtxos(Value.ada(100))
        val emulator = emulatorOver(utxos)
        val tx = TxBuilder(testEnv)
            .output(TransactionOutput.Babbage(bob, Value.ada(10), Some(datum)))
            .complete(utxos, alice)
            .sign(Alice.signer)
            .transaction
        assert(emulator.submitSync(tx) == Right(tx.id))

        val hash = DataHash.fromByteString(
          Builtins.blake2b_256(ByteString.unsafeFromArray(probeBytes))
        )
        assert(datumOf(emulator, hash) == Some(Data.fromCbor(probeBytes)))
        assert(storedBytes(emulator, hash).contains("d879811a0000000a"), "spec [SC-13k]")
    }

    private val probeDatumBytes: Array[Byte] = ByteString.fromHex("d879811a0000000a").bytes

    /** The probe datum with its non-minimal bytes, which re-encode as d8799f0aff. */
    private def probeDatum: KeepRaw[Data] =
        KeepRaw.unsafe(Data.fromCbor(probeDatumBytes), probeDatumBytes)

    private def storedBytes(emulator: Emulator, hash: DataHash): Option[String] =
        emulator.binaryDatums.get(hash).map(d => ByteString.unsafeFromArray(d.raw).toHex)

    test("the datum store keeps the original bytes of a witness datum") {
        // spec [SC-13k]
        val hash = probeDatum.dataHash
        val locked = Input(genesisHash, 1) -> Output(bob, Value.ada(5), DatumOption.Hash(hash))
        val utxos = genesisUtxos(Value.ada(100)) + locked
        // No rules: TxBuilder attaches a datum by its canonical bytes, and the store is under test
        val emulator = Emulator(initialUtxos = utxos, validators = Set.empty)
        val tx = TxBuilder(testEnv)
            .spend(Utxo(locked))
            .payTo(alice, Value.ada(5))
            .complete(utxos, alice)
            .transaction
            .withWitness(
              _.copy(plutusData = KeepRaw(TaggedSortedMap(SortedMap(hash -> probeDatum))))
            )
        assert(emulator.submitSync(tx) == Right(tx.id))

        assert(storedBytes(emulator, hash).contains("d879811a0000000a"))
    }

    test("the datum store keeps the original bytes of an inline datum") {
        // spec [SC-13k]
        val hash = probeDatum.dataHash
        val emulator = emulatorOver(genesisUtxos(Value.ada(100)))
        emulator.addUtxo(
          Input(genesisHash, 9),
          Output(bob, Value.ada(5), DatumOption.Inline.fromBinaryData(probeDatum))
        )

        assert(storedBytes(emulator, hash).contains("d879811a0000000a"))
    }

    test("addDatum stores the given bytes and returns the hash of exactly those bytes") {
        val emulator = emulatorOver(genesisUtxos(Value.ada(100)))
        val expected = DataHash.fromByteString(
          Builtins.blake2b_256(ByteString.unsafeFromArray(probeDatumBytes))
        )

        assert(emulator.addDatum(probeDatum) == expected)
        assert(storedBytes(emulator, expected).contains("d879811a0000000a"))
        assert(datumOf(emulator, expected).contains(Data.fromCbor(probeDatumBytes)))
    }

    test("addDatum of a Data stores its canonical bytes and returns their hash") {
        val emulator = emulatorOver(genesisUtxos(Value.ada(100)))
        val data = Data.fromCbor(probeDatumBytes)
        val canonical = Cbor.encode(data).toByteArray
        val expected = DataHash.fromByteString(
          Builtins.blake2b_256(ByteString.unsafeFromArray(canonical))
        )

        val hash = emulator.addDatum(data)

        assert(hash == expected)
        assert(hash != probeDatum.dataHash, "the probe bytes are not canonical")
        assert(storedBytes(emulator, hash).contains(ByteString.unsafeFromArray(canonical).toHex))
    }

    test("adding the same datum twice leaves the store as one addDatum left it") {
        val emulator = emulatorOver(genesisUtxos(Value.ada(100)))
        val first = emulator.addDatum(probeDatum)
        val afterFirst = emulator.binaryDatums

        assert(emulator.addDatum(probeDatum) == first)
        assert(emulator.binaryDatums == afterFirst)
        assert(storedBytes(emulator, first).contains("d879811a0000000a"))
    }

    test("a hash-datum UTxO added with addUtxo is spendable with the datum addDatum stored") {
        val script = PlutusV3.alwaysOk.script
        val scriptAddress = ShelleyAddress(
          Network.Mainnet,
          ShelleyPaymentPart.Script(script.scriptHash),
          ShelleyDelegationPart.Null
        )
        val datum: Data = Data.I(42)
        val hash = KeepRaw(datum).dataHash
        val locked =
            Input(genesisHash, 9) -> Output(scriptAddress, Value.ada(5), DatumOption.Hash(hash))
        val emulator = emulatorOver(genesisUtxos(Value.ada(100)))
        emulator.addUtxo(locked._1, locked._2)
        emulator.addDatum(datum)

        // the lookup a provider such as Lucid's makes before it attaches the datum
        val found = datumOf(emulator, hash).getOrElse(fail("getDatum must find the added datum"))
        val witness = ThreeArgumentPlutusScriptWitness(
          ScriptSource.PlutusScriptValue(script),
          Data.unit,
          Datum.DatumValue(found)
        )
        val tx = TxBuilder(testEnv)
            .spend(Utxo(locked), witness)
            .payTo(alice, Value.ada(5))
            .complete(emulator.utxos, alice)
            .sign(Alice.signer)
            .transaction

        assert(emulator.submitSync(tx) == Right(tx.id))
    }
}
