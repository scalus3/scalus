package scalus.testing.integration

import org.scalatest.funsuite.AnyFunSuite
import scalus.uplc.builtin.Builtins.sha3_256
import scalus.cardano.ledger.*
import scalus.examples.htlc.*
import scalus.utils.await

import java.time.Instant
import scala.concurrent.ExecutionContext.Implicits.global

/** Integration tests for HTLC (Hash Time Locked Contracts).
  *
  * These tests run against multiple environments:
  *   - Emulator (default, fast): `sbtn scalusCardanoLedgerIt/testOnly *HtlcIntegrationTest`
  *   - YaciDevKit: `SCALUS_TEST_ENV=yaci sbtn ...`
  *   - Preprod: `SCALUS_TEST_ENV=preprod BLOCKFROST_API_KEY=... WALLET_MNEMONIC_PREPROD=... sbtn
  *     ...`
  *
  * Note: For Emulator environment, each test creates a fresh context to ensure isolation. For
  * Yaci/Blockfrost, a shared context is used since container/connection setup is expensive.
  */
class HtlcIntegrationTest extends AnyFunSuite with IntegrationTest {

    // Test data
    private val validPreimage: Preimage = genByteStringOfN(32).sample.get
    private val wrongPreimage: Preimage = genByteStringOfN(12).sample.get
    private lazy val image: Image = sha3_256(validPreimage)

    // HTLC contract (shared across all tests)
    private lazy val contract = HtlcContract.compiled.withErrorTraces

    // Shared context for non-emulator environments
    private lazy val sharedCtx = createTestContext()

    // Get test context - fresh for emulator, shared for others
    private def ctx: IntegrationTestContext =
        if testEnvName == "emulator" then createTestContext()
        else sharedCtx

    // The timeout of a test that spends after the timeout. The test waits this long.
    private val timeoutSlots = 10L

    // The timeout of a test that spends before the timeout. On a real network the lock
    // transaction takes one block or more, which is 20 seconds on average and can be minutes.
    private val farTimeoutSlots = 1200L

    /** Test helper containing all state for a single test */
    case class TestSetup(
        ctx: IntegrationTestContext,
        txCreator: HtlcTransactions,
        timeout: Instant
    )

    /** @param timeoutSlots
      *   the HTLC timeout, in slots from now
      */
    private def setup(timeoutSlots: Long): TestSetup = {
        val testCtx = ctx
        val txCreator = HtlcTransactions(testCtx.cardanoInfo, contract)
        val timeout = {
            val timeoutSlot = testCtx.currentSlot + timeoutSlots
            Instant.ofEpochMilli(testCtx.cardanoInfo.slotConfig.slotToTime(timeoutSlot))
        }
        TestSetup(testCtx, txCreator, timeout)
    }

    /** Lock funds in HTLC and return the locked UTxO */
    private def lock(s: TestSetup): Utxo = {
        val utxos = s.ctx.provider.findUtxos(s.ctx.alice.address).await().toOption.get

        val lockTx = s.txCreator.lock(
          utxos = utxos,
          value = Value.ada(10),
          sponsor = s.ctx.alice.address,
          committer = s.ctx.alice.addrKeyHash,
          receiver = s.ctx.bob.addrKeyHash,
          image = image,
          timeout = s.timeout,
          signer = s.ctx.alice.signer
        )

        val result = s.ctx.submit(lockTx).await()
        assert(result.isRight, s"Lock transaction failed: $result")

        // Find the UTxO created by our lock transaction. On shared environments (Yaci,
        // Blockfrost) the script address accumulates locked UTxOs from earlier tests with
        // older timeouts, so picking an arbitrary one breaks the timeout-sensitive tests.
        val scriptAddr = contract.address(s.ctx.cardanoInfo.network)
        val scriptUtxos = s.ctx.provider.findUtxos(scriptAddr).await().toOption.get
        val locked = scriptUtxos
            .find { case (input, _) => input.transactionId == lockTx.id }
            .getOrElse(fail(s"Locked UTxO from tx ${lockTx.id.toHex} not found at $scriptAddr"))
        Utxo(locked)
    }

    // ===== Success Tests =====

    test(s"[${testEnvName}] lock HTLC funds") {
        val s = setup(farTimeoutSlots)
        val utxos = s.ctx.provider.findUtxos(s.ctx.alice.address).await().toOption.get

        val lockTx = s.txCreator.lock(
          utxos = utxos,
          value = Value.ada(10),
          sponsor = s.ctx.alice.address,
          committer = s.ctx.alice.addrKeyHash,
          receiver = s.ctx.bob.addrKeyHash,
          image = image,
          timeout = s.timeout,
          signer = s.ctx.alice.signer
        )

        val result = s.ctx.submit(lockTx).await()
        assert(result.isRight, s"Lock failed: $result")
    }

    test(s"[${testEnvName}] receiver reveals preimage before timeout") {
        val s = setup(farTimeoutSlots)
        val lockedUtxo = lock(s)
        val bobUtxos = s.ctx.provider.findUtxos(s.ctx.bob.address).await().toOption.get

        val revealTx = s.txCreator.reveal(
          utxos = bobUtxos,
          lockedUtxo = lockedUtxo,
          payeeAddress = s.ctx.bob.address,
          sponsor = s.ctx.bob.address,
          preimage = validPreimage,
          receiverPkh = s.ctx.bob.addrKeyHash,
          validTo = s.timeout,
          signer = s.ctx.bob.signer
        )

        val result = s.ctx.submit(revealTx).await()
        assert(result.isRight, s"Reveal failed: $result")
    }

    test(s"[${testEnvName}] committer reclaims after timeout") {
        val s = setup(timeoutSlots)
        val lockedUtxo = lock(s)

        // Advance past timeout
        s.ctx.awaitSlots(timeoutSlots + 1).await()

        val aliceUtxos = s.ctx.provider.findUtxos(s.ctx.alice.address).await().toOption.get
        // One slot after the timeout, not the slot of the clock: a real network checks the
        // interval against its latest block, which `awaitSlots` waited for.
        val afterTimeout = s.timeout.plusMillis(s.ctx.cardanoInfo.slotConfig.slotLength)

        val timeoutTx = s.txCreator.timeout(
          utxos = aliceUtxos,
          lockedUtxo = lockedUtxo,
          payeeAddress = s.ctx.alice.address,
          sponsor = s.ctx.alice.address,
          committerPkh = s.ctx.alice.addrKeyHash,
          validFrom = afterTimeout,
          signer = s.ctx.alice.signer
        )

        val result = s.ctx.submit(timeoutTx).await()
        assert(result.isRight, s"Timeout failed: $result")
    }

    // ===== Failure Tests =====

    test(s"[${testEnvName}] receiver fails with wrong preimage") {
        val s = setup(farTimeoutSlots)
        val lockedUtxo = lock(s)
        val bobUtxos = s.ctx.provider.findUtxos(s.ctx.bob.address).await().toOption.get

        buildFails(HtlcValidator.InvalidReceiverPreimage) {
            s.txCreator.reveal(
              utxos = bobUtxos,
              lockedUtxo = lockedUtxo,
              payeeAddress = s.ctx.bob.address,
              sponsor = s.ctx.bob.address,
              preimage = wrongPreimage,
              receiverPkh = s.ctx.bob.addrKeyHash,
              validTo = s.timeout,
              signer = s.ctx.bob.signer
            )
        }
    }

    test(s"[${testEnvName}] receiver fails with wrong receiver") {
        val s = setup(farTimeoutSlots)
        val lockedUtxo = lock(s)
        val eveUtxos = s.ctx.provider.findUtxos(s.ctx.eve.address).await().toOption.get

        buildFails(HtlcValidator.UnsignedReceiverTransaction) {
            s.txCreator.reveal(
              utxos = eveUtxos,
              lockedUtxo = lockedUtxo,
              payeeAddress = s.ctx.eve.address,
              sponsor = s.ctx.eve.address,
              preimage = validPreimage,
              receiverPkh = s.ctx.eve.addrKeyHash,
              validTo = s.timeout,
              signer = s.ctx.eve.signer
            )
        }
    }

    test(s"[${testEnvName}] receiver fails after timeout") {
        val s = setup(timeoutSlots)
        val lockedUtxo = lock(s)

        // Advance past timeout
        s.ctx.awaitSlots(timeoutSlots + 1).await()

        val afterTimeout = Instant.ofEpochMilli(
          s.ctx.cardanoInfo.slotConfig.slotToTime(s.ctx.currentSlot + 1)
        )
        val bobUtxos = s.ctx.provider.findUtxos(s.ctx.bob.address).await().toOption.get

        buildFails(HtlcValidator.InvalidReceiverTimePoint) {
            s.txCreator.reveal(
              utxos = bobUtxos,
              lockedUtxo = lockedUtxo,
              payeeAddress = s.ctx.bob.address,
              sponsor = s.ctx.bob.address,
              preimage = validPreimage,
              receiverPkh = s.ctx.bob.addrKeyHash,
              validTo = afterTimeout,
              signer = s.ctx.bob.signer
            )
        }
    }

    test(s"[${testEnvName}] committer fails with wrong committer") {
        val s = setup(timeoutSlots)
        val lockedUtxo = lock(s)
        s.ctx.awaitSlots(timeoutSlots + 1).await()

        val afterTimeout = Instant.ofEpochMilli(
          s.ctx.cardanoInfo.slotConfig.slotToTime(s.ctx.currentSlot)
        )
        val eveUtxos = s.ctx.provider.findUtxos(s.ctx.eve.address).await().toOption.get

        buildFails(HtlcValidator.UnsignedCommitterTransaction) {
            s.txCreator.timeout(
              utxos = eveUtxos,
              lockedUtxo = lockedUtxo,
              payeeAddress = s.ctx.eve.address,
              sponsor = s.ctx.eve.address,
              committerPkh = s.ctx.eve.addrKeyHash,
              validFrom = afterTimeout,
              signer = s.ctx.eve.signer
            )
        }
    }

    test(s"[${testEnvName}] committer fails before timeout") {
        val s = setup(farTimeoutSlots)
        val lockedUtxo = lock(s)
        // Don't advance time - still before timeout

        val beforeTimeout = Instant.ofEpochMilli(
          s.ctx.cardanoInfo.slotConfig.slotToTime(s.ctx.currentSlot)
        )
        val aliceUtxos = s.ctx.provider.findUtxos(s.ctx.alice.address).await().toOption.get

        buildFails(HtlcValidator.InvalidCommitterTimePoint) {
            s.txCreator.timeout(
              utxos = aliceUtxos,
              lockedUtxo = lockedUtxo,
              payeeAddress = s.ctx.alice.address,
              sponsor = s.ctx.alice.address,
              committerPkh = s.ctx.alice.addrKeyHash,
              validFrom = beforeTimeout,
              signer = s.ctx.alice.signer
            )
        }
    }
}
