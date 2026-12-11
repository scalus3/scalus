package scalus.testing.integration

import scalus.cardano.ledger.{CardanoInfo, SlotNo, Transaction, TransactionHash}
import scalus.cardano.node.{BlockchainProvider, BlockfrostProvider, SubmitError}

import scala.concurrent.{ExecutionContext, Future}

/** Integration test context for real Cardano networks via Blockfrost.
  *
  * Uses system time for slot calculation and Thread.sleep for time advancement. `submit` returns
  * after a block contains the transaction, or with an error after 5 minutes.
  *
  * @param cardanoInfo
  *   Cardano network information
  * @param provider
  *   BlockfrostProvider connected to Preprod or Mainnet
  * @param parties
  *   Available test parties (derived from wallet mnemonic)
  * @param envName
  *   Environment name ("Preprod" or "Mainnet")
  */
class BlockfrostTestContext(
    val cardanoInfo: CardanoInfo,
    val provider: BlockchainProvider,
    val parties: IndexedSeq[TestParty],
    val envName: String
) extends IntegrationTestContext {

    override def currentSlot: SlotNo =
        cardanoInfo.slotConfig.timeToSlot(System.currentTimeMillis())

    /** Waits `n` slots, then waits until the latest block is at that slot or later.
      *
      * The host checks a validity interval against the slot of its latest block, which is some
      * seconds behind the clock.
      */
    override def awaitSlots(n: Long)(using ExecutionContext): Future[Unit] = {
        val target = currentSlot + n
        Future {
            // Real network slot length (typically 1 second)
            Thread.sleep(n * cardanoInfo.slotConfig.slotLength)
        }.flatMap(_ => awaitBlockAt(target, BlockfrostTestContext.confirmationAttempts))
    }

    private def awaitBlockAt(slot: SlotNo, attemptsLeft: Int)(using
        ExecutionContext
    ): Future[Unit] = provider match
        case blockfrost: BlockfrostProvider =>
            blockfrost.fetchLatestBlock.flatMap { block =>
                if block.slot.exists(_ >= slot) then Future.unit
                else if attemptsLeft <= 1 then
                    Future.failed(IllegalStateException(s"No block at slot $slot or later"))
                else
                    Future(Thread.sleep(BlockfrostTestContext.confirmationDelayMs))
                        .flatMap(_ => awaitBlockAt(slot, attemptsLeft - 1))
            }
        case _ => Future.unit

    override def submit(
        tx: Transaction
    )(using ExecutionContext): Future[Either[SubmitError, TransactionHash]] = {
        // A fixed wait is not enough: the time between two blocks has no upper limit. The next
        // transaction of the test then spends an input that the host still shows as unspent.
        provider.submitAndPoll(
          tx,
          BlockfrostTestContext.confirmationAttempts,
          BlockfrostTestContext.confirmationDelayMs
        )
    }
}

object BlockfrostTestContext {
    // 100 attempts, 3 seconds apart: 5 minutes.
    private val confirmationAttempts = 100
    private val confirmationDelayMs = 3000L
}
