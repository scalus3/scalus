package scalus.bloxbean

import com.bloxbean.cardano.client.transaction.spec.{Transaction, TransactionBody}
import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.ledger.SlotConfig
import scalus.uplc.builtin.Data.toData
import scalus.utils.Hex

import java.math.BigInteger

/** The ledger's V3 TxInfo maps a zero donation to `Nothing` (Conway/TxInfo.hs:539-542). The
  * Bloxbean translator must give the same Data as `LedgerToPlutusTranslation`.
  */
class InteropTreasuryDonationTest extends AnyFunSuite {
    for (donation, expected) <- Seq(
          None -> "d87a80",
          Some(BigInteger.ZERO) -> "d87a80",
          Some(BigInteger.ONE) -> "d8799f01ff"
        )
    do
        test(s"V3 treasuryDonation Data for donation $donation is $expected") {
            val builder = TransactionBody.builder().fee(BigInteger.ZERO)
            donation.foreach(builder.donation)
            val tx = Transaction.builder().body(builder.build()).build()
            val info =
                Interop.getTxInfoV3(tx, "00" * 32, Seq.empty, Map.empty, SlotConfig.mainnet, 9)
            assert(Hex.bytesToHex(info.treasuryDonation.toData.toCbor) == expected)
        }
}
