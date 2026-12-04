package scalus.bloxbean

import com.bloxbean.cardano.client.plutus.spec.PlutusData
import org.scalatest.funsuite.AnyFunSuite
import scalus.bloxbean.Interop.toScalusData
import scalus.cardano.onchain.plutus.prelude.List as PList
import scalus.uplc.builtin.Data

/** The constructor index across the Cardano Client Lib conversions. CCL holds it as a `long`. */
class InteropConstrIndexTest extends AnyFunSuite {

    private val twoTo64 = BigInt(1) << 64

    test("an index of 2^63 or more read by CCL keeps its value") {
        // tag 102, [2^64 - 1, []]: CCL reads the index as the long -1
        val data = PlutusData.deserialize(scalus.utils.Hex.hexToBytes("d866821bffffffffffffffff80"))
        assert(data.toScalusData == Data.Constr(twoTo64 - 1, PList.Nil))
        // tag 102, [2^63, []]
        val atLongMin =
            PlutusData.deserialize(scalus.utils.Hex.hexToBytes("d866821b800000000000000080"))
        assert(atLongMin.toScalusData == Data.Constr(BigInt(1) << 63, PList.Nil))
    }

    test("an index that fits a long round-trips") {
        for index <- Seq(BigInt(0), BigInt(7), BigInt(128), BigInt(Long.MaxValue)) do
            val constr = Data.Constr(index, PList.Nil)
            assert(Interop.toPlutusData(constr).toScalusData == constr, s"$index")
    }

    test("toPlutusData rejects an index that CCL cannot write") {
        for index <- Seq(BigInt(-1), BigInt(1) << 63, twoTo64 - 1) do
            assertThrows[IllegalArgumentException](
              Interop.toPlutusData(Data.Constr(index, PList.Nil))
            )
    }
}
