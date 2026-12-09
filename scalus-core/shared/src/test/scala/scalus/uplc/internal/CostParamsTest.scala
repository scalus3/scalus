package scalus.uplc.internal

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.ledger.{CostModels, Language, MajorProtocolVersion}
import scalus.uplc.eval.MachineParams

class CostParamsTest extends AnyFunSuite {

    private val cases =
        for
            language <- List(Language.PlutusV1, Language.PlutusV2, Language.PlutusV3)
            pv <- List(7, 9, 10, 11, 12).map(MajorProtocolVersion(_))
            if language != Language.PlutusV3 || pv.version >= 9
        yield (language, pv)

    private def load(language: Language, pv: MajorProtocolVersion, costs: IndexedSeq[Long]) =
        MachineParams.fromCostModels(CostModels(Map(language.ordinal -> costs)), language, pv)

    test("a parameter that the array does not reach is Long.MaxValue") {
        val params = CostParams(Language.PlutusV3, Vector(5L, 6L))
        assert(params("addInteger-cpu-arguments-slope") == 6L)
        assert(params("addInteger-memory-arguments-intercept") == Long.MaxValue)
    }

    test("a parameter that only another language has is absent") {
        val params = CostParams(Language.PlutusV3, Vector.fill(500)(1L))
        assert(CostParamNames.v1.contains("modInteger-memory-arguments-minimum"))
        assert(params("modInteger-memory-arguments-minimum") == Long.MaxValue)
    }

    test("a name that no language has throws, it does not become Long.MaxValue") {
        val params = CostParams(Language.PlutusV3, Vector.fill(500)(1L))
        assertThrows[IllegalArgumentException](params("addInteger-cpu-argument-intercept"))
    }

    test("Plutus V4 has the parameters of Plutus V3") {
        val costs = (0 until 400).map(_.toLong)
        val (v3, v4) = (CostParams(Language.PlutusV3, costs), CostParams(Language.PlutusV4, costs))
        assert(CostParamNames.v3.map(v3(_)) == CostParamNames.v3.map(v4(_)))
    }

    test("no name is in a list twice") {
        for names <- List(CostParamNames.v1, CostParamNames.v2, CostParamNames.v3) do
            assert(names.distinct.size == names.size)
    }

    test("each parameter of each language reaches the machine parameters") {
        // A name that the builder does not read, or reads under another name, changes nothing.
        for (language, pv) <- cases do
            val names = CostParamNames.of(language)
            val costs = names.indices.map(i => i * 7L + 13)
            val base = load(language, pv, costs)
            val unread = names.indices.filter(i =>
                load(language, pv, costs.updated(i, costs(i) + 1)) == base
            )
            assert(unread.map(names).isEmpty, s"$language at protocol version ${pv.version}")
    }
}
