package scalus.uplc

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.ledger.{CostModels, Language, MajorProtocolVersion}
import scalus.uplc.eval.{BuiltinCostModel, CekMachineCosts, MachineParams}
import upickle.default.{read, write}

import scala.annotation.nowarn

// These tests are for the deprecated cost model parameter classes, until their removal.
@nowarn("cat=deprecation")
class PlutusParamsJsonTest extends AnyFunSuite {
    // every parameter V1 and V2 have: 332 enacted on mainnet, and the 19 of batch 7
    private val costs = (1L to PlutusV1Params.numberOfParams.toLong).toVector
    private val v1 = PlutusV1Params.fromSeq(costs)
    private val v2 = PlutusV2Params.fromSeq(costs)

    private def prefixJson(json: String, size: Int): String =
        ujson.write(ujson.Obj.from(ujson.read(json).obj.iterator.take(size)))

    test("V1 reads historical JSON without appended parameters") {
        val decoded = read[PlutusV1Params](prefixJson(v1.toJson, 166))
        assert(PlutusV1Params.toSeq(decoded).take(166) == costs.take(166))
        assert(PlutusV1Params.toSeq(decoded).drop(166).forall(_ == Long.MaxValue))
    }

    test("V2 reads historical JSON without appended parameters") {
        for size <- Seq(175, 185) do
            val decoded = read[PlutusV2Params](prefixJson(v2.toJson, size))
            assert(PlutusV2Params.toSeq(decoded).take(size) == costs.take(size))
            assert(PlutusV2Params.toSeq(decoded).drop(size).forall(_ == Long.MaxValue))
    }

    test("V1 and V2 JSON round trips retain every supplied parameter") {
        assert(PlutusV1Params.toSeq(read[PlutusV1Params](write(v1))) == costs)
        assert(PlutusV2Params.toSeq(read[PlutusV2Params](write(v2))) == costs)
    }

    test("the deprecated classes give the machine parameters of the cost model array") {
        val pv = MajorProtocolVersion.vanRossemPV
        val v3 = PlutusV3Params.fromSeq((1L to PlutusV3Params.numberOfParams.toLong).toVector)
        for (params, language) <- Seq[(PlutusParams, Language)](
              (v1, Language.PlutusV1),
              (v2, Language.PlutusV2),
              (v3, Language.PlutusV3)
            )
        do
            val semvar = BuiltinSemanticsVariant.fromProtocolAndPlutusVersion(pv, language)
            val array = (1L to 369L).toVector
            val expected = MachineParams.fromCostModels(
              CostModels(Map(language.ordinal -> array)),
              language,
              pv
            )
            assert(CekMachineCosts.fromPlutusParams(params) == expected.machineCosts)
            assert(
              BuiltinCostModel.fromPlutusParams(
                params,
                language,
                semvar
              ) == expected.builtinCostModel
            )
    }
}
