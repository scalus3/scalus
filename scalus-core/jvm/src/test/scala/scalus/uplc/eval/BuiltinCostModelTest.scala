package scalus.uplc.eval

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.ledger.{CardanoInfo, CostModels, Language, MajorProtocolVersion, ProtocolParams}
import scalus.uplc.*
import scalus.uplc.builtin.platform

class BuiltinCostModelTest extends AnyFunSuite:
    test("BuiltinSemanticsVariant follows the Plutus protocol version mapping") {
        assert(
          BuiltinSemanticsVariant.fromProtocolAndPlutusVersion(
            MajorProtocolVersion.plominPV,
            Language.PlutusV3
          ) == BuiltinSemanticsVariant.C
        )
        assert(
          BuiltinSemanticsVariant.fromProtocolAndPlutusVersion(
            MajorProtocolVersion.vanRossemPV,
            Language.PlutusV3
          ) == BuiltinSemanticsVariant.E
        )
        assert(
          BuiltinSemanticsVariant.fromProtocolAndPlutusVersion(
            MajorProtocolVersion.vanRossemPV,
            Language.PlutusV2
          ) == BuiltinSemanticsVariant.D
        )
        // from Dijkstra (PV12): F for PlutusV1 and V2, G for V3 and for V4, which exists only there
        for (language, variant) <- List(
              Language.PlutusV1 -> BuiltinSemanticsVariant.F,
              Language.PlutusV2 -> BuiltinSemanticsVariant.F,
              Language.PlutusV3 -> BuiltinSemanticsVariant.G,
              Language.PlutusV4 -> BuiltinSemanticsVariant.G
            )
        do
            assert(
              BuiltinSemanticsVariant.fromProtocolAndPlutusVersion(
                MajorProtocolVersion.dijkstraPV,
                language
              ) == variant,
              language
            )
        assertThrows[IllegalArgumentException](
          BuiltinSemanticsVariant.fromProtocolAndPlutusVersion(
            MajorProtocolVersion.vanRossemPV,
            Language.PlutusV4
          )
        )
    }

    test("a script runs under the variant of its protocol version and of every later one") {
        import BuiltinSemanticsVariant.*
        def on(pv: MajorProtocolVersion, language: Language) =
            BuiltinSemanticsVariant.fromProtocolAndPlutusVersionOn(pv, language)
        assert(on(MajorProtocolVersion.plominPV, Language.PlutusV3) == Set(C, E, G))
        assert(on(MajorProtocolVersion.vanRossemPV, Language.PlutusV3) == Set(E, G))
        assert(on(MajorProtocolVersion.dijkstraPV, Language.PlutusV3) == Set(G))
        assert(on(MajorProtocolVersion(13), Language.PlutusV3) == Set(G))
        assert(on(MajorProtocolVersion.vasilPV, Language.PlutusV2) == Set(A, B, D, F))
        assert(on(MajorProtocolVersion.changPV, Language.PlutusV1) == Set(B, D, F))
        // before the language exists: from the protocol version that introduces it
        assert(on(MajorProtocolVersion.vanRossemPV, Language.PlutusV4) == Set(G))
        assert(on(MajorProtocolVersion.vasilPV, Language.PlutusV3) == Set(C, E, G))
    }

    test("PlutusV3Params reads the batch 7 parameters after scaleValue, in Plutus's order") {
        val params = PlutusV3Params.fromSeq(1L to 369L)
        assert(params.`scaleValue-memory-arguments-slope` == 350L)
        assert(params.`multiIndexArray-cpu-arguments-c0` == 351L)
        assert(params.`multiIndexArray-memory-arguments-slope` == 355L)
        assert(params.`assetCount-cpu-arguments` == 356L)
        assert(params.`assetCount-memory-arguments` == 357L)
        assert(params.`policies-cpu-arguments-intercept` == 358L)
        assert(params.`keepPolicies-cpu-arguments-intercept` == 362L)
        assert(params.`dropPolicies-cpu-arguments-intercept` == 366L)
        assert(params.`dropPolicies-memory-arguments-slope` == 369L)
    }

    test("a model that predates a builtin prices it out rather than inventing a cost") {
        // Was: the missing van Rossem parameters were filled from the Plutus reference model, so a
        // script could use those builtins at a plausible cost. plutus instead pads with maxBound,
        // which prices them beyond any budget - the node would refuse such a script, so we do too.
        val mainnetV3 =
            CardanoInfo.mainnet.protocolParams.costModels.models(Language.PlutusV3.languageId)
        val legacyCostModels = CostModels(Map(Language.PlutusV3.languageId -> mainnetV3.take(297)))
        val pv11 = MachineParams.fromCostModels(
          legacyCostModels,
          Language.PlutusV3,
          MajorProtocolVersion.vanRossemPV
        )
        val listArgs = Seq(
          CekValue.VCon(Constant.Integer(1)),
          CekValue.VCon(Constant.List(DefaultUni.Integer, List(Constant.Integer(1))))
        )
        assert(pv11.builtinCostModel.dropList.calculateCost(listArgs*).steps == Long.MaxValue)

        // A builtin the model does cover keeps its supplied cost, at either protocol version.
        val plomin = MachineParams.fromCostModels(
          legacyCostModels,
          Language.PlutusV3,
          MajorProtocolVersion.plominPV
        )
        assert(pv11.builtinCostModel.addInteger == plomin.builtinCostModel.addInteger)

        // The current mainnet model supplies every parameter, so nothing is padded and the
        // supplied values match the reference ones the chain enacted.
        val mainnetPv11 =
            MachineParams.defaultParamsFor(Language.PlutusV3, MajorProtocolVersion.vanRossemPV)
        assert(
          mainnetPv11.builtinCostModel.dropList == BuiltinCostModel.vanRossemReferenceE.dropList
        )
    }

    test("PlutusV3Params accepts PV11 350-parameter cost model tail") {
        val params = PlutusV3Params.fromSeq(1L to 350L)
        // 350 enacted on mainnet, and the 19 of batch 7, priced out when the model lacks them
        assert(params.numberOfParams == 369)
        assert(params.`multiIndexArray-cpu-arguments-c0` == Long.MaxValue)
        assert(params.`dropPolicies-memory-arguments-slope` == Long.MaxValue)
        assert(params.`ripemd_160-memory-arguments` == 297L)
        assert(params.`expModInteger-cpu-arguments-coefficient00` == 298L)
        assert(params.`dropList-cpu-arguments-intercept` == 303L)
        assert(params.`bls12_381_G2_multiScalarMul-memory-arguments` == 319L)
        assert(params.`scaleValue-memory-arguments-slope` == 350L)

        val legacyParams = PlutusV3Params.fromSeq(Seq.fill(297)(1L))
        assert(legacyParams.`expModInteger-cpu-arguments-coefficient00` == Long.MaxValue)
    }

    test("PlutusV3 PV11 divideInteger uses above-and-below-diagonal costing") {
        val params = new PlutusV3Params
        params.`divideInteger-cpu-arguments-constant` = 85848L
        params.`divideInteger-cpu-arguments-c00` = 123203L
        params.`divideInteger-cpu-arguments-c01` = 7305L
        params.`divideInteger-cpu-arguments-c02` = -900L
        params.`divideInteger-cpu-arguments-c10` = 1716L
        params.`divideInteger-cpu-arguments-c11` = 960L
        params.`divideInteger-cpu-arguments-c20` = 57L
        params.`divideInteger-cpu-arguments-minimum` = 85848L
        params.`divideInteger-memory-arguments-intercept` = 0L
        params.`divideInteger-memory-arguments-minimum` = 1L
        params.`divideInteger-memory-arguments-slope` = 1L

        val oneWord = CekValue.VCon(Constant.Integer(0))
        val twoWords = CekValue.VCon(Constant.Integer(BigInt(1) << 64))

        val pv10 = BuiltinCostModel
            .fromPlutusParams(params, Language.PlutusV3, BuiltinSemanticsVariant.C)
            .divideInteger
            .calculateCost(oneWord, twoWords)
        val pv11 = BuiltinCostModel
            .fromPlutusParams(params, Language.PlutusV3, BuiltinSemanticsVariant.E)
            .divideInteger
            .calculateCost(oneWord, twoWords)

        assert(pv10.steps == 85848L)
        assert(pv11.steps == 135188L)
        assert(pv11.steps - pv10.steps == 49340L)
        assert(pv11.memory == pv10.memory)
    }

    test("Van Rossem string builtins cost text by UTF-8 byte length") {
        val params = new PlutusV3Params
        params.`appendString-cpu-arguments-intercept` = 0L
        params.`appendString-cpu-arguments-slope` = 1L
        params.`appendString-memory-arguments-intercept` = 0L
        params.`appendString-memory-arguments-slope` = 1L
        params.`equalsString-cpu-arguments-constant` = 999L
        params.`equalsString-cpu-arguments-intercept` = 0L
        params.`equalsString-cpu-arguments-slope` = 1L
        params.`equalsString-memory-arguments` = 1L
        params.`encodeUtf8-cpu-arguments-intercept` = 0L
        params.`encodeUtf8-cpu-arguments-slope` = 1L
        params.`encodeUtf8-memory-arguments-intercept` = 0L
        params.`encodeUtf8-memory-arguments-slope` = 1L

        val text = CekValue.VCon(Constant.String("abcdefgh"))
        val empty = CekValue.VCon(Constant.String(""))

        val pv10Builtins = new CardanoBuiltins(
          BuiltinCostModel.fromPlutusParams(params, Language.PlutusV3, BuiltinSemanticsVariant.C),
          platform,
          BuiltinSemanticsVariant.C
        )
        val pv11Builtins = new CardanoBuiltins(
          BuiltinCostModel.fromPlutusParams(params, Language.PlutusV3, BuiltinSemanticsVariant.E),
          platform,
          BuiltinSemanticsVariant.E
        )

        assert(pv10Builtins.AppendString.costFunction.calculateCost(text, empty).steps == 8L)
        assert(pv11Builtins.AppendString.costFunction.calculateCost(text, empty).steps == 2L)
        assert(pv11Builtins.EqualsString.costFunction.calculateCost(text, text).steps == 2L)
        assert(pv11Builtins.EncodeUtf8.costFunction.calculateCost(text).steps == 2L)

        // and from Dijkstra (PV12), variant G
        val pv12Builtins = new CardanoBuiltins(
          BuiltinCostModel.fromPlutusParams(params, Language.PlutusV3, BuiltinSemanticsVariant.G),
          platform,
          BuiltinSemanticsVariant.G
        )
        assert(pv12Builtins.AppendString.costFunction.calculateCost(text, empty).steps == 2L)
        assert(pv12Builtins.EqualsString.costFunction.calculateCost(text, text).steps == 2L)
        assert(pv12Builtins.EncodeUtf8.costFunction.calculateCost(text).steps == 2L)
    }

    test("variants F and G (Dijkstra, PV12) cost as D and E (van Rossem, PV11)") {
        // plutus gives F and G the cost models of D and E (`ExBudgetingDefaults`), so one set of
        // cost model parameters prices a script the same at both protocol versions
        val costModels = CardanoInfo.mainnet.protocolParams.costModels
        for language <- List(Language.PlutusV1, Language.PlutusV2, Language.PlutusV3) do
            val pv11 =
                MachineParams.fromCostModels(costModels, language, MajorProtocolVersion.vanRossemPV)
            val pv12 =
                MachineParams.fromCostModels(costModels, language, MajorProtocolVersion.dijkstraPV)
            assert(pv12.builtinCostModel == pv11.builtinCostModel, language)
            assert(pv12.machineCosts == pv11.machineCosts, language)
    }

    test("BuiltinCostModel from Cardano Protocol Parameters") {
        val pparams = ProtocolParams.fromCardanoCliJson(
          this.getClass.getResourceAsStream("/protocol-params.json")
        )
        val v1 = pparams.costModels.models(Language.PlutusV1.languageId)
        val v2 = pparams.costModels.models(Language.PlutusV2.languageId)
        val v3 = pparams.costModels.models(Language.PlutusV3.languageId)
        val paramsV1 = PlutusV1Params.fromSeq(v1)
        val paramsV2 = PlutusV2Params.fromSeq(v2)
        val paramsV3 = PlutusV3Params.fromSeq(v3)
        BuiltinCostModel.fromPlutusParams(paramsV1, Language.PlutusV1, BuiltinSemanticsVariant.B)
        BuiltinCostModel.fromPlutusParams(paramsV2, Language.PlutusV2, BuiltinSemanticsVariant.B)
        BuiltinCostModel.fromPlutusParams(paramsV3, Language.PlutusV3, BuiltinSemanticsVariant.C)
        // epoch 642: van Rossem cost models extend PlutusV1/V2 to 332 entries and PlutusV3 to 350
        assert(v1.size == 332)
        assert(v2.size == 332)
        assert(v3.size == 350)
        assert(paramsV3.`expModInteger-cpu-arguments-coefficient00` != 300_000_000L)
    }

    test("BuiltinCostModel from Blockfrost pre-Plomin HF Protocol Parameters epoch 507") {
        val pparams = ProtocolParams.fromBlockfrostJson(
          this.getClass.getResourceAsStream("/blockfrost-params-epoch-507.json")
        )
        val v1 = pparams.costModels.models(Language.PlutusV1.languageId)
        val v2 = pparams.costModels.models(Language.PlutusV2.languageId)
        val v3 = pparams.costModels.models(Language.PlutusV3.languageId)
        val paramsV1 = PlutusV1Params.fromSeq(v1)
        val paramsV2 = PlutusV2Params.fromSeq(v2)
        val paramsV3 = PlutusV3Params.fromSeq(v3)
        BuiltinCostModel.fromPlutusParams(paramsV1, Language.PlutusV1, BuiltinSemanticsVariant.B)
        BuiltinCostModel.fromPlutusParams(paramsV2, Language.PlutusV2, BuiltinSemanticsVariant.B)
        BuiltinCostModel.fromPlutusParams(paramsV3, Language.PlutusV3, BuiltinSemanticsVariant.C)
        assert(v1.size == 166)
        assert(v2.size == 175)
        assert(v3.size == 251)
        assert(paramsV1.`addInteger-cpu-arguments-intercept` == 100788)
        // Not available pre-Plomin: absent parameters are padded with maxBound, so the
        // builtins that need them are priced out rather than given a plausible cost.
        assert(paramsV2.`integerToByteString-cpu-arguments-c0` == Long.MaxValue)
        assert(paramsV2.`byteStringToInteger-cpu-arguments-c0` == Long.MaxValue)
        assert(paramsV3.`andByteString-cpu-arguments-slope1` == Long.MaxValue)
    }

    test("BuiltinCostModel from Blockfrost Plomin HF Protocol Parameters epoch 544") {
        val pparams = ProtocolParams.fromBlockfrostJson(
          this.getClass.getResourceAsStream("/blockfrost-params-epoch-544.json")
        )
        val v1 = pparams.costModels.models(Language.PlutusV1.languageId)
        val v2 = pparams.costModels.models(Language.PlutusV2.languageId)
        val v3 = pparams.costModels.models(Language.PlutusV3.languageId)
        val paramsV1 = PlutusV1Params.fromSeq(v1)
        val paramsV2 = PlutusV2Params.fromSeq(v2)
        val paramsV3 = PlutusV3Params.fromSeq(v3)
        BuiltinCostModel.fromPlutusParams(paramsV1, Language.PlutusV1, BuiltinSemanticsVariant.B)
        BuiltinCostModel.fromPlutusParams(paramsV2, Language.PlutusV2, BuiltinSemanticsVariant.B)
        BuiltinCostModel.fromPlutusParams(paramsV3, Language.PlutusV3, BuiltinSemanticsVariant.C)
        assert(v1.size == 166)
        assert(v2.size == 175)
        assert(v3.size == 297)
        assert(paramsV1.`addInteger-cpu-arguments-intercept` == 100788)
        // for some reason, these values are absent in Blockfrost params
        assert(paramsV2.`integerToByteString-cpu-arguments-c0` == Long.MaxValue)
        assert(paramsV2.`byteStringToInteger-cpu-arguments-c0` == Long.MaxValue)
        assert(paramsV3.`andByteString-cpu-arguments-slope1` == 726)
    }
