package scalus.uplc.internal

import scalus.cardano.ledger.{ExUnits, Language}
import scalus.uplc.BuiltinSemanticsVariant
import scalus.uplc.eval.*
import scalus.uplc.eval.{FourArguments as Four, OneArgument as One, ThreeArguments as Three, TwoArguments as Two}

/** The cost model parameters of one language, read by name.
  *
  * The rule is the one of Plutus, Note [Cost model parameters from the ledger's point of view]: a
  * parameter that the array does not reach is `Long.MaxValue`, and the entries after the last name
  * are ignored. Neither is an error. So a builtin whose parameters are all absent costs more than
  * any budget.
  *
  * A name that no language has is a programming error, and throws.
  */
final class CostParams(language: Language, values: IndexedSeq[Long]) {
    private val index = CostParams.indexOf(language)

    def apply(name: String): Long = {
        val i = index.getOrElse(name, CostParams.Unknown)
        if i >= 0 then if i < values.size then values(i) else Long.MaxValue
        else if i == CostParams.OtherLanguage then Long.MaxValue
        else throw new IllegalArgumentException(s"Unknown cost model parameter: $name")
    }
}

object CostParams {
    private inline val OtherLanguage = -1
    private inline val Unknown = -2

    private val languages = List(Language.PlutusV1, Language.PlutusV2, Language.PlutusV3)

    /** For each language, the position of each name. A name that only another language has is
      * [[OtherLanguage]]: the builder can ask for it, and it is absent.
      */
    private val indexes: Map[Language, Map[String, Int]] = {
        val all = languages.flatMap(CostParamNames.of).map(_ -> OtherLanguage).toMap
        languages.map(l => l -> (all ++ CostParamNames.of(l).zipWithIndex)).toMap
    }

    private def indexOf(language: Language): Map[String, Int] = language match
        case Language.PlutusV4 => indexes(Language.PlutusV3)
        case other             => indexes(other)
}

/** Builds the machine costs and the builtin cost model from the parameters of a language.
  *
  * The names give the numbers, and this code gives the shape of each costing function. The shapes
  * are the ones of `builtinCostModelA.json` to `builtinCostModelE.json` of Plutus.
  */
object CostModelBuilder {

    def machineCosts(p: CostParams): CekMachineCosts = {
        def cost(step: String): ExUnits =
            ExUnits(memory = p(step + "-exBudgetMemory"), steps = p(step + "-exBudgetCPU"))
        CekMachineCosts(
          startupCost = cost("cekStartupCost"),
          varCost = cost("cekVarCost"),
          constCost = cost("cekConstCost"),
          lamCost = cost("cekLamCost"),
          delayCost = cost("cekDelayCost"),
          forceCost = cost("cekForceCost"),
          applyCost = cost("cekApplyCost"),
          builtinCost = cost("cekBuiltinCost"),
          constrCost = cost("cekConstrCost"),
          caseCost = cost("cekCaseCost")
        )
    }

    def builtinCostModel(
        p: CostParams,
        language: Language,
        semvar: BuiltinSemanticsVariant
    ): BuiltinCostModel = {
        import BuiltinSemanticsVariant.*

        // Variants F and G (protocol version 12) cost as D and E: plutus gives them the builtin
        // cost models of D and E (`builtinCostModelVariantD`, `E` in `ExBudgetingDefaults`).
        val costedAs = semvar match
            case F     => D
            case G     => E
            case other => other
        val v3 = language == Language.PlutusV3 || language == Language.PlutusV4
        val supported =
            if v3 then costedAs == C || costedAs == E else costedAs != C && costedAs != E
        if !supported then
            throw new IllegalArgumentException(
              s"Unsupported combination of Plutus version $language and semantics variant $semvar"
            )
        // Protocol version 11 changed three things in the costs of the integer builtins.
        val pv11 = costedAs == D || costedAs == E

        // A key is the name of a parameter, or the common start of the names of one function.
        def cpu(builtin: String): String = builtin + "-cpu-arguments"
        def mem(builtin: String): String = builtin + "-memory-arguments"
        def int(key: String): CostingInteger = CostingInteger(p(key))
        def lin(key: String) =
            OneVariableLinearFunction(int(key + "-intercept"), int(key + "-slope"))
        def lin2(key: String) =
            TwoVariableLinearFunction(
              int(key + "-intercept"),
              int(key + "-slope1"),
              int(key + "-slope2")
            )
        def sub(key: String) = SubtractedSizesLinearFunction(
          intercept = int(key + "-intercept"),
          slope = int(key + "-slope"),
          minimum = int(key + "-minimum")
        )
        def quad(key: String) =
            OneVariableQuadraticFunction(int(key + "-c0"), int(key + "-c1"), int(key + "-c2"))
        def quad2(key: String) = TwoVariableQuadraticFunction(
          minimum = int(key + "-minimum"),
          c00 = int(key + "-c00"),
          c10 = int(key + "-c10"),
          c01 = int(key + "-c01"),
          c20 = int(key + "-c20"),
          c11 = int(key + "-c11"),
          c02 = int(key + "-c02")
        )
        def constantOrLinear(key: String) =
            ConstantOrLinear(int(key + "-constant"), int(key + "-intercept"), int(key + "-slope"))

        // Whole costing functions that many builtins share.
        def const(b: String) = ConstCostingFun(int(cpu(b)), int(mem(b)))
        def linearInX(b: String) =
            DefaultCostingFun(One.LinearInX(lin(cpu(b))), One.LinearInX(lin(mem(b))))
        def hash(b: String) =
            DefaultCostingFun(One.LinearInX(lin(cpu(b))), One.ConstantCost(int(mem(b))))
        def twoLinearInX(b: String) =
            DefaultCostingFun(Two.LinearInX(lin(cpu(b))), Two.ConstantCost(int(mem(b))))
        def compare(b: String) =
            DefaultCostingFun(Two.MinSize(lin(cpu(b))), Two.ConstantCost(int(mem(b))))
        def equalsOnDiagonal(b: String) = DefaultCostingFun(
          Two.LinearOnDiagonal(constantOrLinear(cpu(b))),
          Two.ConstantCost(int(mem(b)))
        )
        def bitwise(b: String) =
            DefaultCostingFun(Three.LinearInYAndZ(lin2(cpu(b))), Three.LinearInMaxYZ(lin(mem(b))))
        def multipliedSizes(b: String) =
            DefaultCostingFun(Two.MultipliedSizes(lin(cpu(b))), Two.MultipliedSizes(lin(mem(b))))

        // The division family. The cpu cost is a constant on one side of the diagonal and a model
        // on the other side. Plutus V3 has a quadratic model, Plutus V1 and V2 a linear one.
        def divisionCpu(b: String, bothSides: Boolean): TwoArguments = {
            val model =
                if v3 then Two.QuadraticInXAndY(quad2(cpu(b) + "-model-arguments"))
                else Two.MultipliedSizes(lin(cpu(b) + "-model-arguments"))
            val cost = ConstantOrTwoArguments(int(cpu(b) + "-constant"), model)
            if bothSides then Two.AboveAndBelowDiagonal(cost) else Two.ConstAboveDiagonal(cost)
        }
        def quotient(b: String, bothSides: Boolean) =
            DefaultCostingFun(divisionCpu(b, bothSides), Two.SubtractedSizes(sub(mem(b))))
        def remainder(b: String, bothSides: Boolean) = DefaultCostingFun(
          divisionCpu(b, bothSides),
          if v3 then Two.LinearInY(lin(mem(b)))
          else if pv11 then Two.LinearInY2(sub(mem(b)))
          else Two.SubtractedSizes(sub(mem(b)))
        )

        BuiltinCostModel(
          addInteger = DefaultCostingFun(
            Two.MaxSize(lin(cpu("addInteger"))),
            Two.MaxSize(lin(mem("addInteger")))
          ),
          subtractInteger = DefaultCostingFun(
            Two.MaxSize(lin(cpu("subtractInteger"))),
            Two.MaxSize(lin(mem("subtractInteger")))
          ),
          multiplyInteger = DefaultCostingFun(
            if costedAs == A then Two.AddedSizes(lin(cpu("multiplyInteger")))
            else Two.MultipliedSizes(lin(cpu("multiplyInteger"))),
            Two.AddedSizes(lin(mem("multiplyInteger")))
          ),
          divideInteger = quotient("divideInteger", bothSides = pv11),
          quotientInteger = quotient("quotientInteger", bothSides = false),
          remainderInteger = remainder("remainderInteger", bothSides = false),
          modInteger = remainder("modInteger", bothSides = pv11),
          equalsInteger = compare("equalsInteger"),
          lessThanInteger = compare("lessThanInteger"),
          lessThanEqualsInteger = compare("lessThanEqualsInteger"),
          appendByteString = DefaultCostingFun(
            Two.AddedSizes(lin(cpu("appendByteString"))),
            Two.AddedSizes(lin(mem("appendByteString")))
          ),
          consByteString = DefaultCostingFun(
            Two.LinearInY(lin(cpu("consByteString"))),
            Two.AddedSizes(lin(mem("consByteString")))
          ),
          sliceByteString = DefaultCostingFun(
            Three.LinearInZ(lin(cpu("sliceByteString"))),
            Three.LinearInZ(lin(mem("sliceByteString")))
          ),
          lengthOfByteString = const("lengthOfByteString"),
          indexByteString = const("indexByteString"),
          equalsByteString = equalsOnDiagonal("equalsByteString"),
          lessThanByteString = compare("lessThanByteString"),
          lessThanEqualsByteString = compare("lessThanEqualsByteString"),
          sha2_256 = hash("sha2_256"),
          sha3_256 = hash("sha3_256"),
          blake2b_256 = hash("blake2b_256"),
          verifyEd25519Signature = DefaultCostingFun(
            if costedAs == A then Three.LinearInZ(lin(cpu("verifyEd25519Signature")))
            else Three.LinearInY(lin(cpu("verifyEd25519Signature"))),
            Three.ConstantCost(int(mem("verifyEd25519Signature")))
          ),
          verifyEcdsaSecp256k1Signature = const("verifyEcdsaSecp256k1Signature"),
          verifySchnorrSecp256k1Signature = DefaultCostingFun(
            Three.LinearInY(lin(cpu("verifySchnorrSecp256k1Signature"))),
            Three.ConstantCost(int(mem("verifySchnorrSecp256k1Signature")))
          ),
          appendString = DefaultCostingFun(
            Two.AddedSizes(lin(cpu("appendString"))),
            Two.AddedSizes(lin(mem("appendString")))
          ),
          equalsString = equalsOnDiagonal("equalsString"),
          encodeUtf8 = linearInX("encodeUtf8"),
          decodeUtf8 = linearInX("decodeUtf8"),
          ifThenElse = const("ifThenElse"),
          chooseUnit = const("chooseUnit"),
          trace = const("trace"),
          fstPair = const("fstPair"),
          sndPair = const("sndPair"),
          chooseList = const("chooseList"),
          mkCons = const("mkCons"),
          headList = const("headList"),
          tailList = const("tailList"),
          nullList = const("nullList"),
          chooseData = const("chooseData"),
          constrData = const("constrData"),
          mapData = const("mapData"),
          listData = const("listData"),
          iData = const("iData"),
          bData = const("bData"),
          unConstrData = const("unConstrData"),
          unMapData = const("unMapData"),
          unListData = const("unListData"),
          unIData = const("unIData"),
          unBData = const("unBData"),
          equalsData = compare("equalsData"),
          mkPairData = const("mkPairData"),
          mkNilData = const("mkNilData"),
          mkNilPairData = const("mkNilPairData"),
          serialiseData = linearInX("serialiseData"),
          blake2b_224 = hash("blake2b_224"),
          keccak_256 = hash("keccak_256"),
          bls12_381_G1_add = const("bls12_381_G1_add"),
          bls12_381_G1_neg = const("bls12_381_G1_neg"),
          bls12_381_G1_scalarMul = twoLinearInX("bls12_381_G1_scalarMul"),
          bls12_381_G1_equal = const("bls12_381_G1_equal"),
          bls12_381_G1_compress = const("bls12_381_G1_compress"),
          bls12_381_G1_uncompress = const("bls12_381_G1_uncompress"),
          bls12_381_G1_hashToGroup = twoLinearInX("bls12_381_G1_hashToGroup"),
          bls12_381_G2_add = const("bls12_381_G2_add"),
          bls12_381_G2_neg = const("bls12_381_G2_neg"),
          bls12_381_G2_scalarMul = twoLinearInX("bls12_381_G2_scalarMul"),
          bls12_381_G2_equal = const("bls12_381_G2_equal"),
          bls12_381_G2_compress = const("bls12_381_G2_compress"),
          bls12_381_G2_uncompress = const("bls12_381_G2_uncompress"),
          bls12_381_G2_hashToGroup = twoLinearInX("bls12_381_G2_hashToGroup"),
          bls12_381_millerLoop = const("bls12_381_millerLoop"),
          bls12_381_mulMlResult = const("bls12_381_mulMlResult"),
          bls12_381_finalVerify = const("bls12_381_finalVerify"),
          bls12_381_G1_multiScalarMul = twoLinearInX("bls12_381_G1_multiScalarMul"),
          bls12_381_G2_multiScalarMul = twoLinearInX("bls12_381_G2_multiScalarMul"),
          integerToByteString = IntegerToByteStringCostingFun(
            Three.QuadraticInZ(quad(cpu("integerToByteString"))),
            Three.LiteralInYOrLinearInZ(lin(mem("integerToByteString")))
          ),
          byteStringToInteger = DefaultCostingFun(
            Two.QuadraticInY(quad(cpu("byteStringToInteger"))),
            Two.LinearInY(lin(mem("byteStringToInteger")))
          ),
          andByteString = bitwise("andByteString"),
          orByteString = bitwise("orByteString"),
          xorByteString = bitwise("xorByteString"),
          complementByteString = linearInX("complementByteString"),
          readBit = const("readBit"),
          writeBits = WriteBitsCostingFun(
            Three.LinearInY(lin(cpu("writeBits"))),
            Three.LinearInX(lin(mem("writeBits")))
          ),
          replicateByte = ReplicateByteCostingFun(
            Two.LinearInX(lin(cpu("replicateByte"))),
            Two.LinearInX(lin(mem("replicateByte")))
          ),
          shiftByteString = ShiftOrRotateByteStringCostingFun(
            Two.LinearInX(lin(cpu("shiftByteString"))),
            Two.LinearInX(lin(mem("shiftByteString")))
          ),
          rotateByteString = ShiftOrRotateByteStringCostingFun(
            Two.LinearInX(lin(cpu("rotateByteString"))),
            Two.LinearInX(lin(mem("rotateByteString")))
          ),
          countSetBits = hash("countSetBits"),
          findFirstSetBit = hash("findFirstSetBit"),
          ripemd_160 = hash("ripemd_160"),
          expModInteger = ExpModIntegerCostingFun(
            Three.ExpModCost(
              ExpModCostingFunction(
                coefficient00 = int(cpu("expModInteger") + "-coefficient00"),
                coefficient11 = int(cpu("expModInteger") + "-coefficient11"),
                coefficient12 = int(cpu("expModInteger") + "-coefficient12")
              )
            ),
            Three.LinearInZ(lin(mem("expModInteger")))
          ),
          dropList = DropListCostingFun(
            Two.LinearInX(lin(cpu("dropList"))),
            Two.ConstantCost(int(mem("dropList")))
          ),
          lengthOfArray = DefaultCostingFun(
            One.ConstantCost(int(cpu("lengthOfArray"))),
            One.ConstantCost(int(mem("lengthOfArray")))
          ),
          listToArray = linearInX("listToArray"),
          indexArray = DefaultCostingFun(
            Two.ConstantCost(int(cpu("indexArray"))),
            Two.ConstantCost(int(mem("indexArray")))
          ),
          insertCoin = DefaultCostingFun(
            Four.LinearInU(lin(cpu("insertCoin"))),
            Four.LinearInU(lin(mem("insertCoin")))
          ),
          lookupCoin = DefaultCostingFun(
            Three.LinearInZ(lin(cpu("lookupCoin"))),
            Three.ConstantCost(int(mem("lookupCoin")))
          ),
          unionValue = DefaultCostingFun(
            Two.WithInteractionInXAndY(
              TwoVariableWithInteractionFunction(
                c00 = int(cpu("unionValue") + "-c00"),
                c10 = int(cpu("unionValue") + "-c10"),
                c01 = int(cpu("unionValue") + "-c01"),
                c11 = int(cpu("unionValue") + "-c11")
              )
            ),
            Two.AddedSizes(lin(mem("unionValue")))
          ),
          valueContains = DefaultCostingFun(
            Two.ConstAboveDiagonal(
              ConstantOrTwoArguments(
                int(cpu("valueContains") + "-constant"),
                Two.LinearInXAndY(lin2(cpu("valueContains") + "-model-arguments"))
              )
            ),
            Two.ConstantCost(int(mem("valueContains")))
          ),
          valueData = linearInX("valueData"),
          unValueData = DefaultCostingFun(
            One.QuadraticInX(quad(cpu("unValueData"))),
            One.LinearInX(lin(mem("unValueData")))
          ),
          scaleValue = DefaultCostingFun(
            Two.LinearInY(lin(cpu("scaleValue"))),
            Two.LinearInY(lin(mem("scaleValue")))
          ),
          multiIndexArray = DefaultCostingFun(
            Two.QuadraticInY(quad(cpu("multiIndexArray"))),
            Two.LinearInY(lin(mem("multiIndexArray")))
          ),
          policies = linearInX("policies"),
          assetCount = DefaultCostingFun(
            One.ConstantCost(int(cpu("assetCount"))),
            One.ConstantCost(int(mem("assetCount")))
          ),
          keepPolicies = multipliedSizes("keepPolicies"),
          dropPolicies = multipliedSizes("dropPolicies")
        )
    }
}
