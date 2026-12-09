package scalus.uplc.eval

import scalus.cardano.ledger.Language
import scalus.uplc.internal.{CostModelBuilder, CostParams}
import scalus.uplc.{BuiltinSemanticsVariant, PlutusParams}
import scalus.utils.Macros
import upickle.default.*

case class BuiltinCostModel(
    // Integers
    addInteger: DefaultCostingFun[TwoArguments],
    subtractInteger: DefaultCostingFun[TwoArguments],
    multiplyInteger: DefaultCostingFun[TwoArguments],
    divideInteger: DefaultCostingFun[TwoArguments],
    quotientInteger: DefaultCostingFun[TwoArguments],
    remainderInteger: DefaultCostingFun[TwoArguments],
    modInteger: DefaultCostingFun[TwoArguments],
    equalsInteger: DefaultCostingFun[TwoArguments],
    lessThanInteger: DefaultCostingFun[TwoArguments],
    lessThanEqualsInteger: DefaultCostingFun[TwoArguments],
    // Bytestrings
    appendByteString: DefaultCostingFun[TwoArguments],
    consByteString: DefaultCostingFun[TwoArguments],
    sliceByteString: DefaultCostingFun[ThreeArguments],
    lengthOfByteString: ConstCostingFun,
    indexByteString: ConstCostingFun,
    equalsByteString: DefaultCostingFun[TwoArguments],
    lessThanByteString: DefaultCostingFun[TwoArguments],
    lessThanEqualsByteString: DefaultCostingFun[TwoArguments],
    // // Cryptography and hashes
    sha2_256: DefaultCostingFun[OneArgument],
    sha3_256: DefaultCostingFun[OneArgument],
    blake2b_256: DefaultCostingFun[OneArgument],
    verifyEd25519Signature: DefaultCostingFun[ThreeArguments],
    verifyEcdsaSecp256k1Signature: ConstCostingFun,
    verifySchnorrSecp256k1Signature: DefaultCostingFun[ThreeArguments],
    // Strings
    appendString: DefaultCostingFun[TwoArguments],
    equalsString: DefaultCostingFun[TwoArguments],
    encodeUtf8: DefaultCostingFun[OneArgument],
    decodeUtf8: DefaultCostingFun[OneArgument],
    // Bool
    // ifThenElse: DefaultCostingFun[ThreeArguments],
    ifThenElse: ConstCostingFun,
    // Unit
    chooseUnit: ConstCostingFun,
    // Tracing
    trace: ConstCostingFun,
    // Pairs
    fstPair: ConstCostingFun,
    sndPair: ConstCostingFun,
    // Lists
    chooseList: ConstCostingFun,
    mkCons: ConstCostingFun,
    headList: ConstCostingFun,
    tailList: ConstCostingFun,
    nullList: ConstCostingFun,
    // Data
    chooseData: ConstCostingFun,
    constrData: ConstCostingFun,
    mapData: ConstCostingFun,
    listData: ConstCostingFun,
    iData: ConstCostingFun,
    bData: ConstCostingFun,
    unConstrData: ConstCostingFun,
    unMapData: ConstCostingFun,
    unListData: ConstCostingFun,
    unIData: ConstCostingFun,
    unBData: ConstCostingFun,
    equalsData: DefaultCostingFun[TwoArguments],
    // Misc constructors
    mkPairData: ConstCostingFun,
    mkNilData: ConstCostingFun,
    mkNilPairData: ConstCostingFun,
    serialiseData: DefaultCostingFun[OneArgument],
    blake2b_224: DefaultCostingFun[OneArgument],
    keccak_256: DefaultCostingFun[OneArgument],
    // BLS
    bls12_381_G1_add: ConstCostingFun,
    bls12_381_G1_neg: ConstCostingFun,
    bls12_381_G1_scalarMul: DefaultCostingFun[TwoArguments],
    bls12_381_G1_equal: ConstCostingFun,
    bls12_381_G1_compress: ConstCostingFun,
    bls12_381_G1_uncompress: ConstCostingFun,
    bls12_381_G1_hashToGroup: DefaultCostingFun[TwoArguments],
    bls12_381_G2_add: ConstCostingFun,
    bls12_381_G2_neg: ConstCostingFun,
    bls12_381_G2_scalarMul: DefaultCostingFun[TwoArguments],
    bls12_381_G2_equal: ConstCostingFun,
    bls12_381_G2_compress: ConstCostingFun,
    bls12_381_G2_uncompress: ConstCostingFun,
    bls12_381_G2_hashToGroup: DefaultCostingFun[TwoArguments],
    bls12_381_millerLoop: ConstCostingFun,
    bls12_381_mulMlResult: ConstCostingFun,
    bls12_381_finalVerify: ConstCostingFun,
    bls12_381_G1_multiScalarMul: DefaultCostingFun[TwoArguments],
    bls12_381_G2_multiScalarMul: DefaultCostingFun[TwoArguments],
    integerToByteString: IntegerToByteStringCostingFun,
    byteStringToInteger: DefaultCostingFun[TwoArguments],
    andByteString: DefaultCostingFun[ThreeArguments],
    orByteString: DefaultCostingFun[ThreeArguments],
    xorByteString: DefaultCostingFun[ThreeArguments],
    complementByteString: DefaultCostingFun[OneArgument],
    readBit: ConstCostingFun,
    writeBits: WriteBitsCostingFun,
    replicateByte: ReplicateByteCostingFun,
    shiftByteString: ShiftOrRotateByteStringCostingFun,
    rotateByteString: ShiftOrRotateByteStringCostingFun,
    countSetBits: DefaultCostingFun[OneArgument],
    findFirstSetBit: DefaultCostingFun[OneArgument],
    ripemd_160: DefaultCostingFun[OneArgument],
    // CIP-109 modular exponentiation
    expModInteger: ExpModIntegerCostingFun = ExpModIntegerCostingFun(
      cpu = ThreeArguments.ExpModCost(
        ExpModCostingFunction(
          coefficient00 = CostingInteger(607153L),
          coefficient11 = CostingInteger(231697L),
          coefficient12 = CostingInteger(53144L)
        )
      ),
      memory = ThreeArguments.LinearInZ(
        OneVariableLinearFunction(intercept = CostingInteger(0L), slope = CostingInteger(1L))
      )
    ),
    // Plutus 1.53 new builtins
    dropList: DropListCostingFun,
    // Array builtins
    lengthOfArray: DefaultCostingFun[OneArgument],
    listToArray: DefaultCostingFun[OneArgument],
    indexArray: DefaultCostingFun[TwoArguments],
    // MaryEraValue builtins (CIP-0153) - from Plutus builtinCostModelC.json
    insertCoin: DefaultCostingFun[FourArguments] = DefaultCostingFun(
      FourArguments.LinearInU(
        OneVariableLinearFunction(CostingInteger(356924L), CostingInteger(18413L))
      ),
      FourArguments.LinearInU(
        OneVariableLinearFunction(CostingInteger(45L), CostingInteger(21L))
      )
    ),
    lookupCoin: DefaultCostingFun[ThreeArguments] = DefaultCostingFun(
      ThreeArguments.LinearInZ(
        OneVariableLinearFunction(CostingInteger(219951L), CostingInteger(9444L))
      ),
      ThreeArguments.ConstantCost(CostingInteger(1L))
    ),
    unionValue: DefaultCostingFun[TwoArguments] = DefaultCostingFun(
      TwoArguments.WithInteractionInXAndY(
        TwoVariableWithInteractionFunction(
          CostingInteger(1000L),
          CostingInteger(172116L),
          CostingInteger(183150L),
          CostingInteger(6L)
        )
      ),
      TwoArguments.AddedSizes(
        OneVariableLinearFunction(CostingInteger(24L), CostingInteger(21L))
      )
    ),
    valueContains: DefaultCostingFun[TwoArguments] = DefaultCostingFun(
      TwoArguments.ConstAboveDiagonal(
        ConstantOrTwoArguments(
          CostingInteger(213283L),
          TwoArguments.LinearInXAndY(
            TwoVariableLinearFunction(
              CostingInteger(618401L),
              CostingInteger(1998L),
              CostingInteger(28258L)
            )
          )
        )
      ),
      TwoArguments.ConstantCost(CostingInteger(1L))
    ),
    valueData: DefaultCostingFun[OneArgument] = DefaultCostingFun(
      OneArgument.LinearInX(
        OneVariableLinearFunction(CostingInteger(1000L), CostingInteger(38159L))
      ),
      OneArgument.LinearInX(
        OneVariableLinearFunction(CostingInteger(2L), CostingInteger(22L))
      )
    ),
    unValueData: DefaultCostingFun[OneArgument] = DefaultCostingFun(
      OneArgument.QuadraticInX(
        OneVariableQuadraticFunction(
          CostingInteger(1000L),
          CostingInteger(95933L),
          CostingInteger(1L)
        )
      ),
      OneArgument.LinearInX(
        OneVariableLinearFunction(CostingInteger(11L), CostingInteger(1L))
      )
    ),
    scaleValue: DefaultCostingFun[TwoArguments] = DefaultCostingFun(
      TwoArguments.LinearInY(
        OneVariableLinearFunction(CostingInteger(1000L), CostingInteger(277577L))
      ),
      TwoArguments.LinearInY(
        OneVariableLinearFunction(CostingInteger(12L), CostingInteger(21L))
      )
    ),
    // Batch 7 (CIP-168): the reference model of plutus 1.73
    multiIndexArray: DefaultCostingFun[TwoArguments] = DefaultCostingFun(
      TwoArguments.QuadraticInY(
        OneVariableQuadraticFunction(
          CostingInteger(326163L),
          CostingInteger(12304L),
          CostingInteger(2L)
        )
      ),
      TwoArguments.LinearInY(OneVariableLinearFunction(CostingInteger(4L), CostingInteger(3L)))
    ),
    policies: DefaultCostingFun[OneArgument] = DefaultCostingFun(
      OneArgument.LinearInX(
        OneVariableLinearFunction(CostingInteger(930912L), CostingInteger(13220L))
      ),
      OneArgument.LinearInX(OneVariableLinearFunction(CostingInteger(4L), CostingInteger(3L)))
    ),
    assetCount: DefaultCostingFun[OneArgument] = DefaultCostingFun(
      OneArgument.ConstantCost(CostingInteger(129043L)),
      OneArgument.ConstantCost(CostingInteger(10L))
    ),
    keepPolicies: DefaultCostingFun[TwoArguments] = DefaultCostingFun(
      TwoArguments.MultipliedSizes(
        OneVariableLinearFunction(CostingInteger(335279L), CostingInteger(57077L))
      ),
      TwoArguments.MultipliedSizes(
        OneVariableLinearFunction(CostingInteger(32L), CostingInteger(32L))
      )
    ),
    dropPolicies: DefaultCostingFun[TwoArguments] = DefaultCostingFun(
      TwoArguments.MultipliedSizes(
        OneVariableLinearFunction(CostingInteger(345402L), CostingInteger(57932L))
      ),
      TwoArguments.MultipliedSizes(
        OneVariableLinearFunction(CostingInteger(32L), CostingInteger(36L))
      )
    )
) {

    /** Convert a [[BuiltinCostModel]] to a flat map of cost parameters
      *
      * @return
      *   a flat map of cost parameters, like Map("addInteger-cpu-arguments-intercept" -> 205665,
      *   ...)
      */
    def flattenCostModel: Map[String, Long] = {
        val obj = writeJs(this).obj
        // recursively flatten the object
        def flatten(obj: ujson.Obj, prefix: Option[String] = None): Map[String, Long] = {
            obj.value.flatMap {
                case (k, v: ujson.Obj) =>
                    prefix match
                        case Some(p) => flatten(v, Some(s"$p-$k"))
                        case None    => flatten(v, Some(k))
                case (k, v: ujson.Num) =>
                    prefix match
                        case Some(p) => Map(s"$p-$k" -> v.num.toLong)
                        case None    => Map(s"$k" -> v.num.toLong)
                case (k, v) => Map.empty
            }.toMap
        }
        flatten(obj)
    }

    def toJsonString: String = write(this)
}

object BuiltinCostModel {

    /** Plutus reference cost model for builtin semantics variant D (PlutusV1/V2 in the van Rossem /
      * PV11 era), vendored from `builtinCostModelD.json`.
      *
      * Used as a fallback by [[MachineParams.fromCostModels]] when a pre-van-Rossem cost model
      * (which lacks the PV11 builtin parameters) is used for a PV11 evaluation, so that the new
      * builtins are not costed with the `300_000_000` placeholder.
      */
    lazy val vanRossemReferenceD: BuiltinCostModel =
        fromJsonString(inlineResource("builtinCostModelD.json"))

    /** Plutus reference cost model for builtin semantics variant E (PlutusV3/V4 in the van Rossem /
      * PV11 era), vendored from `builtinCostModelE.json`. See [[vanRossemReferenceD]].
      */
    lazy val vanRossemReferenceE: BuiltinCostModel =
        fromJsonString(inlineResource("builtinCostModelE.json"))

    /** Embeds a resource file's contents as a string at compile time (cross-platform). */
    private inline def inlineResource(inline name: String): String =
        ${ Macros.inlineResource('name) }

    given ReadWriter[BuiltinCostModel] = readwriter[ujson.Value].bimap(
      model =>
          ujson.Obj(
            "addInteger" -> writeJs(model.addInteger),
            "subtractInteger" -> writeJs(model.subtractInteger),
            "multiplyInteger" -> writeJs(model.multiplyInteger),
            "divideInteger" -> writeJs(model.divideInteger),
            "quotientInteger" -> writeJs(model.quotientInteger),
            "remainderInteger" -> writeJs(model.remainderInteger),
            "modInteger" -> writeJs(model.modInteger),
            "equalsInteger" -> writeJs(model.equalsInteger),
            "lessThanInteger" -> writeJs(model.lessThanInteger),
            "lessThanEqualsInteger" -> writeJs(model.lessThanEqualsInteger),
            "appendByteString" -> writeJs(model.appendByteString),
            "consByteString" -> writeJs(model.consByteString),
            "sliceByteString" -> writeJs(model.sliceByteString),
            "lengthOfByteString" -> writeJs(model.lengthOfByteString.toDefaultFun[OneArgument]),
            "indexByteString" -> writeJs(model.indexByteString.toDefaultFun[TwoArguments]),
            "equalsByteString" -> writeJs(model.equalsByteString),
            "lessThanByteString" -> writeJs(model.lessThanByteString),
            "lessThanEqualsByteString" -> writeJs(model.lessThanEqualsByteString),
            "sha2_256" -> writeJs(model.sha2_256),
            "sha3_256" -> writeJs(model.sha3_256),
            "blake2b_256" -> writeJs(model.blake2b_256),
            "verifyEd25519Signature" -> writeJs(model.verifyEd25519Signature),
            "verifyEcdsaSecp256k1Signature" -> writeJs(
              model.verifyEcdsaSecp256k1Signature.toDefaultFun[ThreeArguments]
            ),
            "verifySchnorrSecp256k1Signature" -> writeJs(model.verifySchnorrSecp256k1Signature),
            "appendString" -> writeJs(model.appendString),
            "equalsString" -> writeJs(model.equalsString),
            "encodeUtf8" -> writeJs(model.encodeUtf8),
            "decodeUtf8" -> writeJs(model.decodeUtf8),
            "ifThenElse" -> writeJs(model.ifThenElse.toDefaultFun[ThreeArguments]),
            "chooseUnit" -> writeJs(model.chooseUnit.toDefaultFun[TwoArguments]),
            "trace" -> writeJs(model.trace.toDefaultFun[TwoArguments]),
            "fstPair" -> writeJs(model.fstPair.toDefaultFun[OneArgument]),
            "sndPair" -> writeJs(model.sndPair.toDefaultFun[OneArgument]),
            "chooseList" -> writeJs(model.chooseList.toDefaultFun[ThreeArguments]),
            "mkCons" -> writeJs(model.mkCons.toDefaultFun[TwoArguments]),
            "headList" -> writeJs(model.headList.toDefaultFun[OneArgument]),
            "tailList" -> writeJs(model.tailList.toDefaultFun[OneArgument]),
            "nullList" -> writeJs(model.nullList.toDefaultFun[OneArgument]),
            "chooseData" -> writeJs(model.chooseData.toDefaultFun[SixArguments]),
            "constrData" -> writeJs(model.constrData.toDefaultFun[TwoArguments]),
            "mapData" -> writeJs(model.mapData.toDefaultFun[OneArgument]),
            "listData" -> writeJs(model.listData.toDefaultFun[OneArgument]),
            "iData" -> writeJs(model.iData.toDefaultFun[OneArgument]),
            "bData" -> writeJs(model.bData.toDefaultFun[OneArgument]),
            "unConstrData" -> writeJs(model.unConstrData.toDefaultFun[OneArgument]),
            "unMapData" -> writeJs(model.unMapData.toDefaultFun[OneArgument]),
            "unListData" -> writeJs(model.unListData.toDefaultFun[OneArgument]),
            "unIData" -> writeJs(model.unIData.toDefaultFun[OneArgument]),
            "unBData" -> writeJs(model.unBData.toDefaultFun[OneArgument]),
            "equalsData" -> writeJs(model.equalsData),
            "mkPairData" -> writeJs(model.mkPairData.toDefaultFun[TwoArguments]),
            "mkNilData" -> writeJs(model.mkNilData.toDefaultFun[OneArgument]),
            "mkNilPairData" -> writeJs(model.mkNilPairData.toDefaultFun[OneArgument]),
            "serialiseData" -> writeJs(model.serialiseData),
            "blake2b_224" -> writeJs(model.blake2b_224),
            "keccak_256" -> writeJs(model.keccak_256),
            "bls12_381_G1_add" -> writeJs(model.bls12_381_G1_add.toDefaultFun[TwoArguments]),
            "bls12_381_G1_neg" -> writeJs(model.bls12_381_G1_neg.toDefaultFun[OneArgument]),
            "bls12_381_G1_scalarMul" -> writeJs(model.bls12_381_G1_scalarMul),
            "bls12_381_G1_equal" -> writeJs(model.bls12_381_G1_equal.toDefaultFun[TwoArguments]),
            "bls12_381_G1_compress" -> writeJs(
              model.bls12_381_G1_compress.toDefaultFun[OneArgument]
            ),
            "bls12_381_G1_uncompress" -> writeJs(
              model.bls12_381_G1_uncompress.toDefaultFun[OneArgument]
            ),
            "bls12_381_G1_hashToGroup" -> writeJs(model.bls12_381_G1_hashToGroup),
            "bls12_381_G2_add" -> writeJs(model.bls12_381_G2_add.toDefaultFun[TwoArguments]),
            "bls12_381_G2_neg" -> writeJs(model.bls12_381_G2_neg.toDefaultFun[OneArgument]),
            "bls12_381_G2_scalarMul" -> writeJs(model.bls12_381_G2_scalarMul),
            "bls12_381_G2_equal" -> writeJs(model.bls12_381_G2_equal.toDefaultFun[TwoArguments]),
            "bls12_381_G2_compress" -> writeJs(
              model.bls12_381_G2_compress.toDefaultFun[OneArgument]
            ),
            "bls12_381_G2_uncompress" -> writeJs(
              model.bls12_381_G2_uncompress.toDefaultFun[OneArgument]
            ),
            "bls12_381_G2_hashToGroup" -> writeJs(model.bls12_381_G2_hashToGroup),
            "bls12_381_millerLoop" -> writeJs(
              model.bls12_381_millerLoop.toDefaultFun[TwoArguments]
            ),
            "bls12_381_mulMlResult" -> writeJs(
              model.bls12_381_mulMlResult.toDefaultFun[TwoArguments]
            ),
            "bls12_381_finalVerify" -> writeJs(
              model.bls12_381_finalVerify.toDefaultFun[TwoArguments]
            ),
            "bls12_381_G1_multiScalarMul" -> writeJs(model.bls12_381_G1_multiScalarMul),
            "bls12_381_G2_multiScalarMul" -> writeJs(model.bls12_381_G2_multiScalarMul),
            "integerToByteString" -> writeJs(model.integerToByteString),
            "byteStringToInteger" -> writeJs(model.byteStringToInteger),
            "andByteString" -> writeJs(model.andByteString),
            "orByteString" -> writeJs(model.orByteString),
            "xorByteString" -> writeJs(model.xorByteString),
            "complementByteString" -> writeJs(model.complementByteString),
            "readBit" -> writeJs(model.readBit.toDefaultFun[TwoArguments]),
            "writeBits" -> writeJs(model.writeBits),
            "replicateByte" -> writeJs(model.replicateByte),
            "shiftByteString" -> writeJs(model.shiftByteString),
            "rotateByteString" -> writeJs(model.rotateByteString),
            "countSetBits" -> writeJs(model.countSetBits),
            "findFirstSetBit" -> writeJs(model.findFirstSetBit),
            "ripemd_160" -> writeJs(model.ripemd_160),
            // CIP-109 modular exponentiation
            "expModInteger" -> writeJs(model.expModInteger),
            // Plutus 1.53 new builtins
            "dropList" -> writeJs(model.dropList),
            // Array builtins
            "lengthOfArray" -> writeJs(model.lengthOfArray),
            "listToArray" -> writeJs(model.listToArray),
            "indexArray" -> writeJs(model.indexArray),
            // MaryEraValue builtins (CIP-0153)
            "insertCoin" -> writeJs(model.insertCoin),
            "lookupCoin" -> writeJs(model.lookupCoin),
            "unionValue" -> writeJs(model.unionValue),
            "valueContains" -> writeJs(model.valueContains),
            "valueData" -> writeJs(model.valueData),
            "unValueData" -> writeJs(model.unValueData),
            "scaleValue" -> writeJs(model.scaleValue),
            // Batch 7 (CIP-168)
            "multiIndexArray" -> writeJs(model.multiIndexArray),
            "policies" -> writeJs(model.policies),
            "assetCount" -> writeJs(model.assetCount),
            "keepPolicies" -> writeJs(model.keepPolicies),
            "dropPolicies" -> writeJs(model.dropPolicies)
          ),
      json =>
          BuiltinCostModel(
            addInteger = read[DefaultCostingFun[TwoArguments]](json("addInteger")),
            subtractInteger = read[DefaultCostingFun[TwoArguments]](json("subtractInteger")),
            multiplyInteger = read[DefaultCostingFun[TwoArguments]](json("multiplyInteger")),
            divideInteger = read[DefaultCostingFun[TwoArguments]](json("divideInteger")),
            quotientInteger = read[DefaultCostingFun[TwoArguments]](json("quotientInteger")),
            remainderInteger = read[DefaultCostingFun[TwoArguments]](json("remainderInteger")),
            modInteger = read[DefaultCostingFun[TwoArguments]](json("modInteger")),
            equalsInteger = read[DefaultCostingFun[TwoArguments]](json("equalsInteger")),
            lessThanInteger = read[DefaultCostingFun[TwoArguments]](json("lessThanInteger")),
            lessThanEqualsInteger =
                read[DefaultCostingFun[TwoArguments]](json("lessThanEqualsInteger")),
            appendByteString = read[DefaultCostingFun[TwoArguments]](json("appendByteString")),
            consByteString = read[DefaultCostingFun[TwoArguments]](json("consByteString")),
            sliceByteString = read[DefaultCostingFun[ThreeArguments]](json("sliceByteString")),
            lengthOfByteString = ConstCostingFun
                .readDefaultFun[OneArgument]("lengthOfByteString", json("lengthOfByteString")),
            indexByteString = ConstCostingFun
                .readDefaultFun[TwoArguments]("indexByteString", json("indexByteString")),
            equalsByteString = read[DefaultCostingFun[TwoArguments]](json("equalsByteString")),
            lessThanByteString = read[DefaultCostingFun[TwoArguments]](json("lessThanByteString")),
            lessThanEqualsByteString =
                read[DefaultCostingFun[TwoArguments]](json("lessThanEqualsByteString")),
            sha2_256 = read[DefaultCostingFun[OneArgument]](json("sha2_256")),
            sha3_256 = read[DefaultCostingFun[OneArgument]](json("sha3_256")),
            blake2b_256 = read[DefaultCostingFun[OneArgument]](json("blake2b_256")),
            verifyEd25519Signature =
                read[DefaultCostingFun[ThreeArguments]](json("verifyEd25519Signature")),
            verifyEcdsaSecp256k1Signature = ConstCostingFun.readDefaultFun[ThreeArguments](
              "verifyEcdsaSecp256k1Signature",
              json("verifyEcdsaSecp256k1Signature")
            ),
            verifySchnorrSecp256k1Signature =
                read[DefaultCostingFun[ThreeArguments]](json("verifySchnorrSecp256k1Signature")),
            appendString = read[DefaultCostingFun[TwoArguments]](json("appendString")),
            equalsString = read[DefaultCostingFun[TwoArguments]](json("equalsString")),
            encodeUtf8 = read[DefaultCostingFun[OneArgument]](json("encodeUtf8")),
            decodeUtf8 = read[DefaultCostingFun[OneArgument]](json("decodeUtf8")),
            ifThenElse = ConstCostingFun
                .fromDefaultFun(
                  read[DefaultCostingFun[TwoArguments]](json("ifThenElse"))
                )
                .getOrElse {
                    throw new IllegalArgumentException(
                      "ifThenElse must be a constant costing function"
                    )
                },
            chooseUnit =
                ConstCostingFun.readDefaultFun[TwoArguments]("chooseUnit", json("chooseUnit")),
            trace = ConstCostingFun.readDefaultFun[TwoArguments]("trace", json("trace")),
            fstPair = ConstCostingFun.readDefaultFun[OneArgument]("fstPair", json("fstPair")),
            sndPair = ConstCostingFun.readDefaultFun[OneArgument]("sndPair", json("sndPair")),
            chooseList =
                ConstCostingFun.readDefaultFun[ThreeArguments]("chooseList", json("chooseList")),
            mkCons = ConstCostingFun.readDefaultFun[TwoArguments]("mkCons", json("mkCons")),
            headList = ConstCostingFun.readDefaultFun[OneArgument]("headList", json("headList")),
            tailList = ConstCostingFun.readDefaultFun[OneArgument]("tailList", json("tailList")),
            nullList = ConstCostingFun.readDefaultFun[OneArgument]("nullList", json("nullList")),
            chooseData =
                ConstCostingFun.readDefaultFun[SixArguments]("chooseData", json("chooseData")),
            constrData =
                ConstCostingFun.readDefaultFun[TwoArguments]("constrData", json("constrData")),
            mapData = ConstCostingFun.readDefaultFun[OneArgument]("mapData", json("mapData")),
            listData = ConstCostingFun.readDefaultFun[OneArgument]("listData", json("listData")),
            iData = ConstCostingFun.readDefaultFun[OneArgument]("iData", json("iData")),
            bData = ConstCostingFun.readDefaultFun[OneArgument]("bData", json("bData")),
            unConstrData =
                ConstCostingFun.readDefaultFun[OneArgument]("unConstrData", json("unConstrData")),
            unMapData = ConstCostingFun.readDefaultFun[OneArgument]("unMapData", json("unMapData")),
            unListData =
                ConstCostingFun.readDefaultFun[OneArgument]("unListData", json("unListData")),
            unIData = ConstCostingFun.readDefaultFun[OneArgument]("unIData", json("unIData")),
            unBData = ConstCostingFun.readDefaultFun[OneArgument]("unBData", json("unBData")),
            equalsData = read[DefaultCostingFun[TwoArguments]](json("equalsData")),
            mkPairData =
                ConstCostingFun.readDefaultFun[TwoArguments]("mkPairData", json("mkPairData")),
            mkNilData = ConstCostingFun.readDefaultFun[OneArgument]("mkNilData", json("mkNilData")),
            mkNilPairData =
                ConstCostingFun.readDefaultFun[OneArgument]("mkNilPairData", json("mkNilPairData")),
            serialiseData = read[DefaultCostingFun[OneArgument]](json("serialiseData")),
            blake2b_224 = read[DefaultCostingFun[OneArgument]](json("blake2b_224")),
            keccak_256 = read[DefaultCostingFun[OneArgument]](json("keccak_256")),
            bls12_381_G1_add = ConstCostingFun
                .readDefaultFun[TwoArguments]("bls12_381_G1_add", json("bls12_381_G1_add")),
            bls12_381_G1_neg = ConstCostingFun
                .readDefaultFun[OneArgument]("bls12_381_G1_neg", json("bls12_381_G1_neg")),
            bls12_381_G1_scalarMul =
                read[DefaultCostingFun[TwoArguments]](json("bls12_381_G1_scalarMul")),
            bls12_381_G1_equal = ConstCostingFun
                .readDefaultFun[TwoArguments]("bls12_381_G1_equal", json("bls12_381_G1_equal")),
            bls12_381_G1_compress = ConstCostingFun.readDefaultFun[OneArgument](
              "bls12_381_G1_compress",
              json("bls12_381_G1_compress")
            ),
            bls12_381_G1_uncompress = ConstCostingFun.readDefaultFun[OneArgument](
              "bls12_381_G1_uncompress",
              json("bls12_381_G1_uncompress")
            ),
            bls12_381_G1_hashToGroup =
                read[DefaultCostingFun[TwoArguments]](json("bls12_381_G1_hashToGroup")),
            bls12_381_G2_add = ConstCostingFun
                .readDefaultFun[TwoArguments]("bls12_381_G2_add", json("bls12_381_G2_add")),
            bls12_381_G2_neg = ConstCostingFun
                .readDefaultFun[OneArgument]("bls12_381_G2_neg", json("bls12_381_G2_neg")),
            bls12_381_G2_scalarMul =
                read[DefaultCostingFun[TwoArguments]](json("bls12_381_G2_scalarMul")),
            bls12_381_G2_equal = ConstCostingFun
                .readDefaultFun[TwoArguments]("bls12_381_G2_equal", json("bls12_381_G2_equal")),
            bls12_381_G2_compress = ConstCostingFun.readDefaultFun[OneArgument](
              "bls12_381_G2_compress",
              json("bls12_381_G2_compress")
            ),
            bls12_381_G2_uncompress = ConstCostingFun.readDefaultFun[OneArgument](
              "bls12_381_G2_uncompress",
              json("bls12_381_G2_uncompress")
            ),
            bls12_381_G2_hashToGroup =
                read[DefaultCostingFun[TwoArguments]](json("bls12_381_G2_hashToGroup")),
            bls12_381_millerLoop = ConstCostingFun
                .readDefaultFun[TwoArguments]("bls12_381_millerLoop", json("bls12_381_millerLoop")),
            bls12_381_mulMlResult = ConstCostingFun.readDefaultFun[TwoArguments](
              "bls12_381_mulMlResult",
              json("bls12_381_mulMlResult")
            ),
            bls12_381_finalVerify = ConstCostingFun.readDefaultFun[TwoArguments](
              "bls12_381_finalVerify",
              json("bls12_381_finalVerify")
            ),
            bls12_381_G1_multiScalarMul =
                read[DefaultCostingFun[TwoArguments]](json("bls12_381_G1_multiScalarMul")),
            bls12_381_G2_multiScalarMul =
                read[DefaultCostingFun[TwoArguments]](json("bls12_381_G2_multiScalarMul")),
            integerToByteString = read[IntegerToByteStringCostingFun](json("integerToByteString")),
            byteStringToInteger =
                read[DefaultCostingFun[TwoArguments]](json("byteStringToInteger")),
            andByteString =
                if json.obj.keySet.contains("andByteString") then
                    read[DefaultCostingFun[ThreeArguments]](json("andByteString"))
                else null,
            orByteString =
                if json.obj.keySet.contains("orByteString") then
                    read[DefaultCostingFun[ThreeArguments]](json("orByteString"))
                else null,
            xorByteString =
                if json.obj.keySet.contains("xorByteString") then
                    read[DefaultCostingFun[ThreeArguments]](json("xorByteString"))
                else null,
            complementByteString =
                if json.obj.keySet.contains("complementByteString") then
                    read[DefaultCostingFun[OneArgument]](json("complementByteString"))
                else null,
            readBit =
                if json.obj.keySet.contains("readBit") then
                    ConstCostingFun.readDefaultFun[TwoArguments]("readBit", json("readBit"))
                else null,
            writeBits =
                if json.obj.keySet.contains("writeBits") then
                    read[WriteBitsCostingFun](json("writeBits"))
                else null,
            replicateByte =
                if json.obj.keySet.contains("replicateByte") then
                    read[ReplicateByteCostingFun](json("replicateByte"))
                else null,
            shiftByteString =
                if json.obj.keySet.contains("shiftByteString") then
                    read[ShiftOrRotateByteStringCostingFun](json("shiftByteString"))
                else null,
            rotateByteString =
                if json.obj.keySet.contains("rotateByteString") then
                    read[ShiftOrRotateByteStringCostingFun](json("rotateByteString"))
                else null,
            countSetBits =
                if json.obj.keySet.contains("countSetBits") then
                    read[DefaultCostingFun[OneArgument]](json("countSetBits"))
                else null,
            findFirstSetBit =
                if json.obj.keySet.contains("findFirstSetBit") then
                    read[DefaultCostingFun[OneArgument]](json("findFirstSetBit"))
                else null,
            ripemd_160 =
                if json.obj.keySet.contains("ripemd_160") then
                    read[DefaultCostingFun[OneArgument]](json("ripemd_160"))
                else null,
            // CIP-109 modular exponentiation
            expModInteger =
                if json.obj.keySet.contains("expModInteger") then
                    read[ExpModIntegerCostingFun](json("expModInteger"))
                else
                    ExpModIntegerCostingFun(
                      cpu = ThreeArguments.ExpModCost(
                        ExpModCostingFunction(
                          coefficient00 = CostingInteger(607153L),
                          coefficient11 = CostingInteger(231697L),
                          coefficient12 = CostingInteger(53144L)
                        )
                      ),
                      memory = ThreeArguments.LinearInZ(
                        OneVariableLinearFunction(
                          intercept = CostingInteger(0L),
                          slope = CostingInteger(1L)
                        )
                      )
                    )
            ,
            // Plutus 1.53 new builtins
            dropList =
                if json.obj.keySet.contains("dropList") then
                    read[DropListCostingFun](json("dropList"))
                else null,
            // Array builtins
            lengthOfArray =
                if json.obj.keySet.contains("lengthOfArray") then
                    read[DefaultCostingFun[OneArgument]](json("lengthOfArray"))
                else null,
            listToArray =
                if json.obj.keySet.contains("listToArray") then
                    read[DefaultCostingFun[OneArgument]](json("listToArray"))
                else null,
            indexArray =
                if json.obj.keySet.contains("indexArray") then
                    read[DefaultCostingFun[TwoArguments]](json("indexArray"))
                else null,
            // MaryEraValue builtins (CIP-0153)
            insertCoin =
                if json.obj.keySet.contains("insertCoin") then
                    read[DefaultCostingFun[FourArguments]](json("insertCoin"))
                else
                    DefaultCostingFun(
                      FourArguments.LinearInU(
                        OneVariableLinearFunction(CostingInteger(356924L), CostingInteger(18413L))
                      ),
                      FourArguments.LinearInU(
                        OneVariableLinearFunction(CostingInteger(45L), CostingInteger(21L))
                      )
                    )
            ,
            lookupCoin =
                if json.obj.keySet.contains("lookupCoin") then
                    read[DefaultCostingFun[ThreeArguments]](json("lookupCoin"))
                else
                    DefaultCostingFun(
                      ThreeArguments.LinearInZ(
                        OneVariableLinearFunction(CostingInteger(219951L), CostingInteger(9444L))
                      ),
                      ThreeArguments.ConstantCost(CostingInteger(1L))
                    )
            ,
            unionValue =
                if json.obj.keySet.contains("unionValue") then
                    read[DefaultCostingFun[TwoArguments]](json("unionValue"))
                else
                    DefaultCostingFun(
                      TwoArguments.WithInteractionInXAndY(
                        TwoVariableWithInteractionFunction(
                          CostingInteger(1000L),
                          CostingInteger(172116L),
                          CostingInteger(183150L),
                          CostingInteger(6L)
                        )
                      ),
                      TwoArguments.AddedSizes(
                        OneVariableLinearFunction(CostingInteger(24L), CostingInteger(21L))
                      )
                    )
            ,
            valueContains =
                if json.obj.keySet.contains("valueContains") then
                    read[DefaultCostingFun[TwoArguments]](json("valueContains"))
                else
                    DefaultCostingFun(
                      TwoArguments.ConstAboveDiagonal(
                        ConstantOrTwoArguments(
                          CostingInteger(213283L),
                          TwoArguments.LinearInXAndY(
                            TwoVariableLinearFunction(
                              CostingInteger(618401L),
                              CostingInteger(1998L),
                              CostingInteger(28258L)
                            )
                          )
                        )
                      ),
                      TwoArguments.ConstantCost(CostingInteger(1L))
                    )
            ,
            valueData =
                if json.obj.keySet.contains("valueData") then
                    read[DefaultCostingFun[OneArgument]](json("valueData"))
                else
                    DefaultCostingFun(
                      OneArgument.LinearInX(
                        OneVariableLinearFunction(CostingInteger(1000L), CostingInteger(38159L))
                      ),
                      OneArgument.LinearInX(
                        OneVariableLinearFunction(CostingInteger(2L), CostingInteger(22L))
                      )
                    )
            ,
            unValueData =
                if json.obj.keySet.contains("unValueData") then
                    read[DefaultCostingFun[OneArgument]](json("unValueData"))
                else
                    DefaultCostingFun(
                      OneArgument.QuadraticInX(
                        OneVariableQuadraticFunction(
                          CostingInteger(1000L),
                          CostingInteger(95933L),
                          CostingInteger(1L)
                        )
                      ),
                      OneArgument.LinearInX(
                        OneVariableLinearFunction(CostingInteger(11L), CostingInteger(1L))
                      )
                    )
            ,
            scaleValue =
                if json.obj.keySet.contains("scaleValue") then
                    read[DefaultCostingFun[TwoArguments]](json("scaleValue"))
                else
                    DefaultCostingFun(
                      TwoArguments.LinearInY(
                        OneVariableLinearFunction(CostingInteger(1000L), CostingInteger(277577L))
                      ),
                      TwoArguments.LinearInY(
                        OneVariableLinearFunction(CostingInteger(12L), CostingInteger(21L))
                      )
                    )
            ,
            // Batch 7 (CIP-168): where the JSON has none, priced out, as a model of protocol
            // parameters without them is (see `withoutBatch7`)
            multiIndexArray =
                if json.obj.keySet.contains("multiIndexArray") then
                    read[DefaultCostingFun[TwoArguments]](json("multiIndexArray"))
                else withoutBatch7.multiIndexArray,
            policies =
                if json.obj.keySet.contains("policies") then
                    read[DefaultCostingFun[OneArgument]](json("policies"))
                else withoutBatch7.policies,
            assetCount =
                if json.obj.keySet.contains("assetCount") then
                    read[DefaultCostingFun[OneArgument]](json("assetCount"))
                else withoutBatch7.assetCount,
            keepPolicies =
                if json.obj.keySet.contains("keepPolicies") then
                    read[DefaultCostingFun[TwoArguments]](json("keepPolicies"))
                else withoutBatch7.keepPolicies,
            dropPolicies =
                if json.obj.keySet.contains("dropPolicies") then
                    read[DefaultCostingFun[TwoArguments]](json("dropPolicies"))
                else withoutBatch7.dropPolicies
          )
    )

    protected[eval] val defaultValue = 300_000_000L

    /** A model of protocol parameters that have none of the batch 7 parameters: its five batch 7
      * costing functions price the builtins beyond any budget, the rule of a model that predates a
      * builtin. A model read from JSON without batch 7 takes them, so both ways agree.
      */
    private lazy val withoutBatch7: BuiltinCostModel =
        CostModelBuilder.builtinCostModel(
          CostParams(Language.PlutusV3, Vector.empty),
          Language.PlutusV3,
          BuiltinSemanticsVariant.E
        )

    @deprecated(
      "Use MachineParams.fromCostModels. It reads the cost model array of the protocol parameters",
      "1.5.0"
    )
    def fromPlutusParams(
        params: PlutusParams,
        language: Language,
        semvar: BuiltinSemanticsVariant,
    ): BuiltinCostModel =
        CostModelBuilder.builtinCostModel(PlutusParams.costParams(params), language, semvar)

    /** Read a BuiltinCostModel from an input stream of JSON
      *
      * @param input
      *   the input stream
      * @return
      *   a BuiltinCostModel
      */
    def fromInputStream(input: java.io.InputStream): BuiltinCostModel = {
        read[BuiltinCostModel](input)
    }

    /** Read a BuiltinCostModel from a string of JSON
      * @param json
      *   the JSON string
      * @return
      *   a BuiltinCostModel
      */
    def fromJsonString(json: String): BuiltinCostModel = {
        read[BuiltinCostModel](json)
    }
}
