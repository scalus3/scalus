package scalus.uplc.builtin

import org.scalatest.funsuite.AnyFunSuite
import scalus.*
import scalus.cardano.ledger.{CardanoInfo, CostModels, Language, MajorProtocolVersion}
import scalus.compiler.compile
import scalus.uplc.eval.{BuiltinCostModel, BuiltinException, BuiltinValueOps, MachineParams, PlutusVM, Result}
import scalus.uplc.{Constant, DefaultFun, DefaultUni, Term}

/** The batch 7 builtins of CIP-168 (protocol version 12): what the plutus 1.73 conformance corpus
  * does not show. Their results and budgets on the corpus are in `PlutusConformanceNextJvmTest`.
  */
class Batch7BuiltinsTest extends AnyFunSuite {

    /** A machine of protocol version 12 whose cost model has the batch 7 parameters, which
      * mainnet's does not have yet: its 350 PlutusV3 parameters, then the 19 of batch 7 in the
      * reference model of plutus 1.73
      */
    private given vm: PlutusVM = {
        val batch7 = Vector[Long](
          326163, 12304, 2, 4, 3, // multiIndexArray
          129043, 10, // assetCount
          930912, 13220, 4, 3, // policies
          335279, 57077, 32, 32, // keepPolicies
          345402, 57932, 32, 36 // dropPolicies
        )
        val mainnet = CardanoInfo.mainnet.protocolParams.costModels
        val v3 = Language.PlutusV3.languageId
        val costModels = CostModels(mainnet.models.updated(v3, mainnet.models(v3) ++ batch7))
        val params =
            MachineParams.fromCostModels(
              costModels,
              Language.PlutusV3,
              MajorProtocolVersion.dijkstraPV
            )
        PlutusVM.makePlutusV3VM(params, MajorProtocolVersion.dijkstraPV)
    }

    private val policyA = ByteString.fromHex("aa")
    private val policyB = ByteString.fromHex("bb")
    private val policyC = ByteString.fromHex("cc")
    private val token = ByteString.fromString("T")

    /** A value with one token of each of `policies` */
    private def valueOf(policies: ByteString*): BuiltinValue =
        policies.foldLeft(BuiltinValue.empty)((v, p) =>
            BuiltinValueOps.insertCoin(p, token, BigInt(1), v)
        )

    private val abc = valueOf(policyA, policyB, policyC)

    private def con(c: Constant): Term = Term.Const(c)
    private def bytes(xs: ByteString*): Term =
        con(Constant.List(DefaultUni.ByteString, xs.map(Constant.ByteString(_)).toList))
    private def apply(f: Term, args: Term*): Term = args.foldLeft(f)(Term.Apply(_, _))

    private def evaluate(term: Term): Result = term.evaluateDebug

    // ==================== the type of a list argument ====================

    test("keepPolicies and dropPolicies take a list of bytestrings, and no other, even empty") {
        for fun <- List(DefaultFun.KeepPolicies, DefaultFun.DropPolicies) do
            val ok = apply(Term.Builtin(fun), bytes(), con(Constant.BuiltinValue(abc)))
            assert(evaluate(ok).isSuccess, fun)
            val emptyIntegers = con(Constant.List(DefaultUni.Integer, Nil))
            val wrong = apply(Term.Builtin(fun), emptyIntegers, con(Constant.BuiltinValue(abc)))
            assert(!evaluate(wrong).isSuccess, fun)
    }

    test("multiIndexArray takes a list of integers, and no other, even empty") {
        val array = con(Constant.Array(DefaultUni.Integer, Vector(Constant.Integer(7))))
        val multiIndexArray = Term.Force(Term.Builtin(DefaultFun.MultiIndexArray))
        val ok = apply(multiIndexArray, array, con(Constant.List(DefaultUni.Integer, Nil)))
        assert(evaluate(ok).isSuccess)
        val wrong = apply(multiIndexArray, array, con(Constant.List(DefaultUni.Bool, Nil)))
        assert(!evaluate(wrong).isSuccess)
    }

    // ==================== off-chain Builtins ====================

    test("off-chain multiIndexArray checks every index as a BigInt") {
        val array = BuiltinArray(BigInt(10), BigInt(20), BigInt(30))
        assert(
          Builtins.multiIndexArray(array, BuiltinList(BigInt(2), BigInt(0))).toList ==
              List(BigInt(30), BigInt(10))
        )
        // 2^32 would wrap to 0 as an Int
        for index <- List(BigInt(2).pow(32), BigInt(-1), BigInt(3)) do
            assertThrows[BuiltinException](
              Builtins.multiIndexArray(array, BuiltinList(index))
            )
        assertThrows[BuiltinException](
          Builtins.multiIndexArray(array, BuiltinList.from(List.fill(1025)(BigInt(0))))
        )
    }

    test("multiIndexArray takes 1024 indices, and counts them before it reads them") {
        val array = BuiltinArray(BigInt(10), BigInt(20), BigInt(30))
        assert(
          Builtins.multiIndexArray(array, BuiltinList.from(List.fill(1024)(BigInt(1)))).toList ==
              List.fill(1024)(BigInt(20))
        )
        // Plutus reads the first index before it counts the 1025th, and fails on its bounds: the
        // call fails all the same, at the same cost, only on another message
        val tooMany = BuiltinList.from(BigInt(3) :: List.fill(1024)(BigInt(0)))
        val e = intercept[BuiltinException](Builtins.multiIndexArray(array, tooMany))
        assert(e.getMessage.contains("too many indices"))
    }

    test("keepPolicies and dropPolicies ignore ids the value does not have, and repeated ones") {
        val longId = ByteString.unsafeFromArray(new Array[Byte](33))
        val ids = BuiltinList(policyB, policyA, policyB, ByteString.fromHex("dd"), longId)
        assert(Builtins.keepPolicies(ids, abc) == valueOf(policyA, policyB))
        assert(Builtins.dropPolicies(ids, abc) == valueOf(policyC))
        assertThrows[BuiltinException](
          Builtins.keepPolicies(BuiltinList.from(List.fill(257)(policyA)), abc)
        )
    }

    // ==================== cost models ====================

    test("a cost model without batch 7 prices it out, from JSON as from protocol parameters") {
        // the bundled reference model of plutus 1.70 has no batch 7; mainnet has not enacted it
        val fromJson = BuiltinCostModel.vanRossemReferenceE
        val fromParams =
            MachineParams
                .defaultParamsFor(Language.PlutusV3, MajorProtocolVersion.vanRossemPV)
                .builtinCostModel
        assert(fromJson.multiIndexArray == fromParams.multiIndexArray)
        assert(fromJson.policies == fromParams.policies)
        assert(fromJson.assetCount == fromParams.assetCount)
        assert(fromJson.keepPolicies == fromParams.keepPolicies)
        assert(fromJson.dropPolicies == fromParams.dropPolicies)
    }

    // ==================== compiled from Scala ====================

    test("Builtins.policies, assetCount, keepPolicies and dropPolicies compile and evaluate") {
        val policies = compile((v: BuiltinValue) => Builtins.policies(v)).toUplc()
        assert(
          evaluate(apply(policies, con(Constant.BuiltinValue(abc)))) match
              case Result
                      .Success(Term.Const(Constant.List(DefaultUni.ByteString, ids), _), _, _, _) =>
                  ids == List(policyA, policyB, policyC).map(Constant.ByteString(_))
              case _ => false
        )
        val assetCount = compile((v: BuiltinValue) => Builtins.assetCount(v)).toUplc()
        assert(
          evaluate(apply(assetCount, con(Constant.BuiltinValue(abc)))) match
              case Result.Success(Term.Const(Constant.Integer(n), _), _, _, _) => n == 3
              case _                                                           => false
        )
        val keep = compile((ids: BuiltinList[ByteString], v: BuiltinValue) =>
            Builtins.keepPolicies(ids, v)
        ).toUplc()
        val drop = compile((ids: BuiltinList[ByteString], v: BuiltinValue) =>
            Builtins.dropPolicies(ids, v)
        ).toUplc()
        def valueResult(term: Term) = evaluate(term) match
            case Result.Success(Term.Const(Constant.BuiltinValue(v), _), _, _, _) => v
            case other => fail(s"not a value: $other")
        val args = List(bytes(policyA), con(Constant.BuiltinValue(abc)))
        assert(valueResult(apply(keep, args*)) == valueOf(policyA))
        assert(valueResult(apply(drop, args*)) == valueOf(policyB, policyC))
    }

    test("Builtins.multiIndexArray compiles and evaluates") {
        // an array of Data, as the lowering holds the elements of a polymorphic builtin
        val multiIndexArray = compile((a: BuiltinArray[Data], is: BuiltinList[BigInt]) =>
            Builtins.multiIndexArray(a, is)
        ).toUplc()
        val elements = Vector(10, 20, 30).map(i => Constant.Data(Data.I(i)))
        val array = con(Constant.Array(DefaultUni.Data, elements))
        val indices = con(
          Constant.List(DefaultUni.Integer, List(2, 0).map(i => Constant.Integer(i)))
        )
        assert(
          evaluate(apply(multiIndexArray, array, indices)) match
              case Result.Success(Term.Const(Constant.List(DefaultUni.Data, xs), _), _, _, _) =>
                  xs == List(elements(2), elements(0))
              case _ => false
        )
    }
}
