package scalus.uplc.jit

import org.scalatest.funsuite.AnyFunSuite
import scalus.uplc.eval.{BuiltinError, MachineParams, NoBudgetSpender, NoLogger}
import scalus.uplc.{BuiltinSemanticsVariant, Constant, DefaultFun}

/** The bridge caches the CEK runtimes per variant and cost model. Building them creates about 100
  * runtimes, so a cache miss on every bridged call would make bridged builtins very slow.
  */
class CekBridgeTest extends AnyFunSuite {

    private val v1 = MachineParams.defaultPlutusV1PostConwayParams
    private val v3 = MachineParams.defaultPlutusV3Params
    private val E = BuiltinSemanticsVariant.E
    private val G = BuiltinSemanticsVariant.G

    test("alternating between two cost models does not rebuild the runtimes") {
        assert(v1.builtinCostModel != v3.builtinCostModel)
        val first1 = CekBridge.builtinsFor(v1, E).byOrdinal
        val first3 = CekBridge.builtinsFor(v3, E).byOrdinal
        for _ <- 1 to 3 do
            assert(CekBridge.builtinsFor(v1, E).byOrdinal eq first1)
            assert(CekBridge.builtinsFor(v3, E).byOrdinal eq first3)
    }

    test("equal cost models in distinct params share the runtimes") {
        val copy = v3.copy()
        assert(!(copy eq v3))
        assert(CekBridge.builtinsFor(copy, E).byOrdinal eq CekBridge.builtinsFor(v3, E).byOrdinal)
    }

    test("the same params hit the fast path and get the same runtimes") {
        val r = CekBridge.builtinsFor(v3, E)
        assert(CekBridge.builtinsFor(v3, E) eq r)
    }

    test("variants E and G have their own runtimes: G takes an integer over the bound of E") {
        assert(!(CekBridge.builtinsFor(v3, G).byOrdinal eq CekBridge.builtinsFor(v3, E).byOrdinal))
        val over = BigInt(2).pow(262143)
        def add(variant: BuiltinSemanticsVariant): UplcValue =
            CekBridge.call(
              CekBridge.builtinsFor(v3, variant),
              DefaultFun.AddInteger.ordinal,
              NoLogger,
              NoBudgetSpender,
              Array[AnyRef](Constant.Integer(over), Constant.Integer(1))
            )
        assert(add(G) == Constant.Integer(over + 1))
        assertThrows[BuiltinError](add(E))
    }

    test("the variants the JIT implements: E at PV11, G from PV12, and no other") {
        import scalus.cardano.ledger.MajorProtocolVersion
        assert(CekBridge.variantFor(MajorProtocolVersion.vanRossemPV) == E)
        assert(CekBridge.variantFor(MajorProtocolVersion.dijkstraPV) == G)
        // before van Rossem, the PlutusV3 variant is C, which the bridge does not run
        val pv10 = CekBridge.variantFor(MajorProtocolVersion.plominPV)
        assert(pv10 == BuiltinSemanticsVariant.C)
        assertThrows[IllegalArgumentException](CekBridge.builtinsFor(v3, pv10))
    }
}
