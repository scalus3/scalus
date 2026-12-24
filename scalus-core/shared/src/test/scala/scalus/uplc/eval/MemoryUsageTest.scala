package scalus.uplc.eval

import org.scalatest.funsuite.AnyFunSuite
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import scalus.cardano.ledger.{CardanoInfo, ExUnits, Language, MajorProtocolVersion}
import scalus.uplc.Program
import scalus.uplc.builtin.Data
import scalus.uplc.test.ArbitraryInstances

class MemoryUsageTest extends AnyFunSuite with ScalaCheckPropertyChecks with ArbitraryInstances {
    test("memoryUsageInteger(0) == 1") {
        assert(MemoryUsage.memoryUsageInteger(0).toLong == 1L)
        assert(MemoryUsage.memoryUsageInteger2(0).toLong == 1L)
    }

    test("memoryUsageInteger(2^64) == 1") {
        assert(MemoryUsage.memoryUsageInteger(BigInt(2).pow(64) - 1).toLong == 1L)
        assert(MemoryUsage.memoryUsageInteger2(BigInt(2).pow(64) - 1).toLong == 1L)
        assert(MemoryUsage.memoryUsageInteger(BigInt(2).pow(64)).toLong == 2L)
        assert(MemoryUsage.memoryUsageInteger2(BigInt(2).pow(64)).toLong == 2L)
        assert(MemoryUsage.memoryUsageInteger(BigInt(2).pow(64) + 1).toLong == 2L)
        assert(MemoryUsage.memoryUsageInteger2(BigInt(2).pow(64) + 1).toLong == 2L)
    }

    test("MemoryUsage.memoryUsageInteger(x) == MemoryUsage.memoryUsageInteger2(x)") {
        forAll { (x: BigInt) =>
            assert(
              MemoryUsage.memoryUsageInteger(x).toLong == MemoryUsage.memoryUsageInteger2(x).toLong
            )
            assert(
              MemoryUsage.memoryUsageInteger(-x).toLong == MemoryUsage
                  .memoryUsageInteger2(-x)
                  .toLong
            )
        }
    }

    test("a string is sized by its code points in variants A to C, by its UTF-8 bytes / 4 after") {
        // 2 code points, 3 UTF-16 units and 5 UTF-8 bytes
        val mixed = "\uD83D\uDE00a"
        assert(MemoryUsage.memoryUsageString(mixed).toLong == 2L)

        // 4 code points, 8 UTF-16 units and 16 UTF-8 bytes
        val emoji = "\uD83D\uDE00" * 4
        assert(MemoryUsage.memoryUsageString(emoji).toLong == 4L)

        def term(string: String) = Program
            .parseUplc(
              s"""(program 1.1.0
                 |  [ (lam c [ (lam r (con unit ()))
                 |      [ [ (builtin appendString) (con string "$string") ] (con string "$string") ] ])
                 |    (con unit ()) ])""".stripMargin
            )
            .toOption
            .get
            .deBruijnedProgram
            .term
        def budget(string: String, language: Language, pv: MajorProtocolVersion): ExUnits = {
            val params = MachineParams.fromCostModels(
              CardanoInfo.mainnet.protocolParams.costModels,
              language,
              pv
            )
            val vm = language match
                case Language.PlutusV1 => PlutusVM.makePlutusV1VM(params, pv)
                case Language.PlutusV2 => PlutusVM.makePlutusV2VM(params, pv)
                case _                 => PlutusVM.makePlutusV3VM(params, pv)
            val spender = new CountingBudgetSpender
            vm.evaluateDeBruijnedTerm(term(string), spender, NoLogger)
            spender.getSpentBudget
        }
        // With the cost models of mainnet. The two sizes agree on `emoji`, 4 code points and
        // 16 bytes / 4, and differ on `mixed`, 2 code points and 5 bytes / 4.
        val (byCodePoints, byBytes) = (ExUnits(1208, 416928), ExUnits(1206, 297014))
        for (language, pv, expected) <- Seq(
              (Language.PlutusV1, MajorProtocolVersion.valentinePV, byCodePoints), // A
              (Language.PlutusV2, MajorProtocolVersion.plominPV, byCodePoints), // B
              (Language.PlutusV3, MajorProtocolVersion.plominPV, byCodePoints), // C
              (Language.PlutusV1, MajorProtocolVersion.vanRossemPV, byBytes), // D
              (Language.PlutusV3, MajorProtocolVersion.vanRossemPV, byBytes) // E
            )
        do
            assert(budget(emoji, language, pv) == ExUnits(1212, 656756), s"$language at $pv")
            assert(budget(mixed, language, pv) == expected, s"$language at $pv")
    }

    test("memory usage of Data is that of the recursive definition it replaced") {
        forAll { (d: Data) =>
            assert(MemoryUsage.memoryUsageData(d).toLong == recursiveMemoryUsage(d))
            assert(MemoryUsage.memoryUsageDataNodeCount(d).toLong == recursiveNodeCount(d))
        }
    }

    // The recursive definitions that `memoryUsageData` and `memoryUsageDataNodeCount` replaced
    // (#398), kept as oracles: 4 per node plus the size of each leaf, and 1 per node.
    private def recursiveMemoryUsage(d: Data): Long = {
        val content = d match
            case Data.I(i)         => MemoryUsage.memoryUsageInteger(i).toLong
            case Data.B(bs)        => MemoryUsage.memoryUsageByteString(bs).toLong
            case Data.Constr(_, l) => l.toScalaList.map(recursiveMemoryUsage).sum
            case Data.Map(l) =>
                l.toScalaList.map((k, v) => recursiveMemoryUsage(k) + recursiveMemoryUsage(v)).sum
            case Data.List(l) => l.toScalaList.map(recursiveMemoryUsage).sum
        4L + content
    }

    private def recursiveNodeCount(d: Data): Long = {
        val children = d match
            case Data.I(_) | Data.B(_) => 0L
            case Data.Constr(_, l)     => l.toScalaList.map(recursiveNodeCount).sum
            case Data.Map(l) =>
                l.toScalaList.map((k, v) => recursiveNodeCount(k) + recursiveNodeCount(v)).sum
            case Data.List(l) => l.toScalaList.map(recursiveNodeCount).sum
        1L + children
    }
}
