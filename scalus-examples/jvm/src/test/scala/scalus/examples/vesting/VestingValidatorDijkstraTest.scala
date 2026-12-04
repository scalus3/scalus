package scalus.examples.vesting

import org.scalatest.funsuite.AnyFunSuite
import scalus.*
import scalus.cardano.ledger.MajorProtocolVersion
import scalus.cardano.onchain.plutus.v3.*
import scalus.cardano.onchain.plutus.prelude.*
import scalus.compiler.sir.TargetLoweringBackend
import scalus.compiler.{compileWithOptions, Options}
import scalus.testing.kit.ScalusTest
import scalus.uplc.{PlutusCoreVersion, Program}
import scalus.uplc.builtin.Data.toData
import scalus.uplc.eval.{CaseDataNotSupportedError, PlutusVM, Result}

/** The vesting validator compiled for Dijkstra (protocol version 12), where the lowering cases on
  * `Data`: the testkit wraps the term in a program of Plutus Core 1.2.0, so it runs on a Dijkstra
  * machine. A program of 1.1.0 could not case on `Data` there.
  */
class VestingValidatorDijkstraTest extends AnyFunSuite, ScalusTest {

    override protected def plutusVM: PlutusVM =
        PlutusVM.makePlutusV3VM(MajorProtocolVersion.dijkstraPV)

    private val options = Options(
      targetLoweringBackend = TargetLoweringBackend.SirToUplcV3Lowering,
      targetProtocolVersion = MajorProtocolVersion.dijkstraPV,
      generateErrorTraces = true,
      optimizeUplc = false
    )

    private val compiled = compileWithOptions(options, VestingValidator.validate)

    /** The contexts of [[VestingValidatorTest]] */
    private val cases = new VestingValidatorTest

    test("the testkit wraps a term compiled for Dijkstra in a program of 1.2.0") {
        assert(compiled.scriptV3(using options)().version == PlutusCoreVersion.v120)
    }

    test("a full withdrawal at the end of the vesting period succeeds at Dijkstra") {
        val vestingDatum = Config(
          beneficiary = scalus.testing.kit.TestUtil.mockPubKeyHash(1),
          startTimestamp = BigInt(1609459200000L),
          duration = BigInt(31536000000L),
          initialAmount = BigInt(20_000_000L)
        )
        val context = cases.scriptContext(
          cases.TestCase(
            signatories = List(vestingDatum.beneficiary),
            interval = Interval.after(vestingDatum.startTimestamp + vestingDatum.duration),
            vestingDatum = vestingDatum,
            redeemer = Action(vestingDatum.initialAmount),
            beneficiaryInputAmount = BigInt(1_000_000L)
          )
        )
        val result = compiled.runScript(using options)(context)
        assert(result.isSuccess, result)
        // not vacuous: as a program of 1.1.0 the same term fails, on its case on Data
        val as110 = Program.plutusV3(compiled.toUplc(using options)()) $ context.toData
        assert(as110.version == PlutusCoreVersion.v110)
        as110.evaluateDebug match
            case Result.Failure(_: CaseDataNotSupportedError, _, _, _) =>
            case other => fail(s"expected CaseDataNotSupportedError, got $other")
    }
}
