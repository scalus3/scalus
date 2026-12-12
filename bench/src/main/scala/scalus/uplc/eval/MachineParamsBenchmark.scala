package scalus.uplc.eval

import org.openjdk.jmh.annotations.Benchmark
import org.openjdk.jmh.annotations.BenchmarkMode
import org.openjdk.jmh.annotations.Mode
import org.openjdk.jmh.annotations.OutputTimeUnit
import org.openjdk.jmh.annotations.Param
import org.openjdk.jmh.annotations.Scope
import org.openjdk.jmh.annotations.Setup
import org.openjdk.jmh.annotations.State
import scalus.cardano.ledger.{CardanoInfo, CostModels, Language, MajorProtocolVersion}

import java.util.concurrent.TimeUnit
import scala.annotation.nowarn

/** Benchmark for [[MachineParams.fromCostModels]]: the build of the machine costs and of the
  * builtin cost model from the cost model array of the mainnet protocol parameters.
  *
  * An evaluator pays this once for each Plutus language and protocol version, not once for each
  * script.
  */
@State(Scope.Benchmark)
class MachineParamsBenchmark:
    @Param(Array("PlutusV1", "PlutusV2", "PlutusV3"))
    @nowarn("msg=unset private variable")
    private var languageName: String = ""
    private var language: Language = Language.PlutusV3
    private var costModels: CostModels = null

    @Setup
    def readCostModels() = {
        language = Language.valueOf(languageName)
        costModels = CardanoInfo.mainnet.protocolParams.costModels
    }

    @Benchmark
    @BenchmarkMode(Array(Mode.AverageTime))
    @OutputTimeUnit(TimeUnit.MICROSECONDS)
    def fromCostModels() =
        MachineParams.fromCostModels(costModels, language, MajorProtocolVersion.vanRossemPV)
