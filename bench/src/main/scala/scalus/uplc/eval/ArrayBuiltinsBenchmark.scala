package scalus.uplc.eval

import org.openjdk.jmh.annotations.*
import scalus.cardano.ledger.{CardanoInfo, CostModels, ExUnits, Language, MajorProtocolVersion}
import scalus.uplc.builtin.{BuiltinArray, BuiltinList, Builtins, ByteString}
import scalus.uplc.{Constant, DefaultFun, DefaultUni, Term}

import java.util.concurrent.TimeUnit
import scala.annotation.nowarn
import scala.util.Random

/** One call of `multiIndexArray`, on the CEK machine at protocol version 12 (`cek`) and off-chain
  * (`offChain`). As in the Plutus costing benchmark, the array holds 4096 bytestrings of up to 64
  * bytes, and the indices are drawn uniformly over it.
  *
  * For y indices, the reference cost model charges 326163 + 12304 y + 2 y^2 CPU units, about
  * picoseconds: 0.34 us at 1 index, 0.45 us at 10, 1.6 us at 100, 15 us at 1024. On an Intel
  * i7-9750H, the CEK machine took 0.65, 3.7 and 41 us at 10, 100 and 1024 indices before the loop
  * of `ArrayOps.multiIndexArray`, and 0.43, 1.5 and 13 us with it; off-chain 0.29, 3.1 and 40 us
  * before, 0.10, 1.0 and 14 us after.
  */
@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.NANOSECONDS)
class ArrayBuiltinsBenchmark {

    @Param(Array("1", "10", "100", "1024"))
    @nowarn("msg=unset private variable")
    private var indexCount: Int = 0

    private val arraySize = 4096

    /** A machine of protocol version 12 whose cost model has the batch 7 parameters, which
      * mainnet's does not have yet, as in `Batch7BuiltinsTest`: the default parameters of version
      * 12 charge them `Long.MaxValue`
      */
    private val vm = {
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
        val params = MachineParams.fromCostModels(
          costModels,
          Language.PlutusV3,
          MajorProtocolVersion.dijkstraPV
        )
        PlutusVM.makePlutusV3VM(params, MajorProtocolVersion.dijkstraPV)
    }
    private var term: Term = null
    private var array: BuiltinArray[ByteString] = null
    private var indices: BuiltinList[BigInt] = null

    @Setup
    def setup(): Unit = {
        val random = new Random(42)
        val elements = Vector.fill(arraySize)(
          ByteString.unsafeFromArray(random.nextBytes(random.nextInt(65)))
        )
        val is = List.fill(indexCount)(BigInt(random.nextInt(arraySize)))
        array = BuiltinArray.from(elements)
        indices = BuiltinList.from(is)
        term = Term.Apply(
          Term.Apply(
            Term.Force(Term.Builtin(DefaultFun.MultiIndexArray)),
            Term.Const(Constant.Array(DefaultUni.ByteString, elements.map(Constant.ByteString(_))))
          ),
          Term.Const(Constant.List(DefaultUni.Integer, is.map(Constant.Integer(_))))
        )
        // both succeed: a failure would measure the error path
        cek()
        offChain()
    }

    @Benchmark
    def cek(): Term =
        vm.evaluateDeBruijnedTerm(term, RestrictingBudgetSpender(ExUnits.enormous), NoLogger)

    @Benchmark
    def offChain(): BuiltinList[ByteString] = Builtins.multiIndexArray(array, indices)
}
