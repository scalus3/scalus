package scalus.uplc.eval

import org.scalatest.funsuite.AnyFunSuite
import upickle.default.*

/** The upickle codecs of the cost models must read what they write. */
class CostModelJsonTest extends AnyFunSuite {

    private val twoTo53 = 1L << 53

    /** A `Double` holds every integer up to 2^53. Above that the codec must not lose digits. */
    private val costs =
        Seq(0L, 4L, -1L, twoTo53, twoTo53 + 1, -twoTo53 - 1, Long.MaxValue, Long.MinValue)

    private def constantCostTests[A: ReadWriter](name: String, constant: CostingInteger => A)(
        cost: A => CostingInteger
    ): Unit = {
        test(s"$name.ConstantCost round-trips through upickle") {
            for c <- costs do
                val json = write[A](constant(CostingInteger(c)))
                assert(cost(read[A](json)).toLong == c, s"from $json")
        }

        test(s"$name.ConstantCost writes a JSON number, as the Plutus cost model files do") {
            assert(
              write[A](constant(CostingInteger(4))) == """{"type":"constant_cost","arguments":4}"""
            )
        }

        test(s"$name.ConstantCost writes a string when a Double cannot hold the cost") {
            assert(
              write[A](constant(CostingInteger(Long.MaxValue))) ==
                  """{"type":"constant_cost","arguments":"9223372036854775807"}"""
            )
        }

        test(s"$name.ConstantCost reads a JSON number") {
            val model = read[A]("""{"type":"constant_cost","arguments":4}""")
            assert(cost(model).toLong == 4)
        }

        test(s"$name.ConstantCost reads the string that earlier versions wrote") {
            val model = read[A]("""{"type":"constant_cost","arguments":"4"}""")
            assert(cost(model).toLong == 4)
        }
    }

    constantCostTests[OneArgument]("OneArgument", OneArgument.ConstantCost(_)) {
        case OneArgument.ConstantCost(c) => c
        case other                       => fail(s"not a constant cost: $other")
    }
    constantCostTests[TwoArguments]("TwoArguments", TwoArguments.ConstantCost(_)) {
        case TwoArguments.ConstantCost(c) => c
        case other                        => fail(s"not a constant cost: $other")
    }
    constantCostTests[ThreeArguments]("ThreeArguments", ThreeArguments.ConstantCost(_)) {
        case ThreeArguments.ConstantCost(c) => c
        case other                          => fail(s"not a constant cost: $other")
    }
    constantCostTests[FourArguments]("FourArguments", FourArguments.ConstantCost(_)) {
        case FourArguments.ConstantCost(c) => c
        case other                         => fail(s"not a constant cost: $other")
    }
    constantCostTests[FiveArguments]("FiveArguments", FiveArguments.ConstantCost(_)) {
        case FiveArguments.ConstantCost(c) => c
        case other                         => fail(s"not a constant cost: $other")
    }
    constantCostTests[SixArguments]("SixArguments", SixArguments.ConstantCost(_)) {
        case SixArguments.ConstantCost(c) => c
        case other                        => fail(s"not a constant cost: $other")
    }

    private val referenceModels = Seq(
      "vanRossemReferenceD" -> BuiltinCostModel.vanRossemReferenceD,
      "vanRossemReferenceE" -> BuiltinCostModel.vanRossemReferenceE
    )

    for (name, model) <- referenceModels do
        test(s"BuiltinCostModel.$name round-trips through toJsonString and fromJsonString") {
            assert(BuiltinCostModel.fromJsonString(model.toJsonString) == model)
        }

        test(s"BuiltinCostModel.$name.flattenCostModel has the constant costs") {
            val flat = model.flattenCostModel
            // blake2b_256 has a constant memory cost of 4 in the Plutus reference files
            assert(flat.get("blake2b_256-memory-arguments").contains(4L))
            assert(flat.get("addInteger-cpu-arguments-intercept").nonEmpty)
        }
}
