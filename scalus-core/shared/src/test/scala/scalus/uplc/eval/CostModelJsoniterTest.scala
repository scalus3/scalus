package scalus.uplc.eval

import com.github.plokhotnyuk.jsoniter_scala.core.{readFromString, writeToString, JsonReaderException, JsonValueCodec}
import org.scalatest.funsuite.AnyFunSuite
import upickle.default.{read, write, ReadWriter}

import scala.reflect.ClassTag

/** The jsoniter codecs of the cost models against the upickle ones: each reads what the other
  * writes.
  */
class CostModelJsoniterTest extends AnyFunSuite {

    /** Every cost model of the two reference builtin cost models. */
    private val referenceModels: Seq[CostModel] = for
        reference <- Seq(BuiltinCostModel.vanRossemReferenceD, BuiltinCostModel.vanRossemReferenceE)
        costingFun <- reference.productIterator.toSeq.collect { case fun: Product => fun }
        model <- costingFun.productIterator.collect { case model: CostModel => model }
    yield model

    private def c(value: Long): CostingInteger = CostingInteger(value)
    private val linear = OneVariableLinearFunction(c(1), c(2))

    private val quadratic = OneVariableQuadraticFunction(c(1), c(2), c(3))
    private val subtracted = SubtractedSizesLinearFunction(c(1), c(2), c(3))
    private val twoLinear = TwoVariableLinearFunction(c(1), c(2), c(3))
    private val orTwo = ConstantOrTwoArguments(c(8), TwoArguments.MultipliedSizes(linear))

    /** One model of every case, so that each tag is read and written whatever the reference models
      * hold.
      */
    private val everyCase: Seq[CostModel] = Seq(
      OneArgument.ConstantCost(c(1)),
      OneArgument.LinearInX(linear),
      OneArgument.QuadraticInX(quadratic),
      TwoArguments.ConstantCost(c(2)),
      TwoArguments.LinearInX(linear),
      TwoArguments.LinearInY(linear),
      TwoArguments.LinearInY2(subtracted),
      TwoArguments.LinearInXAndY(twoLinear),
      TwoArguments.AddedSizes(linear),
      TwoArguments.SubtractedSizes(subtracted),
      TwoArguments.MultipliedSizes(linear),
      TwoArguments.MinSize(linear),
      TwoArguments.MaxSize(linear),
      TwoArguments.LinearOnDiagonal(ConstantOrLinear(c(1), c(2), c(3))),
      TwoArguments.ConstBelowDiagonal(
        ConstantOrTwoArguments(c(7), TwoArguments.ConstAboveDiagonal(orTwo))
      ),
      TwoArguments.ConstAboveDiagonal(orTwo),
      TwoArguments.AboveAndBelowDiagonal(orTwo),
      TwoArguments.ConstOffDiagonal(ConstantOrOneArgument(c(7), OneArgument.LinearInX(linear))),
      TwoArguments.QuadraticInY(quadratic),
      TwoArguments.QuadraticInXAndY(
        TwoVariableQuadraticFunction(c(1), c(2), c(3), c(4), c(5), c(6), c(7))
      ),
      TwoArguments.WithInteractionInXAndY(
        TwoVariableWithInteractionFunction(c(1), c(2), c(3), c(4))
      ),
      ThreeArguments.ConstantCost(c(3)),
      ThreeArguments.LinearInX(linear),
      ThreeArguments.LinearInY(linear),
      ThreeArguments.LinearInZ(linear),
      ThreeArguments.QuadraticInZ(quadratic),
      ThreeArguments.LiteralInYOrLinearInZ(linear),
      ThreeArguments.LinearInMaxYZ(linear),
      ThreeArguments.LinearInYAndZ(twoLinear),
      ThreeArguments.ExpModCost(ExpModCostingFunction(c(1), c(2), c(3))),
      FourArguments.ConstantCost(c(4)),
      FourArguments.LinearInU(linear),
      FiveArguments.ConstantCost(c(5)),
      SixArguments.ConstantCost(c(-6))
    )

    /** `cases` is the number of cases of `A`: the test fails when a case has no sample here. */
    private def checkAgainstUpickle[A <: CostModel: ClassTag: ReadWriter: JsonValueCodec](
        cases: Int
    ): Unit = {
        val models = (referenceModels ++ everyCase).collect { case model: A => model }.distinct
        assert(models.map(_.getClass).distinct.size == cases)
        for model <- models do
            // jsoniter reads what upickle writes, and upickle reads what jsoniter writes
            assert(readFromString[A](write[A](model)) == model)
            assert(read[A](writeToString[A](model)) == model)
            assert(readFromString[A](writeToString[A](model)) == model)
    }

    test("the reference cost models hold models of several arities") {
        assert(referenceModels.size > 100)
        assert(referenceModels.exists(_.isInstanceOf[OneArgument]))
        assert(referenceModels.exists(_.isInstanceOf[TwoArguments]))
        assert(referenceModels.exists(_.isInstanceOf[ThreeArguments]))
    }

    test("OneArgument: the jsoniter codec agrees with the upickle one") {
        checkAgainstUpickle[OneArgument](cases = 3)
    }

    test("TwoArguments: the jsoniter codec agrees with the upickle one") {
        checkAgainstUpickle[TwoArguments](cases = 18)
    }

    test("ThreeArguments: the jsoniter codec agrees with the upickle one") {
        checkAgainstUpickle[ThreeArguments](cases = 9)
    }

    test("FourArguments: the jsoniter codec agrees with the upickle one") {
        checkAgainstUpickle[FourArguments](cases = 2)
    }

    test("FiveArguments: the jsoniter codec agrees with the upickle one") {
        checkAgainstUpickle[FiveArguments](cases = 1)
    }

    test("SixArguments: the jsoniter codec agrees with the upickle one") {
        checkAgainstUpickle[SixArguments](cases = 1)
    }

    test("the text is the same as the upickle one, and a constant cost is a number") {
        // The reference cost model files have a number for a constant cost. What the upickle writer
        // gives for it is not pinned here: `CostModelJsonTest` owns that.
        val function: OneArgument = OneArgument.LinearInX(linear)
        assert(writeToString(function) == write(function))
        assert(
          writeToString(
            function
          ) == """{"type":"linear_in_x","arguments":{"intercept":1,"slope":2}}"""
        )
        val constant: OneArgument = OneArgument.ConstantCost(c(4))
        assert(writeToString(constant) == """{"type":"constant_cost","arguments":4}""")
    }

    test("a cost above 2^53 is written as an exact number, and read from a number or a string") {
        val model: OneArgument = OneArgument.ConstantCost(c(Long.MaxValue))
        val text = writeToString(model)
        assert(text == """{"type":"constant_cost","arguments":9223372036854775807}""")
        assert(readFromString[OneArgument](text) == model)
        // the upickle writer gives a string for it
        assert(write(model) == """{"type":"constant_cost","arguments":"9223372036854775807"}""")
        assert(readFromString[OneArgument](write(model)) == model)
    }

    test("a field of a derived codec reads through the CostingInteger codec") {
        assert(
          readFromString[OneVariableLinearFunction]("""{"intercept":"1","slope":2}""") == linear
        )
    }

    test("a cost in a string must be plain decimal digits") {
        def constant(text: String): String = s"""{"type":"constant_cost","arguments":"$text"}"""
        assert(readFromString[OneArgument](constant("-5")) == OneArgument.ConstantCost(c(-5)))
        val plus = intercept[JsonReaderException](readFromString[OneArgument](constant("+5")))
        assert(plus.getMessage.startsWith("""expected a whole number, got "+5""""), plus.getMessage)
        // U+0665, the Arabic-Indic digit five, which `toLong` reads as 5
        intercept[JsonReaderException](readFromString[OneArgument](constant("\u0665")))
        intercept[JsonReaderException](readFromString[OneArgument](constant("")))
        intercept[JsonReaderException](readFromString[OneArgument](constant("1" * 20)))
    }

    test("an unknown type and a cost that is not whole fail as parse errors") {
        val unknown = intercept[JsonReaderException](
          readFromString[OneArgument]("""{"type":"cubic_in_x","arguments":1}""")
        )
        assert(unknown.getMessage.startsWith("Unexpected type cubic_in_x"), unknown.getMessage)
        intercept[JsonReaderException](
          readFromString[OneArgument]("""{"type":"constant_cost","arguments":1.5}""")
        )
        intercept[JsonReaderException](
          readFromString[OneArgument]("""{"type":"constant_cost","arguments":true}""")
        )
    }
}
