package scalus.compiler.sir.lowering

import org.scalatest.funsuite.AnyFunSuite
import scalus.*
import scalus.cardano.onchain.plutus.prelude.*
import scalus.compiler.{Compile, Options, UplcRepr, UplcRepresentation}
import scalus.uplc.{Constant, PlutusV3, Term}
import scalus.uplc.Term.asTerm
import scalus.uplc.builtin.Data
import scalus.uplc.builtin.Data.toData
import scalus.uplc.eval.{PlutusVM, Result}

case class UnitTypeArgTagged[A](value: A, tag: BigInt)

@Compile
object UnitTypeArgFixtures {
    def unitBare(c: Boolean): UnitTypeArgTagged[Unit] = UnitTypeArgTagged((), BigInt(1))
    def useUnitBare(d: Data): Data = unitBare(true).tag.toData

    def unitInOption(c: Boolean): Option[UnitTypeArgTagged[Unit]] =
        if c then Option.Some(UnitTypeArgTagged((), BigInt(1))) else Option.None
    def useUnitInOption(d: Data): Data = unitInOption(true) match
        case Option.Some(r) => r.tag.toData
        case Option.None    => d

    def unitTuple(c: Boolean): Option[(Unit, BigInt)] =
        if c then Option.Some(((), BigInt(1))) else Option.None
    def useUnitTuple(d: Data): Data = unitTuple(true) match
        case Option.Some(r) => r._2.toData
        case Option.None    => d

    def optUnit(c: Boolean): Option[Unit] = if c then Option.Some(()) else Option.None
    def useOptUnit(d: Data): Data = optUnit(true) match
        case Option.Some(r) => BigInt(1).toData
        case Option.None    => d

    def wrap[A](a: A): Option[A] = Option.Some(a)
    def useWrapUnit(d: Data): Data = wrap(()) match
        case Option.Some(r) => BigInt(1).toData
        case Option.None    => d

    def useListOfUnit(d: Data): Data = List.Cons((), List.Cons((), List.Nil)).length.toData

    def check(c: Boolean): Unit = if c then () else fail("check")
    def checked[A](c: Boolean, a: A): A = if c then a else fail("checked")

    /** Unit to Data of an expression that can fail: `check` must still run. */
    def wrapChecked(n: BigInt): Option[Unit] = wrap(check(n == BigInt(1)))

    /** Data to Unit of an expression that can fail: `checked` must still run. */
    def unitFromChecked(n: BigInt): Unit = checked(n == BigInt(1), ())

    /** `getOrElse` of a native `Option` is an intrinsic whose type parameter is `Unwrapped`. */
    def nativeGetOrElse(@UplcRepr(UplcRepresentation.UplcConstr) o: Option[Unit]): Option[Unit] =
        Option.Some(o.getOrElse(()))
    def useNativeGetOrElse(c: Boolean): Option[Unit] =
        nativeGetOrElse(if c then Option.Some(()) else Option.None)

    /** `foldLeft` of a native list is an intrinsic whose accumulator type is `Unwrapped`. */
    def nativeFoldUnit(xs: List[BigInt] @UplcRepr(UplcRepresentation.UplcConstr)): Option[Unit] =
        Option.Some(xs.foldLeft(())((acc, x) => acc))
    def useNativeFoldUnit(d: Data): Option[Unit] = nativeFoldUnit(List.Cons(BigInt(1), List.Nil))

    /** In the intrinsic, `combiner(acc, ...)` refers to the `Unwrapped` accumulator by name, so its
      * label must stay the native form of `B`, not the Data form.
      */
    def nativeFoldInt(xs: List[BigInt] @UplcRepr(UplcRepresentation.UplcConstr)): Option[BigInt] =
        Option.Some(xs.foldLeft(BigInt(0))((acc, x) => acc + x))
    def useNativeFoldInt(d: Data): Option[BigInt] = nativeFoldInt(List.Cons(BigInt(3), List.Nil))
}

/** A `Unit` as the argument of a type parameter: `Tagged[Unit]`, `(Unit, BigInt)`, `Option[Unit]`.
  * See https://github.com/scalus3/scalus/issues/552.
  */
class UnitTypeArgLoweringTest extends AnyFunSuite {
    private given PlutusVM = PlutusVM.makePlutusV3VM()

    private def eval(t: Term): Term =
        t.evaluateDebug match
            case Result.Success(v, _, _, _) => v
            case other                      => fail(s"evaluation failed: $other")

    private def data(d: Data): Term = Term.Const(Constant.Data(d))

    private val arg = BigInt(7).toData.asTerm
    private val one = data(BigInt(1).toData)

    private val allOptions = Seq(Options.default, Options.release, Options.debug)

    test("Tagged[Unit] returned from a function") {
        for options <- allOptions do
            given Options = options
            val t = PlutusV3.compile(UnitTypeArgFixtures.useUnitBare).program.term
            assert(eval(t $ arg) == one, s"options $options")
    }

    test("Option[Tagged[Unit]]") {
        for options <- allOptions do
            given Options = options
            val t = PlutusV3.compile(UnitTypeArgFixtures.useUnitInOption).program.term
            assert(eval(t $ arg) == one, s"options $options")
    }

    test("Option[(Unit, BigInt)]") {
        for options <- allOptions do
            given Options = options
            val t = PlutusV3.compile(UnitTypeArgFixtures.useUnitTuple).program.term
            assert(eval(t $ arg) == one, s"options $options")
    }

    test("Option[Unit]") {
        for options <- allOptions do
            given Options = options
            val t = PlutusV3.compile(UnitTypeArgFixtures.useOptUnit).program.term
            assert(eval(t $ arg) == one, s"options $options")
    }

    test("Unit passed to a generic function") {
        for options <- allOptions do
            given Options = options
            val t = PlutusV3.compile(UnitTypeArgFixtures.useWrapUnit).program.term
            assert(eval(t $ arg) == one, s"options $options")
    }

    test("List[Unit]") {
        for options <- allOptions do
            given Options = options
            val t = PlutusV3.compile(UnitTypeArgFixtures.useListOfUnit).program.term
            assert(eval(t $ arg) == data(BigInt(2).toData), s"options $options")
    }

    test("Option[Unit] has the encoding of ToData[Option[Unit]]") {
        for options <- allOptions do
            given Options = options
            val t = PlutusV3.compile(UnitTypeArgFixtures.optUnit).program.term
            assert(eval(t $ true.asTerm) == data(Option.Some(()).toData), s"options $options")
            assert(
              eval(t $ false.asTerm) == data((Option.None: Option[Unit]).toData),
              s"options $options"
            )
    }

    test("a Unit converted to Data is still evaluated") {
        for options <- allOptions do
            given Options = options
            val t = PlutusV3.compile(UnitTypeArgFixtures.wrapChecked).program.term
            assert(eval(t $ BigInt(1).asTerm) == data(Option.Some(()).toData), s"options $options")
            assert(
              (t $ BigInt(2).asTerm).evaluateDebug.isFailure,
              s"the failing check was dropped, options $options"
            )
    }

    test("getOrElse of a native Option[Unit], stored in a Data Option") {
        for options <- allOptions do
            given Options = options
            val t = PlutusV3.compile(UnitTypeArgFixtures.useNativeGetOrElse).program.term
            val some = data(Option.Some(()).toData)
            assert(eval(t $ true.asTerm) == some, s"options $options")
            assert(eval(t $ false.asTerm) == some, s"options $options")
    }

    test("foldLeft of a native list to Unit, stored in a Data Option") {
        for options <- allOptions do
            given Options = options
            val t = PlutusV3.compile(UnitTypeArgFixtures.useNativeFoldUnit).program.term
            assert(eval(t $ arg) == data(Option.Some(()).toData), s"options $options")
    }

    test("foldLeft of a native list to BigInt, stored in a Data Option") {
        for options <- allOptions do
            given Options = options
            val t = PlutusV3.compile(UnitTypeArgFixtures.useNativeFoldInt).program.term
            assert(eval(t $ arg) == data(Option.Some(BigInt(3)).toData), s"options $options")
    }

    test("a Unit converted from Data is still evaluated") {
        for options <- allOptions do
            given Options = options
            val t = PlutusV3.compile(UnitTypeArgFixtures.unitFromChecked).program.term
            assert(eval(t $ BigInt(1).asTerm) == Term.Const(Constant.Unit), s"options $options")
            assert(
              (t $ BigInt(2).asTerm).evaluateDebug.isFailure,
              s"the failing check was dropped, options $options"
            )
    }
}
