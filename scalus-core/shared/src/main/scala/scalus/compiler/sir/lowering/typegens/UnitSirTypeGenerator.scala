package scalus.compiler.sir.lowering
package typegens

import scalus.compiler.sir.*
import scalus.compiler.sir.lowering.LoweredValue.Builder.*
import scalus.uplc.Constant
import scalus.uplc.builtin.Data

/** `Unit` is the constant `()` in UPLC. Its Data form is `Constr 0 []`, the encoding of
  * `ToData[Unit]` and of `()` in Plutus.
  *
  * The Data form is needed where a `Unit` is stored in a Data structure: the field `value: A` of a
  * `Tagged[Unit]`, the element of an `Option[Unit]` or a `List[Unit]`, the argument of a generic
  * function. Unit has one value, so a conversion carries no information: it evaluates its input,
  * which may fail or trace, and yields the constant of the other form. See
  * https://github.com/scalus3/scalus/issues/552.
  */
object UnitSirTypeGenerator extends PrimitiveSirTypeGenerator {

    override def toRepresentation(
        input: LoweredValue,
        outputRepresentation: LoweredValueRepresentation,
        pos: SIRPosition
    )(using lctx: LoweringContext): LoweredValue = {
        import SIRType.TypeVarKind.*
        (input.representation, outputRepresentation) match
            case (ErrorRepresentation, _) => input
            // The bytes of a Transparent (passthrough) value are of unknown form. Unit has one
            // value, so the conversion need not read them: it evaluates the input and gives the
            // constant of the target form.
            case (TypeVarRepresentation(Transparent), out @ TypeVarRepresentation(Fixed)) =>
                new RepresentationProxyLoweredValue(uplcToDataValue(input, pos), out, pos)
            case (TypeVarRepresentation(Transparent), out @ TypeVarRepresentation(Unwrapped)) =>
                new RepresentationProxyLoweredValue(dataToUplcValue(input, pos), out, pos)
            case _ => super.toRepresentation(input, outputRepresentation, pos)
    }

    override def uplcToDataValue(input: LoweredValue, pos: SIRPosition)(using
        LoweringContext
    ): LoweredValue =
        evaluateThen(input, Constant.Data(Data.unit), PrimitiveRepresentation.PackedData, pos)

    override def dataToUplcValue(input: LoweredValue, pos: SIRPosition)(using
        LoweringContext
    ): LoweredValue =
        evaluateThen(input, Constant.Unit, PrimitiveRepresentation.Constant, pos)

    /** `result`, after `input` is evaluated. An input that costs nothing to evaluate (a constant, a
      * variable) is dropped. An input that never returns, such as `fail(...)`, is kept as it is.
      * Any other is passed to a lambda that ignores it, which the inliner keeps because the
      * argument is not pure.
      */
    private def evaluateThen(
        input: LoweredValue,
        result: Constant,
        resultRepr: LoweredValueRepresentation,
        pos: SIRPosition
    )(using LoweringContext): LoweredValue = {
        val resultValue =
            ConstantLoweredValue(SIR.Const(result, SIRType.Unit, AnnotationsDecl(pos)), resultRepr)
        if input.isEffortLess then resultValue
        else if neverReturns(input) then
            new TypeRepresentationProxyLoweredValue(input, SIRType.Unit, resultRepr, pos)
        else
            val ignore = lvLamAbs(
              "_unit",
              input.sirType,
              input.representation,
              _ => resultValue,
              pos
            )
            lvApplyDirect(ignore, input, SIRType.Unit, resultRepr, pos)
    }

    /** The value is an error, or of type `Nothing`, seen through the proxies that only relabel its
      * type or representation and keep its term, and through scope brackets, which put the bindings
      * of their scope around a body that never returns.
      */
    private def neverReturns(value: LoweredValue): Boolean =
        value match
            case _ if value.representation == ErrorRepresentation => true
            case proxy: RepresentationProxyLoweredValue           => neverReturns(proxy.origin)
            case proxy: TypeRepresentationProxyLoweredValue       => neverReturns(proxy.origin)
            case scope: ScopeBracketsLoweredValue                 => neverReturns(scope.body)
            case _                                                => false

}
