package scalus.compiler.sir.lowering
package typegens

import scalus.compiler.sir.*
import scalus.uplc.Constant

/** The forms of the fields of a `@UplcRepr(UplcConstrOnDefault)` type.
  *
  * The value is a native `Constr(tag, fields)`, as with `UplcConstr`. They differ in what a field
  * holds when its type is a type parameter:
  *   - with `UplcConstr`, the field has the type argument's own form, a plain integer in
  *     `Cell[BigInt]`. Generic code does not know the type argument, so it can neither make nor
  *     read such a field, and a `Cell` is rebuilt where concrete code meets generic code;
  *   - with `UplcConstrOnDefault`, the field has the form in which generic code holds a value of an
  *     abstract type (`defaultTypeVarReperesentation`): `Data`, and a function that takes and
  *     returns its values so.
  *
  * So the forms come from the declaration alone, and never from the type arguments. Generic and
  * concrete code agree on them, and the constructor converts its arguments to them.
  */
private[lowering] object UplcConstrOnDefault {

    /** The name in the `uplcRepr` annotation. */
    val Name = "UplcConstrOnDefault"

    /** The form of a field whose type is a type parameter. */
    val TypeParameterRepr: LoweredValueRepresentation =
        TypeVarRepresentation(SIRType.TypeVarKind.Fixed)

    /** Whether `anns` asks for this form. */
    def isIn(anns: AnnotationsDecl): Boolean = anns.data.get("uplcRepr") match
        case Some(SIR.Const(Constant.String(Name), _, _)) => true
        case _                                            => false

    /** Whether the type is declared, or annotated where it is used, with this form. A constructor
      * of an enum has the form of its enum.
      */
    def appliesTo(tp: SIRType): Boolean = tp match
        case SIRType.CaseClass(decl, _, optParent) =>
            isIn(decl.annotations) || optParent.exists(appliesTo)
        case SIRType.SumCaseClass(decl, _)         => isIn(decl.annotations)
        case SIRType.Annotated(inner, anns)        => isIn(anns) || appliesTo(inner)
        case SIRType.TypeLambda(_, body)           => appliesTo(body)
        case SIRType.TypeProxy(ref) if ref != null => appliesTo(ref)
        case _                                     => false

    /** Whether `value` is in this form: its type says so, or a field of its representation has the
      * type parameter's form where the type's own form is another.
      */
    def isFormOf(value: LoweredValue)(using LoweringContext): Boolean =
        appliesTo(value.sirType) || isFormOf(value.sirType, value.representation)

    def isFormOf(tp: SIRType, repr: LoweredValueRepresentation)(using LoweringContext): Boolean =
        repr match
            case proxy: SumCaseClassRepresentation.SumReprProxy => isFormOf(tp, proxy.ref)
            case sum: SumCaseClassRepresentation.SumUplcConstr
                if sum.variants.values.exists(_.fieldReprs.contains(TypeParameterRepr)) =>
                val own = SumUplcConstrOps.buildSumUplcConstr(tp)
                sum.variants.exists { (tag, variant) =>
                    own.variants.get(tag).exists { ownVariant =>
                        variant.fieldReprs.zip(ownVariant.fieldReprs).exists { (field, ownField) =>
                            field == TypeParameterRepr && ownField != TypeParameterRepr
                        }
                    }
                }
            case _ => false

    /** The form of the field `param`, unless it is a recursive field of an enum, which the caller
      * ties to the form of the enum.
      */
    def fieldRepr(param: TypeBinding)(using LoweringContext): LoweredValueRepresentation = {
        val tp = declaredType(param.tp)
        SirTypeUplcGenerator.resolveFieldRepr(param, tp).getOrElse {
            if isTypeParameter(tp) then TypeParameterRepr
            else SirTypeUplcGenerator.defaultRepresentation(tp)
        }
    }

    /** Converts an argument of the constructor to the form of its field.
      *
      * @param fieldType
      *   the type of the field with the type arguments of the constructed value
      */
    def adoptArgument(
        arg: LoweredValue,
        fieldType: SIRType,
        repr: LoweredValueRepresentation,
        pos: SIRPosition
    )(using LoweringContext): LoweredValue = {
        val value = if isTypeParameter(fieldType) then arg else arg.maybeUpcast(fieldType, pos)
        repr match
            case TypeParameterRepr =>
                val converted =
                    if SIRType.isPolyFunOrFun(value.sirType) then value.toRepresentation(repr, pos)
                    else
                        value
                            .toRepresentation(
                              SirTypeUplcGenerator.defaultTypeVarReperesentation(value.sirType),
                              pos
                            )
                            .toRepresentation(repr, pos)
                if converted.representation == repr then converted
                else new RepresentationProxyLoweredValue(converted, repr, pos)
            case _ => value.toRepresentation(repr, pos)
    }

    private def isTypeParameter(tp: SIRType): Boolean = tp match
        case _: SIRType.TypeVar | SIRType.FreeUnificator => true
        case SIRType.TypeProxy(ref) if ref != null       => isTypeParameter(ref)
        case SIRType.Annotated(inner, _)                 => isTypeParameter(inner)
        case _                                           => false

    /** The type with other names for its type variables. The context can hold what the type
      * parameters of the declaration stand for at the place that is lowered now, and the form of
      * the field does not depend on it.
      */
    private def declaredType(tp: SIRType): SIRType =
        SIRType.mapTypeVars(
          tp,
          tv => SIRType.TypeVar(s"${tv.name}$$declared", tv.optId, SIRType.TypeVarKind.Fixed)
        )
}
