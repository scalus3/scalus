package scalus.compiler.sir.lowering
package typegens

import scalus.compiler.sir.lowering.LoweredValue.Builder.*
import scalus.compiler.sir.*

object FunSirTypeGenerator extends SirTypeUplcConvertingGenerator {

    override def defaultRepresentation(
        tp: SIRType
    )(using lctx: LoweringContext): LoweredValueRepresentation =
        collect(tp) match {
            case Some((typeVars, input, output)) =>
                val typeVarsList = typeVars.toList
                val (inputTypeVars, _) = SIRType.partitionGround(typeVarsList, input)
                val nInput =
                    if inputTypeVars.isEmpty then input
                    else SIRType.TypeLambda(inputTypeVars, input)
                val (outputTypeVars, _) = SIRType.partitionGround(typeVarsList, output)
                // TODO: handle case when output is type-lambda
                val nOutput =
                    if outputTypeVars.isEmpty then output
                    else SIRType.TypeLambda(outputTypeVars, output)
                LambdaRepresentation(
                  tp,
                  InOutRepresentationPair(
                    SirTypeUplcGenerator(input).defaultRepresentation(nInput),
                    SirTypeUplcGenerator(output).defaultRepresentation(nOutput)
                  )
                )

            case None =>
                throw IllegalStateException(
                  s"Function type generator can't be used for type ${tp.show}",
                )
        }

    override def defaultDataRepresentation(
        tp: SIRType
    )(using LoweringContext): LoweredValueRepresentation =
        throw IllegalStateException(
          "Can't ask defaultDataRepresentaion acceoss function type generator"
        )

    override def defaultTypeVarReperesentation(
        tp: SIRType
    )(using lctx: LoweringContext): LoweredValueRepresentation = {
        // Generic code calls a function with values in the type variable's form, and takes such a
        // value from it.
        val inTypeVarForm = TypeVarRepresentation(SIRType.TypeVarKind.Fixed)
        LambdaRepresentation(tp, InOutRepresentationPair(inTypeVarForm, inTypeVarForm))
    }

    /** `input` in the form `output`, where one of the two is a type variable's. The function is
      * wrapped, as one that is given to a generic function is, where it takes or returns its values
      * in other forms. A `Transparent` form is not known, so there it only changes the name.
      */
    private def throughTypeVar(
        input: LoweredValue,
        output: LoweredValueRepresentation,
        pos: SIRPosition
    )(using LoweringContext): LoweredValue = {
        val isUnknown = input.representation match
            case tvr: TypeVarRepresentation => tvr.isBuiltin
            case _                          => false
        val converted =
            if isUnknown || !SIRType.isPolyFunOrFun(input.sirType) then input
            else
                LoweredValue.alignTypeArgumentsAndRepresentations(
                  input,
                  input.sirType,
                  output,
                  pos
                )
        if converted.representation == output then converted
        else new RepresentationProxyLoweredValue(converted, output, pos)
    }

    override def canBeConvertedToData(tp: SIRType)(using LoweringContext): Boolean = false

    override def toRepresentation(
        input: LoweredValue,
        outputRepresentation: LoweredValueRepresentation,
        pos: SIRPosition
    )(using
        lctx: LoweringContext
    ): LoweredValue = {
        if input.representation == outputRepresentation then input
        else {
            val (typeVars, tpIn, tpOut) = collect(input.sirType)
                .getOrElse(
                  throw LoweringException(
                    s"Function type generator can't convert from ${input.sirType.show} to $outputRepresentation",
                    pos
                  )
                )
            (input.representation, outputRepresentation) match
                case (
                      LambdaRepresentation(inFunTp, inCanonicalPair),
                      LambdaRepresentation(outFunTp, outCanonicalPair)
                    ) =>
                    if inCanonicalPair.inRepr.isCompatibleOn(
                          SIRType.FreeUnificator,
                          outCanonicalPair.inRepr,
                          pos
                        ) &&
                        inCanonicalPair.outRepr.isCompatibleOn(
                          SIRType.FreeUnificator,
                          outCanonicalPair.outRepr,
                          pos
                        )
                    then new RepresentationProxyLoweredValue(input, outputRepresentation, pos)
                    else
                        val newInName = lctx.uniqueVarName("x")
                        lvLamAbs(
                          newInName,
                          tpIn,
                          outCanonicalPair.inRepr,
                          x =>
                              lvApply(
                                input,
                                x.toRepresentation(inCanonicalPair.inRepr, pos),
                                pos,
                                Some(tpOut),
                                Some(inCanonicalPair.outRepr)
                              ).toRepresentation(outCanonicalPair.outRepr, pos),
                          pos
                        )
                case (
                      inLambda: LambdaRepresentation,
                      tvr: TypeVarRepresentation
                    ) =>
                    if tvr.isBuiltin then input
                    else throughTypeVar(input, tvr, pos)
                case (
                      tvr: TypeVarRepresentation,
                      LambdaRepresentation(outInRepr, outOutRepr)
                    ) =>
                    throughTypeVar(input, outputRepresentation, pos)
                case (tvr1: TypeVarRepresentation, tvr2: TypeVarRepresentation) =>
                    if tvr2.isBuiltin then input
                    else throughTypeVar(input, tvr2, pos)
                case _ =>
                    throw LoweringException(
                      s"Unfunctional representation target (${outputRepresentation}) during conversion for ${input.sirType.show} from ${input.representation} to $outputRepresentation",
                      pos
                    )

        }
    }

    private def collect(tp: SIRType): Option[(Set[SIRType.TypeVar], SIRType, SIRType)] = {
        tp match {
            case SIRType.Fun(input, output) =>
                Some((Set.empty, input, output))
            case SIRType.TypeLambda(typeVars, body) =>
                collect(body).map { case (bTypeVars, input, output) =>
                    (typeVars.toSet ++ bTypeVars, input, output)
                }
            case SIRType.Annotated(tp1, _) => collect(tp1)
            case SIRType.TypeProxy(ref) =>
                if ref == null then None
                else collect(ref)
            case tv: SIRType.TypeVar =>
                Some(Set.empty, SIRType.FreeUnificator, SIRType.FreeUnificator)
            case _ => None
        }
    }

    override def upcastOne(input: LoweredValue, targetType: SIRType, pos: SIRPosition)(using
        lctx: LoweringContext
    ): LoweredValue = {
        // For function types, we need to create a wrapper due to variance:
        // Fun(A1, B1) <: Fun(A2, B2) if A2 <: A1 (contravariant) and B1 <: B2 (covariant)
        // Wrapper: \x:A2 -> upcast[B1, B2](originalFunc(upcast[A2, A1](x)))

        (input.sirType, targetType) match {
            case (SIRType.Fun(inType1, outType1), SIRType.Fun(inType2, outType2)) =>
                val argName = lctx.uniqueVarName("upcast_arg")
                val inRepr2 = SirTypeUplcGenerator.defaultRepresentation(inType2)
                val outRepr2 = SirTypeUplcGenerator.defaultRepresentation(outType2)
                val outRepr1 = SirTypeUplcGenerator.defaultRepresentation(outType1)

                lvLamAbs(
                  argName,
                  inType2,
                  inRepr2,
                  arg =>
                      // Upcast argument from A2 to A1 (contravariant position)
                      val convertedArg = arg.maybeUpcast(inType1, pos)
                      // Apply original function
                      val result = lvApply(
                        input,
                        convertedArg,
                        pos,
                        Some(outType1),
                        Some(outRepr1)
                      )
                      // Upcast result from B1 to B2 (covariant position). Also align the
                      // representation: maybeUpcast only fixes the SIR type via structural
                      // unification — for `Integer → FreeUnificator` that succeeds trivially,
                      // leaving the repr as `Constant` even though the wrapper declares
                      // `outRepr2 = TypeVarRepresentation(Fixed)`. Without this alignment, the
                      // top-level coercion later sees a `Constant`-repr value with
                      // FreeUnificator sirType and throws in TypeVarSirTypeGenerator.
                      result.maybeUpcast(outType2, pos).toRepresentation(outRepr2, pos)
                  ,
                  pos
                )

            case _ =>
                throw LoweringException(
                  s"Function type upcast requires both types to be functions: ${input.sirType.show} to ${targetType.show}",
                  pos
                )
        }
    }

    override def genConstrLowered(
        constr: SIR.Constr,
        loweredArgs: scala.List[LoweredValue],
        optTargetType: Option[SIRType]
    )(using lctx: LoweringContext): LoweredValue = {
        throw LoweringException(
          s"Constr can't be generated for function type: name=${constr.name}, tp=${constr.tp.show}",
          constr.anns.pos
        )
    }

    override def genSelect(sel: SIR.Select, loweredScrutinee: LoweredValue)(using
        LoweringContext
    ): LoweredValue = {
        throw LoweringException(
          s"Function type have no fields",
          sel.anns.pos
        )
    }

    override def genMatch(
        matchData: SIR.Match,
        loweredScrutinee: LoweredValue,
        optTargetType: Option[SIRType]
    )(using
        LoweringContext
    ): LoweredValue = {
        throw LoweringException(
          s"Function can't be matched",
          matchData.anns.pos
        )
    }

}
