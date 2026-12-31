package scalus.compiler.sir.lowering
package typegens

import scalus.compiler.sir.*

import java.util.IdentityHashMap

trait SirTypeUplcGenerator {

    /** Get default representation. Assumed that input parameters of functions and vars and are in
      * this representation.
      */
    def defaultRepresentation(tp: SIRType)(using LoweringContext): LoweredValueRepresentation

    /** Get default representation for data representation of this type. This representation is used
      * when converting to data instrucutres, which holds value as data.
      */
    def defaultDataRepresentation(tp: SIRType)(using LoweringContext): LoweredValueRepresentation

    /** Get default representation for type variable. This representation is used when converting to
      * parameters of scala functions with type parameters. (Usually the same as
      * defaultDataRepresentation, except Lambdas).
      */
    def defaultTypeVarReperesentation(tp: SIRType)(using
        LoweringContext
    ): LoweredValueRepresentation

    def canBeConvertedToData(tp: SIRType)(using
        lctx: LoweringContext
    ): Boolean

    def upcastOne(input: LoweredValue, targetType: SIRType, pos: SIRPosition)(using
        LoweringContext
    ): LoweredValue

    /** Generate constructor for this type — the workhorse, takes pre-lowered arguments.
      * Implementations override this. Always called on `DataDecl.tp` (or a more specific
      * case-class type for Sum→Product dispatch).
      *
      * @param constr - constructor SIR node (carries name, decl, parentTypeArgs, anns, tp)
      * @param loweredArgs - already-lowered constructor arguments, in declaration order.
      *   Length matches `constr.args`.
      * @param optTargetType - optional target type (e.g., for Nil typing where the constr's
      *   declared `tp` is `List[Nothing]`).
      */
    def genConstrLowered(
        constr: SIR.Constr,
        loweredArgs: scala.List[LoweredValue],
        optTargetType: Option[SIRType] = None
    )(using LoweringContext): LoweredValue

    /** Convenience entry point — pre-lowers `constr.args` and delegates to [[genConstrLowered]].
      * Use this when the caller hasn't already lowered the arguments; callers that have pre-lowered
      * arguments (like the main lowering driver) should call [[genConstrLowered]] directly to avoid
      * double-lowering. Marked `final` so all dispatch decisions live in [[genConstrLowered]] and
      * its overrides.
      */
    final def genConstr(
        constr: SIR.Constr,
        optTargetType: Option[SIRType] = None
    )(using lctx: LoweringContext): LoweredValue =
        genConstrLowered(constr, constr.args.map(arg => lctx.lower(arg)), optTargetType)

    def genSelect(sel: SIR.Select, loweredScrutinee: LoweredValue)(using
        LoweringContext
    ): LoweredValue

    def genMatch(
        matchData: SIR.Match,
        loweredScrutinee: LoweredValue,
        optTargetType: Option[SIRType]
    )(using
        LoweringContext
    ): LoweredValue

    /** Check if any lowered argument has a Transparent (wildcard, passthrough) TypeVar
      * representation. When true, the constructor should cascade to UplcConstr representation
      * because Transparent values can't be safely serialized to Data without knowing the caller's
      * concrete substitution. Unwrapped TypeVars are NOT included here — they are in the type's
      * defaultRepresentation form, which is independently navigable; the cascade decision for them
      * is handled by the surrounding generator dispatch (see
      * `LoweringException: cannot convert with TypeVar element` paths if this is widened).
      */
    protected def hasTransparentTypeVarArgs(loweredArgs: scala.List[LoweredValue]): Boolean =
        loweredArgs.exists { arg =>
            arg.representation match
                case tvr: TypeVarRepresentation => tvr.isBuiltin
                case _                          => false
        }

}

/** Sub-trait for typegens that know how to convert their values to other representations directly —
  * i.e., types whose conversion logic doesn't go through `SumDispatch` / `ProdDispatch`. Examples:
  * primitives (Integer, ByteString, ...), Data, Fun, TypeVar, Unit, BLS curve elements,
  * BuiltinValue, BuiltinArray, PackedDataMap.
  *
  * Sum and Prod typegens (DataConstrEmitter, SumCaseUplcConstr*, ProductCase*, OneElementWrapper,
  * SumListEmitter*) extend the base `SirTypeUplcGenerator` *without* this sub-trait — their
  * conversions are owned by `SumDispatch.toRepresentation` / `ProdDispatch.toRepresentation` and
  * exposed via per-emitter `emitConvert` methods. Calling `toRepresentation` on those typegens
  * directly is a compile-time error (no method to call), making the "concentrate Sum/Prod
  * conversion in dispatchers" architectural rule machine-checked.
  */
trait SirTypeUplcConvertingGenerator extends SirTypeUplcGenerator {

    def toRepresentation(
        input: LoweredValue,
        representation: LoweredValueRepresentation,
        pos: SIRPosition
    )(using
        lctx: LoweringContext
    ): LoweredValue

}

object SirTypeUplcGenerator {

    /** Static façades for `lctx.typeGenerator(tp).foo(tp)` (Phase 6). Let callers stop reaching
      * into the per-type generator instance; future commits can replace the implementation (e.g.,
      * direct type-class dispatch) without touching the call sites.
      */
    def canBeConvertedToData(tp: SIRType)(using LoweringContext): Boolean =
        apply(tp).canBeConvertedToData(tp)

    def defaultRepresentation(tp: SIRType)(using LoweringContext): LoweredValueRepresentation =
        apply(tp).defaultRepresentation(tp)

    def defaultDataRepresentation(tp: SIRType)(using LoweringContext): LoweredValueRepresentation =
        apply(tp).defaultDataRepresentation(tp)

    def defaultTypeVarReperesentation(tp: SIRType)(using
        LoweringContext
    ): LoweredValueRepresentation =
        apply(tp).defaultTypeVarReperesentation(tp)

    def upcastOne(
        input: LoweredValue,
        targetType: SIRType,
        pos: SIRPosition
    )(using LoweringContext): LoweredValue =
        apply(input.sirType).upcastOne(input, targetType, pos)

    def genSelect(sel: SIR.Select, loweredScrutinee: LoweredValue)(using
        LoweringContext
    ): LoweredValue =
        apply(loweredScrutinee.sirType).genSelect(sel, loweredScrutinee)

    def genMatch(
        matchData: SIR.Match,
        loweredScrutinee: LoweredValue,
        optTargetType: Option[SIRType]
    )(using LoweringContext): LoweredValue =
        apply(loweredScrutinee.sirType).genMatch(matchData, loweredScrutinee, optTargetType)

    /** Extracts the uplcRepr annotation value from AnnotationsDecl. */
    private def getUplcReprAnnotation(anns: AnnotationsDecl): Option[String] =
        anns.data.get("uplcRepr").collect {
            case SIR.Const(scalus.uplc.Constant.String(spec), _, _) => spec
        }

    /** Resolve a field's representation from its @UplcRepr annotation.
      *
      * Looks in two places, in order: the field-param's own annotations (`param.annotations`), and
      * any `SIRType.Annotated` wrapper on the field's declared type (`param.tp`). The latter is how
      * `List[_] @UplcRepr(UplcConstr)` / `Option[_] @UplcRepr(UplcConstr)` field types express the
      * repr hint — the annotation rides on the type, not on the TypeBinding.
      *
      * Returns None if no annotation, otherwise resolves the annotation to a concrete
      * LoweredValueRepresentation based on the field's type.
      */
    def resolveFieldRepr(param: TypeBinding, paramType: SIRType)(using
        lctx: LoweringContext
    ): Option[LoweredValueRepresentation] = {
        def typeLevelReprSir(t: SIRType): Option[SIR] = t match
            case SIRType.Annotated(_, anns) => anns.data.get("uplcRepr")
            case _                          => None
        val reprSirOpt =
            param.annotations.data
                .get("uplcRepr")
                .orElse(typeLevelReprSir(param.tp))
                .orElse(typeLevelReprSir(paramType))
        reprSirOpt.map { reprSir =>
            resolveReprAnnotation(reprSir, paramType)
        }
    }

    /** Resolve a @UplcRepr annotation SIR value to a concrete LoweredValueRepresentation.
      *
      * Handles:
      *   - String constants (e.g., "UplcConstr", "Data") — type-level repr tags
      *   - SIR.Constr with args (e.g., SumBuiltinList(UplcConstr)) — parameterized reprs
      */
    def resolveReprAnnotation(reprSir: SIR, fieldType: SIRType)(using
        lctx: LoweringContext
    ): LoweredValueRepresentation = {
        reprSir match
            case SIR.Const(scalus.uplc.Constant.String(name), _, _) =>
                resolveReprName(name, fieldType)
            case SIR.Constr(name, _, args, _, _) =>
                val shortName = name.split("\\$?\\.").last
                shortName match
                    case "SumBuiltinList" if args.size == 1 =>
                        val elemType = SumCaseClassRepresentation.SumBuiltinList
                            .retrieveListElementTypeOrThrow(
                              fieldType,
                              SIRPosition.empty,
                              "@UplcRepr(SumBuiltinList) annotation"
                            )
                        val elemRepr = resolveReprAnnotation(args.head, elemType)
                        SumCaseClassRepresentation.SumBuiltinList(elemRepr)
                    case "ProdBuiltinPair" if args.size == 2 =>
                        val (fstType, sndType) =
                            ProductCaseClassRepresentation.ProdBuiltinPair
                                .extractPairComponentTypes(fieldType)
                        val fstRepr = resolveReprAnnotation(args(0), fstType)
                        val sndRepr = resolveReprAnnotation(args(1), sndType)
                        ProductCaseClassRepresentation.ProdBuiltinPair(fstRepr, sndRepr)
                    case _ =>
                        throw LoweringException(
                          s"Unsupported parameterized @UplcRepr annotation: $name",
                          SIRPosition.empty
                        )
            case _ =>
                throw LoweringException(
                  s"Cannot interpret @UplcRepr annotation: $reprSir",
                  SIRPosition.empty
                )
    }

    /** Resolve a @UplcRepr annotation SIR value to the appropriate SirTypeUplcGenerator. */
    private def resolveGeneratorFromAnnotation(reprSir: SIR, tp: SIRType, debug: Boolean)(using
        lctx: LoweringContext
    ): SirTypeUplcGenerator = {
        reprSir match
            case SIR.Const(scalus.uplc.Constant.String(name), _, _) =>
                name match
                    // Use-site annotations are honoured regardless of the target: the runtime
                    // support ops for UplcConstr values are written against them and are lowered
                    // eagerly for every compile. If such a term reaches the output of a target
                    // without UPLC 1.1.0, ProgramFlatCodec refuses to encode it.
                    // No support op uses `UplcConstrOnTypeVarRepr`, so it is ignored there.
                    case UplcConstrOnTypeVarRepr.Name if !lctx.uplc110Available =>
                        SirTypeUplcGenerator(tp, debug)
                    case "UplcConstr" | UplcConstrOnTypeVarRepr.Name =>
                        if SIRType.isSum(tp) then SumCaseUplcConstrEmitter
                        else ProductCaseUplcConstrEmitter
                    case "Data" => DataSirTypeGenerator
                    case _      => SirTypeUplcGenerator(tp, debug)
            case _ =>
                // Parameterized annotations (SumBuiltinList etc.) — fall back to inner type
                SirTypeUplcGenerator(tp, debug)
    }

    /** Resolve a type-level repr name to a concrete LoweredValueRepresentation for a given type. */
    private def resolveReprName(name: String, fieldType: SIRType)(using
        lctx: LoweringContext
    ): LoweredValueRepresentation = {
        name match
            case "UplcConstr" =>
                // Use UplcConstr generator's defaultRepresentation for this type. Honoured
                // regardless of the target - see resolveGeneratorFromAnnotation.
                if SIRType.isSum(fieldType) then
                    SumCaseUplcConstrEmitter.defaultRepresentation(fieldType)
                else ProductCaseUplcConstrEmitter.defaultRepresentation(fieldType)
            case UplcConstrOnTypeVarRepr.Name if !lctx.uplc110Available =>
                SirTypeUplcGenerator.defaultRepresentation(fieldType)
            case UplcConstrOnTypeVarRepr.Name =>
                if SIRType.isSum(fieldType) then
                    SumUplcConstrOps.buildSumUplcConstr(fieldType, onTypeVarRepr = true)
                else
                    ProdUplcConstrOps.buildProdUplcConstrRepr(
                      fieldType,
                      honorFieldAnnotations = true,
                      onTypeVarRepr = true
                    )
            case "Data" =>
                SirTypeUplcGenerator.defaultDataRepresentation(fieldType)
            case "DataData" =>
                SumCaseClassRepresentation.DataData
            case "DataConstr" =>
                SumCaseClassRepresentation.DataConstr
            case "Constant" =>
                PrimitiveRepresentation.Constant
            case _ =>
                // Fallback: use the type's own generator
                SirTypeUplcGenerator.defaultRepresentation(fieldType)
    }

    /** Resolves the encoded UplcRepresentation string to the appropriate generator.
      * @param isSum
      *   true when resolving for a SumCaseClass type, false for a CaseClass (product) type
      */
    private def resolveUplcRepresentation(
        encoded: String,
        tp: SIRType,
        constrDecl: ConstrDecl,
        typeArgs: List[SIRType],
        debug: Boolean,
        isSum: Boolean = false
    )(using lctx: LoweringContext): SirTypeUplcGenerator =
        encoded match {
            case "ProductCase" => ProductCaseEmitter
            case "SumCase"     => DataConstrEmitter
            case "SumDataList" =>
                // FIXME(X2 follow-up): PackedData hardcodes Data-packed list elements, which is
                // impossible for BLS12-381 G1/G2 element lists (they cannot be Data-encoded). To
                // enable on-chain `bls12_381_G{1,2}_multiScalarMul`, choose the element
                // representation from the element type — native/Constant for BLS elements — and
                // thread it through the emitter, mkCons lowering, and empty-list constant lowering.
                // See docs/internal/UPLC_CORRECTNESS_AUDIT.md (X2).
                new SumBuiltinListEmitter(PrimitiveRepresentation.PackedData)
            case "SumPairDataList"       => SumPairBuiltinListEmitter
            case "PackedDataMap"         => PackedDataMapEmitter
            case "Data"                  => DataSirTypeGenerator
            case "BuiltinArray"          => ProdBuiltinArrayEmitter
            case "ProductCaseOneElement" =>
                // Derive inner type from first constructor parameter
                val paramType = SIRType.substitute(
                  constrDecl.params.head.tp,
                  constrDecl.typeParams.zip(typeArgs).toMap,
                  Map.empty
                )
                val innerGenerator = SirTypeUplcGenerator(paramType, debug)
                OneElementWrapperEmitter(innerGenerator)
            case "UplcConstr" | UplcConstrOnTypeVarRepr.Name =>
                if lctx.uplc110Available then
                    if isSum then SumCaseUplcConstrEmitter
                    else ProductCaseUplcConstrEmitter
                else uplcConstrFallback(encoded, tp, constrDecl, isSum)
            case other =>
                throw IllegalArgumentException(s"Unknown UplcRepresentation: $other")
        }

    /** The generator for a `@UplcRepr(UplcConstr)` or `@UplcRepr(UplcConstrOnTypeVarRepr)` type on
      * a target without UPLC 1.1.0.
      *
      * The annotation is an optimisation hint, so a type that can also be Data-encoded falls back
      * to the structural default (the representation it had before the annotation) with a warning.
      * A type holding a function cannot be Data-encoded at all: `constr`/`case` is its only
      * encoding, and on this target there is none, so lowering fails with the type name rather than
      * emitting a program the ledger will reject.
      */
    private def uplcConstrFallback(
        encoded: String,
        tp: SIRType,
        constrDecl: ConstrDecl,
        isSum: Boolean
    )(using lctx: LoweringContext): SirTypeUplcGenerator = {
        if containsFun(tp, new IdentityHashMap[SIRType, SIRType]()) then
            lctx.requireUplc110(tp, "holds a function")
        val typeName = tp match
            case SIRType.SumCaseClass(decl, _) => decl.name
            case _                             => constrDecl.name
        lctx.warn(
          s"@UplcRepr($encoded) on $typeName ignored: ${lctx.targetLanguage} at protocol " +
              s"version ${lctx.targetProtocolVersion} has no UPLC 1.1.0; using the Data " +
              "representation",
          SIRPosition.empty
        )
        if isSum then DataConstrEmitter else ProductCaseEmitter
    }

    def apply(tp: SIRType, debug: Boolean = false)(using
        lctx: LoweringContext
    ): SirTypeUplcGenerator = {
        val retval = tp match
            case SIRType.Boolean =>
                BooleanSirTypeGenerator
            case SIRType.Integer =>
                IntegerSirTypeGenerator
            case SIRType.ByteString =>
                ByteStringSirTypeGenerator
            case SIRType.String =>
                StringSirTypeGenerator
            case SIRType.Unit =>
                UnitSirTypeGenerator
            case SIRType.SumCaseClass(decl, typeArgs) =>
                // Check for @UplcRepr annotation on the sum type
                getUplcReprAnnotation(decl.annotations)
                    .map { encoded =>
                        // For sum types, we need to pick a constructor to resolve the representation
                        // Use the first constructor if available
                        decl.constructors.headOption match {
                            case Some(constr) =>
                                resolveUplcRepresentation(
                                  encoded,
                                  tp,
                                  constr,
                                  typeArgs,
                                  debug,
                                  isSum = true
                                )
                            case None =>
                                throw IllegalArgumentException(
                                  s"Sum type ${decl.name} has no constructors but has @UplcRepr annotation"
                                )
                        }
                    }
                    .getOrElse {
                        // Existing structural logic
                        val trace = new IdentityHashMap[SIRType, SIRType]()
                        if decl.name == SIRType.Data.name then DataSirTypeGenerator
                        else if decl.name == SumListEmitterCommon.PairListDataDeclName then
                            if !containsFun(tp, trace) then SumPairBuiltinListEmitter
                            else sumUplcConstrOnly(tp)
                        else if decl.name == "scalus.cardano.onchain.plutus.prelude.List" then
                            if !containsFun(tp, trace) then {
                                val elemRepr = elementReprFor(typeArgs.head)
                                elemRepr match
                                    case _: ProductCaseClassRepresentation.ProdUplcConstr |
                                        _: SumCaseClassRepresentation.SumUplcConstr =>
                                        SumCaseUplcConstrEmitter
                                    case _ if isPair(typeArgs.head) =>
                                        SumPairBuiltinListEmitter
                                    case _ => new SumBuiltinListEmitter(elemRepr)
                            } else sumUplcConstrOnly(tp)
                        else if decl.name == SIRType.BuiltinList.name then
                            if isPair(typeArgs.head) then SumPairBuiltinListEmitter
                            else new SumBuiltinListEmitter(elementReprFor(typeArgs.head))
                        else if !containsFun(tp, trace) then DataConstrEmitter
                        else sumUplcConstrOnly(tp)
                    }
            case SIRType.CaseClass(constrDecl, typeArgs, optParent) =>
                // Data constructors are handled by DataSirTypeGenerator
                if constrDecl.name == SIRType.Data.Constr.name
                    || constrDecl.name == SIRType.Data.Map.name
                    || constrDecl.name == SIRType.Data.List.name
                    || constrDecl.name == SIRType.Data.I.name
                    || constrDecl.name == SIRType.Data.B.name
                then DataSirTypeGenerator
                // BuiltinArray has its own generator for proper Data conversion
                else if constrDecl.name == SIRType.BuiltinArray.name
                then ProdBuiltinArrayEmitter
                else
                    // 1. Non-trivial structural constraints (can't be expressed by annotations)
                    resolveWithConstraints(constrDecl, typeArgs)
                        // 2. @UplcRepr annotation
                        .orElse(
                          getUplcReprAnnotation(constrDecl.annotations)
                              .map(encoded =>
                                  resolveUplcRepresentation(
                                    encoded,
                                    tp,
                                    constrDecl,
                                    typeArgs,
                                    debug
                                  )
                              )
                        )
                        // 3. Basic structural inference with diagnostic check
                        .getOrElse {
                            warnIfExpectedAnnotation(constrDecl)
                            resolveBasicStructural(tp, constrDecl)
                        }
            case SIRType.TypeLambda(_, body) =>
                SirTypeUplcGenerator(body, debug)
            case SIRType.TypeProxy(ref) =>
                SirTypeUplcGenerator(ref)
            case SIRType.Fun(input, output) =>
                FunSirTypeGenerator
            case SIRType.TypeVar(_, _, _) =>
                TypeVarSirTypeGenerator
            case SIRType.FreeUnificator =>
                TypeVarSirTypeGenerator
            case SIRType.TypeNothing =>
                TypeNothingSirTypeGenerator
            case SIRType.BLS12_381_G1_Element =>
                BLS12_381_G1_SirTypeGenerator
            case SIRType.BLS12_381_G2_Element =>
                BLS12_381_G2_SirTypeGenerator
            case SIRType.BLS12_381_MlResult =>
                BLS12_381_MLResultSirTypeGenerator
            case SIRType.BuiltinValue =>
                BuiltinValueSirTypeGenerator
            case SIRType.Annotated(tp, anns) =>
                anns.data.get("uplcRepr") match
                    case Some(reprSir) =>
                        resolveGeneratorFromAnnotation(reprSir, tp, debug)
                    case None =>
                        SirTypeUplcGenerator(tp, debug)
            case _ =>
                // TODO: implement
                ???
        if debug then println(s"SirTypeUplcGenerator: ${tp} ->${retval.getClass.getSimpleName}")
        retval
    }

    /** Types that should have @UplcRepr annotation. If we reach here, the annotation wasn't
      * propagated.
      */
    private val expectedAnnotatedTypes = Set(
      "scalus.cardano.onchain.plutus.v1.PubKeyHash",
      "scalus.cardano.onchain.plutus.v3.TxId",
      "scalus.cardano.onchain.plutus.prelude.AssocMap",
      "scalus.cardano.onchain.plutus.prelude.SortedMap",
      "scalus.cardano.onchain.plutus.prelude.Varargs",
      "scalus.cardano.onchain.plutus.v1.Value"
    )

    private def warnIfExpectedAnnotation(constrDecl: ConstrDecl): Unit =
        if expectedAnnotatedTypes.contains(constrDecl.name) then
            System.err.println(
              s"WARNING: ${constrDecl.name} expected @UplcRepr annotation but none found. " +
                  "Falling back to structural inference, which may produce incorrect representation."
            )

    /** Non-trivial structural constraints that can't be expressed by annotations
      * (List/BuiltinList/PairList handling with containsFun/isPairOrTuple2 checks).
      */
    private def resolveWithConstraints(
        constrDecl: ConstrDecl,
        typeArgs: List[SIRType]
    )(using lctx: LoweringContext): Option[SirTypeUplcGenerator] = {
        if constrDecl.name == SIRType.List.NilConstr.name || constrDecl.name == SIRType.List.Cons.name
            || constrDecl.name == SIRType.BuiltinList.Nil.name || constrDecl.name == SIRType.BuiltinList.Cons.name
            || constrDecl.name == SumListEmitterCommon.PairNilName || constrDecl.name == SumListEmitterCommon.PairConsName
        then
            val hasFun = containsFun(constrDecl, new IdentityHashMap[SIRType, SIRType]())
            if hasFun then Some(sumUplcConstrOnly(SIRType.CaseClass(constrDecl, typeArgs, None)))
            else if constrDecl.name == SumListEmitterCommon.PairNilName
                || constrDecl.name == SumListEmitterCommon.PairConsName
            then Some(SumPairBuiltinListEmitter)
            else if (constrDecl.name == SIRType.List.Cons.name || constrDecl.name == SIRType.BuiltinList.Cons.name) && isPair(
                  typeArgs.head
                )
            then Some(SumPairBuiltinListEmitter)
            else if typeArgs.nonEmpty && typeArgs.head != SIRType.TypeNothing then
                Some(new SumBuiltinListEmitter(elementReprFor(typeArgs.head)))
            else if constrDecl.name == SIRType.List.NilConstr.name
                || constrDecl.name == SIRType.BuiltinList.Nil.name
                || constrDecl.name == SumListEmitterCommon.PairNilName
            then
                Some(
                  new SumBuiltinListEmitter(
                    TypeVarRepresentation(SIRType.TypeVarKind.Fixed)
                  )
                )
            else
                throw LoweringException(
                  s"Cannot determine element representation for list constructor ${constrDecl.name} with typeArgs=${typeArgs.map(_.show)}",
                  SIRPosition.empty
                )
        else None
    }

    /** Basic structural inference: ProductCase or ProductCaseUplcConstrOnly based on containsFun.
      */
    private def resolveBasicStructural(
        tp: SIRType,
        constrDecl: ConstrDecl
    )(using LoweringContext): SirTypeUplcGenerator =
        val hasFun = containsFun(constrDecl, new IdentityHashMap[SIRType, SIRType]())
        if hasFun then prodUplcConstrOnly(tp)
        else ProductCaseEmitter

    /** The `*Only` emitters are the ones with no Data form to fall back to, so selecting one on a
      * target without UPLC 1.1.0 is a hard error - see [[LoweringContext.requireUplc110]]. The
      * runtime support bindings never reach here: they are polymorphic, and a type variable does
      * not count as a function.
      */
    private def sumUplcConstrOnly(tp: SIRType)(using lctx: LoweringContext): SirTypeUplcGenerator =
        lctx.requireUplc110(tp, "holds a function")
        SumCaseUplcConstrOnlyEmitter

    private def prodUplcConstrOnly(tp: SIRType)(using
        lctx: LoweringContext
    ): SirTypeUplcGenerator =
        lctx.requireUplc110(tp, "holds a function")
        ProductCaseUplcConstrOnlyEmitter

    def isPairOrTuple2(tp: SIRType): Boolean =
        ProductCaseClassRepresentation.ProdBuiltinPair.isPairOrTuple2(tp)

    def isPrimitiveElementType(tp: SIRType): Boolean = tp match
        case SIRType.Integer | SIRType.ByteString | SIRType.String | SIRType.Boolean => true
        case _                                                                       => false

    /** Compute the element representation for a list element type. Note: only BuiltinPair gets
      * ProdBuiltinPair. Tuple2 gets ProdDataConstr via defaultDataRepresentation because Tuple2 is
      * constr-encoded (Data.Constr(0, [fst, snd])), not pair-encoded.
      */
    def elementReprFor(elemType: SIRType)(using lctx: LoweringContext): LoweredValueRepresentation =
        if isPair(elemType) then
            val (fstType, sndType) =
                ProductCaseClassRepresentation.ProdBuiltinPair.extractPairComponentTypes(elemType)
            ProductCaseClassRepresentation.ProdBuiltinPair(
              elementReprFor(fstType),
              elementReprFor(sndType)
            )
        else if elemType == SIRType.TypeNothing then
            TypeVarRepresentation(SIRType.TypeVarKind.Fixed)
        else
            elemType match
                case tv: SIRType.TypeVar                   => TypeVarRepresentation(tv.kind)
                case SIRType.TypeLambda(_, body)           => elementReprFor(body)
                case SIRType.TypeProxy(ref) if ref != null => elementReprFor(ref)
                case _ =>
                    val gen = SirTypeUplcGenerator(elemType)
                    if gen.canBeConvertedToData(elemType) then
                        gen.defaultDataRepresentation(elemType)
                    else gen.defaultRepresentation(elemType)

    def isPair(tp: SIRType): Boolean =
        SIRType.retrieveConstrDecl(tp) match {
            case Right(constrDecl) => constrDecl.name == SIRType.BuiltinPair.name
            case Left(_)           => false
        }

    private def containsFun(tp: SIRType, trace: IdentityHashMap[SIRType, SIRType]): Boolean = {
        if !(trace.get(tp) eq null) then false
        else
            tp match
                case SIRType.Fun(_, _) => true
                case SIRType.TypeLambda(_, body) =>
                    trace.put(tp, tp)
                    containsFun(body, trace)
                case SIRType.SumCaseClass(decl, typeArgs) =>
                    trace.put(tp, tp)
                    decl.constructors.exists(constr => containsFun(constr, trace)) || typeArgs
                        .exists(ta => containsFun(ta, trace))
                case SIRType.CaseClass(constrDecl, typeArgs, _) =>
                    trace.put(tp, tp)
                    typeArgs.exists(ta => containsFun(ta, trace)) || containsFun(constrDecl, trace)
                case SIRType.TypeProxy(ref) =>
                    containsFun(ref, trace)
                case SIRType.Annotated(tp1, _) =>
                    containsFun(tp1, trace)
                case _ => false
    }

    private def containsFun(
        constrDecl: ConstrDecl,
        trace: IdentityHashMap[SIRType, SIRType]
    ): Boolean = {
        constrDecl.params.exists(tpb => containsFun(tpb.tp, trace)) ||
        constrDecl.typeParams.exists(tp => containsFun(tp, trace))
    }

}
