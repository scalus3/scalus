package scalus.compiler.sir.lowering
package typegens

import scalus.compiler.sir.*
import scalus.uplc.Constant

import scala.collection.mutable

/** The forms of the fields of a `@UplcRepr(UplcConstrOnTypeVarRepr)` type.
  *
  * The value is a native `Constr(tag, fields)`, as with `UplcConstr`. They differ in what a field
  * holds when its type is a type parameter:
  *   - with `UplcConstr`, the field has the type argument's own form, a plain integer in
  *     `Cell[BigInt]`. Generic code does not know the type argument, so it can neither make nor
  *     read such a field, and a `Cell` is rebuilt where concrete code meets generic code;
  *   - with `UplcConstrOnTypeVarRepr`, the field has the type variable's representation, the form
  *     in which generic code holds a value of an abstract type. That is `Data` for a value that has
  *     a `Data` form. A function is held as one that takes and returns its values so, and any other
  *     type with no `Data` form, as a case class with a function, is held in its own form.
  *
  * So the forms come from the declaration alone, and never from the type arguments. Generic and
  * concrete code agree on them, and the constructor converts its arguments to them.
  *
  * Only the annotation asks for these forms. A value made by an annotated type, or at an annotated
  * place, is marked by [[ProductCaseClassRepresentation.ProdUplcConstr.onTypeVarRepr]], and the
  * code that reads it goes by the mark. The fields can't tell: a `UplcConstr` value filled by
  * generic code holds `Data` as well.
  */
private[sir] object UplcConstrOnTypeVarRepr {

    /** The name in the `uplcRepr` annotation. */
    val Name = "UplcConstrOnTypeVarRepr"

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

    /** Whether a constructor makes its value in this form though its type is not declared so: the
      * annotation is on the type that the value is made for, or the constructor adds an element to
      * a list in this form.
      */
    def isAskedFor(
        constr: SIR.Constr,
        loweredArgs: scala.List[LoweredValue],
        target: Option[SIRType]
    )(using lctx: LoweringContext): Boolean =
        lctx.uplc110Available && target.exists(appliesTo) ||
            (constr.name == SIRType.List.Cons.name &&
                loweredArgs.lastOption.exists(tail => isFormOf(tail.representation)))

    /** The type `tp`, for which an expression is lowered, if it is annotated with this form, or is
      * that of a function whose result is. The value is then made in this form at once, and not
      * converted to it at the end.
      *
      * A target without UPLC 1.1.0 has no `Constr`. The annotation is ignored there, as it is on
      * the declaration of a type, and the value is made in the form of its type.
      */
    def annotatedTarget(tp: SIRType)(using lctx: LoweringContext): Option[SIRType] = {
        def isAnnotated(tp: SIRType): Boolean = SIRType.collectPolyOrFun(tp) match
            case Some((_, _, out)) => isAnnotated(out)
            case None =>
                tp match
                    case SIRType.Annotated(_, anns) => isIn(anns)
                    case _                          => false
        Option.when(lctx.uplc110Available && isAnnotated(tp))(tp)
    }

    /** The type of the parameter of `fun`, for which its argument is lowered, if the parameter, or
      * the result of a function that it takes, is annotated with this form.
      *
      * The type of `fun` has no annotations. Those are in the declared type, which its
      * representation has.
      *
      * @param argType
      *   the type of the argument. The type parameters of `fun` stand for what it has at their
      *   places, and the target has that too: an `if` or a `match` gets the type of its target, and
      *   [[checkArgument]] looks there for a function.
      */
    def parameterTarget(fun: LoweredValue, argType: SIRType)(using
        LoweringContext
    ): Option[SIRType] = {
        def annotations(tp: SIRType): Option[AnnotationsDecl] =
            SIRType.collectPolyOrFun(tp) match
                case Some((_, _, out)) => annotations(out)
                case None =>
                    tp match
                        case SIRType.Annotated(_, anns) if isIn(anns) => Some(anns)
                        case _                                        => None
        def annotate(tp: SIRType, anns: AnnotationsDecl): SIRType = tp match
            case SIRType.Fun(in, out)          => SIRType.Fun(in, annotate(out, anns))
            case SIRType.TypeLambda(tps, body) => SIRType.TypeLambda(tps, annotate(body, anns))
            case SIRType.Annotated(_, _)       => tp
            case _                             => SIRType.Annotated(tp, anns)
        def withTypeArguments(tp: SIRType): SIRType =
            SIRUnify.topLevelUnifyType(argType, tp, SIRUnify.Env.empty.withUpcasting) match
                case SIRUnify.UnificationSuccess(env, _) =>
                    // The type parameters of the code around, in generic code
                    val others = env.eqTypes.flatMap((tv, eq) => eq.find(_ != tv).map(tv -> _))
                    // An empty list does not tell what the type parameter stands for.
                    val known = env.filledTypes.filter { (_, tp) =>
                        tp != SIRType.TypeNothing && tp != SIRType.FreeUnificator
                    }
                    SIRType.substitute(tp, others ++ known, Map.empty)
                case SIRUnify.UnificationFailure(_, _, _) => tp
        fun.representation match
            case LambdaRepresentation(declared, _) =>
                for
                    (_, declaredIn, _) <- SIRType.collectPolyOrFun(declared)
                    target <- annotatedTarget(declaredIn)
                    anns <- annotations(target)
                    (_, in, _) <- SIRType.collectPolyOrFun(fun.sirType)
                yield annotate(withTypeArguments(in), anns)
            case _ => None
    }

    /** For each argument of a constructor, the annotated type that it is made for, if this form is
      * asked for there: by the annotation of the field, or for the tail of a list by `target`, the
      * type that the list itself is made for. The argument is then made in this form at once, and
      * not converted to it from `Data`, which can't hold a function.
      *
      * @param tp
      *   the type of the constructed value
      */
    def argumentTargets(
        constr: SIR.Constr,
        tp: SIRType,
        target: Option[SIRType]
    )(using lctx: LoweringContext): scala.List[Option[SIRType]] = {
        def fieldTarget(param: TypeBinding, typeArgs: Map[SIRType.TypeVar, SIRType]) = {
            val (inner, typeAnns) = param.tp match
                case SIRType.Annotated(inner, anns) => (inner, Some(anns))
                case tp                             => (tp, None)
            (Some(param.annotations) ++ typeAnns)
                .find(isIn)
                .map(SIRType.Annotated(SIRType.substitute(inner, typeArgs, Map.empty), _))
        }
        SIRType.collectProd(tp) match
            case Some((_, decl, typeArgs))
                if lctx.uplc110Available && decl.params.length == constr.args.length =>
                val subst = decl.typeParams.zip(typeArgs).toMap
                val targets = decl.params.map(fieldTarget(_, subst))
                if constr.name == SIRType.List.Cons.name && targets.nonEmpty then
                    targets.init :+ targets.last.orElse(target.filter(appliesTo))
                else targets
            case _ => constr.args.map(_ => None)
    }

    /** Whether the function type `tp` mentions the type parameter `tv` in a value of this form. The
      * function then has the functions that `tv` stands for from that value, or gives them to it,
      * and they are held as [[functionRepr]] says.
      */
    def isHeldIn(tp: SIRType, tv: SIRType.TypeVar): Boolean = {
        def mentions(tp: SIRType): Boolean = SIRType.isTypeVarsUsedIn(scala.List(tv), tp)
        tp match
            case SIRType.Fun(in, out)        => isHeldIn(in, tv) || isHeldIn(out, tv)
            case SIRType.TypeLambda(_, body) => isHeldIn(body, tv)
            case SIRType.Annotated(inner, anns) =>
                if isIn(anns) then mentions(inner) else isHeldIn(inner, tv)
            case SIRType.SumCaseClass(_, args) =>
                if appliesTo(tp) then args.exists(mentions) else args.exists(isHeldIn(_, tv))
            case SIRType.CaseClass(_, args, _) =>
                if appliesTo(tp) then args.exists(mentions) else args.exists(isHeldIn(_, tv))
            case _ => false
    }

    /** The form `repr` of a value of the type `tp`, with the functions that stand for type
      * parameters held as [[functionRepr]] says.
      *
      * Generic code can take a function from a value in another native form, as `UplcConstr`, and
      * put it into a value of this form. It does not know that it is a function, so it can't change
      * it, and the function has to come in the form that it is held in.
      *
      * @param tp
      *   the type in the declaration of the generic function
      * @param functions
      *   the type parameters that stand for functions
      */
    def withHeldFunctions(
        repr: LoweredValueRepresentation,
        tp: SIRType,
        functions: Map[SIRType.TypeVar, SIRType]
    ): LoweredValueRepresentation = {
        import ProductCaseClassRepresentation.ProdUplcConstr
        import SumCaseClassRepresentation.{SumReprProxy, SumUplcConstr}
        type Functions = SIRType.TypeVar => Option[SIRType]

        def fields(
            prod: ProdUplcConstr,
            constr: ConstrDecl,
            typeArgs: scala.List[SIRType],
            functions: Functions
        ): ProdUplcConstr = {
            // The type parameters of a constructor have the names of those of its enum.
            val byName = constr.typeParams.map(_.name).zip(typeArgs).toMap
            def ofField(tv: SIRType.TypeVar) = byName.get(tv.name).flatMap(function(_, functions))
            val converted = prod.fieldReprs.zip(constr.params).map { (repr, param) =>
                convert(repr, param.tp, ofField)
            }
            if converted.corresponds(prod.fieldReprs)(_ eq _) then prod
            else prod.copy(fieldReprs = converted)
        }
        @scala.annotation.tailrec
        def function(tp: SIRType, functions: Functions): Option[SIRType] = tp match
            case tv: SIRType.TypeVar                   => functions(tv)
            case SIRType.Annotated(inner, _)           => function(inner, functions)
            case SIRType.TypeProxy(ref) if ref != null => function(ref, functions)
            case _                                     => None
        def convert(
            repr: LoweredValueRepresentation,
            tp: SIRType,
            functions: Functions
        ): LoweredValueRepresentation = (repr, tp) match
            case (TypeParameterRepr, _) => function(tp, functions).fold(repr)(functionRepr)
            case (_, SIRType.Annotated(inner, _))           => convert(repr, inner, functions)
            case (_, SIRType.TypeLambda(_, body))           => convert(repr, body, functions)
            case (_, SIRType.TypeProxy(ref)) if ref != null => convert(repr, ref, functions)
            case (LambdaRepresentation(funTp, pair), SIRType.Fun(in, out)) =>
                val inRepr = convert(pair.inRepr, in, functions)
                val outRepr = convert(pair.outRepr, out, functions)
                if (inRepr eq pair.inRepr) && (outRepr eq pair.outRepr) then repr
                else LambdaRepresentation(funTp, InOutRepresentationPair(inRepr, outRepr))
            case (prod: ProdUplcConstr, SIRType.CaseClass(decl, typeArgs, None))
                if !prod.onTypeVarRepr =>
                fields(prod, decl, typeArgs, functions)
            case (sum: SumUplcConstr, SIRType.SumCaseClass(decl, typeArgs)) if !sum.onTypeVarRepr =>
                val variants = sum.variants.map { (tag, prod) =>
                    tag -> fields(prod, decl.constructors(tag), typeArgs, functions)
                }
                if variants.forall((tag, prod) => prod eq sum.variants(tag)) then sum
                else
                    // The recursive fields have the new form too.
                    val self = SumReprProxy(null)
                    val result = SumUplcConstr(variants.map { (tag, prod) =>
                        tag -> prod.copy(fieldReprs = prod.fieldReprs.map {
                            case proxy: SumReprProxy if proxy.ref eq sum => self
                            case other                                   => other
                        })
                    })
                    self.ref = result
                    result
            case _ => repr
        convert(repr, tp, functions.get)
    }

    /** The forms `pair` of the argument and of the result of a function, changed as
      * [[withHeldFunctions]] says for the type parameters that stand for functions in `argType`,
      * the type of the argument that it is applied to.
      *
      * @param funTp
      *   the type of the function, with its type parameters
      */
    def withFunctionsOf(
        argType: SIRType,
        funTp: SIRType,
        in: SIRType,
        out: SIRType,
        pair: InOutRepresentationPair
    ): InOutRepresentationPair = {
        def hasOtherNative(repr: LoweredValueRepresentation): Boolean = repr match
            case prod: ProductCaseClassRepresentation.ProdUplcConstr => !prod.onTypeVarRepr
            case sum: SumCaseClassRepresentation.SumUplcConstr       => !sum.onTypeVarRepr
            case LambdaRepresentation(_, pair) =>
                hasOtherNative(pair.inRepr) || hasOtherNative(pair.outRepr)
            case _ => false
        if !hasOtherNative(pair.inRepr) && !hasOtherNative(pair.outRepr) then pair
        else
            SIRUnify.topLevelUnifyType(argType, in, SIRUnify.Env.empty.withUpcasting) match
                case SIRUnify.UnificationSuccess(env, _) =>
                    val functions = env.filledTypes.filter { (tv, tp) =>
                        !tv.isBuiltin && SIRType.isPolyFunOrFun(tp) && isHeldIn(funTp, tv)
                    }
                    if functions.isEmpty then pair
                    else
                        InOutRepresentationPair(
                          withHeldFunctions(pair.inRepr, in, functions),
                          withHeldFunctions(pair.outRepr, out, functions)
                        )
                case SIRUnify.UnificationFailure(_, _, _) => pair
    }

    /** Whether a value with the representation `repr` was made in this form. */
    def isFormOf(repr: LoweredValueRepresentation): Boolean = repr match
        case prod: ProductCaseClassRepresentation.ProdUplcConstr => prod.onTypeVarRepr
        case sum: SumCaseClassRepresentation.SumUplcConstr       => sum.onTypeVarRepr
        case proxy: SumCaseClassRepresentation.SumReprProxy =>
            proxy.ref != null && isFormOf(proxy.ref)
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

    /** The representation of a field that is read, where the field has the form `repr` and the type
      * `tp`, with the type arguments of the value. A field of a type parameter's type that is known
      * here gets the representation that describes what it holds.
      */
    def readRepr(tp: SIRType, repr: LoweredValueRepresentation, pos: SIRPosition)(using
        LoweringContext
    ): LoweredValueRepresentation =
        if repr != TypeParameterRepr || isTypeParameter(tp) then repr
        else if SIRType.isPolyFunOrFun(tp) then functionRepr(tp)
        else if hasDataForm(tp) then SirTypeUplcGenerator.defaultTypeVarReperesentation(tp)
        else
            checkOwnForm(tp, pos)
            SirTypeUplcGenerator.defaultRepresentation(tp)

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
                val tp = value.sirType
                val converted =
                    if SIRType.isPolyFunOrFun(tp) then
                        LoweredValue.alignTypeArgumentsAndRepresentations(value, tp, repr, pos)
                    else if hasDataForm(tp) then
                        value
                            .toRepresentation(
                              SirTypeUplcGenerator.defaultTypeVarReperesentation(tp),
                              pos
                            )
                            .toRepresentation(repr, pos)
                    else
                        checkOwnForm(tp, pos)
                        value.toRepresentation(SirTypeUplcGenerator.defaultRepresentation(tp), pos)
                if converted.representation == repr then converted
                else new RepresentationProxyLoweredValue(converted, repr, pos)
            case _ => value.toRepresentation(repr, pos)
    }

    /** The value with the type of its enum, if its type is a constructor of the enum. The type
      * arguments come from the declaration: the parent in the type can be a `List[*]`.
      */
    def withEnumType(value: LoweredValue, pos: SIRPosition)(using LoweringContext): LoweredValue =
        value.sirType match
            case SIRType.CaseClass(decl, typeArgs, Some(parent)) =>
                SIRType.retrieveDataDecl(parent) match
                    case Right(enumDecl) =>
                        val subst = decl.typeParams.zip(typeArgs).toMap
                        val enumArgs =
                            decl.parentTypeArgs.map(SIRType.substitute(_, subst, Map.empty))
                        val enumType = SIRType.SumCaseClass(enumDecl, enumArgs)
                        val up = value.maybeUpcast(enumType, pos)
                        TypeRepresentationProxyLoweredValue(up, enumType, up.representation, pos)
                    case Left(_) => value
            case _ => value

    /** The type as an error message has it: without the annotation, which `show` prints as a mark.
      */
    def shown(tp: SIRType): String = tp match
        case SIRType.Annotated(inner, _)           => shown(inner)
        case SIRType.TypeProxy(ref) if ref != null => shown(ref)
        case _                                     => tp.show

    /** A place where a value in this form, of the type `tp`, is converted to `Data`. */
    final case class DataConversion(tp: SIRType, pos: SIRPosition)

    /** Refuses a value in this form that is about to become `Data` if it can hold a function: the
      * script would fail. The code that converts native values calls it. A value in another form is
      * not looked at.
      *
      * In generic code, whether it holds one depends on the type arguments. Its type parameters are
      * noted, and [[checkArgument]] looks at what they stand for in each call.
      */
    def requireDataForm(value: LoweredValue, pos: SIRPosition)(using LoweringContext): Unit =
        if isFormOf(value.representation) then
            val tp = value.sirType
            if !hasDataForm(tp) then
                throw LoweringException(
                  s"A ${shown(tp)} can't be converted to Data: it holds a function, or another value " +
                      "that has no Data form. If it is passed to a function, annotate the type of " +
                      s"the parameter with @UplcRepr($Name).",
                  pos
                )
            noteTypeParameters(tp, DataConversion(tp, pos))

    /** Refuses the call of `fun` with `arg` where the function needs `Data` and the argument can
      * hold a function: as a value in this form for a parameter that is not annotated, or where a
      * type parameter that [[requireDataForm]] has noted stands for a type with no `Data` form.
      *
      * The parameter has the form that the body of `fun` was lowered with. The form for the type
      * arguments of the call can be another one: a `List[A]` is a builtin list, and a list of
      * functions is not.
      */
    def checkArgument(fun: LambdaRepresentation, arg: LoweredValue, pos: SIRPosition)(using
        LoweringContext
    ): Unit = {
        fun.canonicalRepresentationPair.inRepr match
            case _: ProductCaseClassRepresentation.ProdUplcConstr |
                _: SumCaseClassRepresentation.SumUplcConstr |
                _: SumCaseClassRepresentation.SumReprProxy | _: TypeVarRepresentation |
                _: LambdaRepresentation =>
                ()
            case _ => requireDataForm(arg, pos)
        checkTypeArguments(fun, arg.sirType, pos)
    }

    private def checkTypeArguments(fun: LambdaRepresentation, argType: SIRType, pos: SIRPosition)(
        using lctx: LoweringContext
    ): Unit = {
        def check(tv: SIRType.TypeVar, tp: SIRType): Unit =
            tv.optId.flatMap(id => lctx.dataTypeParameters.get((tv.name, id))).foreach {
                conversion =>
                    if !hasDataForm(tp) then
                        throw LoweringException(
                          s"The type parameter ${tv.name} can't be ${shown(tp)} in this call: the " +
                              s"function converts a ${shown(conversion.tp)} to Data at " +
                              s"${conversion.pos.show}, and ${shown(tp)} has no Data form. Annotate the " +
                              s"type that the value is converted for with @UplcRepr($Name).",
                          pos
                        )
                    // The caller is generic too, and its type parameters have to meet the same.
                    noteTypeParameters(tp, conversion)
            }
        if lctx.dataTypeParameters.nonEmpty then
            for
                (_, in, _) <- SIRType.collectPolyOrFun(fun.funTp)
                env <- SIRUnify.topLevelUnifyType(
                  argType,
                  in,
                  SIRUnify.Env.empty.withUpcasting
                ) match
                    case SIRUnify.UnificationSuccess(env, _)  => Some(env)
                    case SIRUnify.UnificationFailure(_, _, _) => None
            do
                env.filledTypes.foreach(check)
                for (tv, others) <- env.eqTypes; other <- others if other != tv do check(tv, other)
    }

    private def noteTypeParameters(tp: SIRType, conversion: DataConversion)(using
        lctx: LoweringContext
    ): Unit = tp match
        case tv: SIRType.TypeVar =>
            lctx.resolveTypeVarIfNeeded(tv) match
                case SIRType.TypeVar(name, Some(id), _) =>
                    lctx.dataTypeParameters.getOrElseUpdate((name, id), conversion)
                case _: SIRType.TypeVar => // of a builtin: another one can have the same name
                case known              => noteTypeParameters(known, conversion)
        case SIRType.Annotated(inner, _)           => noteTypeParameters(inner, conversion)
        case SIRType.TypeProxy(ref) if ref != null => noteTypeParameters(ref, conversion)
        case SIRType.SumCaseClass(_, args) => args.foreach(noteTypeParameters(_, conversion))
        case SIRType.CaseClass(_, args, _) => args.foreach(noteTypeParameters(_, conversion))
        case _                             => ()

    /** Whether generic code can hold a value of the type as `Data`. */
    def hasDataForm(tp: SIRType)(using LoweringContext): Boolean = {
        val seen = mutable.Set.empty[String]
        def constr(decl: ConstrDecl): Boolean = decl.params.forall(p => check(p.tp))
        def check(tp: SIRType): Boolean = tp match
            case SIRType.Fun(_, _)                     => false
            case SIRType.BLS12_381_MlResult            => false
            case SIRType.Annotated(inner, _)           => check(inner)
            case SIRType.TypeLambda(_, body)           => check(body)
            case SIRType.TypeProxy(ref) if ref != null => check(ref)
            case SIRType.SumCaseClass(decl, args) =>
                args.forall(check) && (!seen.add(decl.name) || decl.constructors.forall(constr))
            case SIRType.CaseClass(decl, args, _) =>
                args.forall(check) && (!seen.add(decl.name) || constr(decl))
            case _ => true
        check(tp)
    }

    /** The representation of a function that is held at a type parameter's place: it takes and
      * returns its values as generic code holds them, and so do the functions among them.
      */
    def functionRepr(tp: SIRType): LoweredValueRepresentation =
        SIRType.collectPolyOrFun(tp) match
            case Some((_, in, out)) =>
                LambdaRepresentation(
                  tp,
                  InOutRepresentationPair(functionRepr(in), functionRepr(out))
                )
            case None => TypeParameterRepr

    /** A type with no `Data` form is held in its own form. If that form depends on a type parameter
      * of the code around, generic and concrete code would not agree on it.
      */
    private def checkOwnForm(tp: SIRType, pos: SIRPosition)(using lctx: LoweringContext): Unit = {
        def mentionsTypeParameter(tp: SIRType): Boolean = tp match
            case _: SIRType.TypeVar =>
                lctx.resolveTypeVarIfNeeded(tp) match
                    case _: SIRType.TypeVar => true
                    case known              => mentionsTypeParameter(known)
            case SIRType.Fun(in, out) => mentionsTypeParameter(in) || mentionsTypeParameter(out)
            case SIRType.Annotated(inner, _)   => mentionsTypeParameter(inner)
            case SIRType.SumCaseClass(_, args) => args.exists(mentionsTypeParameter)
            case SIRType.CaseClass(_, args, _) => args.exists(mentionsTypeParameter)
            case _                             => false
        def dependsOnTypeParameter(tp: SIRType): Boolean = tp match
            case SIRType.Annotated(inner, _) => dependsOnTypeParameter(inner)
            case SIRType.CaseClass(_, args, _) if appliesTo(tp) =>
                args.exists(a => !isHeldAlike(a) && dependsOnTypeParameter(a))
            case SIRType.SumCaseClass(_, args) if appliesTo(tp) =>
                args.exists(a => !isHeldAlike(a) && dependsOnTypeParameter(a))
            case _ => mentionsTypeParameter(tp)
        def isHeldAlike(tp: SIRType): Boolean =
            isTypeParameter(tp) || SIRType.isPolyFunOrFun(tp) || hasDataForm(tp)
        if dependsOnTypeParameter(tp) then
            throw LoweringException(
              s"A field of a type parameter's type in a @UplcRepr($Name) type can't hold a " +
                  s"${tp.show} in generic code: the type has no Data form, and its own form " +
                  "depends on a type parameter that is not known here.",
              pos
            )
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
