package scalus.uplc.builtin.internal

import scala.quoted.*

/** Macro helpers shared by `ToData.derived` and `FromData.derived` for case classes, including case
  * classes with type parameters.
  *
  * A derived instance is asked for an applied type, such as `Box[A]` in
  * `given [A: ToData]: ToData[Box[A]] = ToData.derived`. The class's constructor and fields name
  * the class's own type parameter; these helpers give them in terms of the applied type, so that
  * the field of type `A` is encoded with the `ToData[A]` in scope.
  */
private[scalus] object CaseClassMacroUtils {

    /** The type arguments of `tpe`, a case class type, one for each type parameter of the class.
      *
      * Aborts with an error at the call site when `tpe` does not give one argument for each type
      * parameter, as for a class with type parameters named without arguments.
      */
    def classTypeArgs(using
        Quotes
    )(tpe: quotes.reflect.TypeRepr, derivation: String): scala.List[quotes.reflect.TypeRepr] = {
        import quotes.reflect.*
        val classSym = tpe.typeSymbol
        val typeParams = classSym.primaryConstructor.paramSymss.headOption
            .filter(_.exists(_.isTypeParam))
            .getOrElse(Nil)
        val typeArgs = tpe.typeArgs
        if typeArgs.size != typeParams.size then
            report.errorAndAbort(
              s"Cannot derive $derivation for ${tpe.show}: ${classSym.fullName} has " +
                  s"${typeParams.size} type parameter(s), the type gives ${typeArgs.size} type argument(s)"
            )
        typeArgs
    }

    /** The case fields of `tpe`, a case class type, in declaration order, each with its type as a
      * member of `tpe`: a field declared with a type parameter of the class has the type argument
      * of `tpe`.
      *
      * Aborts with an error at the call site when `tpe` lacks type arguments (see
      * [[classTypeArgs]]), or when a parameter list after the first has parameters, which the
      * derivation does not support. Empty lists after the first, as in `case class C(a: A)()`, are
      * allowed.
      */
    def caseFields(using
        Quotes
    )(
        tpe: quotes.reflect.TypeRepr,
        derivation: String
    ): scala.List[(quotes.reflect.Symbol, quotes.reflect.TypeRepr)] = {
        import quotes.reflect.*
        val classSym = tpe.typeSymbol
        // without its type arguments, the type of a field like `value: A` is unknown
        classTypeArgs(tpe, derivation)
        if termParamLists(classSym).drop(1).exists(_.nonEmpty) then
            report.errorAndAbort(
              s"Cannot derive $derivation for ${tpe.show}: the constructor of " +
                  s"${classSym.fullName} has parameters after its first parameter list"
            )
        classSym.caseFields.map(field => field -> tpe.memberType(field))
    }

    /** The term parameter lists of the primary constructor of `classSym`. */
    private def termParamLists(using
        Quotes
    )(classSym: quotes.reflect.Symbol): scala.List[scala.List[quotes.reflect.Symbol]] =
        classSym.primaryConstructor.paramSymss.filterNot(_.exists(_.isTypeParam))

    /** A reference to `unapply` of the companion of `tpe`, a case class type, applied to the type
      * arguments of `tpe` when the class has type parameters.
      */
    def unapplyFun(using
        Quotes
    )(tpe: quotes.reflect.TypeRepr, derivation: String): quotes.reflect.Term = {
        import quotes.reflect.*
        val classSym = tpe.typeSymbol
        val unapplyRef = classSym.companionModule.methodMember("unapply") match
            case sym :: _ => sym.termRef
            case Nil =>
                report.errorAndAbort(
                  s"Cannot derive $derivation for ${tpe.show}: the companion of ${classSym.fullName} has no unapply"
                )
        val typeArgs = classTypeArgs(tpe, derivation)
        if typeArgs.isEmpty then Ident(unapplyRef)
        else TypeApply(Ident(unapplyRef), typeArgs.map(Inferred(_)))
    }

    /** The type of `child`, a case class that is a case of the sum type `parentTpe`, with the type
      * arguments that `parentTpe` gives it: for `parentTpe = Maybe[T]` and
      * `case class Just[A](value: A) extends Maybe[A]`, it is `Just[T]`.
      *
      * Aborts with an error at the call site when a type parameter of `child` is not a type
      * argument of its parent type, as in `case class Pair[A, B](a: A, b: B) extends Maybe[A]`.
      */
    def childClassType(using
        Quotes
    )(
        parentTpe: quotes.reflect.TypeRepr,
        child: quotes.reflect.Symbol,
        derivation: String
    ): quotes.reflect.TypeRepr = {
        import quotes.reflect.*
        val typeParams = child.primaryConstructor.paramSymss.headOption
            .filter(_.exists(_.isTypeParam))
            .getOrElse(Nil)
            .map(param => child.typeMember(param.name))
        if typeParams.isEmpty then child.typeRef
        else
            // the parent type as `child` declares it, in terms of its own type parameters
            val declaredParent = child.typeRef
                .appliedTo(typeParams.map(_.typeRef))
                .baseType(parentTpe.typeSymbol)
            val determined = declaredParent.typeArgs
                .zip(parentTpe.typeArgs)
                .collect {
                    case (declared, actual) if typeParams.contains(declared.typeSymbol) =>
                        declared.typeSymbol -> actual
                }
                .toMap
            val typeArgs = typeParams.map { param =>
                determined.getOrElse(
                  param,
                  report.errorAndAbort(
                    s"Cannot derive $derivation for ${parentTpe.show}: the type parameter " +
                        s"${param.name} of ${child.fullName} is not a type argument of its parent " +
                        s"${declaredParent.show}"
                  )
                )
            }
            child.typeRef.appliedTo(typeArgs)
    }

    /** A call of the primary constructor of `tpe`, a case class type, with `args` in its first
      * parameter list, and with each further parameter list empty (see [[caseFields]]).
      */
    def constructorCall(using
        Quotes
    )(
        tpe: quotes.reflect.TypeRepr,
        args: scala.List[quotes.reflect.Term],
        derivation: String
    ): quotes.reflect.Term = {
        import quotes.reflect.*
        val constr = tpe.typeSymbol.primaryConstructor
        val typeArgs = classTypeArgs(tpe, derivation)
        val newTerm = New(Inferred(tpe)).select(constr)
        val applied = if typeArgs.isEmpty then newTerm else newTerm.appliedToTypes(typeArgs)
        val emptyLists = termParamLists(tpe.typeSymbol).drop(1).map(_ => scala.List.empty[Term])
        applied.appliedToArgss(args :: emptyLists)
    }
}
