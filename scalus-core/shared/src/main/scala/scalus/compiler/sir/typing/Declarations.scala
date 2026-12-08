package scalus.compiler.sir.typing

import scalus.compiler.sir.{ConstrDecl, DataDecl, SIRPosition, SIRType}
import scalus.compiler.sir.SIRType.{Annotated, CaseClass, Fun, SumCaseClass, TypeLambda, TypeNothing, TypeProxy, TypeVar}

import java.util.IdentityHashMap
import scala.collection.mutable

/** The declarations of one input: the rules of section 8.2 of the design, and the declaration
  * measures of section 9.4.
  *
  * A constructor of a constructor type that belongs to no declaration of the input counts as a
  * product declaration of its own name. Such a constructor is a plain case class, a tuple, the
  * builtin pair or the builtin array. The design defines the rules of a field and the two measures
  * for a declaration only, so this is a choice of the builder.
  *
  * @param all
  *   the first copy of each declaration, in the order met
  * @param copies
  *   each copy of each declaration by name
  * @param constructorCopies
  *   each copy of each constructor by name: in a declaration, a constructor type or a pattern
  */
private[scalus] final class Declarations private (
    all: Vector[DataDecl],
    copies: Map[String, Vector[DataDecl]],
    constructorCopies: Map[String, Vector[ConstrDecl]]
) {
    import Declarations.{isProduct, isTupleName, sameConstructor, sameDeclaration}

    /** The names of the declarations that have a constructor of each name.
      *
      * spec [sir-types.decl.constr-owner]
      */
    private val owners: Map[String, Set[String]] =
        all.flatMap(decl => decl.constructors.map(_.name -> decl.name))
            .groupMapReduce(_._1)(pair => Set(pair._2))(_ ++ _)

    /** The declaration of each constructor name: the first one met, when
      * `[sir-types.decl.constr-owner]` reports two.
      */
    private val owner: Map[String, DataDecl] =
        all.reverseIterator.flatMap(decl => decl.constructors.map(_.name -> decl)).toMap

    /** Each constructor, the first one of each name. */
    private val constructors: Vector[ConstrDecl] = all.flatMap(_.constructors).distinctBy(_.name)

    /** The field types of each constructor, by its name. */
    private val fields: Map[String, List[SIRType]] =
        constructors.map(constr => constr.name -> constr.params.map(p => Types.unfold(p.tp))).toMap

    /** The name of each constructor that belongs to a declaration that is not a product
      * declaration.
      *
      * spec [sir-types.type.parent-present]
      */
    val sumConstructors: Set[String] =
        all.filterNot(isProduct).flatMap(_.constructors.map(_.name)).toSet

    /** The findings of section 8.2, once for each declaration and under its name.
      *
      * spec [sir-types.decl.each] [sir-types.decl.once]
      */
    val findings: Seq[Finding] = all.flatMap(check)

    private def check(decl: DataDecl): Seq[Finding] = {
        val found = Vector.newBuilder[Finding]
        def report(rule: String, pos: SIRPosition, part: Option[SIRType]): Unit =
            found += Finding(rule, Verdict.Violation, None, decl.name, pos, part, None, Nil)
        def hasDuplicate(names: List[String]): Boolean = names.distinct.length != names.length

        // spec [sir-types.decl.unique]
        val unique = !copies.getOrElse(decl.name, Vector.empty).exists(!sameDeclaration(decl, _))
        if !unique then report("sir-types.decl.unique", decl.annotations.pos, None)
        // spec [sir-types.decl.constr-distinct]
        if hasDuplicate(decl.constructors.map(_.name)) then
            report("sir-types.decl.constr-distinct", decl.annotations.pos, None)
        for constr <- decl.constructors do
            val pos = constr.annotations.pos
            // spec [sir-types.decl.constr-unique]: a copy of a declaration that differs already
            // has a report of [sir-types.decl.unique].
            val constrCopies = constructorCopies.getOrElse(constr.name, Vector.empty)
            if unique && constrCopies.exists(!sameConstructor(constr, _)) then
                report("sir-types.decl.constr-unique", pos, None)
            // spec [sir-types.decl.constr-owner]
            if owners.getOrElse(constr.name, Set.empty).size > 1 then
                report("sir-types.decl.constr-owner", pos, None)
            // spec [sir-types.decl.field-distinct]
            if hasDuplicate(constr.params.map(_.name)) then
                report("sir-types.decl.field-distinct", pos, None)
            for param <- constr.params do
                val fieldType = Types.unfold(param.tp)
                // spec [sir-types.decl.field-closed]
                if !Types.freeVariables(fieldType).subsetOf(constr.typeParams.toSet) then
                    report("sir-types.decl.field-closed", pos, Some(fieldType))
                // spec [sir-types.decl.field-mono]
                if Types.parts(fieldType).exists(_.isInstanceOf[TypeLambda]) then
                    report("sir-types.decl.field-mono", pos, Some(fieldType))
            if isProduct(decl) then
                // spec [sir-types.decl.product-params]
                if decl.typeParams.length != constr.typeParams.length then
                    report("sir-types.decl.product-params", pos, None)
            else
                // spec [sir-types.decl.tuple-product]
                if isTupleName(constr.name) then report("sir-types.decl.tuple-product", pos, None)
                val parentArgs = constr.parentTypeArgs.map(Types.unfold)
                // spec [sir-types.decl.parent-arity]
                if parentArgs.length != decl.typeParams.length then
                    report("sir-types.decl.parent-arity", pos, None)
                // spec [sir-types.decl.parent-regular]
                for arg <- parentArgs if arg != TypeNothing && !constr.typeParams.contains(arg) do
                    report("sir-types.decl.parent-regular", pos, Some(arg))
                // spec [sir-types.decl.no-existential]
                val inParent = parentArgs.flatMap(Types.freeVariables).toSet
                for param <- constr.typeParams if !inParent(param) do
                    report("sir-types.decl.no-existential", pos, Some(param))
        found.result()
    }

    /** The name of each declaration, in the order met. */
    def names: Seq[String] = all.map(_.name)

    private val (constructorVariance, declarationVariance) = parameterFlags(strictly = false)

    /** Whether each type parameter is strictly positive, by constructor and by declaration. */
    private val (constructorStrict, declarationStrict) = parameterFlags(strictly = true)

    /** Whether the type parameter `index` of the declaration `name`, or of the constructor `name`
      * of a constructor type, is covariant. A product declaration and its constructor have one
      * name, and their numbers of type parameters can differ: `[sir-types.decl.product-params]`.
      *
      * spec [sir-types.measure.depth-variance]
      *
      * @param constructor
      *   `name` is the name of a constructor of a constructor type
      */
    def isCovariant(name: String, index: Int, constructor: Boolean): Boolean = {
        val table = if constructor then constructorVariance else declarationVariance
        table.get(name).exists(flags => flags.lift(index).contains(true))
    }

    /** Whether each type parameter of the declaration `name` is covariant: each of its occurrences
      * in the field types is positive.
      *
      * spec [sir-types.measure.variance]
      */
    def covariant(name: String): List[Boolean] = declarationVariance(name)

    /** The greatest fixpoint: a parameter is covariant until one of its occurrences is not
      * positive. A parameter of a declaration stands for the parameters of each constructor that
      * the constructor gives to it.
      *
      * @param strictly
      *   compute the strictly positive parameters instead: no occurrence is on the left side of an
      *   arrow, and each passes strictly positive parameters only
      */
    private def parameterFlags(
        strictly: Boolean
    ): (Map[String, List[Boolean]], Map[String, List[Boolean]]) = {
        val ofConstructor =
            constructors.map(c => c.name -> Array.fill(c.typeParams.length)(true)).toMap
        val ofDeclaration = all.map(d => d.name -> Array.fill(d.typeParams.length)(true)).toMap

        def flagged(table: Map[String, Array[Boolean]], name: String)(index: Int): Boolean =
            table.get(name).exists(flags => index < flags.length && flags(index))

        // An occurrence is positive when its path passes the left side of an arrow an even number
        // of times, and passes covariant parameters only. It is strictly positive when its path
        // passes the left side of no arrow.
        def positive(tp: SIRType, variable: TypeVar, sign: Boolean): Boolean = tp match
            case other: TypeVar => other != variable || sign
            case Fun(in, out) =>
                val left =
                    if strictly then !Types.freeVariables(in)(variable)
                    else positive(in, variable, !sign)
                left && positive(out, variable, sign)
            case SumCaseClass(decl, args) =>
                positiveArgs(args, variable, sign, flagged(ofDeclaration, decl.name))
            case CaseClass(constr, args, _) =>
                positiveArgs(args, variable, sign, flagged(ofConstructor, constr.name))
            case TypeLambda(params, body) =>
                params.contains(variable) || positive(body, variable, sign)
            case _ => true

        def positiveArgs(
            args: List[SIRType],
            variable: TypeVar,
            sign: Boolean,
            covariantAt: Int => Boolean
        ): Boolean = args.zipWithIndex.forall { (arg, index) =>
            if covariantAt(index) then positive(arg, variable, sign)
            else !Types.freeVariables(arg)(variable)
        }

        var changed = true
        while changed do
            changed = false
            for
                constr <- constructors
                flags = ofConstructor(constr.name)
                (param, index) <- constr.typeParams.zipWithIndex
                if flags(index) && !fields(constr.name).forall(positive(_, param, sign = true))
            do
                flags(index) = false
                changed = true
            for
                decl <- all
                flags = ofDeclaration(decl.name)
                index <- flags.indices
                if flags(index) && !decl.constructors.forall { constr =>
                    standsFor(decl, constr, index).forall(flagged(ofConstructor, constr.name))
                }
            do
                flags(index) = false
                changed = true
        (ofConstructor.view.mapValues(_.toList).toMap, ofDeclaration.view.mapValues(_.toList).toMap)
    }

    /** The type parameters of `constr` that the type parameter `index` of `decl` stands for. */
    private def standsFor(decl: DataDecl, constr: ConstrDecl, index: Int): Seq[Int] =
        if isProduct(decl) then Seq(index).filter(_ < constr.typeParams.length)
        else
            val passed =
                constr.parentTypeArgs.lift(index).map(Types.freeVariables).getOrElse(Set.empty)
            constr.typeParams.indices.filter(k => passed(constr.typeParams(k)))

    private val positivity: Map[String, Boolean] = strictPositivity()

    /** Whether the declaration `name` is strictly positive: no field type has a bad occurrence of
      * the declaration, or of a declaration that refers back to it. A bad occurrence is on the left
      * side of an arrow, or in a type argument of a parameter that is not strictly positive.
      *
      * spec [sir-types.measure.positivity]
      */
    def strictlyPositive(name: String): Boolean = positivity(name)

    private def strictPositivity(): Map[String, Boolean] = {
        // The declarations that a type names: by a datatype type, or by a constructor type.
        def named(tp: SIRType): List[String] = Types.parts(tp).collect {
            case SumCaseClass(decl, _)                                  => decl.name
            case CaseClass(constr, _, _) if owner.contains(constr.name) => owner(constr.name).name
        }
        val references: Map[String, Set[String]] = all.map { decl =>
            decl.name -> decl.constructors
                .flatMap(c => fields.getOrElse(c.name, Nil))
                .flatMap(named)
                .toSet
        }.toMap
        def reachable(from: String): Set[String] = {
            val seen = mutable.Set.empty[String]
            def visit(name: String): Unit =
                for next <- references.getOrElse(name, Set.empty) if seen.add(next) do visit(next)
            visit(from)
            seen.toSet
        }
        val reaches = all.map(decl => decl.name -> reachable(decl.name)).toMap

        def strict(tp: SIRType, group: Set[String]): Boolean = tp match
            case Fun(in, out) => !named(in).exists(group) && strict(out, group)
            case SumCaseClass(decl, args) =>
                strictArgs(args, group, isStrict(declarationStrict, decl.name))
            case CaseClass(constr, args, _) =>
                strictArgs(args, group, isStrict(constructorStrict, constr.name))
            case TypeLambda(_, body) => strict(body, group)
            case _                   => true

        def isStrict(table: Map[String, List[Boolean]], name: String)(index: Int): Boolean =
            table.get(name).exists(_.lift(index).contains(true))

        def strictArgs(
            args: List[SIRType],
            group: Set[String],
            strictAt: Int => Boolean
        ): Boolean =
            args.zipWithIndex.forall { (arg, index) =>
                if strictAt(index) then strict(arg, group) else !named(arg).exists(group)
            }

        all.map { decl =>
            // The declaration, and each declaration that refers back to it.
            val group = reaches(decl.name).filter(other => reaches(other)(decl.name)) + decl.name
            val fieldTypes = decl.constructors.flatMap(constr => fields.getOrElse(constr.name, Nil))
            decl.name -> fieldTypes.forall(strict(_, group))
        }.toMap
    }
}

private[scalus] object Declarations {

    /** The declarations that `declarations` and `types` name, and each declaration that a field
      * type of them names. Also each constructor of `patterns`.
      *
      * spec [sir-types.decl.each]
      */
    def collect(
        declarations: Iterable[DataDecl],
        types: Iterable[SIRType],
        patterns: Iterable[ConstrDecl] = Nil
    ): Declarations = {
        val collector = new Collector
        declarations.foreach(collector.declaration)
        types.foreach(collector.tpe)
        patterns.foreach(collector.constructor)
        val owned =
            collector.copies.valuesIterator.flatten.flatMap(_.constructors.map(_.name)).toSet
        val standalone = collector.constructorTypes.valuesIterator
            .filterNot(constr => owned(constr.name))
            .map(constr =>
                DataDecl(constr.name, List(constr), constr.typeParams, constr.annotations)
            )
        new Declarations(
          collector.copies.valuesIterator.map(_.head).toVector ++ standalone,
          collector.copies.toMap,
          collector.constructorCopies.toMap
        )
    }

    /** A declaration with one constructor that has the name of the declaration. */
    private[typing] def isProduct(decl: DataDecl): Boolean = decl.constructors match
        case List(constr) => constr.name == decl.name
        case _            => false

    /** The name of a tuple class, `scala.TupleN`. `SIRType.CaseClass` throws for a constructor type
      * of such a name with a parent type.
      *
      * spec [sir-types.decl.tuple-product]
      */
    private[typing] def isTupleName(name: String): Boolean = {
        val prefix = "scala.Tuple"
        name.length > prefix.length && name.startsWith(prefix) &&
        name.drop(prefix.length).forall(_.isDigit)
    }

    /** The type arguments of `constr` that give the datatype type `decl[args]`. A constructor of a
      * product declaration takes `args` as they are: the design does not say this, it is a choice
      * of the builder. `None` when no type arguments give the type, and for a tuple constructor of
      * a sum, which has no constructor type: `[sir-types.decl.tuple-product]`.
      */
    private[typing] def constructorArguments(
        decl: DataDecl,
        constr: ConstrDecl,
        args: List[SIRType]
    ): Option[List[SIRType]] =
        if isProduct(decl) then Option.when(args.length == constr.typeParams.length)(args)
        else if isTupleName(constr.name) then None
        else
            val passed = constr.parentTypeArgs.map(Types.unfold).zip(args)
            val typeArgs =
                constr.typeParams.map(param => passed.collectFirst { case (`param`, arg) => arg })
            Option
                .when(typeArgs.forall(_.isDefined))(typeArgs.flatten)
                .filter { found =>
                    val constructorType = CaseClass(constr, found, Some(decl.tp))
                    Types.hasUpcast(constructorType, SumCaseClass(decl, args))
                }

    /** spec [sir-types.decl.compare-unfolded] [sir-types.decl.compare-renamed] */
    private def sameDeclaration(a: DataDecl, b: DataDecl): Boolean =
        (a eq b) || a.typeParams.length == b.typeParams.length &&
            a.constructors.length == b.constructors.length &&
            a.constructors.lazyZip(b.constructors).forall(sameConstructor)

    /** spec [sir-types.decl.compare-unfolded] [sir-types.decl.compare-renamed] */
    private def sameConstructor(a: ConstrDecl, b: ConstrDecl): Boolean = (a eq b) || {
        // The type parameters of `b` get the names that `a` gives them.
        val renaming = b.typeParams.zip(a.typeParams).toMap[TypeVar, SIRType]
        def sameType(x: SIRType, y: SIRType): Boolean =
            Types.equal(x, SIRType.substitute(Types.unfold(y), renaming, Map.empty))
        a.name == b.name && a.typeParams.length == b.typeParams.length &&
        a.params.length == b.params.length &&
        a.params.lazyZip(b.params).forall((x, y) => x.name == y.name && sameType(x.tp, y.tp)) &&
        a.parentTypeArgs.length == b.parentTypeArgs.length &&
        a.parentTypeArgs.lazyZip(b.parentTypeArgs).forall(sameType)
    }

    /** One run of the collection. It visits each declaration, constructor and proxy once, so it
      * terminates on a declaration that contains itself.
      *
      * spec [sir-types.check.terminates]
      */
    private final class Collector {
        val copies = mutable.LinkedHashMap.empty[String, Vector[DataDecl]]

        /** The constructor of each constructor type, by its name. */
        val constructorTypes = mutable.LinkedHashMap.empty[String, ConstrDecl]

        /** Each copy of each constructor, by its name. */
        val constructorCopies = mutable.LinkedHashMap.empty[String, Vector[ConstrDecl]]

        private val seen = new IdentityHashMap[AnyRef, AnyRef]
        private def isNew(node: AnyRef): Boolean = seen.put(node, node) == null

        def declaration(decl: DataDecl): Unit =
            if isNew(decl) then
                copies(decl.name) = copies.getOrElse(decl.name, Vector.empty) :+ decl
                decl.constructors.foreach(constructor)

        def constructor(constr: ConstrDecl): Unit =
            if isNew(constr) then
                val known = constructorCopies.getOrElse(constr.name, Vector.empty)
                constructorCopies(constr.name) = known :+ constr
                constr.params.foreach(param => tpe(param.tp))
                constr.parentTypeArgs.foreach(tpe)

        def tpe(tp: SIRType): Unit = tp match
            case Annotated(inner, _) => tpe(inner)
            case proxy: TypeProxy =>
                val ref = proxy.ref
                if ref != null && isNew(proxy) then tpe(ref)
            case Fun(in, out) =>
                tpe(in)
                tpe(out)
            case TypeLambda(_, body) => tpe(body)
            case SumCaseClass(decl, args) =>
                declaration(decl)
                args.foreach(tpe)
            case CaseClass(constr, args, parent) =>
                constructorTypes.getOrElseUpdate(constr.name, constr)
                constructor(constr)
                args.foreach(tpe)
                parent.foreach(tpe)
            case _ => ()
    }
}
