package scalus.compiler.sir.typing

import scalus.compiler.sir.{ConstrDecl, DataDecl, SIRType}
import scalus.compiler.sir.SIRType.{Annotated, CaseClass, FreeUnificator, Fun, SumCaseClass, TypeLambda, TypeNonCaseModule, TypeNothing, TypeProxy, TypeVar}

/** A report of section 8.1 of the design for one part of a type. */
private[scalus] final case class TypeDefect(rule: String, part: SIRType)

/** A source of new type variables for one comparison or one inference.
  *
  * The id of a new variable is below each `Int`, and the plugin gives no such id. The first id is
  * above each such id of the types that the source is made for. So a new variable is no variable of
  * these types, and the same types give the same new variables in each run.
  */
private[typing] final class FreshVariables private (private var next: Long) {

    /** A type variable with the name of `variable` and an id that no other variable has. */
    def apply(variable: TypeVar): TypeVar = {
        val id = next
        next += 1
        TypeVar(variable.name, Some(id), variable.kind)
    }
}

private[typing] object FreshVariables {

    def above(types: SIRType*): FreshVariables = {
        val used =
            for
                tp <- types.iterator
                case variable: TypeVar <- Types.parts(tp)
                id <- variable.optId if id < Int.MinValue
            yield id
        new FreshVariables(used.maxOption.fold(Long.MinValue)(_ + 1))
    }
}

/** The types of the SIR type system: sections 8.1, 8.3 and 8.4 of the design.
  *
  * Each function reads its arguments through [[unfold]] first. So it takes a type as the plugin
  * stores it, and it terminates on a type that contains itself.
  */
private[scalus] object Types {

    /** `tp` with no `Annotated` wrapper and no filled proxy, at each depth. The result is a finite
      * tree. A declaration stays a reference: no function of this object looks into one.
      *
      * A proxy that contains itself has no finite form. It stays in the result, where each function
      * treats it as an unfilled proxy.
      *
      * spec [sir-types.type.read-annotated] [sir-types.type.read-proxy]
      * [sir-types.check.terminates]
      */
    def unfold(tp: SIRType): SIRType = unfold(tp, Nil)

    private def unfold(tp: SIRType, open: List[TypeProxy]): SIRType = tp match
        case Annotated(inner, _) => unfold(inner, open)
        case proxy: TypeProxy =>
            val ref = proxy.ref
            if ref == null || open.exists(_ eq proxy) then proxy
            else unfold(ref, proxy :: open)
        case Fun(in, out)             => Fun(unfold(in, open), unfold(out, open))
        case SumCaseClass(decl, args) => SumCaseClass(decl, args.map(unfold(_, open)))
        case CaseClass(constr, args, parent) =>
            CaseClass(constr, args.map(unfold(_, open)), parent.map(unfold(_, open)))
        case TypeLambda(params, body) => TypeLambda(params, unfold(body, open))
        case _                        => tp

    /** The bodies of two polymorphic types that bind the same number of variables, with one new
      * name for each pair of bound variables.
      */
    private[typing] def bodies(a: TypeLambda, b: TypeLambda): (SIRType, SIRType) =
        bodies(a, b, FreshVariables.above(a, b))

    /** [[bodies]] with the new names from `fresh`. */
    private[typing] def bodies(
        a: TypeLambda,
        b: TypeLambda,
        fresh: FreshVariables
    ): (SIRType, SIRType) = {
        val names = a.params.map(fresh(_))
        def renamed(tp: TypeLambda): SIRType =
            SIRType.substitute(tp.body, tp.params.zip(names).toMap[TypeVar, SIRType], Map.empty)
        (renamed(a), renamed(b))
    }

    /** The type variables of `tp` that no `∀` of `tp` binds. */
    private[typing] def freeVariables(tp: SIRType): Set[TypeVar] = {
        def free(part: SIRType): Set[TypeVar] = part match
            case variable: TypeVar        => Set(variable)
            case TypeLambda(params, body) => free(body) -- params
            case _                        => children(part).flatMap(free).toSet
        free(unfold(tp))
    }

    /** Each part of `tp`, with `tp` itself first. */
    private[typing] def parts(tp: SIRType): List[SIRType] = {
        def all(part: SIRType): List[SIRType] = part :: children(part).flatMap(all)
        all(unfold(tp))
    }

    /** The stored parent of a constructor type is not a part of it. */
    private def children(tp: SIRType): List[SIRType] = tp match
        case Fun(in, out)          => List(in, out)
        case SumCaseClass(_, args) => args
        case CaseClass(_, args, _) => args
        case TypeLambda(_, body)   => List(body)
        case _                     => Nil

    /** Equality of types: the same form and equal parts. A type variable matches no other type.
      *
      * spec [sir-types.eq.structural] [sir-types.eq.no-unifier]
      */
    def equal(a: SIRType, b: SIRType): Boolean = same(unfold(a), unfold(b))

    private def same(a: SIRType, b: SIRType): Boolean = same(a, b, Map.empty, Map.empty)

    /** `a` and `b` are unfolded. `left` and `right` give each bound variable the position of its
      * binder, so two bound variables are equal when their binders have one position.
      */
    private def same(
        a: SIRType,
        b: SIRType,
        left: Map[TypeVar, Int],
        right: Map[TypeVar, Int]
    ): Boolean = (a, b) match
        case (x: TypeVar, y: TypeVar) =>
            (left.get(x), right.get(y)) match
                case (None, None) => x == y // spec [sir-types.eq.var]
                case (i, j)       => i == j
        // spec [sir-types.eq.datatype]
        case (SumCaseClass(decl1, args1), SumCaseClass(decl2, args2)) =>
            decl1.name == decl2.name && sameAll(args1, args2, left, right)
        // spec [sir-types.eq.constructor]: the stored parent is not a part of the type
        case (CaseClass(constr1, args1, _), CaseClass(constr2, args2, _)) =>
            constr1.name == constr2.name && sameAll(args1, args2, left, right)
        case (Fun(in1, out1), Fun(in2, out2)) =>
            same(in1, in2, left, right) && same(out1, out2, left, right)
        // spec [sir-types.eq.forall]
        case (TypeLambda(params1, body1), TypeLambda(params2, body2)) =>
            params1.length == params2.length && {
                // Each position is new: it is above each position that `left` holds.
                val positions = params1.indices.map(_ + left.values.maxOption.fold(0)(_ + 1))
                same(body1, body2, left ++ params1.zip(positions), right ++ params2.zip(positions))
            }
        // A primitive, Nothing, and what section 8.1 reports. No pair of one class gets here with
        // a declaration inside, so `==` does not compare declarations.
        case _ => a == b

    private def sameAll(
        as: List[SIRType],
        bs: List[SIRType],
        left: Map[TypeVar, Int],
        right: Map[TypeVar, Int]
    ): Boolean = as.length == bs.length && as.lazyZip(bs).forall(same(_, _, left, right))

    /** The parent type of a constructor type: the datatype type of the declaration that its stored
      * parent names, with the parent type arguments of the constructor under the type arguments.
      * `None` for each other type, and for a constructor type that has no stored parent, a wrong
      * number of type arguments, or a constructor that the named declaration does not have.
      *
      * spec [sir-types.type.parent-from-decl] [sir-types.type.parent-member]
      */
    def parentType(tp: SIRType): Option[SumCaseClass] = unfold(tp) match
        case constructorType: CaseClass => parentOf(constructorType)
        case _                          => None

    private def parentOf(tp: CaseClass): Option[SumCaseClass] = {
        val constr = tp.constrDecl
        for
            stored <- tp.parent
            decl <- namedDeclaration(stored)
            if hasConstructor(decl, constr) && tp.typeArgs.length == constr.typeParams.length
        yield
            val arguments = constr.typeParams.zip(tp.typeArgs).toMap
            val parentArgs =
                constr.parentTypeArgs.map(arg =>
                    SIRType.substitute(unfold(arg), arguments, Map.empty)
                )
            SumCaseClass(decl, parentArgs)
    }

    /** The declaration that a stored parent names: as a datatype type, or in the declaration form.
      */
    private def namedDeclaration(storedParent: SIRType): Option[DataDecl] = storedParent match
        case SumCaseClass(decl, _)                => Some(decl)
        case TypeLambda(_, SumCaseClass(decl, _)) => Some(decl)
        case _                                    => None

    private def hasConstructor(decl: DataDecl, constr: ConstrDecl): Boolean =
        decl.constructors.exists(_.name == constr.name)

    /** The declaration of a constructor type: the one that its stored parent names. */
    private[typing] def declarationOf(tp: CaseClass): Option[DataDecl] =
        tp.parent.flatMap(parent => namedDeclaration(unfold(parent)))

    /** The declaration of an unfolded datatype type or constructor type. */
    private[typing] def declarationOfType(tp: SIRType): Option[DataDecl] = tp match
        case SumCaseClass(decl, _)      => Some(decl)
        case constructorType: CaseClass => declarationOf(constructorType)
        case _                          => None

    /** `tp` unfolded, without its outer `∀`. */
    def monotype(tp: SIRType): SIRType = unfold(tp) match
        case TypeLambda(_, body) => body
        case other               => other

    /** The upcast relation. It holds at the top of a type only.
      *
      * spec [sir-types.upcast.closed]
      */
    def hasUpcast(from: SIRType, to: SIRType): Boolean = upcast(unfold(from), unfold(to))

    private def upcast(from: SIRType, to: SIRType): Boolean = (from, to) match
        case (TypeNothing, _) => true // spec [sir-types.upcast.nothing]
        // spec [sir-types.upcast.parent]
        case (constructorType: CaseClass, SumCaseClass(decl, args)) =>
            parentOf(constructorType).exists { parent =>
                val declared = constructorType.constrDecl.parentTypeArgs
                parent.decl.name == decl.name && parent.typeArgs.length == args.length &&
                declared.lazyZip(parent.typeArgs).lazyZip(args).forall {
                    (declaredArg, parentArg, arg) =>
                        // spec [sir-types.upcast.nothing-arg]
                        unfold(declaredArg) == TypeNothing || same(parentArg, arg)
                }
            }
        case _ => false

    /** An actual type fits an expected type when the two are equal, when the actual type has an
      * upcast to the expected type, and when the two are a depth flow.
      */
    private def fits(actual: SIRType, expected: SIRType): Boolean =
        same(actual, expected) || upcast(actual, expected) || depth(actual, expected)

    private def fitAll(actual: List[SIRType], expected: List[SIRType]): Boolean =
        actual.length == expected.length && actual.lazyZip(expected).forall(fits)

    /** A depth flow: the two types are not equal, the actual type has no upcast to the expected
      * type, and the parts of the actual type fit the parts of the expected type.
      *
      * spec [sir-types.implicit.depth]
      */
    def isDepthFlow(actual: SIRType, expected: SIRType): Boolean =
        depth(unfold(actual), unfold(expected))

    private def depth(actual: SIRType, expected: SIRType): Boolean =
        !same(actual, expected) && !upcast(actual, expected) && ((actual, expected) match
            case (SumCaseClass(decl1, args1), SumCaseClass(decl2, args2)) =>
                decl1.name == decl2.name && fitAll(args1, args2)
            case (CaseClass(constr1, args1, _), CaseClass(constr2, args2, _))
                if constr1.name == constr2.name =>
                fitAll(args1, args2)
            // The parameter type flows in the opposite direction.
            case (Fun(in1, out1), Fun(in2, out2)) => fits(out1, out2) && fits(in2, in1)
            case (a: TypeLambda, e: TypeLambda) =>
                a.params.length == e.params.length && {
                    val (body1, body2) = bodies(a, e)
                    depth(body1, body2)
                }
            case (constructorType: CaseClass, _) =>
                parentOf(constructorType).exists(depth(_, expected))
            case _ => false)

    /** A forall move: the two types differ only in where their `∀` stand on an arrow spine. Each
      * `∀` of a result type moves out, across each arrow whose parameter type does not have its
      * variable, and a `∀` that binds no variable goes away. The two types then are equal.
      *
      * spec [sir-types.implicit.forall-move]
      */
    def isForallMove(actual: SIRType, expected: SIRType): Boolean =
        same(prenex(actual), prenex(expected))

    /** `tp` with each `∀` of the arrow spine moved out as far as it can go. An inner `∀` shadows an
      * outer `∀` of the same variable.
      */
    private[typing] def prenex(tp: SIRType): SIRType = {
        // `unfold` leaves a proxy only where it closes a cycle, so the walk does not unfold again.
        def walk(part: SIRType): SIRType = part match
            case TypeLambda(params, body) =>
                walk(body) match
                    case TypeLambda(inner, innerBody) =>
                        forall(params.filterNot(inner.contains) ++ inner, innerBody)
                    case other => forall(params, other)
            case Fun(in, out) =>
                walk(out) match
                    case TypeLambda(params, result) if !params.exists(freeVariables(in)) =>
                        TypeLambda(params, Fun(in, result))
                    case result => Fun(in, result)
            case other => other
        walk(unfold(tp))
    }

    /** `∀params. body`, with only the variables that are free in `body`, in the order of their
      * first occurrence in `body`: two moves that bind the variables in another order give one
      * type. A variable that only an inner `∀` of `body` binds is no use.
      */
    private def forall(params: List[TypeVar], body: SIRType): SIRType = {
        val free = freeVariables(body)
        val used = parts(body).collect {
            case v: TypeVar if params.contains(v) && free(v) => v
        }.distinct
        if used.isEmpty then body else TypeLambda(used, body)
    }

    /** A partial flow from the result type of an application to its stored type: the form that the
      * plugin gives a partial application whose later argument needs an upcast.
      *
      * spec [sir-types.implicit.partial]
      */
    def isPartialFlow(result: SIRType, stored: SIRType): Boolean =
        partial(unfold(result), unfold(stored))

    private def partial(result: SIRType, stored: SIRType): Boolean = (result, stored) match
        case (Fun(in1, out1), Fun(in2, out2)) =>
            !same(result, stored) && fits(in2, in1) && (same(out1, out2) || partial(out1, out2))
        case _ => false

    /** The path to each part where `actual` and `expected` differ, for two types that are a depth
      * flow or a partial flow. A differing part is a pair of parts that are an upcast.
      *
      * spec [sir-types.measure.flow-path] [sir-types.measure.depth-variance]
      *
      * @param covariant
      *   whether a type parameter is covariant, by the name of its declaration or constructor, by
      *   its index, and whether the name is that of a constructor. A product declaration and its
      *   constructor have one name.
      */
    def flowPaths(
        actual: SIRType,
        expected: SIRType,
        covariant: (String, Int, Boolean) => Boolean
    ): List[List[Step]] = {
        def underArguments(
            name: String,
            constructor: Boolean,
            actual: List[SIRType],
            expected: List[SIRType]
        ): List[List[Step]] =
            actual.lazyZip(expected).lazyZip(actual.indices).toList.flatMap { (a, e, index) =>
                val step = Step.TypeParameter(name, index, covariant(name, index, constructor))
                paths(a, e).map(step :: _)
            }

        def paths(actual: SIRType, expected: SIRType): List[List[Step]] =
            if same(actual, expected) then Nil
            else if upcast(actual, expected) then List(Nil)
            else
                (actual, expected) match
                    case (SumCaseClass(decl1, args1), SumCaseClass(decl2, args2))
                        if decl1.name == decl2.name =>
                        underArguments(decl1.name, constructor = false, args1, args2)
                    case (CaseClass(constr1, args1, _), CaseClass(constr2, args2, _))
                        if constr1.name == constr2.name =>
                        underArguments(constr1.name, constructor = true, args1, args2)
                    case (Fun(in1, out1), Fun(in2, out2)) =>
                        paths(in2, in1).map(Step.FunctionParameter :: _) ++
                            paths(out1, out2).map(Step.FunctionResult :: _)
                    case (a: TypeLambda, e: TypeLambda) if a.params.length == e.params.length =>
                        val (body1, body2) = bodies(a, e)
                        paths(body1, body2)
                    case (constructorType: CaseClass, _) =>
                        parentOf(constructorType).fold(List(Nil))(paths(_, expected))
                    // Two parts that do not fit: the two types are no flow.
                    case _ => List(Nil)

        paths(unfold(actual), unfold(expected))
    }

    /** The reports of section 8.1 for `tp`, in the order of its parts.
      *
      * @param bound
      *   the type variables that a binder in scope binds
      * @param sumConstructors
      *   the name of each constructor that belongs to a declaration that is not a product
      *   declaration
      * @param castFunction
      *   `tp` is the type of a listed cast function
      */
    def defects(
        tp: SIRType,
        bound: Set[TypeVar],
        sumConstructors: Set[String],
        castFunction: Boolean
    ): List[TypeDefect] = {
        val found = List.newBuilder[TypeDefect]

        def walk(part: SIRType, bound: Set[TypeVar], inArgument: Boolean): Unit = part match {
            // An unfilled proxy, or a proxy that contains itself.
            case _: TypeProxy => found += TypeDefect("sir-types.type.proxy-filled", part)
            case variable: TypeVar =>
                if !bound(variable) then found += TypeDefect("sir-types.type.var-bound", part)
            case FreeUnificator       => found += TypeDefect("sir-types.type.no-wildcard", part)
            case _: TypeNonCaseModule => found += TypeDefect("sir-types.type.no-module", part)
            case TypeLambda(params, body) =>
                if inArgument then found += TypeDefect("sir-types.type.forall-in-arg", part)
                walk(body, bound ++ params, inArgument)
            case Fun(in, out) =>
                walk(in, bound, inArgument)
                walk(out, bound, inArgument)
            case SumCaseClass(decl, args) =>
                if args.length != decl.typeParams.length then
                    found += TypeDefect("sir-types.type.arity-datatype", part)
                args.foreach(walk(_, bound, inArgument = true))
            case constructorType @ CaseClass(constr, args, parent) =>
                if args.length != constr.typeParams.length then
                    found += TypeDefect("sir-types.type.arity-constructor", part)
                parent match
                    case None =>
                        if sumConstructors(constr.name) then
                            found += TypeDefect("sir-types.type.parent-present", part)
                    case Some(stored) =>
                        val named = namedDeclaration(unfold(stored))
                        if named.exists(!hasConstructor(_, constr)) then
                            found += TypeDefect("sir-types.type.parent-member", part)
                        else if !isParentForm(constructorType, stored) then
                            found += TypeDefect("sir-types.type.parent-form", part)
                args.foreach(walk(_, bound, inArgument = true))
            case _ => () // a primitive or Nothing
        }

        // spec [sir-types.type.no-wildcard]: the exception for the first parameter type of a
        // listed cast function
        def walkCastFunction(part: SIRType, bound: Set[TypeVar]): Unit = part match
            case TypeLambda(params, body) => walkCastFunction(body, bound ++ params)
            case Fun(in, out) =>
                if in != FreeUnificator then walk(in, bound, inArgument = false)
                walk(out, bound, inArgument = false)
            case _ => walk(part, bound, inArgument = false)

        if castFunction then walkCastFunction(unfold(tp), bound)
        else walk(unfold(tp), bound, inArgument = false)
        found.result()
    }

    /** spec [sir-types.type.parent-form] */
    private def isParentForm(tp: CaseClass, storedParent: SIRType): Boolean =
        parentOf(tp).exists(same(storedParent, _)) ||
            isDeclarationForm(storedParent)

    /** The declaration form: `∀α1 … αn. D[α1, …, αn]` for a declaration `D` with n type parameters.
      */
    private def isDeclarationForm(tp: SIRType): Boolean = tp match
        case SumCaseClass(decl, Nil) => decl.typeParams.isEmpty
        case TypeLambda(params, SumCaseClass(decl, args)) =>
            args == params && params.length == decl.typeParams.length
        case _ => false
}
