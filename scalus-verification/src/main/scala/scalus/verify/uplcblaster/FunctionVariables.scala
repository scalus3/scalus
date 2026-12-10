package scalus.verify.uplcblaster

import scalus.compiler.sir.{AnnotatedSIR, SIR, SIRPosition, SIRType}
import scalus.verify.{Prop, PropExpr, PropIdentity}

/** The variables of a function type of a statement, as `blaster-uplc` takes them
  * (docs/design/verification-plan.md, §7, decision 10).
  *
  * To Lean, such a variable is any lambda, whose code is unknown. A program that applies it runs
  * code Blaster does not have, and passing it on, to code that may apply it, is no better: Blaster
  * takes a statement of a function only where no expression of the statement uses the variable, as
  * where the walks it was passed to are unknowns ([[CallsAsUnknowns]]). Its quantifier then says
  * nothing, as every type has values, and is left out of what Blaster is given. A statement that
  * uses one is proved by hand (`lean-manual`), of every lambda, and so of every function: only
  * where the variable stands for every value, as a lambda may be no function of the type
  * ([[UplcBlaster]]'s `Variable.Function`).
  */
private[uplcblaster] object FunctionVariables {

    /** `prop` without its quantifiers over functions that no expression in their scope uses: such a
      * quantifier says nothing, as every type has values, wherever it stands. Every tactic lowers
      * this: a function left out is no variable of the programs, so it is not refused where it
      * would stand for some value only.
      */
    def withoutUnused(prop: Prop): Prop = prop match
        case Prop.Forall(ident, body) if unused(ident, body)       => withoutUnused(body)
        case Prop.Exists(ident, None, body) if unused(ident, body) => withoutUnused(body)
        case Prop.Forall(ident, body) => Prop.Forall(ident, withoutUnused(body))
        // Of a witness, a function too, the code is known: the lowering puts it in its place.
        case Prop.Exists(ident, witness, body) => Prop.Exists(ident, witness, withoutUnused(body))
        case Prop.Call(fn, arg, result, total, body) =>
            Prop.Call(fn, arg, result, total, withoutUnused(body))
        case Prop.And(left, right)     => Prop.And(withoutUnused(left), withoutUnused(right))
        case Prop.Or(left, right)      => Prop.Or(withoutUnused(left), withoutUnused(right))
        case Prop.Implies(left, right) => Prop.Implies(withoutUnused(left), withoutUnused(right))
        case Prop.Rejects(left, right) => Prop.Rejects(withoutUnused(left), withoutUnused(right))
        case Prop.Iff(left, right)     => Prop.Iff(withoutUnused(left), withoutUnused(right))
        case Prop.Not(inner)           => Prop.Not(withoutUnused(inner))
        case leaf @ (_: Prop.Bool | _: Prop.Denotes[?] | _: Prop.Equal[?] | _: Prop.Satisfies) =>
            leaf

    /** `prop` as Blaster takes it, [[withoutUnused]], or why it cannot: a variable of a function
      * that an expression uses. A function given as the witness of an `existsLet` is no variable:
      * its code is the witness's.
      */
    def forBlaster(prop: Prop): Either[String, Prop] = {
        val lowered = withoutUnused(prop)
        functionVariable(lowered) match
            case Some((ident, scope)) =>
                Left(
                  s"${PropIdentity.written(ident.name)} is a function, and the statement uses " +
                      s"it${at(firstUse(scope, ident.name))}: Blaster cannot run a function whose " +
                      "code it does not know. A proof by hand (lean-manual) takes the statement " +
                      "where the variable stands for every function, as in a forAll in a positive " +
                      "position"
                )
            case None => Right(lowered)
    }

    private def isFunction(ident: PropExpr.Ident[?]): Boolean = SIRType.isPolyFunOrFun(ident.tp)

    private def unused(ident: PropExpr.Ident[?], body: Prop): Boolean =
        isFunction(ident) && !uses(body, ident.name)

    /** The first quantifier of `prop` over a function, and its scope. In [[withoutUnused]]'s result
      * the scope of each uses it.
      */
    private def functionVariable(prop: Prop): Option[(PropExpr.Ident[?], Prop)] = prop match
        case Prop.Forall(ident, body) if isFunction(ident)       => Some(ident -> body)
        case Prop.Exists(ident, None, body) if isFunction(ident) => Some(ident -> body)
        case Prop.Forall(_, body)                                => functionVariable(body)
        case Prop.Exists(_, _, body)                             => functionVariable(body)
        case Prop.Call(_, _, _, _, body)                         => functionVariable(body)
        case Prop.And(left, right) => functionVariable(left).orElse(functionVariable(right))
        case Prop.Or(left, right)  => functionVariable(left).orElse(functionVariable(right))
        case Prop.Implies(left, right) =>
            functionVariable(left).orElse(functionVariable(right))
        case Prop.Rejects(left, right) =>
            functionVariable(left).orElse(functionVariable(right))
        case Prop.Iff(left, right) => functionVariable(left).orElse(functionVariable(right))
        case Prop.Not(inner)       => functionVariable(inner)
        case _: Prop.Bool | _: Prop.Denotes[?] | _: Prop.Equal[?] | _: Prop.Satisfies => None

    /** The expressions of `prop` in which `name` is the variable of that name around `prop`: those
      * where no variable of `prop` of that name is in scope, in the order of `prop`. Only names
      * matter here, not where an expression stands: a quantifier whose variable no expression uses
      * says nothing, under a negation as anywhere else.
      */
    private def expressions(prop: Prop, name: String): Iterator[PropExpr[?]] = {
        def unless(bound: String, body: Prop): Iterator[PropExpr[?]] =
            if bound == name then Iterator.empty else expressions(body, name)
        prop match
            case Prop.Bool(expr)                    => Iterator(expr)
            case Prop.Denotes(expr)                 => Iterator(expr)
            case Prop.Equal(left, right)            => Iterator(left, right)
            case Prop.Satisfies(_, value)           => Iterator(value)
            case Prop.Call(_, arg, result, _, body) => Iterator(arg) ++ unless(result.name, body)
            case Prop.Forall(ident, body)           => unless(ident.name, body)
            case Prop.Exists(ident, witness, body) =>
                witness.iterator ++ unless(ident.name, body)
            case Prop.And(left, right)     => expressions(left, name) ++ expressions(right, name)
            case Prop.Or(left, right)      => expressions(left, name) ++ expressions(right, name)
            case Prop.Implies(left, right) => expressions(left, name) ++ expressions(right, name)
            case Prop.Rejects(left, right) => expressions(left, name) ++ expressions(right, name)
            case Prop.Iff(left, right)     => expressions(left, name) ++ expressions(right, name)
            case Prop.Not(inner)           => expressions(inner, name)
    }

    /** Whether an expression of `prop` uses the variable `name` ([[expressions]]). */
    private def uses(prop: Prop, name: String): Boolean =
        expressions(prop, name).exists {
            case PropExpr.Ident(other, _, _) => other == name
            case PropExpr.SIRExpr(sir)       => UplcBlaster.freeVariables(sir).contains(name)
        }

    /** Where an expression of `prop` first uses the variable `name` ([[expressions]]), as a person
      * finds it: the place of the nearest expression around the use that has one, or
      * `SIRPosition.empty` where none has, or where no expression uses it. Only for a message.
      */
    private def firstUse(prop: Prop, name: String): SIRPosition =
        expressions(prop, name)
            .flatMap {
                case PropExpr.Ident(other, _, _) => Option.when(other == name)(SIRPosition.empty)
                case PropExpr.SIRExpr(sir)       => firstFreeUse(sir, name, SIRPosition.empty)
            }
            .nextOption()
            .getOrElse(SIRPosition.empty)

    private def firstFreeUse(
        sir: SIR,
        name: String,
        enclosing: SIRPosition
    ): Option[SIRPosition] = {
        val here = sir match
            case annotated: AnnotatedSIR if annotated.anns.pos.file.nonEmpty => annotated.anns.pos
            case _                                                           => enclosing
        def under(inner: SIR): Option[SIRPosition] = firstFreeUse(inner, name, here)
        def first(inner: Iterator[SIR]): Option[SIRPosition] = inner.flatMap(under).nextOption()
        sir match
            case SIR.Var(other, _, _)            => Option.when(other == name)(enclosing)
            case SIR.ExternalVar(_, other, _, _) => Option.when(other == name)(enclosing)
            case SIR.Let(bindings, body, flags, _) =>
                val bound = bindings.exists(_.name == name)
                val inValues =
                    if bound && SIR.LetFlags.isRec(flags) then None
                    else first(bindings.iterator.map(_.value))
                inValues.orElse(if bound then None else under(body))
            case SIR.LamAbs(parameter, body, _, _) =>
                if parameter.name == name then None else under(body)
            case SIR.Apply(function, argument, _, _) => under(function).orElse(under(argument))
            case SIR.Select(scrutinee, _, _, _)      => under(scrutinee)
            case _: SIR.Const | _: SIR.Builtin       => None
            case SIR.And(left, right, _)             => under(left).orElse(under(right))
            case SIR.Or(left, right, _)              => under(left).orElse(under(right))
            case SIR.Not(inner, _)                   => under(inner)
            case SIR.IfThenElse(condition, ifTrue, ifFalse, _, _) =>
                first(Iterator(condition, ifTrue, ifFalse))
            case SIR.Error(message, _, _)          => under(message)
            case SIR.Constr(_, _, arguments, _, _) => first(arguments.iterator)
            case SIR.Match(scrutinee, cases, _, _) =>
                under(scrutinee).orElse(
                  cases.iterator
                      .flatMap { caze =>
                          val bound = caze.pattern match
                              case SIR.Pattern.Constr(_, bindings, _) => bindings.contains(name)
                              case _                                  => false
                          if bound then None else under(caze.body)
                      }
                      .nextOption()
                )
            case SIR.Cast(inner, _, _) => under(inner)
            case SIR.Decl(_, term)     => under(term)
    }

    /** ` at <file>:<line>` of `place`, as a person finds it, or nothing where it is not known. */
    private def at(place: SIRPosition): String = {
        val file = place.file
        if file.isEmpty then ""
        else
            val name = file.substring(math.max(file.lastIndexOf('/'), file.lastIndexOf('\\')) + 1)
            s" at $name:${place.startLine + 1}"
    }
}
