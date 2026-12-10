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

    /** `prop` without its quantifiers over functions, which no expression in their scope uses, or
      * why Blaster cannot take it: a variable that one uses. A function given as the witness of an
      * `existsLet` is no variable: its code is the witness's.
      */
    def forBlaster(prop: Prop): Either[String, Prop] = {
        def unused(ident: PropExpr.Ident[?], body: Prop): Either[String, Prop] =
            useOf(body, ident.name) match
                case Some(place) =>
                    Left(
                      s"${PropIdentity.written(ident.name)} is a function, and the statement " +
                          s"uses it${at(place)}: Blaster cannot run a function whose code it does " +
                          "not know. A proof by hand (lean-manual) takes the statement where the " +
                          "variable stands for every function, as in a forAll in a positive " +
                          "position"
                    )
                case None => forBlaster(body)
        prop match
            case Prop.Forall(ident, body) if SIRType.isPolyFunOrFun(ident.tp) =>
                unused(ident, body)
            case Prop.Exists(ident, None, body) if SIRType.isPolyFunOrFun(ident.tp) =>
                unused(ident, body)
            case Prop.Forall(ident, body) => forBlaster(body).map(Prop.Forall(ident, _))
            // Of a witness, a function too, the code is known: the lowering puts it in its place.
            case Prop.Exists(ident, witness, body) =>
                forBlaster(body).map(Prop.Exists(ident, witness, _))
            case Prop.Call(fn, arg, result, total, body) =>
                forBlaster(body).map(Prop.Call(fn, arg, result, total, _))
            case Prop.And(left, right)     => both(left, right)(Prop.And(_, _))
            case Prop.Or(left, right)      => both(left, right)(Prop.Or(_, _))
            case Prop.Implies(left, right) => both(left, right)(Prop.Implies(_, _))
            case Prop.Rejects(left, right) => both(left, right)(Prop.Rejects(_, _))
            case Prop.Iff(left, right)     => both(left, right)(Prop.Iff(_, _))
            case Prop.Not(inner)           => forBlaster(inner).map(Prop.Not(_))
            case leaf @ (_: Prop.Bool | _: Prop.Denotes[?] | _: Prop.Equal[?] |
                _: Prop.Satisfies) =>
                Right(leaf)
    }

    private def both(left: Prop, right: Prop)(
        build: (Prop, Prop) => Prop
    ): Either[String, Prop] =
        for
            l <- forBlaster(left)
            r <- forBlaster(right)
        yield build(l, r)

    /** Where an expression of `prop` first uses the variable `name`, where no variable of its own
      * of that name is in scope: the place of the use in the source, or of the nearest expression
      * around it that has one, or none that is known, `SIRPosition.empty`. None where no expression
      * uses it.
      */
    private def useOf(prop: Prop, name: String): Option[SIRPosition] = {
        def in(expr: PropExpr[?]): Option[SIRPosition] = expr match
            case PropExpr.Ident(other, _, _) => Option.when(other == name)(SIRPosition.empty)
            case PropExpr.SIRExpr(sir)       => occurrence(sir, name, SIRPosition.empty)
        def unless(bound: String, body: Prop): Option[SIRPosition] =
            if bound == name then None else useOf(body, name)
        prop match
            case Prop.Bool(expr)          => in(expr)
            case Prop.Denotes(expr)       => in(expr)
            case Prop.Equal(left, right)  => in(left).orElse(in(right))
            case Prop.Satisfies(_, value) => in(value)
            case Prop.Call(_, arg, result, _, body) =>
                in(arg).orElse(unless(result.name, body))
            case Prop.Forall(ident, body) => unless(ident.name, body)
            case Prop.Exists(ident, witness, body) =>
                witness.flatMap(in).orElse(unless(ident.name, body))
            case Prop.And(left, right)     => useOf(left, name).orElse(useOf(right, name))
            case Prop.Or(left, right)      => useOf(left, name).orElse(useOf(right, name))
            case Prop.Implies(left, right) => useOf(left, name).orElse(useOf(right, name))
            case Prop.Rejects(left, right) => useOf(left, name).orElse(useOf(right, name))
            case Prop.Iff(left, right)     => useOf(left, name).orElse(useOf(right, name))
            case Prop.Not(inner)           => useOf(inner, name)
    }

    /** Where `sir` first uses `name` free, as [[UplcBlaster.freeVariables]] reads its scopes: the
      * place of the nearest node around the use that has one, `enclosing` where none has. Not the
      * use's own: the statement's macros write each use of a variable of the statement, and it has
      * their place, while the expression around it, as `p(d)`, has the statement's.
      */
    private def occurrence(sir: SIR, name: String, enclosing: SIRPosition): Option[SIRPosition] = {
        val here = sir match
            case annotated: AnnotatedSIR if annotated.anns.pos.file.nonEmpty => annotated.anns.pos
            case _                                                           => enclosing
        def under(inner: SIR): Option[SIRPosition] = occurrence(inner, name, here)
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
    private def at(place: SIRPosition): String =
        if place.file.isEmpty then ""
        else s" at ${place.file.substring(place.file.lastIndexOf('/') + 1)}:${place.startLine + 1}"
}
