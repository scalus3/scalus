package scalus.verify.uplcblaster

import scalus.verify.{Prop, PropExpr, PropIdentity}
import scalus.verify.SirTypes.isFunction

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
            if uses(body, ident.name) then
                Left(
                  s"${PropIdentity.written(ident.name)} is a function, and the statement uses " +
                      "it: Blaster cannot run a function whose code it does not know. A proof by " +
                      "hand (lean-manual) takes the statement where the variable stands for " +
                      "every function, as in a forAll in a positive position"
                )
            else forBlaster(body)
        prop match
            case Prop.Forall(ident, body) if isFunction(ident.tp)       => unused(ident, body)
            case Prop.Exists(ident, None, body) if isFunction(ident.tp) => unused(ident, body)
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

    /** Whether an expression of `prop` uses the variable `name`, where no variable of its own of
      * that name is in scope.
      */
    private def uses(prop: Prop, name: String): Boolean = {
        def in(expr: PropExpr[?]): Boolean = expr match
            case PropExpr.Ident(other, _, _) => other == name
            case PropExpr.SIRExpr(sir)       => UplcBlaster.freeVariables(sir).contains(name)
        prop match
            case Prop.Bool(expr)          => in(expr)
            case Prop.Denotes(expr)       => in(expr)
            case Prop.Equal(left, right)  => in(left) || in(right)
            case Prop.Satisfies(_, value) => in(value)
            case Prop.Call(_, arg, result, _, body) =>
                in(arg) || (result.name != name && uses(body, name))
            case Prop.Forall(ident, body) => ident.name != name && uses(body, name)
            case Prop.Exists(ident, witness, body) =>
                witness.exists(in) || (ident.name != name && uses(body, name))
            case Prop.And(left, right)     => uses(left, name) || uses(right, name)
            case Prop.Or(left, right)      => uses(left, name) || uses(right, name)
            case Prop.Implies(left, right) => uses(left, name) || uses(right, name)
            case Prop.Rejects(left, right) => uses(left, name) || uses(right, name)
            case Prop.Iff(left, right)     => uses(left, name) || uses(right, name)
            case Prop.Not(inner)           => uses(inner, name)
    }
}
