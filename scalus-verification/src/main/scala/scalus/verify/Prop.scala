package scalus.verify

import scalus.compiler.sir.{SIR, SIRType}
import scalus.compiler.compileInlineWithOptions
import scalus.compiler.sir.linking.Wrappers
import scalus.verify.uplcblaster.UplcBlaster
import scalus.cardano.onchain.plutus.prelude
import scalus.cardano.onchain.plutus.v3.{ScriptContext, TxInfo, TxOutRef}
import scalus.uplc.builtin.{Data, FromData}
import scala.language.implicitConversions

enum PropExpr[A] {
    case Ident(name: String, id: Long, tp: SIRType)
    case SIRExpr(sir: SIR)
}

/** A logical statement about Scalus code: typed quantifiers, connectives, tests and calls.
  *
  * See `docs/design/verification-overview.md`, §3. Statements are built with the combinators in
  * [[Props]] ([[Props.forAll]], [[Props.exists]], [[Props.existsLet]], [[Props.call]],
  * [[Props.whenReturns]], [[Props.denotes]], [[Props.equal]]) and the connectives below. Source
  * lambdas are syntax sugar; the runtime form uses explicit [[PropExpr.Ident]] values.
  *
  * This is the runtime representation of a statement. The compiler captures source syntax into
  * explicit logical nodes and SIR terms; proving tactics consume those nodes directly.
  *
  * Leaves built from Scala expressions contain a [[PropExpr.SIRExpr]] compiled by the Scalus
  * compiler. A call names its function in a [[FunctionTable]].
  *
  * Semantics (§3.3): the `Bool` leaf contains Boolean code whose result is interpreted under
  * on-chain semantics. An error is not `true`. [[Props.denotes]] states separately that an
  * expression terminates without an error. Connectives are classical. `!` on a `Prop` is logical
  * negation; `!` inside a Boolean expression is part of the test. The two differ when the
  * expression can fail.
  *
  * Implication is written `premise ==>: conclusion`. The name ends in `:`, so it is
  * right-associative, as implication is read: `p ==>: q ==>: r` means `p ==>: (q ==>: r)`. The same
  * holds of `premise ==>?: claim` ([[Prop.Rejects]]).
  *
  * Precedence: Scala ranks an operator by its first character, so `==>:` binds like `==` and `<=>`
  * like `<`, both tighter than `&&` and `||`, on either side: `p && q ==>: r` means
  * `p && (q ==>: r)`, and `p ==>: q && r` means `(p ==>: q) && r`. Parenthesize, or use
  * [[implies_:]] and [[iff]], whose names begin with a letter and so bind loosest of all:
  * `p && q implies_: r && s` means `(p && q) implies_: (r && s)`. `implies_:` ends in `:`, so it is
  * right-associative as `==>:` is. Nor does Scala mix operators of one precedence and of both
  * associativities: `x == y ==>: p` is a compile error, and is written `(x == y) ==>: p`, or
  * `x == y implies_: p`.
  */
enum Prop {

    /** A compiled Boolean expression. */
    case Bool(expr: PropExpr[Boolean])

    /** A compiled expression whose evaluation must terminate successfully. */
    case Denotes[A](expr: PropExpr[A])

    /** Two compiled expressions that must be equal. */
    case Equal[A](left: PropExpr[A], right: PropExpr[A])

    /** A call of the function `fn` names in the [[FunctionTable]], continuing with its result. With
      * `total`, the call must return (total correctness). Without it, a call that fails satisfies
      * the proposition (partial correctness).
      */
    case Call[A, R](
        fn: FunctionRef[A, R],
        arg: PropExpr[A],
        result: PropExpr.Ident[R],
        total: Boolean,
        body: Prop
    )
    case Forall[A](ident: PropExpr.Ident[A], body: Prop)
    case Exists[A](ident: PropExpr.Ident[A], witness: Option[PropExpr[A]], body: Prop)
    case And(a: Prop, b: Prop)
    case Or(a: Prop, b: Prop)
    case Implies(a: Prop, b: Prop)

    /** `premise` rejects every value that `claim`, a test, is false of: where the claim returns
      * `false`, the premise does not hold. Where the claim holds, or fails, it says nothing.
      * Written `premise ==>?: claim`. Unlike `premise ==>: claim`, a claim that fails is no
      * counterexample: where the premise holds of a value the claim cannot be evaluated of, as a
      * validator that accepts a context its claim cannot read, this holds. A tactic checks it in
      * the rejecting form, `if claim then error else premise`, whose failure on every value it is.
      * A claim of several tests, `Prop(a) && Prop(b)`, is the one test `a && b`, which reads `b`
      * only where `a` holds: it fails where `a` fails, and where `a` holds and `b` fails.
      */
    case Rejects(premise: Prop, claim: Prop)

    /** `value`'s `Data` satisfies `predicate`, a Boolean function of Lean: a test that no program
      * runs, which only Lean evaluates, without a budget. `value` is a statement variable, or the
      * `Data` of a value as a constant ([[Props.isValid]]).
      */
    case Satisfies(predicate: LeanPredicate, value: PropExpr[?])
    case Iff(a: Prop, b: Prop)
    case Not(a: Prop)

    def &&(q: Prop): Prop = And(this, q)
    def ||(q: Prop): Prop = Or(this, q)

    /** [[Prop.Implies]]: `premise ==>: this`. A right-associative operator is a method of its right
      * operand, so the premise is the argument: `p ==>: q` is `q.==>:(p)`, `Implies(p, q)`.
      *
      * The premise is an inline parameter. Scala evaluates the left operand of a right-associative
      * call first, binding it to a local value, except where it is given to an inline parameter. A
      * premise written as a Boolean is converted by [[Props.booleanToProp]], into a test of its
      * code, before Scala binds it; an inline premise is not bound at all, so it reaches the
      * conversion as code whatever that order is. The right operand, `this`, is then built first,
      * which changes nothing: the names of a statement's variables are fixed where it is compiled.
      */
    inline def ==>:(inline premise: Prop): Prop = Implies(premise, this)

    /** [[Prop.Rejects]]: `premise ==>?: this`, where `this` is a test. The premise rejects every
      * value the test is false of; a value the test fails on says nothing. Right-associative, as
      * [[==>:]], so in `p ==>?: q ==>: r` the claim is the implication `q ==>: r`, which is no
      * test, and a tactic rejects it: the other reading is `(p ==>?: q) ==>: r`.
      */
    inline def ==>?:(inline premise: Prop): Prop = Rejects(premise, this)

    def <=>(q: Prop): Prop = Iff(this, q)
    def unary_! : Prop = Not(this)

    /** [[==>:]] with the lowest precedence: its name begins with a letter.
      * `p && q implies_: r && s` means `(p && q) ==>: (r && s)`, and `x == y implies_: p` means
      * `(x == y) ==>: p`. Its name ends in `:`, so it is right-associative as `==>:` is, and has
      * its premise inline: `p implies_: q implies_: r` means `p implies_: (q implies_: r)`.
      */
    infix inline def implies_:(inline premise: Prop): Prop = Implies(premise, this)

    /** [[<=>]] with the lowest precedence. */
    infix def iff(q: Prop): Prop = Iff(this, q)
}

/** The contract of a function, built by [[Props.contract]] or [[Props.totalContract]], and declared
  * with [[Verifier.contract]].
  *
  * It says `∀ variables. expects ==>: guarantees`: `variables` stand for the function's arguments,
  * `expects` is what every caller must establish, and `guarantees` is what the function then
  * provides, the postcondition last. `returnsWhen` and `failsWhen` on a contract add a guarantee:
  * where a condition holds, the function returns, or fails. A contract is built only by those
  * forms, so it always has this shape.
  */
final class FunctionContract[A, R] private[verify] (
    val function: FunctionRef[A, R],
    val variables: List[PropExpr.Ident[?]],
    val expects: Prop,
    val guarantees: List[Prop],
    /** The clauses of the function's code the contract was read from
      * ([[FunctionContract.inSource]]): none for a contract written beside the function.
      */
    val clauses: List[Clause]
) {

    /** The contract as one statement. */
    def prop: Prop =
        variables.foldRight(Prop.Implies(expects, guarantees.reduceRight(Prop.And(_, _)))) {
            case (variable: PropExpr.Ident[t], inner) => Prop.Forall[t](variable, inner)
        }

    /** This contract with one more guarantee. `guarantee` speaks of the arguments under `names`, in
      * order, which are renamed after the contract's variables.
      */
    private[verify] def withClause(names: List[String], guarantee: Prop): FunctionContract[A, R] =
        new FunctionContract(
          function,
          variables,
          expects,
          Props.renameVariables(guarantee, names.zip(variables.map(_.name)).toMap) :: guarantees,
          clauses
        )

    override def toString: String = s"FunctionContract(${function.name})"
}

/** The clauses that state a contract's outcome. They are extensions here, in the contract's own
  * scope, so `contract.returnsWhen(...)` needs no import.
  */
object FunctionContract {

    /** The constructor, for the code the contract macro generates. */
    private[verify] def of[A, R](
        function: FunctionRef[A, R],
        variables: List[PropExpr.Ident[?]],
        expects: Prop,
        guarantees: List[Prop]
    ): FunctionContract[A, R] = new FunctionContract(function, variables, expects, guarantees, Nil)

    /** [[of]], read from the clauses `clauses` of the function's code. */
    private[verify] def of[A, R](
        function: FunctionRef[A, R],
        variables: List[PropExpr.Ident[?]],
        expects: Prop,
        guarantees: List[Prop],
        clauses: List[Clause]
    ): FunctionContract[A, R] =
        new FunctionContract(function, variables, expects, guarantees, clauses)

    /** The contract `function` states in its own body, with `Spec.expects` and `ensuring`
      * ([[scalus.cardano.onchain.plutus.prelude.Spec]]), or `None` when it states none. It is the
      * contract [[Props.contract]] builds from the same conditions, so it is declared, proved and
      * owed by callers in the same way. Add `returnsWhen` or `failsWhen` to it as to any contract.
      */
    def inSource[A, R](function: FunctionDef[A, R]): Option[FunctionContract[A, R]] =
        Specifications.read(function)

    extension [A, R](contract: FunctionContract[A, R]) {

        /** The function returns on every argument that satisfies the precondition and `when`. With
          * [[failsWhen]] it states which outcome the function has; arguments that satisfy neither
          * condition are left open. `returnsWhen(_ => true)` makes the contract total.
          *
          * {{{
          * contract(div10)(expects = x => true, ensures = x => r => r <= BigInt(10))
          *     .returnsWhen(x => x != BigInt(0))
          *     .failsWhen(x => x == BigInt(0))
          * }}}
          */
        inline def returnsWhen(inline when: A => Prop | Boolean): FunctionContract[A, R] =
            ${ PropMacro.contractClause('contract, 'when, false) }

        /** The function fails on every argument that satisfies the precondition and `when`. */
        inline def failsWhen(inline when: A => Prop | Boolean): FunctionContract[A, R] =
            ${ PropMacro.contractClause('contract, 'when, true) }
    }

    extension [A, B, R](contract: FunctionContract[(A, B), R]) {

        /** [[returnsWhen]] for a function of two parameters. */
        inline def returnsWhen(inline when: (A, B) => Prop | Boolean): FunctionContract[(A, B), R] =
            ${ PropMacro.contractClause('contract, 'when, false) }

        /** [[failsWhen]] for a function of two parameters. */
        inline def failsWhen(inline when: (A, B) => Prop | Boolean): FunctionContract[(A, B), R] =
            ${ PropMacro.contractClause('contract, 'when, true) }
    }

    extension [A, B, C, R](contract: FunctionContract[(A, B, C), R]) {

        /** [[returnsWhen]] for a function of three parameters. */
        inline def returnsWhen(
            inline when: (A, B, C) => Prop | Boolean
        ): FunctionContract[(A, B, C), R] = ${ PropMacro.contractClause('contract, 'when, false) }

        /** [[failsWhen]] for a function of three parameters. */
        inline def failsWhen(
            inline when: (A, B, C) => Prop | Boolean
        ): FunctionContract[(A, B, C), R] = ${ PropMacro.contractClause('contract, 'when, true) }
    }

    extension [A, B, C, D, R](contract: FunctionContract[(A, B, C, D), R]) {

        /** [[returnsWhen]] for a function of four parameters. */
        inline def returnsWhen(
            inline when: (A, B, C, D) => Prop | Boolean
        ): FunctionContract[(A, B, C, D), R] =
            ${ PropMacro.contractClause('contract, 'when, false) }

        /** [[failsWhen]] for a function of four parameters. */
        inline def failsWhen(
            inline when: (A, B, C, D) => Prop | Boolean
        ): FunctionContract[(A, B, C, D), R] =
            ${ PropMacro.contractClause('contract, 'when, true) }
    }

    extension [A, B, C, D, E, R](contract: FunctionContract[(A, B, C, D, E), R]) {

        /** [[returnsWhen]] for a function of five parameters. */
        inline def returnsWhen(
            inline when: (A, B, C, D, E) => Prop | Boolean
        ): FunctionContract[(A, B, C, D, E), R] =
            ${ PropMacro.contractClause('contract, 'when, false) }

        /** [[failsWhen]] for a function of five parameters. */
        inline def failsWhen(
            inline when: (A, B, C, D, E) => Prop | Boolean
        ): FunctionContract[(A, B, C, D, E), R] =
            ${ PropMacro.contractClause('contract, 'when, true) }
    }
}

object Props {

    /** Constructs an explicit universal quantifier from an identifier and a proposition. */
    def forAllSIR[A](ident: PropExpr.Ident[A], body: Prop): Prop = Prop.Forall(ident, body)

    /** The `Spec.ensures` clause of `function` whose condition is `condition`, written over the
      * function's parameters as the code writes it:
      *
      * {{{
      * clause(VestingValidator.spend)((datum, redeemer, txInfo, txOutRef) =>
      *     amountOf(redeemer) > 0
      * )
      * }}}
      *
      * The clause is found by the normal form of its condition, and not by a name: its variables
      * named by where they are bound, without positions and types ([[ClauseExpression]]). It throws
      * where the function states no such clause, with the clauses it states and where the nearest
      * differs. Its statement is among those [[Verifier.guarantees]] declares
      * ([[StatedGuarantees.apply]]).
      */
    inline def clause[A, R](inline function: A => R)(inline condition: A => Boolean): Clause =
        ClauseExpression.find(
          compileInlineWithOptions(UplcBlaster.options, function),
          1,
          compileInlineWithOptions(UplcBlaster.options, condition)
        )

    /** [[clause]] of a function of two parameters. */
    inline def clause[A, B, R](inline function: (A, B) => R)(
        inline condition: (A, B) => Boolean
    ): Clause =
        ClauseExpression.find(
          compileInlineWithOptions(UplcBlaster.options, function),
          2,
          compileInlineWithOptions(UplcBlaster.options, condition)
        )

    /** [[clause]] of a function of three parameters. */
    inline def clause[A, B, C, R](inline function: (A, B, C) => R)(
        inline condition: (A, B, C) => Boolean
    ): Clause =
        ClauseExpression.find(
          compileInlineWithOptions(UplcBlaster.options, function),
          3,
          compileInlineWithOptions(UplcBlaster.options, condition)
        )

    /** [[clause]] of a function of four parameters, as a validator's `spend`. */
    inline def clause[A, B, C, D, R](inline function: (A, B, C, D) => R)(
        inline condition: (A, B, C, D) => Boolean
    ): Clause =
        ClauseExpression.find(
          compileInlineWithOptions(UplcBlaster.options, function),
          4,
          compileInlineWithOptions(UplcBlaster.options, condition)
        )

    /** [[clause]] of a function of five parameters. */
    inline def clause[A, B, C, D, E, R](inline function: (A, B, C, D, E) => R)(
        inline condition: (A, B, C, D, E) => Boolean
    ): Clause =
        ClauseExpression.find(
          compileInlineWithOptions(UplcBlaster.options, function),
          5,
          compileInlineWithOptions(UplcBlaster.options, condition)
        )

    /** Every value of `A` satisfies the body. The body is a statement about the lambda's parameter,
      * such as `forAll[BigInt](x => denotes(BigInt(10) / x) ==>: (x != BigInt(0)))`, or a Boolean
      * test, such as `forAll[BigInt](x => Math.abs(x) >= 0)`. A Boolean body is one test, whatever
      * it contains: `if`, `match` and local `val`s included. In a statement, the parameter may be
      * used in its tests and expressions, not to compute the statement itself.
      *
      * A tactic chooses how the variable's value reaches it. `UplcBlaster` passes a case class or
      * an enum as its fields, and so names a counterexample's values by their fields (`w.a0`), but
      * one that would be more than 20 Lean variables so, as a `ScriptContext`, as one `Data`: its
      * counterexample is then one `Data` value, under the variable's name
      * (docs/design/verification-details/uplc-blaster.md, "Mapping a variable").
      */
    inline def forAll[A: Quantifiable](inline body: A => Prop | Boolean): Prop =
        ${ PropMacro.forAll[A]('body) }

    /** A statement about two universally quantified values:
      * `forAll[BigInt, BigInt]((x, y) => Math.min(x, y) <= x)` is `∀ x. ∀ y. Bool(...)`.
      */
    inline def forAll[A: Quantifiable, B: Quantifiable](
        inline body: (A, B) => Prop | Boolean
    ): Prop =
        ${ PropMacro.forAll2[A, B]('body) }

    /** A statement about three universally quantified values. */
    inline def forAll[A: Quantifiable, B: Quantifiable, C: Quantifiable](
        inline body: (A, B, C) => Prop | Boolean
    ): Prop = ${ PropMacro.forAll3[A, B, C]('body) }

    /** A statement about four universally quantified values. */
    inline def forAll[A: Quantifiable, B: Quantifiable, C: Quantifiable, D: Quantifiable](
        inline body: (A, B, C, D) => Prop | Boolean
    ): Prop = ${ PropMacro.forAll4[A, B, C, D]('body) }

    /** A statement about five universally quantified values. */
    inline def forAll[
        A: Quantifiable,
        B: Quantifiable,
        C: Quantifiable,
        D: Quantifiable,
        E: Quantifiable
    ](
        inline body: (A, B, C, D, E) => Prop | Boolean
    ): Prop = ${ PropMacro.forAll5[A, B, C, D, E]('body) }

    /** Every value of `A`, as its `Data` encoding: [[forAll]], written over the encodings. The
      * values of a type and their `toData` encodings correspond one to one, so it states what
      * [[forAll]] does, and a tactic checks it as it checks [[forAll]]: `UplcBlaster` maps the
      * variable by fields, or as one `Data` where it would be more than `MappingPlan.mostByFields`
      * Lean variables by fields, as a `ScriptContext`
      * (docs/design/verification-details/uplc-blaster.md, "Mapping a variable"). The statement is
      * the one [[forAll]] builds, and `decode` is not read: it says only that `A` has `Data`
      * encodings.
      *
      * Its values are the encodings that `toData` gives, as the node gives a script its context:
      * `forAllData[ScriptContext]` stands for every context. They are not all the `Data` that
      * `d.to[A]` reads without failing, which checks no more than it reads: for `Data` that a
      * transaction supplies, as a datum a script decodes, quantify over `Data`.
      *
      * A parameter of a quantifier is one such variable where its type is written annotated
      * `@UplcRepr(UplcRepresentation.Data)`, in the lambda: `forAll((x: A @UplcRepr(Data)) => …)`
      * is `forAllData[A](x => …)`, and so is such a parameter of `exists`, `existsLet`,
      * `returnsWhen`, `failsWhen`, and of a quantifier of several variables. Its type is the
      * quantifier's. On a type argument, `forAll[A @UplcRepr(Data)]`, the annotation is not seen:
      * the compiler drops it before the statement is built. A call's result and a contract's
      * variables take no such annotation. Such a parameter needs no `FromData`.
      *
      * {{{
      * forAllData[ScriptContext](ctx => succeeds(validator, ctx) ==>: ctx.txInfo.signatories.nonEmpty)
      * forAll((ctx: ScriptContext @UplcRepr(UplcRepresentation.Data), n: BigInt) => …)
      * }}}
      */
    inline def forAllData[A](inline body: A => Prop | Boolean)(using
        inline decode: FromData[A]
    ): Prop =
        ${ PropMacro.forAllData[A]('body) }

    /** A condition of a validator's `spend`, of the script context `ctx`: `condition` of the datum,
      * the redeemer, the transaction and the spent output's reference, as `Validator` gives them to
      * `spend`; `true` of a context that is no spend, where `spend` is not called. So a statement
      * of a clause of `spend` writes the clause as the code writes it, over `spend`'s parameters:
      *
      * {{{
      * forAllData[ScriptContext](ctx =>
      *     accepts(ctx) ==>?: spending(ctx)((datum, _, txInfo, _) =>
      *         txInfo.isSignedBy(configOf(datum).beneficiary)
      *     )
      * )
      * }}}
      */
    inline def spending(inline ctx: ScriptContext)(
        inline condition: (prelude.Option[Data], Data, TxInfo, TxOutRef) => Boolean
    ): Boolean = ${ PropMacro.spending('ctx, 'condition) }

    /** [[forAllData]] of the values of `A` that meet the limits `limit` says of the variable: on
      * how many elements its collections have ([[Limits]]). It is the statement
      * `forAllData[A](x => limit(x) ==>: body(x))`, whose limits a tactic may take as the shape of
      * the values it checks, and need not run. `UplcBlaster` maps its variable as one `Data`,
      * whatever its size, which the guard of its limits walks; the programs read it with `d.to[A]`,
      * which the compiler compiles to its own reading of the type's representation, the one the
      * premise is derived from, whatever `decode` is.
      *
      * `limit` is limits joined with `&&`, each of them:
      *   - `maxCollectionLength(x) <= n`, or `< n`: every list and map of `x` (not the fields of a
      *     case class, nor a list in a field of type `Data`, which is any `Data`);
      *   - a comparison of `path.length` with `n` (`<=`, `<`, `==`, `>=`, `>`), `path.isEmpty` or
      *     `path.nonEmpty`, where `path` is fields from `x` to a list or a map:
      *     `x.txInfo.inputs.length <= 2`;
      *   - `path.forall(e => limit)` over a list: the limits of each element; and
      *     `path.keys.forall(k => limit)` or `path.values.forall(v => limit)` over a map: the
      *     limits of each key or value.
      *
      * A bound `n` is an expression of `BigInt` or `Int` that uses nothing of the limit's lambda,
      * evaluated where the statement is built. `UplcBlaster` checks bounds up to 64. Another
      * condition is a compile error: it belongs in the statement.
      *
      * {{{
      * forAllDataLimited[ScriptContext](ctx =>
      *     maxCollectionLength(ctx) <= 2 && ctx.txInfo.inputs.nonEmpty
      * )(ctx => succeeds(validator, ctx.toData) ==>: spendsTheSeed(ctx))
      * }}}
      */
    inline def forAllDataLimited[A](inline limit: A => Boolean)(
        inline body: A => Prop | Boolean
    )(using inline decode: FromData[A]): Prop =
        ${ PropMacro.forAllDataLimited[A]('limit, 'body, 'decode) }

    /** The parameter of a function, in the statements a verifier makes of it, as a
      * [[forAllDataLimited]] variable: over the `Data` encodings of the values of `A` that meet
      * `limit`, which says what [[forAllDataLimited]]'s limit does. The function is of one
      * parameter of type `A`, as the validator's entry point on a typed context:
      *
      * {{{
      * val validate = FunctionDef.named(
      *   "validate",
      *   (ctx: ScriptContext) => VestingValidator.validate(ctx.toData)
      * )
      * verifier.guarantees(
      *   validate.ref,
      *   limitedData[ScriptContext](ctx => ctx.txInfo.inputs.length <= 2)
      * )
      * }}}
      */
    inline def limitedData[A](inline limit: A => Boolean)(using
        inline decode: FromData[A]
    ): LimitedData = ${ PropMacro.limitedData[A]('limit, 'decode) }

    /** The parameter of a function, in the statements a verifier makes of it, as a [[forAllData]]
      * variable: over the `Data` encodings of all the values of `A`, without limits, which states
      * what a variable of `A` does. It is [[limitedData]]'s counterpart: a statement over every
      * script context, of which Lean does not finish a validator that walks a list of the context.
      * `decode` is not read.
      */
    inline def unlimitedData[A](using inline decode: FromData[A]): LimitedData =
        ${ PropMacro.unlimitedData[A] }

    /** The length of the longest list or map of `value`: of no use but in a limit of
      * [[forAllDataLimited]], which says it of the variable, and does not run it.
      */
    def maxCollectionLength[A](value: A): BigInt =
        throw new UnsupportedOperationException(
          "maxCollectionLength is a limit of forAllDataLimited, which does not run it"
        )

    /** Constructs an explicit existential quantifier from an identifier and a proposition. */
    def existsSIR[A](
        ident: PropExpr.Ident[A],
        witness: Option[PropExpr[A]],
        body: Prop
    ): Prop = Prop.Exists(ident, witness, body)

    /** Some value of `A` satisfies the body. */
    inline def exists[A: Quantifiable](inline body: A => Prop | Boolean): Prop =
        ${ PropMacro.exists[A]('body) }

    /** Some value of `A` satisfies the body, and `witness` supplies that value. */
    inline def existsLet[A: Quantifiable](inline witness: A)(
        inline body: A => Prop | Boolean
    ): Prop =
        ${ PropMacro.existsLet[A]('witness, 'body) }

    /** `fn` applied to `arg` returns, and its result satisfies the body. */
    inline def callRef[A, R](fn: FunctionRef[A, R], inline arg: A)(
        inline body: R => Prop | Boolean
    ): Prop = ${ PropMacro.call('fn, 'arg, 'body, true) }

    /** Names a method of a `@Compile` object and states a property of its result. */
    inline def call[A, R](inline f: A => R, inline arg: A)(
        inline body: R => Prop | Boolean
    ): Prop = callRef(FunctionRef(f), arg)(body)

    inline def call[A, B, R](inline f: (A, B) => R, inline arg: (A, B))(
        inline body: R => Prop | Boolean
    ): Prop = callRef(FunctionRef(f), arg)(body)

    inline def call[A, B, C, R](inline f: (A, B, C) => R, inline arg: (A, B, C))(
        inline body: R => Prop | Boolean
    ): Prop = callRef(FunctionRef(f), arg)(body)

    inline def call[A, B, C, D, R](inline f: (A, B, C, D) => R, inline arg: (A, B, C, D))(
        inline body: R => Prop | Boolean
    ): Prop = callRef(FunctionRef(f), arg)(body)

    inline def call[A, B, C, D, E, R](
        inline f: (A, B, C, D, E) => R,
        inline arg: (A, B, C, D, E)
    )(inline body: R => Prop | Boolean): Prop = callRef(FunctionRef(f), arg)(body)

    inline def call[A, R](fn: FunctionDef[A, R], inline arg: A)(
        inline body: R => Prop | Boolean
    ): Prop = ${ PropMacro.callDef('fn, 'arg, 'body, true) }

    /** Whenever `fn` applied to `arg` returns, its result satisfies the body. */
    inline def whenReturnsRef[A, R](fn: FunctionRef[A, R], inline arg: A)(
        inline body: R => Prop | Boolean
    ): Prop = ${ PropMacro.call('fn, 'arg, 'body, false) }

    inline def whenReturns[A, R](inline f: A => R, inline arg: A)(
        inline body: R => Prop | Boolean
    ): Prop = whenReturnsRef(FunctionRef(f), arg)(body)

    inline def whenReturns[A, B, R](inline f: (A, B) => R, inline arg: (A, B))(
        inline body: R => Prop | Boolean
    ): Prop = whenReturnsRef(FunctionRef(f), arg)(body)

    inline def whenReturns[A, B, C, R](inline f: (A, B, C) => R, inline arg: (A, B, C))(
        inline body: R => Prop | Boolean
    ): Prop = whenReturnsRef(FunctionRef(f), arg)(body)

    inline def whenReturns[A, B, C, D, R](
        inline f: (A, B, C, D) => R,
        inline arg: (A, B, C, D)
    )(inline body: R => Prop | Boolean): Prop = whenReturnsRef(FunctionRef(f), arg)(body)

    inline def whenReturns[A, B, C, D, E, R](
        inline f: (A, B, C, D, E) => R,
        inline arg: (A, B, C, D, E)
    )(inline body: R => Prop | Boolean): Prop = whenReturnsRef(FunctionRef(f), arg)(body)

    inline def whenReturns[A, R](fn: FunctionDef[A, R], inline arg: A)(
        inline body: R => Prop | Boolean
    ): Prop = ${ PropMacro.callDef('fn, 'arg, 'body, false) }

    /** The contract of a function of one parameter: for every argument that satisfies `expects`, a
      * result the function returns satisfies `ensures` (partial correctness, design doc §3.7):
      * `∀ x. expects(x) ==>: whenReturns(fn, x)(r => ensures(x)(r))`. A failing call satisfies it;
      * use [[totalContract]] to claim that the function returns.
      *
      * {{{
      * contract(div10)(expects = x => x != BigInt(0), ensures = x => r => r * x <= BigInt(10))
      * }}}
      */
    inline def contract[A: Quantifiable, R](fn: FunctionDef[A, R])(
        inline expects: A => Prop | Boolean,
        inline ensures: A => R => Prop | Boolean
    ): FunctionContract[A, R] = ${ PropMacro.contract('fn, 'expects, 'ensures, false) }

    /** The contract of a function of two parameters; see [[contract]]. */
    inline def contract[A: Quantifiable, B: Quantifiable, R](fn: FunctionDef[(A, B), R])(
        inline expects: (A, B) => Prop | Boolean,
        inline ensures: (A, B) => R => Prop | Boolean
    ): FunctionContract[(A, B), R] = ${ PropMacro.contract('fn, 'expects, 'ensures, false) }

    /** The contract of a function of three parameters; see [[contract]].
      *
      * {{{
      * contract(clamp)(
      *   expects = (x, lo, hi) => lo <= hi,
      *   ensures = (x, lo, hi) => r => lo <= r && r <= hi
      * )
      * }}}
      */
    inline def contract[A: Quantifiable, B: Quantifiable, C: Quantifiable, R](
        fn: FunctionDef[(A, B, C), R]
    )(
        inline expects: (A, B, C) => Prop | Boolean,
        inline ensures: (A, B, C) => R => Prop | Boolean
    ): FunctionContract[(A, B, C), R] = ${ PropMacro.contract('fn, 'expects, 'ensures, false) }

    /** The contract of a function of four parameters; see [[contract]]. */
    inline def contract[A: Quantifiable, B: Quantifiable, C: Quantifiable, D: Quantifiable, R](
        fn: FunctionDef[(A, B, C, D), R]
    )(
        inline expects: (A, B, C, D) => Prop | Boolean,
        inline ensures: (A, B, C, D) => R => Prop | Boolean
    ): FunctionContract[(A, B, C, D), R] =
        ${ PropMacro.contract('fn, 'expects, 'ensures, false) }

    /** The contract of a function of five parameters; see [[contract]]. */
    inline def contract[
        A: Quantifiable,
        B: Quantifiable,
        C: Quantifiable,
        D: Quantifiable,
        E: Quantifiable,
        R
    ](
        fn: FunctionDef[(A, B, C, D, E), R]
    )(
        inline expects: (A, B, C, D, E) => Prop | Boolean,
        inline ensures: (A, B, C, D, E) => R => Prop | Boolean
    ): FunctionContract[(A, B, C, D, E), R] =
        ${ PropMacro.contract('fn, 'expects, 'ensures, false) }

    /** The contract of a function of one parameter, with totality: for every argument that
      * satisfies `expects`, the function returns, and its result satisfies `ensures`.
      */
    inline def totalContract[A: Quantifiable, R](fn: FunctionDef[A, R])(
        inline expects: A => Prop | Boolean,
        inline ensures: A => R => Prop | Boolean
    ): FunctionContract[A, R] = ${ PropMacro.contract('fn, 'expects, 'ensures, true) }

    /** The total contract of a function of two parameters; see [[totalContract]]. */
    inline def totalContract[A: Quantifiable, B: Quantifiable, R](fn: FunctionDef[(A, B), R])(
        inline expects: (A, B) => Prop | Boolean,
        inline ensures: (A, B) => R => Prop | Boolean
    ): FunctionContract[(A, B), R] = ${ PropMacro.contract('fn, 'expects, 'ensures, true) }

    /** The total contract of a function of three parameters; see [[totalContract]]. */
    inline def totalContract[A: Quantifiable, B: Quantifiable, C: Quantifiable, R](
        fn: FunctionDef[(A, B, C), R]
    )(
        inline expects: (A, B, C) => Prop | Boolean,
        inline ensures: (A, B, C) => R => Prop | Boolean
    ): FunctionContract[(A, B, C), R] = ${ PropMacro.contract('fn, 'expects, 'ensures, true) }

    /** The total contract of a function of four parameters; see [[totalContract]]. */
    inline def totalContract[
        A: Quantifiable,
        B: Quantifiable,
        C: Quantifiable,
        D: Quantifiable,
        R
    ](
        fn: FunctionDef[(A, B, C, D), R]
    )(
        inline expects: (A, B, C, D) => Prop | Boolean,
        inline ensures: (A, B, C, D) => R => Prop | Boolean
    ): FunctionContract[(A, B, C, D), R] =
        ${ PropMacro.contract('fn, 'expects, 'ensures, true) }

    /** The total contract of a function of five parameters; see [[totalContract]]. */
    inline def totalContract[
        A: Quantifiable,
        B: Quantifiable,
        C: Quantifiable,
        D: Quantifiable,
        E: Quantifiable,
        R
    ](
        fn: FunctionDef[(A, B, C, D, E), R]
    )(
        inline expects: (A, B, C, D, E) => Prop | Boolean,
        inline ensures: (A, B, C, D, E) => R => Prop | Boolean
    ): FunctionContract[(A, B, C, D, E), R] =
        ${ PropMacro.contract('fn, 'expects, 'ensures, true) }

    /** `e` returns a value: [[denotes]], under the name that pairs with [[fails]]. */
    inline def succeeds[A](inline e: A): Prop = denotes(e)

    /** `e` does not return a value: `!denotes(e)`. It is about how the evaluation of `e` ends, not
      * about a Boolean it returns: `fails(x > 0)` holds for no `x`. A bounded tactic proves it by
      * showing that `e` fails within its budget, which it tells apart from an exhausted one.
      *
      * {{{
      * forAll[BigInt](x => (x == BigInt(0)) ==>: fails(BigInt(10) / x))
      * forAll[BigInt](x => (x < BigInt(0)) ==>: fails { require(x >= BigInt(0)); x * BigInt(2) })
      * }}}
      */
    inline def fails[A](inline e: A): Prop = !denotes(e)

    /** `fn` applied to `arg` returns: the total call `call(fn, arg)(_ => true)`. It is [[succeeds]]
      * of an expression for a function in the table, which runs its own program.
      */
    inline def succeeds[A, R](fn: FunctionDef[A, R], inline arg: A): Prop =
        call(fn, arg)(_ => true)

    /** `fn` applied to `arg` does not return: `!succeeds(fn, arg)`. */
    inline def fails[A, R](fn: FunctionDef[A, R], inline arg: A): Prop = !succeeds(fn, arg)

    /** `ctx` is a script context the ledger can give a script: the rules of IOG's CardanoLedgerApi
      * (`CardanoLedgerApi.V3.Contexts.validScriptContext`), of whatever purpose, of the context's
      * `Data` ([[LeanPredicate.validScriptContextV3]]). As the premise of a statement over every
      * context, it leaves out the contexts of no transaction the ledger accepts:
      *
      * {{{
      * forAllData[ScriptContext](ctx =>
      *     (isValid(ctx) && isRefund(ctx) && !signedByTheCommitter(ctx)) ==>: fails(validator, ctx.toData)
      * )
      * }}}
      *
      * Only Lean evaluates it, without a budget, also on the values of a counterexample: a tactic
      * runs no program for it. `ctx` is a statement variable, which the tactic passes as one `Data`
      * (a script context is), or a value that has no statement variable in it, whose `Data` is a
      * constant of the statement. The rules bound no list: a statement that walks one still needs
      * its limits ([[forAllDataLimited]]).
      */
    inline def isValid(inline ctx: scalus.cardano.onchain.plutus.v3.ScriptContext): Prop =
        ${ PropMacro.satisfies('ctx, '{ LeanPredicate.validScriptContextV3 }) }

    /** A function of one parameter returns on every argument that satisfies `when`:
      * `∀ x. when(x) ==>: succeeds(fn, x)`.
      */
    inline def returnsWhen[A: Quantifiable, R](fn: FunctionDef[A, R])(
        inline when: A => Prop | Boolean
    ): Prop = ${ PropMacro.returnsOrFailsWhen('{ fn.ref }, 'when, false) }

    /** A function of two parameters returns on all arguments that satisfy `when`. */
    inline def returnsWhen[A: Quantifiable, B: Quantifiable, R](fn: FunctionDef[(A, B), R])(
        inline when: (A, B) => Prop | Boolean
    ): Prop = ${ PropMacro.returnsOrFailsWhen('{ fn.ref }, 'when, false) }

    /** A function of three parameters returns on all arguments that satisfy `when`. */
    inline def returnsWhen[A: Quantifiable, B: Quantifiable, C: Quantifiable, R](
        fn: FunctionDef[(A, B, C), R]
    )(inline when: (A, B, C) => Prop | Boolean): Prop =
        ${ PropMacro.returnsOrFailsWhen('{ fn.ref }, 'when, false) }

    /** A function of four parameters returns on all arguments that satisfy `when`. */
    inline def returnsWhen[A: Quantifiable, B: Quantifiable, C: Quantifiable, D: Quantifiable, R](
        fn: FunctionDef[(A, B, C, D), R]
    )(inline when: (A, B, C, D) => Prop | Boolean): Prop =
        ${ PropMacro.returnsOrFailsWhen('{ fn.ref }, 'when, false) }

    /** A function of five parameters returns on all arguments that satisfy `when`. */
    inline def returnsWhen[
        A: Quantifiable,
        B: Quantifiable,
        C: Quantifiable,
        D: Quantifiable,
        E: Quantifiable,
        R
    ](
        fn: FunctionDef[(A, B, C, D, E), R]
    )(inline when: (A, B, C, D, E) => Prop | Boolean): Prop =
        ${ PropMacro.returnsOrFailsWhen('{ fn.ref }, 'when, false) }

    /** A function of one parameter fails on every argument that satisfies `when`:
      * `∀ x. when(x) ==>: fails(fn, x)`. It states what the function must reject, as its runtime
      * `require`s do in its code.
      *
      * {{{
      * failsWhen(div10)(x => x == BigInt(0))
      * }}}
      */
    inline def failsWhen[A: Quantifiable, R](fn: FunctionDef[A, R])(
        inline when: A => Prop | Boolean
    ): Prop = ${ PropMacro.returnsOrFailsWhen('{ fn.ref }, 'when, true) }

    /** A function of two parameters fails on all arguments that satisfy `when`. */
    inline def failsWhen[A: Quantifiable, B: Quantifiable, R](fn: FunctionDef[(A, B), R])(
        inline when: (A, B) => Prop | Boolean
    ): Prop = ${ PropMacro.returnsOrFailsWhen('{ fn.ref }, 'when, true) }

    /** A function of three parameters fails on all arguments that satisfy `when`. */
    inline def failsWhen[A: Quantifiable, B: Quantifiable, C: Quantifiable, R](
        fn: FunctionDef[(A, B, C), R]
    )(inline when: (A, B, C) => Prop | Boolean): Prop =
        ${ PropMacro.returnsOrFailsWhen('{ fn.ref }, 'when, true) }

    /** A function of four parameters fails on all arguments that satisfy `when`. */
    inline def failsWhen[A: Quantifiable, B: Quantifiable, C: Quantifiable, D: Quantifiable, R](
        fn: FunctionDef[(A, B, C, D), R]
    )(inline when: (A, B, C, D) => Prop | Boolean): Prop =
        ${ PropMacro.returnsOrFailsWhen('{ fn.ref }, 'when, true) }

    /** A function of five parameters fails on all arguments that satisfy `when`. */
    inline def failsWhen[
        A: Quantifiable,
        B: Quantifiable,
        C: Quantifiable,
        D: Quantifiable,
        E: Quantifiable,
        R
    ](
        fn: FunctionDef[(A, B, C, D, E), R]
    )(inline when: (A, B, C, D, E) => Prop | Boolean): Prop =
        ${ PropMacro.returnsOrFailsWhen('{ fn.ref }, 'when, true) }

    /** `prop` with the statement variables in `names` renamed, in its expressions and binders. */
    private[verify] def renameVariables(prop: Prop, names: Map[String, String]): Prop = {
        def expression[A](expr: PropExpr[A]): PropExpr[A] = expr match
            case PropExpr.SIRExpr(sir)    => PropExpr.SIRExpr(SIR.renameFreeVars(sir, names))
            case ident: PropExpr.Ident[A] => identifier(ident)
        def identifier[A](ident: PropExpr.Ident[A]): PropExpr.Ident[A] =
            names
                .get(ident.name)
                .fold(ident)(name => new PropExpr.Ident[A](name, ident.id, ident.tp))
        def loop(current: Prop): Prop = current match
            case Prop.Bool(expr)         => Prop.Bool(expression(expr))
            case Prop.Denotes(expr)      => Prop.Denotes(expression(expr))
            case Prop.Equal(left, right) => Prop.Equal(expression(left), expression(right))
            case Prop.Call(fn, arg, result, total, body) =>
                Prop.Call(fn, expression(arg), identifier(result), total, loop(body))
            case Prop.Forall(ident, body) => Prop.Forall(identifier(ident), loop(body))
            case Prop.Exists(ident, witness, body) =>
                Prop.Exists(identifier(ident), witness.map(expression), loop(body))
            case Prop.And(left, right)     => Prop.And(loop(left), loop(right))
            case Prop.Or(left, right)      => Prop.Or(loop(left), loop(right))
            case Prop.Implies(left, right) => Prop.Implies(loop(left), loop(right))
            case Prop.Rejects(left, right) => Prop.Rejects(loop(left), loop(right))
            case Prop.Satisfies(predicate, value) =>
                Prop.Satisfies(predicate, expression(value))
            case Prop.Iff(left, right) => Prop.Iff(loop(left), loop(right))
            case Prop.Not(inner)       => Prop.Not(loop(inner))
        if names.isEmpty then prop else loop(prop)
    }

    /** The SIR type of a statement variable, from the compiled identity lambda `(v: A) => v`. */
    private[verify] def variableType(identity: SIR): SIRType =
        compiledLambdas("a statement variable", identity, 1)._1.head.tp

    /** An expression of the statement from the closed lambda it was compiled as: the lambda's body,
      * with each parameter named after the statement variable it stands for, in order.
      */
    private[verify] def openVariables(lambda: SIR, names: List[String]): SIR = {
        val (params, body) = compiledLambdas("an expression of a statement", lambda, names.size)
        SIR.renameFreeVars(body, params.map(_.name).zip(names).toMap)
    }

    /** The parameters of a compiled curried lambda of `arity` parameters, and its body.
      *
      * Compiler supplied definitions surround a lambda when its body references a `@Compile`
      * method; they move inside all of its parameters. The statement keeps those references as
      * `ExternalVar`s, which a backend resolves from its function table using the representation it
      * consumes.
      */
    private def compiledLambdas(kind: String, sir: SIR, arity: Int): (List[SIR.Var], SIR) = {
        def parameters(current: SIR, remaining: Int): (List[SIR.Var], SIR) =
            if remaining == 0 then Nil -> current
            else
                current match
                    case SIR.LamAbs(param, term, Nil, _) =>
                        val (rest, body) = parameters(term, remaining - 1)
                        (param :: rest) -> body
                    case other =>
                        throw new IllegalArgumentException(
                          s"$kind requires a monomorphic SIR lambda of $arity parameters: $other"
                        )

        val (wrappers, root) = Wrappers.of(sir)
        root match
            case lambda: SIR.LamAbs =>
                val (params, term) = parameters(lambda, arity)
                params -> wrappers(term)
            case other =>
                throw new IllegalArgumentException(
                  s"$kind requires a monomorphic SIR lambda: $other"
                )
    }

    inline def denotes[A](inline e: A): Prop = ${ PropMacro.denotes('e) }

    inline def equal[A](inline a: A, inline b: A): Prop = ${ PropMacro.equal('a, 'b) }

    /** A Boolean, as the test of its code. Through it a Boolean on either side of `==>:`, `==>?:`
      * or a connective of `Prop` is a test: as their argument, or as the operand they are methods
      * of.
      */
    implicit inline def booleanToProp(inline b: Boolean): Prop = ${ PropMacro.test('b) }
}

object Prop {

    /** Constructs a proposition from a Boolean expression without executing it. */
    inline def apply(inline b: Boolean): Prop = ${ PropMacro.test('b) }
}
