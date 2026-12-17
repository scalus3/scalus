package scalus.statemachine

import scala.quoted.*
import cps.*
import cps.macros.Async
import scalus.cardano.onchain.plutus.prelude.{List as PList, Option as POption}

/** The `machine` macro: a step written in direct style, to a function with no monad in it.
  *
  * Two passes (docs/design/verification-details/state-machine.md, SM-10):
  *   1. dotty-cps-async's transform of the body, to calls of `flatMap`, `map` and `pure`;
  *   1. the monad removed: `env` and `out` are passed from one line to the next, and a line that
  *      rejects ends the step with `None`.
  */
object MachineMacros {

    def machineImpl[S: Type](
        env: Expr[Env],
        body: Expr[CpsMonadContext[StepM] ?=> POption[S]]
    )(using Quotes): Expr[POption[Step[S]]] = {
        import quotes.reflect.*

        val (ctxParams, userBody, _) = Async.extractContextLambda(body.asTerm)
        if ctxParams.size != 1 then
            report.errorAndAbort(
              s"machine: expected one CpsMonadContext parameter, got ${ctxParams.size}"
            )
        val ctxParam = ctxParams.head

        val monadExpr: Expr[CpsMonad[StepM]] = '{ StepM.stepMonad }

        def isAwait(sym: Symbol): Boolean =
            sym.name == "await" && sym.maybeOwner.fullName.startsWith("cps.")

        def containsOperation(tree: Tree): Boolean = {
            val acc = new TreeAccumulator[Boolean] {
                def foldTree(found: Boolean, t: Tree)(owner: Symbol): Boolean =
                    if found then true
                    else
                        t match
                            case id: Ident if isAwait(id.symbol)    => true
                            case sel: Select if isAwait(sel.symbol) => true
                            case _                                  => foldOverTree(found, t)(owner)
            }
            acc.foldTree(false, tree)(Symbol.spliceOwner)
        }

        val preludeList = TypeRepr.of[PList.type].typeSymbol

        def lambdaOf(t: Term): Option[DefDef] = t match
            case Inlined(_, Nil, inner)                 => lambdaOf(inner)
            case Typed(inner, _)                        => lambdaOf(inner)
            case Block(Nil, inner)                      => lambdaOf(inner)
            case Block(List(dd: DefDef), Closure(_, _)) => Some(dd)
            case _                                      => None

        /** `scala.Predef.require` and the prelude's `require` throw. A step rejects, with
          * `requireThat`.
          */
        def isThrowingRequire(sym: Symbol): Boolean =
            sym.name == "require" && {
                val owner = sym.maybeOwner.fullName
                owner == "scala.Predef$" || owner == "scala.Predef" ||
                owner.startsWith("scalus.cardano.onchain.plutus.prelude")
            }

        def refuseRequire(pos: Position): Nothing =
            report.errorAndAbort(
              "machine: this `require` throws an exception where its condition is false, and a step must reject instead. " +
                  "Write `requireThat(condition)`.",
              pos
            )

        def refuseDeferred(what: String, pos: Position): Nothing =
            report.errorAndAbort(
              s"machine: an operation of the step inside $what is not supported: " +
                  "it would run later than the line it is written on, or not at all. " +
                  "Keep the operations in the body of the step.",
              pos
            )

        def byNameArguments(fn: Term, args: List[Term]): List[Term] =
            fn.tpe.widen match
                case MethodType(_, paramTypes, _) =>
                    args.zip(paramTypes).collect { case (arg, ByNameType(_)) => arg }
                case _ => Nil

        // What the step may not have, checked before the transform, which would give its own
        // error for some of it and none for the rest.
        new TreeTraverser {
            // the functions given to a method that has a form for an operation in its function
            private var inLoop = Set.empty[Symbol]

            override def traverseTree(t: Tree)(owner: Symbol): Unit = t match
                case Inlined(Some(call), _, _) if isThrowingRequire(call.symbol) =>
                    refuseRequire(t.pos)
                case id: Ident if isThrowingRequire(id.symbol)    => refuseRequire(t.pos)
                case sel: Select if isThrowingRequire(sel.symbol) => refuseRequire(t.pos)
                case Apply(fn, args)
                    if fn.symbol.name == "foreach" && fn.symbol.maybeOwner == preludeList =>
                    inLoop = inLoop ++ args.flatMap(lambdaOf).map(_.symbol)
                    super.traverseTree(t)(owner)
                case vd: ValDef if vd.symbol.flags.is(Flags.Lazy) && containsOperation(vd) =>
                    refuseDeferred(s"the lazy value `${vd.name}`", vd.pos)
                case cd: ClassDef if containsOperation(cd) =>
                    refuseDeferred(s"the class or object `${cd.name.stripSuffix("$")}`", cd.pos)
                case Apply(fn, args) if byNameArguments(fn, args).exists(containsOperation) =>
                    refuseDeferred(
                      "an argument passed by name",
                      byNameArguments(fn, args).find(containsOperation).get.pos
                    )
                case dd: DefDef if dd.name.contains("$anonfun") =>
                    if !inLoop.contains(dd.symbol) && containsOperation(dd) then
                        report.errorAndAbort(
                          "machine: an operation of the step inside a function is supported only where the function is written " +
                              "as the argument of `foreach` of the prelude's List (`list.foreach(x => ...)`). " +
                              "Keep the other operations in the body of the step.",
                          dd.pos
                        )
                    super.traverseTree(t)(owner)
                case dd: DefDef if !dd.symbol.flags.is(Flags.Synthetic) =>
                    if containsOperation(dd) then
                        report.errorAndAbort(
                          s"machine: the function `${dd.name}` is defined inside the step and has an operation of the step in it. " +
                              "This is not supported. Loop over a list instead (`list.foreach(x => ...)`), " +
                              "or keep the operations in the body of the step.",
                          dd.pos
                        )
                    super.traverseTree(t)(owner)
                case _ => super.traverseTree(t)(owner)
        }.traverseTree(userBody)(Symbol.spliceOwner)

        // ---- the first pass ----
        val transformedRaw: Term = Async
            .transformMonad[StepM, POption[S], CpsMonadContext[StepM]](
              userBody.changeOwner(Symbol.spliceOwner).asExprOf[POption[S]],
              monadExpr,
              Ref(ctxParam.symbol).asExprOf[CpsMonadContext[StepM]]
            )
            .asTerm

        // The transform leaves functions applied where they are written, as
        // `((x: Unit) => rest).apply(y)`. Reduced here, so that the second pass sees `rest`.
        // A reduction gives what it reduces the owner of the whole macro, so the result is given
        // the owner of the place it stands in: a function, or a `val`.
        val transformed: Term = new TreeMap {
            override def transformTerm(t: Term)(owner: Symbol): Term =
                super.transformTerm(t)(owner) match
                    case app @ Apply(Select(_, "apply"), _) =>
                        Term.betaReduce(app).map(_.changeOwner(owner)).getOrElse(app)
                    case other => other
        }.transformTerm(transformedRaw)(Symbol.spliceOwner)

        // ---- the second pass ----
        def isNothing(tpe: TypeRepr): Boolean =
            tpe =:= TypeRepr.of[Nothing] || tpe =:= TypeRepr.of[Null]

        val monadType = TypeRepr.of[CpsMonad[StepM]]
        val shiftType = TypeRepr.of[AsyncShift[?]]

        def isMonad(t: Term): Boolean = t.tpe <:< monadType

        val stepMModule = TypeRepr.of[StepM.type].typeSymbol
        def isStepM(method: Symbol): Boolean = method.maybeOwner == stepMModule

        /** `f(x)`, with `f` a function of the transform's result, reduced where `f` is a lambda. */
        def applyTo(f: Term, args: List[Term]): Term = {
            val app = Select.unique(f, "apply").appliedToArgs(args)
            Term.betaReduce(app).getOrElse(app)
        }

        type Rest[R] = (Term, Expr[Out]) => Expr[POption[R]]

        def unitTerm: Term = Literal(UnitConstant())

        def isUnit[A: Type]: Boolean = TypeRepr.of[A] =:= TypeRepr.of[Unit]

        /** The lines of `term`, of type `StepM[A]`, and then `rest` of its value and of the `Out`
          * after it. `None` where a line rejects.
          *
          * @param tail
          *   `rest` is short, and may be written once in each branch of `term`. Where it is not, a
          *   branching `term` is given a value first, and `rest` is written once.
          */
        def run[A: Type, R: Type](
            term: Term,
            envRef: Expr[Env],
            out: Expr[Out],
            tail: Boolean
        )(rest: Rest[R]): Expr[POption[R]] =
            term match
                case Inlined(_, bindings, inner) =>
                    if bindings.isEmpty then run[A, R](inner, envRef, out, tail)(rest)
                    else
                        Block(bindings, run[A, R](inner, envRef, out, tail)(rest).asTerm)
                            .asExprOf[POption[R]]
                case Typed(inner, _)     => run[A, R](inner, envRef, out, tail)(rest)
                case Block(stats0, expr) =>
                    // the transform's own name for the monad: nothing refers to it after this pass
                    val stats = stats0.filter {
                        // `Nothing` and `Null` are under every type: a `val` of the step's own
                        case vd: ValDef => isNothing(vd.tpt.tpe) || !(vd.tpt.tpe <:< monadType)
                        case _          => true
                    }
                    if stats.isEmpty then run[A, R](expr, envRef, out, tail)(rest)
                    else
                        Block(stats, run[A, R](expr, envRef, out, tail)(rest).asTerm)
                            .asExprOf[POption[R]]
                case If(_, _, _) | Match(_, _) if !tail =>
                    if isUnit[A] then
                        val value =
                            run[A, Out](term, envRef, out, true)((_, o) => '{ POption.Some($o) })
                        bindOut[R](value)(o => rest(unitTerm, o))
                    else
                        val value = run[A, Ran[A]](term, envRef, out, true)((x, o) =>
                            '{ POption.Some(Ran[A](${ x.asExprOf[A] }, $o)) }
                        )
                        bindRan[A, R](value)(rest)
                case If(cond, thenp, elsep) =>
                    If(
                      cond,
                      run[A, R](thenp, envRef, out, tail)(rest).asTerm,
                      run[A, R](elsep, envRef, out, tail)(rest).asTerm
                    ).asExprOf[POption[R]]
                case Match(scrutinee, cases) =>
                    Match(
                      scrutinee,
                      cases.map(c =>
                          CaseDef(
                            c.pattern,
                            c.guard,
                            run[A, R](c.rhs, envRef, out, tail)(rest).asTerm
                          )
                      )
                    ).asExprOf[POption[R]]
                // pure(x)
                case Apply(TypeApply(Select(m, "pure"), _), List(x)) if isMonad(m) =>
                    rest(x, out)
                // flatMap(fa)(x => next)
                case Apply(Apply(TypeApply(Select(m, "flatMap"), List(a, _)), List(fa)), List(f))
                    if isMonad(m) =>
                    a.tpe.asType match
                        case '[a] =>
                            run[a, R](fa, envRef, out, false)((x, out2) =>
                                run[A, R](applyTo(f, List(x)), envRef, out2, tail)(rest)
                            )
                // map(fa)(x => result)
                case Apply(Apply(TypeApply(Select(m, "map"), List(a, _)), List(fa)), List(f))
                    if isMonad(m) =>
                    a.tpe.asType match
                        case '[a] =>
                            run[a, R](fa, envRef, out, false)((x, out2) =>
                                rest(applyTo(f, List(x)), out2)
                            )
                // a line that gives nothing back, as `StepM.line(StepOps.requireAuthorizedByL(who))`
                case Apply(Select(_, "line"), List(l)) if isStepM(term.symbol) =>
                    val le = l.asExprOf[Line]
                    bindOut[R](Expr.betaReduce('{ $le($envRef, $out) }))(o => rest(unitTerm, o))
                // shifted `foreach` of the prelude's list: an operation inside its function
                case Apply(
                      Apply(Apply(TypeApply(Select(shift, "foreach"), _), List(_, m)), List(list)),
                      List(f)
                    ) if shift.tpe <:< shiftType && isMonad(m) =>
                    list.tpe.widen.baseType(TypeRepr.of[PList[?]].typeSymbol) match
                        case AppliedType(_, List(elem)) =>
                            elem.asType match
                                case '[e] =>
                                    val each = function2[e, Out, POption[Out]]((x, o) =>
                                        run[Unit, Out](
                                          applyTo(f, List(x)),
                                          envRef,
                                          o.asExprOf[Out],
                                          true
                                        )((_, o2) => '{ POption.Some($o2) })
                                    )
                                    val listE = list.asExprOf[PList[e]]
                                    bindOut[R]('{ StepOps.foreachStep[e]($listE, $out, $each) })(
                                      o => rest(unitTerm, o)
                                    )
                        case other =>
                            report.errorAndAbort(
                              s"machine: `foreach` with an operation in it is supported on the prelude's List, and this is ${other.show}",
                              term.pos
                            )
                case Apply(_, _) if mentionsShift(term) =>
                    report.errorAndAbort(
                      s"machine: an operation of the step inside a function given to this method is not supported yet: ${term.show}",
                      term.pos
                    )
                case Apply(Select(m, name), _) if isMonad(m) =>
                    report.errorAndAbort(
                      s"machine: unexpected `$name` of the monad after the transform",
                      term.pos
                    )
                // a line that gives a value back, as `StepM.read(StepOps.observeR(index))`
                case Apply(TypeApply(Select(_, "read"), _), List(r)) if isStepM(term.symbol) =>
                    val re = r.asExprOf[Read[A]]
                    bindRan[A, R](Expr.betaReduce('{ $re($envRef, $out) }))(rest)
                case _ =>
                    report.errorAndAbort(
                      s"machine: this is a value of the monad that is not a line of a step: ${term.show}. " +
                          "A line is an operation, as `requireAuthorizedBy(who)` or `observe(index)`.",
                      term.pos
                    )

        /** `value match { None => None; Some(r) => rest(r.value, r.out) }` */
        def bindRan[A: Type, R: Type](
            value: Expr[POption[Ran[A]]]
        )(rest: Rest[R]): Expr[POption[R]] = {
            val f = function2[A, Out, POption[R]]((x, o) => rest(x, o.asExprOf[Out]))
            '{
                $value match
                    case POption.None    => POption.None
                    case POption.Some(r) => ${ Expr.betaReduce('{ $f(r.value, r.out) }) }
            }
        }

        /** `value match { None => None; Some(out) => rest(out) }` */
        def bindOut[R: Type](
            value: Expr[POption[Out]]
        )(rest: Expr[Out] => Expr[POption[R]]): Expr[POption[R]] = {
            val tpe =
                MethodType(List("out"))(_ => List(TypeRepr.of[Out]), _ => TypeRepr.of[POption[R]])
            val f = Lambda(
              Symbol.spliceOwner,
              tpe,
              (owner, params) =>
                  rest(params(0).asInstanceOf[Term].asExprOf[Out]).asTerm.changeOwner(owner)
            ).asExprOf[Out => POption[R]]
            '{
                $value match
                    case POption.None      => POption.None
                    case POption.Some(out) => ${ Expr.betaReduce('{ $f(out) }) }
            }
        }

        /** A function built so that what `body` returns is owned by the function. It is applied and
          * reduced where it is used, and none is left in the result but a loop's.
          */
        def function2[X: Type, Y: Type, Z: Type](
            body: (Term, Term) => Expr[Z]
        ): Expr[(X, Y) => Z] = {
            val tpe = MethodType(List("x", "out"))(
              _ => List(TypeRepr.of[X], TypeRepr.of[Y]),
              _ => TypeRepr.of[Z]
            )
            Lambda(
              Symbol.spliceOwner,
              tpe,
              (owner, params) =>
                  body(params(0).asInstanceOf[Term], params(1).asInstanceOf[Term]).asTerm
                      .changeOwner(owner)
            ).asExprOf[(X, Y) => Z]
        }

        def mentionsShift(tree: Tree): Boolean = {
            def head(t: Term): Term = t match
                case Apply(fn, _)     => head(fn)
                case TypeApply(fn, _) => head(fn)
                case _                => t
            tree match
                case t: Term =>
                    head(t) match
                        case Select(q, _) => q.tpe <:< shiftType
                        case _            => false
                case _ => false
        }

        val result: Expr[POption[Step[S]]] = ValDef
            .let(Symbol.spliceOwner, "env", env.asTerm) { envRef =>
                run[POption[S], Step[S]](transformed, envRef.asExprOf[Env], '{ Out.empty }, true)(
                  (next, out) =>
                      '{
                          POption.Some(
                            Step[S](${ next.asExprOf[POption[S]] }, $out.requires, $out.transfers)
                          )
                      }
                ).asTerm
            }
            .asExprOf[POption[Step[S]]]

        // No `CpsMonad`, no context of one and no value of the monad may be left: the plugin
        // compiles what is returned.
        new TreeTraverser {
            override def traverseTree(t: Tree)(owner: Symbol): Unit = t match
                case term: Term if !isNothing(term.tpe) && term.tpe <:< TypeRepr.of[StepM[?]] =>
                    report.errorAndAbort(
                      s"machine: this value of the monad is not a line of the step, and would do nothing: ${term.show}. " +
                          "Write the operation, as `requireAuthorizedBy(who)`.",
                      term.pos
                    )
                case term: Term
                    if !isNothing(term.tpe) && (term.tpe <:< monadType ||
                        term.tpe <:< TypeRepr
                            .of[CpsMonadContext[StepM]] || term.tpe <:< shiftType) =>
                    report.errorAndAbort(
                      s"machine: the monad was not removed here: ${term.show}. Please report this.",
                      term.pos
                    )
                case _ => super.traverseTree(t)(owner)
        }.traverseTree(result.asTerm)(Symbol.spliceOwner)

        // To read what the macro made: start sbt with SCALUS_MACHINE_SHOW set.
        if sys.env.contains("SCALUS_MACHINE_SHOW") then report.info(result.show)
        result
    }
}
