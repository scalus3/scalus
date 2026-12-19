package scalus.statemachine

import scala.quoted.*
import cps.*
import cps.macros.Async
import scalus.cardano.onchain.plutus.prelude.Option as POption

/** The `machine` macro: a step written in direct style, to the same step written with the monad.
  *
  * It is dotty-cps-async's transform of the body, to calls of `flatMap`, `map` and `pure`
  * (docs/design/verification-details/state-machine.md, SM-10). The macro then puts the compiled
  * functions of `StepOps` where the transform calls the `CpsMonad`, and does nothing else to the
  * result: it knows no method of a collection and no form of control.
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

        val monadExpr: Expr[CpsMonad[StepM]] = '{ StepMonad.stepMonad }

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

        def isMonadValue(stat: Statement): Boolean = stat match
            case term: Term =>
                val tpe = term.tpe.widen
                tpe.typeSymbol == TypeRepr.of[StepM[Unit]].typeSymbol
            case _ => false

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
            // the functions written as arguments of a call: the transform finds the form of the
            // called method that takes a function with an operation in it, or says that none is
            private var arguments = Set.empty[Symbol]

            override def traverseTree(t: Tree)(owner: Symbol): Unit = t match
                case Inlined(Some(call), _, _) if isThrowingRequire(call.symbol) =>
                    refuseRequire(t.pos)
                case id: Ident if isThrowingRequire(id.symbol)    => refuseRequire(t.pos)
                case sel: Select if isThrowingRequire(sel.symbol) => refuseRequire(t.pos)
                case Apply(_, args) if args.exists(a => lambdaOf(a).isDefined) =>
                    arguments = arguments ++ args.flatMap(lambdaOf).map(_.symbol)
                    super.traverseTree(t)(owner)
                case Block(stats, _) if stats.exists(isMonadValue) =>
                    val stat = stats.find(isMonadValue).get
                    report.errorAndAbort(
                      "machine: this value of the monad is not a line of the step, and would do nothing. " +
                          "Write the operation, as `requireAuthorizedBy(who)`.",
                      stat.pos
                    )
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
                    if !arguments.contains(dd.symbol) && containsOperation(dd) then
                        report.errorAndAbort(
                          "machine: an operation of the step inside a function is supported only where the function is written " +
                              "as the argument of a call (`list.foreach(x => ...)`). " +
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

        // ---- the transform ----
        val transformed: Term = Async
            .transformMonad[StepM, POption[S], CpsMonadContext[StepM]](
              userBody.changeOwner(Symbol.spliceOwner).asExprOf[POption[S]],
              monadExpr,
              Ref(ctxParam.symbol).asExprOf[CpsMonadContext[StepM]]
            )
            .asTerm

        // ---- the monad's functions, compiled ----
        // The transform calls `flatMap`, `map` and `pure` of the `CpsMonad`, a trait of a library.
        // `StepOps` has compiled functions of the same names and parameters, and they are put
        // there. The monad stays in the result: the effects of a step are values in its SIR.
        val monadType = TypeRepr.of[CpsMonad[StepM]]
        val shiftType = TypeRepr.of[AsyncShift[?]]
        val stepOps = Ref(TypeRepr.of[StepOps.type].termSymbol)

        def isNothing(tpe: TypeRepr): Boolean =
            tpe =:= TypeRepr.of[Nothing] || tpe =:= TypeRepr.of[Null]

        def compiled(name: String, pos: Position): Term =
            if stepOps.symbol.methodMember(name).isEmpty then
                report.errorAndAbort(
                  s"machine: the step needs `$name` of the monad's compiled functions, and `StepOps` has none of this name",
                  pos
                )
            else Select.unique(stepOps, name)

        val compiledMonad: Term = new TreeMap {
            override def transformTerm(t: Term)(owner: Symbol): Term =
                super.transformTerm(t)(owner) match
                    // m.flatMap, m.map, m.pure
                    case sel @ Select(m, name) if !isNothing(m.tpe) && m.tpe <:< monadType =>
                        compiled(name, sel.pos)
                    // shift.name[F, T...](obj, m): the form of `name` with an operation in its
                    // function, which is `StepOps.name_async[T...]`
                    case app @ Apply(TypeApply(Select(shift, name), _ :: targs), List(_, m))
                        if shift.tpe <:< shiftType && m.tpe <:< monadType =>
                        val f = compiled(name + "_async", app.pos)
                        if targs.isEmpty then f else TypeApply(f, targs)
                    // the transform's own name for the monad: nothing refers to it now
                    case Block(stats, expr) =>
                        val kept = stats.filter {
                            case vd: ValDef =>
                                isNothing(vd.tpt.tpe) || !(vd.tpt.tpe <:< monadType)
                            case _ => true
                        }
                        Block(kept, expr)
                    case other => other
        }.transformTerm(transformed)(Symbol.spliceOwner)

        val result: Expr[POption[Step[S]]] =
            '{ StepOps.run[S]($env)(${ compiledMonad.asExprOf[StepM[POption[S]]] }) }

        // No `CpsMonad`, no context of one and no `AsyncShift` may be left: the plugin compiles
        // what is returned, and these are of a library it has not compiled.
        new TreeTraverser {
            override def traverseTree(t: Tree)(owner: Symbol): Unit = t match
                case term: Term
                    if !isNothing(term.tpe) && (term.tpe <:< monadType ||
                        term.tpe <:< TypeRepr
                            .of[CpsMonadContext[StepM]] || term.tpe <:< shiftType) =>
                    report.errorAndAbort(
                      s"machine: a value of dotty-cps-async is left in the step: ${term.show}. Please report this.",
                      term.pos
                    )
                case _ => super.traverseTree(t)(owner)
        }.traverseTree(result.asTerm)(Symbol.spliceOwner)

        // To read what the macro made: start sbt with SCALUS_MACHINE_SHOW set.
        if sys.env.contains("SCALUS_MACHINE_SHOW") then report.info(result.show)
        result
    }
}
