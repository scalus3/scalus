package scalus.statemachine

import scalus.compiler.compile
import scalus.compiler.sir.{AnnotatedSIR, AnnotationsDecl, Binding, ConstrDecl, DataDecl, SIR, SIRType, SirPass}
import scalus.compiler.sir.transform.EraseSpecifications
import scalus.compiler.sir.typing.Types

import scala.collection.mutable

/** A form of a step that the pass does not thread. */
final class StepFormNotSupported(message: String) extends RuntimeException(message)

/** Removes the step's context from SIR (docs/design/verification-details/state-machine.md, SM-11).
  *
  * Before the pass an operation of a step is a call of a function of [[StepContextOps]] with the
  * context as its first argument, and a step is a call of `runStep` with a function of the context.
  * After it there is no context: what the step has asked for is a value of [[Out]], passed from one
  * line to the next in local values, and a step that is rejected is `Error`.
  *
  *   - A requirement or a transfer gives the next value of `Out` ([[StepThreaded]]).
  *   - `requireThat(c)` is `if c then ... else Error`.
  *   - A read takes its value from the `Env` of the step.
  *   - A branch with an operation in it gives its value and its `Out` to the lines after it, which
  *     are a local function where they are more than the end of the step.
  *   - A function with an operation in it takes an `Out` after its parameters and returns the `Out`
  *     after it: a lambda, a local function, and a function that is given the context. One that
  *     returns a value returns both, as a [[Returned]].
  *   - A function that is given such a function, as `foreach` and `map` are, gets a second
  *     definition, made from its own, in which that parameter is threaded.
  *   - An arm of a `match` that is reached from several places, which the compiler plugin makes a
  *     function, takes an `Out` after its parameters and gives what the lines after the `match`
  *     give.
  *
  * Not threaded, and refused with a [[StepFormNotSupported]]: a function with an operation that
  * returns a function, a read in a function outside the step, an operation under `&&`, `||` or a
  * lazy value, an operation in a specification clause, a context or a function with an operation
  * that is kept in data or returned, and a local function that uses the context of the step around
  * it and is given a function with an operation. The last is threaded where the local function is
  * given the context too, with `(using StepContext)`.
  *
  * Nothing in a clause may change what the step gives, as the clause is no part of the script. A
  * read can: it rejects the step where there is nothing to read, which would then be off-chain
  * only. So the value is read in a line of the step, and the clause is about the value. A function
  * that rejects nothing can be used in a clause, as `env.observations.get` is.
  */
object ThreadStepContext extends SirPass {

    def name: String = "ThreadStepContext"

    private val Ops = "scalus.statemachine.StepContextOps$."

    def apply(sir: SIR): SIR =
        if mentionsOps(sir) then new Run().program(sir) else sir

    private def mentionsOps(sir: SIR): Boolean =
        SIR.accumulate[Boolean](
          sir,
          false,
          Set.empty,
          (node, _, found) => found || refName(node).exists(_.startsWith(Ops))
        )

    private def refName(sir: SIR): Option[String] = sir match
        case SIR.Var(name, _, _)            => Some(name)
        case SIR.ExternalVar(_, name, _, _) => Some(name)
        case _                              => None

    private def unsupported(what: String, at: AnnotationsDecl): Nothing =
        throw new StepFormNotSupported(s"$what, at ${at.pos.show}")

    /** How an argument of a call is threaded. */
    private enum Arg {

        /** A value with no operation in it. */
        case Plain

        /** The context: the argument is left out. */
        case Context

        /** A function of this many parameters with an operation in it. `withValue` where the
          * function it is given to takes one that returns a value.
          */
        case Function(arity: Int, withValue: Boolean)
    }

    /** A function with an operation in it, as it is after the pass. `withValue` where it returns a
      * value, and so a [[Returned]].
      */
    private case class Threaded(arity: Int, tp: SIRType, withValue: Boolean)

    /** An arm of a `match` that several places call, with an operation in it, as it is after the
      * pass. It has the lines after the `match` in it, so it is called only where `rest` is what
      * follows.
      */
    private case class Arm(arity: Int, tp: SIRType, rest: Rest)

    /** What is in scope.
      *
      * @param contexts
      *   the variables that are a context
      * @param functions
      *   the variables that are a function with an operation in it
      * @param arms
      *   the variables that are an arm with an operation in it
      * @param definitions
      *   the functions bound around, with no operation of the step in them
      * @param dropped
      *   the functions bound around that have operations outside a step, which are left out
      * @param env
      *   the `Env` of the step, where the code is inside one
      * @param result
      *   the type of what the lines after this one give
      */
    private case class Scope(
        contexts: Set[String],
        functions: Map[String, Threaded],
        arms: Map[String, Arm],
        definitions: Map[String, Binding],
        dropped: Set[String],
        env: Option[AnnotatedSIR],
        result: SIRType
    ) {
        def effects: Set[String] = contexts ++ functions.keySet ++ arms.keySet
        def hides(names: Iterable[String]): Scope =
            copy(
              contexts = contexts -- names,
              functions = functions -- names,
              arms = arms -- names,
              dropped = dropped -- names
            )
    }

    /** The lines after an expression, given its value and the `Out` after it. `small` where they
      * are the end only, so that each branch can have them. `returns` is the type of the value
      * where they only return it with its `Out`, as a [[Returned]].
      */
    private case class Rest(
        build: (AnnotatedSIR, AnnotatedSIR) => SIR,
        small: Boolean,
        returns: Option[SIRType] = Option.empty
    )

    /** The type that a function of `arity` parameters returns. */
    private def resultOf(tp: SIRType, arity: Int, at: AnnotationsDecl): SIRType =
        SIRType.resultType(tp, arity) match
            case Some(out) if SIRType.isPolyFunOrFun(out) => returnsFunction(out, at)
            case Some(out)                                => out
            case None =>
                unsupported(
                  s"a function with an operation is given where a value of type ${tp.show} is expected",
                  at
                )

    private def returnsFunction(tp: SIRType, at: AnnotationsDecl): Nothing =
        unsupported(
          s"a function with an operation returns a function, of type ${tp.show}",
          at
        )

    /** Whether a variable of `names` is free in `sir`. */
    private def mentions(sir: SIR, names: Set[String]): Boolean =
        if names.isEmpty then false
        else
            sir match
                case SIR.Var(name, _, _)            => names(name)
                case SIR.ExternalVar(_, name, _, _) => names(name)
                case SIR.Let(bindings, body, flags, _) =>
                    val bound = bindings.map(_.name)
                    if SIR.LetFlags.isRec(flags) then
                        val inner = names -- bound
                        bindings.exists(b => mentions(b.value, inner)) || mentions(body, inner)
                    else
                        var visible = names
                        var found = false
                        bindings.foreach { b =>
                            found = found || mentions(b.value, visible)
                            visible = visible - b.name
                        }
                        found || mentions(body, visible)
                case SIR.LamAbs(param, term, _, _)  => mentions(term, names - param.name)
                case SIR.Apply(f, arg, _, _)        => mentions(f, names) || mentions(arg, names)
                case SIR.Select(scrutinee, _, _, _) => mentions(scrutinee, names)
                case _: SIR.Const                   => false
                case SIR.And(a, b, _)               => mentions(a, names) || mentions(b, names)
                case SIR.Or(a, b, _)                => mentions(a, names) || mentions(b, names)
                case SIR.Not(a, _)                  => mentions(a, names)
                case SIR.IfThenElse(c, t, f, _, _) =>
                    mentions(c, names) || mentions(t, names) || mentions(f, names)
                case _: SIR.Builtin               => false
                case SIR.Error(msg, _, _)         => mentions(msg, names)
                case SIR.Constr(_, _, args, _, _) => args.exists(mentions(_, names))
                case SIR.Match(scrutinee, cases, _, _) =>
                    mentions(scrutinee, names) || cases.exists { c =>
                        c.pattern match
                            case SIR.Pattern.Constr(_, bindings, _) =>
                                mentions(c.body, names -- bindings)
                            case _ => mentions(c.body, names)
                    }
                case SIR.Cast(term, _, _) => mentions(term, names)
                case SIR.Decl(_, term)    => mentions(term, names)

    /** The declarations around a term, the outermost first, and the term. */
    private def declarations(sir: SIR): (scala.List[DataDecl], AnnotatedSIR) = sir match
        case SIR.Decl(data, term) =>
            val (rest, body) = declarations(term)
            (data :: rest, body)
        case annotated: AnnotatedSIR => (scala.Nil, annotated)

    /** A function applied to its arguments: the function, and each argument with the node that
      * applies it.
      */
    private def call(sir: SIR): (AnnotatedSIR, scala.List[SIR.Apply]) = sir match
        case apply @ SIR.Apply(f, _, _, _) =>
            val (head, applies) = call(f)
            (head, applies :+ apply)
        case annotated: AnnotatedSIR => (annotated, scala.Nil)
        case other => throw new IllegalStateException(s"a declaration inside a term: $other")

    /** The parameters of a function written as nested lambdas, and its body. */
    private def lambda(sir: SIR): (scala.List[SIR.LamAbs], SIR) = sir match
        case lam @ SIR.LamAbs(_, term, _, _) =>
            val (rest, body) = lambda(term)
            (lam :: rest, body)
        case other => (scala.Nil, other)

    /** Whether evaluating `sir` only makes a function. */
    private def isFunction(sir: SIR): Boolean = sir match
        case _: SIR.LamAbs        => true
        case SIR.Cast(term, _, _) => isFunction(term)
        case SIR.Decl(_, term)    => isFunction(term)
        case _                    => false

    /** The functions of `Spec` that are statements: their arguments are not part of the script. */
    private val statementClauses = Set(
      EraseSpecifications.Expects,
      EraseSpecifications.Ensures,
      EraseSpecifications.ReturnsWhen
    )

    /** `Spec.ensuring(value)(guarantee)`: the function, the value and the guarantee. */
    private object Guaranteed {
        def unapply(sir: SIR): Option[(AnnotatedSIR, AnnotatedSIR, AnnotatedSIR)] = sir match
            case SIR.Apply(
                  SIR.Apply(
                    ensuring @ SIR.ExternalVar(_, EraseSpecifications.Ensuring, _, _),
                    value,
                    _,
                    _
                  ),
                  guarantee,
                  _,
                  _
                ) =>
                Some((ensuring, value, guarantee))
            case _ => None
    }

    private def annotated(sir: SIR): AnnotatedSIR = sir match
        case a: AnnotatedSIR => a
        case other => throw new IllegalStateException(s"a declaration inside a term: $other")

    /** The operations of [[StepThreaded]], each compiled alone. */
    private object Forms {
        lazy val requireAuthorizedBy: SIR = compile(StepThreaded.requireAuthorizedBy)
        lazy val requireBefore: SIR = compile(StepThreaded.requireBefore)
        lazy val requireAfter: SIR = compile(StepThreaded.requireAfter)
        lazy val transfer: SIR = compile(StepThreaded.transfer)
        lazy val observe: SIR = compile(StepThreaded.observe)
        lazy val start: SIR = compile(StepThreaded.start)
        lazy val accepted: SIR = compile(StepThreaded.accepted)
        lazy val returned: SIR = compile(StepThreaded.returned)

        def of(operation: String): SIR = operation match
            case "requireAuthorizedBy" => requireAuthorizedBy
            case "requireBefore"       => requireBefore
            case "requireAfter"        => requireAfter
            case "transfer"            => transfer
            case "observe"             => observe
            case "start"               => start
            case "accepted"            => accepted
    }

    private final class Run {

        private val none = AnnotationsDecl.empty
        private var counter = 0

        /** The definitions of the forms of [[StepThreaded]] that the program uses, and of what they
          * call, in the order they are bound in, each group with the flags of its `let`.
          */
        private val usedGroups =
            mutable.LinkedHashMap.empty[String, (scala.List[Binding], SIR.LetFlags)]
        private val usedForms = mutable.Map.empty[String, SIR.ExternalVar]
        private val usedDeclarations = mutable.LinkedHashMap.empty[String, DataDecl]

        /** The second definitions asked for, by the function and how its arguments are threaded.
          * They are made at the `let` that binds the function, once what is inside it is threaded,
          * and are then no longer here: a `let` that is threaded twice, as one in a function with
          * two second definitions, has its own each time.
          */
        private val asked = mutable.LinkedHashMap.empty[(String, scala.List[Arg]), String]

        private def fresh(base: String): String = {
            counter += 1
            s"$base$$threaded$counter"
        }

        /** The type of [[Out]], as the compiled forms have it. */
        private lazy val outType: SIRType = form("start").tp match
            case SIRType.Fun(_, out) => out
            case other => throw new IllegalStateException(s"the type of start: ${other.show}")

        /** A [[Returned]], as the plugin makes it. */
        private lazy val returnedPair: SIR.Constr = {
            val (decls, body) = declarations(Forms.returned)
            decls.foreach(d => usedDeclarations.getOrElseUpdate(d.name, d))
            def made(sir: SIR): Option[SIR.Constr] = sir match
                case constr: SIR.Constr        => Some(constr)
                case SIR.Cast(term, _, _)      => made(term)
                case SIR.LamAbs(_, term, _, _) => made(term)
                case SIR.Let(bindings, inner, _, _) =>
                    bindings.flatMap(b => made(b.value)).headOption.orElse(made(inner))
                case _ => None
            made(body).getOrElse(
              throw new IllegalStateException("no Returned in the compiled form of returned")
            )
        }

        private lazy val returnedDecl: ConstrDecl = returnedPair.tp match
            case SIRType.CaseClass(decl, _, _) => decl
            case other => throw new IllegalStateException(s"the type of Returned: ${other.show}")

        /** The type of [[Returned]] with a value of type `value`. */
        private def returnedType(value: SIRType): SIRType =
            SIRType.CaseClass(returnedDecl, scala.List(value), None)

        /** What a function with an operation returns after the pass, where it returned `value`. */
        private def returnedOrOut(value: SIRType, withValue: Boolean): SIRType =
            if withValue then returnedType(value) else outType

        /** The end of a function with an operation, that returns a value of type `tp`. */
        private def end(tp: SIRType, withValue: Boolean): Rest =
            if !withValue then Rest(discard, small = true)
            else
                Rest(
                  (value, out) =>
                      if tp == SIRType.Unit then refuseUncalled(value)
                      SIR.Constr(
                        returnedPair.name,
                        returnedPair.data,
                        scala.List(value, out),
                        returnedType(tp),
                        value.anns
                      )
                  ,
                  small = true,
                  returns = Some(tp)
                )

        /** A form of [[StepThreaded]], as linked code refers to a definition: its definition, and
          * those of what it calls, are bound around the program under their own names. A pass that
          * nests the definitions again, as `EraseSpecifications` does, follows an `ExternalVar`
          * only.
          */
        private def form(operation: String): SIR.ExternalVar =
            usedForms.getOrElseUpdate(
              operation, {
                  val module = "scalus.statemachine.StepThreaded$"
                  val name = s"$module.$operation"
                  val (decls, body) = declarations(Forms.of(operation))
                  decls.foreach(d => usedDeclarations.getOrElseUpdate(d.name, d))
                  var found = Option.empty[Binding]
                  def groups(sir: SIR): Unit = sir match
                      case SIR.Let(bindings, inner, flags, _) =>
                          usedGroups.getOrElseUpdate(bindings.head.name, (bindings, flags))
                          bindings.find(_.name == name).foreach(b => found = Some(b))
                          groups(inner)
                      case _ => ()
                  groups(body)
                  val binding = found.getOrElse(
                    throw new IllegalStateException(s"no definition of $name in its compiled form")
                  )
                  SIR.ExternalVar(module, name, binding.tp, none)
              }
            )

        /** `f` applied to `args`, with the types of the nodes read from the type of `f`, which has
          * no type parameters.
          */
        private def applied(f: AnnotatedSIR, args: scala.List[AnnotatedSIR]): AnnotatedSIR =
            args.foldLeft(f)((fun, arg) => annotated(fun $ arg))

        /** `f`, a threaded function, applied to `args`, each with the type of the node that applies
          * it, then to `out`, which gives a value of type `result`. The types are those of the call
          * that this one replaces, threaded: where `f` has type parameters, they have the types it
          * is called at.
          */
        private def appliedTo(
            f: AnnotatedSIR,
            args: scala.List[(AnnotatedSIR, SIRType)],
            out: AnnotatedSIR,
            result: SIRType
        ): AnnotatedSIR = {
            val called = args.foldLeft(f) { case (fun, (arg, tp)) =>
                SIR.Apply(fun, arg, tp, f.anns)
            }
            SIR.Apply(called, out, result, f.anns)
        }

        def program(sir: SIR): SIR = {
            val (decls, body) = declarations(sir)
            val scope = Scope(Set.empty, Map.empty, Map.empty, Map.empty, Set.empty, None, body.tp)
            val rewritten = plain(body, scope)
            if asked.nonEmpty then
                val names = asked.keySet.map(_._1).mkString(", ")
                throw new StepFormNotSupported(
                  s"a function with an operation is given to a function with no definition in the program: $names"
                )
            if mentionsOps(rewritten) then
                throw new StepFormNotSupported(
                  "an operation of a step is left outside a step: the context is kept in data, returned, or given to a function with no definition in the program, or a function with an operation is given to another function and has a context of its own"
                )
            val declared = decls.map(_.name).toSet
            val all = usedDeclarations.values.toList.filterNot(d => declared(d.name)) ++ decls
            // in the linker's order, which a program with specification clauses is given after this
            // pass: the script's bytes are the same with and without them
            EraseSpecifications.reordered(
              all.foldRight(withForms(body, rewritten))((d, term) => SIR.Decl(d, term))
            )
        }

        /** `rewritten` inside the definitions of the forms. A program applied to its parameters, as
          * `PlutusV3.apply` leaves it, has its own definitions inside the application, around each
          * side of it: the forms go there too, so that all are put in the linker's order together.
          * One that a side does not use is left out of it then. Whether the program is applied is
          * read from `original`: the pass can leave an application with no definition around it.
          */
        private def withForms(original: SIR, rewritten: SIR): SIR = (original, rewritten) match
            case (SIR.Apply(f, a, _, _), SIR.Apply(newF, newA, tp, anns)) =>
                SIR.Apply(annotated(withForms(f, newF)), annotated(withForms(a, newA)), tp, anns)
            case _ =>
                usedGroups.values.toList.foldRight(rewritten)((group, term) =>
                    SIR.Let(group._1, term, group._2, none)
                )

        /** The second definitions asked for of the functions of `bindings`, with `scope` the scope
          * of the bindings.
          */
        private def secondDefinitions(
            bindings: scala.List[Binding],
            scope: Scope
        ): scala.List[Binding] = {
            val byName = bindings.map(b => b.name -> b).toMap
            val result = mutable.ListBuffer.empty[Binding]
            val made = mutable.Set.empty[(String, scala.List[Arg])]
            var more = true
            while more do
                val next = asked.keys.find(key => !made(key) && byName.contains(key._1))
                next match
                    case None => more = false
                    case Some(key) =>
                        made += key
                        result += secondDefinition(byName(key._1), key._2, asked(key), scope)
            asked --= made
            result.toList
        }

        /** `body` inside the second definitions asked for of the functions of `bindings`. */
        private def withSecond(bindings: scala.List[Binding], scope: Scope, body: SIR): SIR =
            secondDefinitions(bindings, scope) match
                case scala.Nil => body
                case second    => SIR.Let(second, body, SIR.LetFlags.Recursivity, none)

        /** The functions of `rewritten` with an operation outside a step, as one that is given the
          * context has, and those that refer to such a function. Only the second definition of one
          * is called, so [[bound]] leaves it out.
          */
        private def droppedOf(rewritten: scala.List[Binding], scope: Scope): Set[String] = {
            val functions = rewritten.filter(b => isFunction(b.value))
            var dropped = functions.filter(b => mentionsOps(b.value)).map(_.name).toSet
            var changed = true
            while changed do
                val more = functions.filter(b =>
                    !dropped(b.name) && mentions(b.value, scope.dropped ++ dropped)
                )
                dropped = dropped ++ more.map(_.name)
                changed = more.nonEmpty
            dropped
        }

        /** `body` inside `rewritten`, without the functions of `dropped` that nothing uses. One
          * that is used stays, with its operation, which is then found in the function around it,
          * or at the end of the pass. A value always stays: it is evaluated where it is bound.
          */
        private def bound(
            rewritten: scala.List[Binding],
            dropped: Set[String],
            body: SIR,
            flags: SIR.LetFlags,
            anns: AnnotationsDecl
        ): SIR = {
            var left = rewritten.filterNot(b => dropped(b.name))
            var changed = true
            while changed do
                val (used, unused) = rewritten
                    .filterNot(left.contains)
                    .partition(b =>
                        mentions(body, Set(b.name)) ||
                            left.exists(l => mentions(l.value, Set(b.name)))
                    )
                left = rewritten.filterNot(unused.contains)
                changed = used.nonEmpty
            if left.isEmpty then body else SIR.Let(left, body, flags, anns)
        }

        /** The definition of a function with some of its arguments threaded: it takes an `Out`
          * after its parameters, and returns the `Out` after it, with its value if it has one.
          */
        private def secondDefinition(
            binding: Binding,
            args: scala.List[Arg],
            name: String,
            scope: Scope
        ): Binding = {
            val (lambdas, body) = lambda(binding.value)
            val withValue = returnsValue(binding)
            var inner = scope
                .copy(env = None, result = returnedOrOut(body.tp, withValue))
                .hides(lambdas.map(_.param.name))
            // the type parameters of a parameter that is left out are those of the next one
            var typeParams = scala.List.empty[SIRType.TypeVar]
            val params = lambdas.zip(args).flatMap { (lam, arg) =>
                typeParams = typeParams ++ lam.typeParams
                val param = arg match
                    case Arg.Plain => Some(lam.param)
                    case Arg.Context =>
                        inner = inner.copy(contexts = inner.contexts + lam.param.name)
                        None
                    case Arg.Function(arity, paramWithValue) =>
                        val tp = threadedType(lam.param.tp, arity, paramWithValue, lam.anns)
                        inner = inner.copy(functions =
                            inner.functions +
                                (lam.param.name -> Threaded(arity, tp, paramWithValue))
                        )
                        Some(SIR.Var(lam.param.name, tp, lam.param.anns))
                param.map { p =>
                    val own = typeParams
                    typeParams = scala.Nil
                    p -> own
                }
            }
            val out = SIR.Var(fresh("out"), outType, none)
            val threaded: AnnotatedSIR = SIR.LamAbs(
              out,
              thread(body, out, inner, end(body.tp, withValue)),
              typeParams,
              none
            )
            val value = params.foldRight(threaded) { case ((param, own), term) =>
                SIR.LamAbs(param, term, own, none)
            }
            Binding(name, value.tp, value)
        }

        /** Whether the function of `binding` returns a value. It is told by the definition: where a
          * function is called, a type parameter that it returns can be `Unit`.
          */
        private def returnsValue(binding: Binding): Boolean = {
            val (lambdas, body) = lambda(binding.value)
            if SIRType.isPolyFunOrFun(body.tp) then
                returnsFunction(body.tp, lambdas.headOption.map(_.anns).getOrElse(none))
            body.tp != SIRType.Unit
        }

        /** The type of a function of `arity` parameters, threaded. */
        private def threadedType(
            tp: SIRType,
            arity: Int,
            withValue: Boolean,
            at: AnnotationsDecl
        ): SIRType =
            tp match
                case SIRType.TypeLambda(params, body) =>
                    SIRType.TypeLambda(params, threadedType(body, arity, withValue, at))
                case SIRType.Fun(in, out) if arity > 0 =>
                    SIRType.Fun(in, threadedType(out, arity - 1, withValue, at))
                case SIRType.Annotated(function, _) if arity > 0 =>
                    threadedType(function, arity, withValue, at)
                case SIRType.TypeProxy(function) if arity > 0 && function != null =>
                    threadedType(function, arity, withValue, at)
                case other =>
                    SIRType.Fun(outType, returnedOrOut(resultOf(other, arity, at), withValue))

        /** A term with no operation of this step in it. A step inside it is threaded. */
        private def plain(sir: SIR, scope: Scope): SIR = sir match
            case SIR.Decl(data, term) => SIR.Decl(data, plain(term, scope))
            case a: AnnotatedSIR      => plainAnnotated(a, scope)

        private def plainAnnotated(sir: AnnotatedSIR, scope: Scope): AnnotatedSIR = sir match
            case apply: SIR.Apply =>
                val (head, applies) = call(apply)
                refName(head) match
                    case Some(name) if name == Ops + "runStep" && applies.length == 2 =>
                        step(applies(0).arg, applies(1).arg, apply.tp, scope)
                    case _ =>
                        SIR.Apply(
                          plainAnnotated(apply.f, scope),
                          plainAnnotated(apply.arg, scope),
                          apply.tp,
                          apply.anns
                        )
            case SIR.Let(bindings, body, flags, anns) =>
                // the operations as they are before the pass are bound around the program
                val kept = bindings.filterNot(_.name.startsWith(Ops))
                val inner = scope.hides(bindings.map(_.name))
                val recursive = SIR.LetFlags.isRec(flags)
                var before = if recursive then withDefinitions(inner, kept) else scope
                val rewritten = kept.map { b =>
                    val value = plain(b.value, before)
                    if !recursive then
                        before = withDefinitions(before.hides(scala.List(b.name)), scala.List(b))
                    Binding(b.name, b.tp, value)
                }
                val dropped = droppedOf(rewritten, scope)
                val inside = withDefinitions(inner, kept)
                val inBody = inside.copy(dropped = inside.dropped ++ dropped)
                val newBody = withSecond(kept, inBody, plain(body, inBody))
                annotated(
                  bound(rewritten, dropped, newBody, flags, anns)
                )
            case SIR.LamAbs(param, term, typeParams, anns) =>
                SIR.LamAbs(
                  param,
                  plain(term, scope.hides(scala.List(param.name))),
                  typeParams,
                  anns
                )
            case SIR.Select(scrutinee, field, tp, anns) =>
                SIR.Select(plain(scrutinee, scope), field, tp, anns)
            case SIR.And(a, b, anns) =>
                SIR.And(plainAnnotated(a, scope), plainAnnotated(b, scope), anns)
            case SIR.Or(a, b, anns) =>
                SIR.Or(plainAnnotated(a, scope), plainAnnotated(b, scope), anns)
            case SIR.Not(a, anns) => SIR.Not(plainAnnotated(a, scope), anns)
            case SIR.IfThenElse(c, t, f, tp, anns) =>
                SIR.IfThenElse(
                  plainAnnotated(c, scope),
                  plainAnnotated(t, scope),
                  plainAnnotated(f, scope),
                  tp,
                  anns
                )
            case SIR.Constr(name, data, args, tp, anns) =>
                SIR.Constr(name, data, args.map(plain(_, scope)), tp, anns)
            case SIR.Match(scrutinee, cases, tp, anns) =>
                SIR.Match(
                  plainAnnotated(scrutinee, scope),
                  cases.map(c => SIR.Case(c.pattern, plain(c.body, hiding(scope, c)), c.anns)),
                  tp,
                  anns
                )
            case SIR.Cast(term, tp, anns) => SIR.Cast(plainAnnotated(term, scope), tp, anns)
            case leaf @ (_: SIR.Var | _: SIR.ExternalVar | _: SIR.Const | _: SIR.Builtin |
                _: SIR.Error) =>
                leaf

        /** The condition of a specification clause, which has no operation in it. */
        private def condition(sir: AnnotatedSIR, scope: Scope): AnnotatedSIR =
            if mentions(sir, scope.effects) then
                unsupported(
                  "an operation in a specification clause: it can reject or change the step, and the clause is no part of the script. Read a value in a line before the clause",
                  sir.anns
                )
            plainAnnotated(sir, scope)

        private def withDefinitions(scope: Scope, bindings: scala.List[Binding]): Scope =
            scope.copy(definitions = scope.definitions ++ bindings.collect {
                case b if b.value.isInstanceOf[SIR.LamAbs] => b.name -> b
            })

        private def hiding(scope: Scope, c: SIR.Case): Scope = c.pattern match
            case SIR.Pattern.Constr(_, bindings, _) => scope.hides(bindings)
            case _                                  => scope

        /** A step: `runStep(env, context => body)`. */
        private def step(
            envArg: AnnotatedSIR,
            body: AnnotatedSIR,
            result: SIRType,
            scope: Scope
        ): AnnotatedSIR = body match
            case SIR.LamAbs(context, lines, _, anns) =>
                val env = SIR.Var(fresh("env"), envArg.tp, none)
                val out = SIR.Var(fresh("out"), outType, none)
                val inner = scope
                    .hides(scala.List(context.name))
                    .copy(
                      contexts = Set(context.name),
                      functions = Map.empty,
                      arms = Map.empty,
                      env = Some(env),
                      result = result
                    )
                val accepted = form("accepted")
                val rest = Rest(
                  (value, after) =>
                      SIR.Apply(
                        SIR.Apply(accepted, value, SIRType.Fun(outType, result), none),
                        after,
                        result,
                        none
                      ),
                  small = true
                )
                SIR.Let(
                  scala.List(Binding(env.name, env.tp, plainAnnotated(envArg, scope))),
                  SIR.Let(
                    scala.List(Binding(out.name, outType, applied(form("start"), scala.List(env)))),
                    thread(lines, out, inner, rest),
                    SIR.LetFlags.None,
                    anns
                  ),
                  SIR.LetFlags.None,
                  anns
                )
            case other =>
                unsupported(
                  "the lines of a step are not written as a function of its context",
                  other.anns
                )

        /** `sir` with the context removed, then the lines after it. `out` is what the step has
          * asked for before `sir`.
          */
        private def thread(sir: SIR, out: AnnotatedSIR, scope: Scope, rest: Rest): SIR =
            if !mentions(sir, scope.effects) then rest.build(annotated(plain(sir, scope)), out)
            else
                sir match
                    case SIR.Decl(data, term) => SIR.Decl(data, thread(term, out, scope, rest))
                    case let: SIR.Let         => threadLet(let, out, scope, rest)
                    case apply: SIR.Apply     => threadCall(apply, out, scope, rest)
                    case SIR.Match(scrutinee, cases, tp, anns) =>
                        valueOf(scrutinee, out, scope, anns) { (value, after) =>
                            branches(tp, after, scope, rest, anns) { inBranch =>
                                SIR.Match(
                                  value,
                                  cases.map(c =>
                                      SIR.Case(
                                        c.pattern,
                                        thread(c.body, after, hiding(scope, c), inBranch),
                                        c.anns
                                      )
                                  ),
                                  scope.result,
                                  anns
                                )
                            }
                        }
                    case SIR.IfThenElse(cond, t, f, tp, anns) =>
                        valueOf(cond, out, scope, anns) { (value, after) =>
                            branches(tp, after, scope, rest, anns) { inBranch =>
                                SIR.IfThenElse(
                                  value,
                                  annotated(thread(t, after, scope, inBranch)),
                                  annotated(thread(f, after, scope, inBranch)),
                                  scope.result,
                                  anns
                                )
                            }
                        }
                    case SIR.Cast(term, tp, _) if Types.equal(term.tp, tp) =>
                        thread(term, out, scope, rest)
                    case SIR.Cast(term, tp, anns) =>
                        thread(
                          term,
                          out,
                          scope,
                          Rest(
                            (value, after) => rest.build(SIR.Cast(value, tp, anns), after),
                            rest.small
                          )
                        )
                    case SIR.Select(scrutinee, field, tp, anns) =>
                        valueOf(scrutinee, out, scope, anns)((value, after) =>
                            rest.build(SIR.Select(value, field, tp, anns), after)
                        )
                    case SIR.Constr(name, data, args, tp, anns) =>
                        valuesOf(args.map(annotated), out, scope, anns)((values, after) =>
                            rest.build(SIR.Constr(name, data, values, tp, anns), after)
                        )
                    case SIR.Not(a, anns) =>
                        valueOf(a, out, scope, anns)((value, after) =>
                            rest.build(SIR.Not(value, anns), after)
                        )
                    case SIR.And(_, _, anns) =>
                        unsupported("an operation of a step under `&&`", anns)
                    case SIR.Or(_, _, anns) =>
                        unsupported("an operation of a step under `||`", anns)
                    case SIR.LamAbs(_, _, _, anns) =>
                        unsupported(
                          "a function with an operation of a step is a value, and not an argument of a call or a local function",
                          anns
                        )
                    case v: SIR.Var =>
                        unsupported(
                          s"${v.name}, a context or a function with an operation, is used as a value",
                          v.anns
                        )
                    case other: AnnotatedSIR =>
                        unsupported("an operation of a step in this form", other.anns)

        /** `sir` without the guarantees around it, which are no part of the script. What the pass
          * does with a value depends on this only, so that the script does not depend on them.
          */
        private def unguaranteed(sir: AnnotatedSIR): AnnotatedSIR = sir match
            case Guaranteed(_, value, _) => unguaranteed(value)
            case other                   => other

        /** `lines` after the guarantees of `value`, a variable or a constant, which `lines` use
          * without them. A verifier finds the guarantees here, where the value is computed, and not
          * where it is used, which can be inside a function. `EraseSpecifications` removes the
          * binding.
          */
        private def guaranteed(value: AnnotatedSIR, lines: SIR): SIR = value match
            case Guaranteed(_, _, _) =>
                SIR.Let(
                  scala.List(
                    Binding(fresh(EraseSpecifications.GuaranteeBinding), value.tp, value)
                  ),
                  lines,
                  SIR.LetFlags.None,
                  value.anns
                )
            case _ => lines

        /** Refuses a function in the place of `value`, of type `Unit`: it is a check that nothing
          * calls, and the script would accept what the check rejects.
          */
        private def refuseUncalled(value: AnnotatedSIR): Unit = unguaranteed(value) match
            case function if SIRType.isPolyFunOrFun(function.tp) =>
                unsupported(
                  s"a value of type ${function.tp.show} ends a branch or a function with an operation, where a value of type Unit is expected: it is a function that is not called",
                  function.anns
                )
            case SIR.Cast(term, _, _) => refuseUncalled(term)
            case _                    => ()

        /** `after` where `value`, of type `Unit`, is not used. It is still evaluated, as it can be
          * a check that fails.
          */
        private def discard(value: AnnotatedSIR, after: AnnotatedSIR): AnnotatedSIR = {
            refuseUncalled(value)
            unguaranteed(value) match
                case _: SIR.Const | _: SIR.Var => annotated(guaranteed(value, after))
                case SIR.Cast(term, _, _) if unguaranteed(value) eq value => discard(term, after)
                case _ =>
                    SIR.Let(
                      scala.List(Binding(fresh("unit"), value.tp, value)),
                      after,
                      SIR.LetFlags.None,
                      value.anns
                    )
        }

        /** The lines after a branch. Where they are more than the end, they are a local function of
          * the branch's value and of the `Out` after it, which each branch calls.
          */
        private def branches(
            tp: SIRType,
            out: AnnotatedSIR,
            scope: Scope,
            rest: Rest,
            anns: AnnotationsDecl
        )(build: Rest => AnnotatedSIR): SIR =
            if rest.small then build(rest)
            else
                val after = SIR.Var(fresh("out"), outType, none)
                val join = fresh("after")
                if tp == SIRType.Unit then
                    val function = SIR.LamAbs(
                      after,
                      rest.build(SIR.Const.unit(none), after),
                      scala.Nil,
                      none
                    )
                    val joinVar = SIR.Var(join, function.tp, none)
                    SIR.Let(
                      scala.List(Binding(join, function.tp, function)),
                      build(
                        Rest(
                          (v, o) => discard(v, SIR.Apply(joinVar, o, scope.result, none)),
                          small = true
                        )
                      ),
                      SIR.LetFlags.None,
                      anns
                    )
                else
                    val value = SIR.Var(fresh("value"), tp, none)
                    val function = SIR.LamAbs(
                      value,
                      SIR.LamAbs(after, rest.build(value, after), scala.Nil, none),
                      scala.Nil,
                      none
                    )
                    val joinVar = SIR.Var(join, function.tp, none)
                    SIR.Let(
                      scala.List(Binding(join, function.tp, function)),
                      build(
                        Rest(
                          (v, o) =>
                              SIR.Apply(
                                SIR.Apply(joinVar, v, SIRType.Fun(outType, scope.result), none),
                                o,
                                scope.result,
                                none
                              ),
                          small = true
                        )
                      ),
                      SIR.LetFlags.None,
                      anns
                    )

        /** The value of `sir` as a variable or a term with no operation, then what uses it. */
        private def valueOf(sir: SIR, out: AnnotatedSIR, scope: Scope, anns: AnnotationsDecl)(
            use: (AnnotatedSIR, AnnotatedSIR) => SIR
        ): SIR =
            if !mentions(sir, scope.effects) then use(annotated(plain(sir, scope)), out)
            else
                thread(
                  sir,
                  out,
                  scope,
                  Rest(
                    (value, after) =>
                        unguaranteed(value) match
                            case bare @ (_: SIR.Var | _: SIR.Const) =>
                                guaranteed(value, use(bare, after))
                            case _ =>
                                val name = fresh("value")
                                SIR.Let(
                                  scala.List(Binding(name, value.tp, value)),
                                  use(SIR.Var(name, value.tp, none), after),
                                  SIR.LetFlags.None,
                                  anns
                                )
                    ,
                    small = false
                  )
                )

        /** The values of `terms`, in their order. */
        private def valuesOf(
            terms: scala.List[AnnotatedSIR],
            out: AnnotatedSIR,
            scope: Scope,
            anns: AnnotationsDecl
        )(use: (scala.List[AnnotatedSIR], AnnotatedSIR) => SIR): SIR = terms match
            case scala.Nil => use(scala.Nil, out)
            case head :: tail =>
                valueOf(head, out, scope, anns)((value, after) =>
                    valuesOf(tail, after, scope, anns)((values, last) => use(value :: values, last))
                )

        private def threadLet(let: SIR.Let, out: AnnotatedSIR, scope: Scope, rest: Rest): SIR = {
            if SIR.LetFlags.isLazy(let.flags) &&
                let.bindings.exists(b => mentions(b.value, scope.effects))
            then threadArm(let, out, scope, rest)
            else if SIR.LetFlags.isRec(let.flags) then
                // the functions of the group that have an operation, or call one that has
                val names = let.bindings.map(_.name)
                var threadedNames = Set.empty[String]
                var changed = true
                while changed do
                    changed = false
                    let.bindings.foreach { b =>
                        if !threadedNames(b.name) && mentions(
                              b.value,
                              (scope.effects -- names) ++ threadedNames
                            )
                        then
                            threadedNames += b.name
                            changed = true
                    }
                val hidden = scope.hides(names)
                val inner = hidden.copy(functions = hidden.functions ++ let.bindings.collect {
                    case b if threadedNames(b.name) =>
                        val arity = lambda(b.value)._1.length
                        val withValue = returnsValue(b)
                        b.name -> Threaded(
                          arity,
                          threadedType(b.tp, arity, withValue, let.anns),
                          withValue
                        )
                })
                val withPlain =
                    withDefinitions(inner, let.bindings.filterNot(b => threadedNames(b.name)))
                val rewritten = let.bindings.map { b =>
                    if threadedNames(b.name) then
                        val value = threadedFunction(b.value, returnsValue(b), withPlain)
                        Binding(b.name, value.tp, value)
                    else Binding(b.name, b.tp, plain(b.value, withPlain))
                }
                val dropped = droppedOf(rewritten, scope)
                val inBody = withPlain.copy(dropped = withPlain.dropped ++ dropped)
                val body = withSecond(let.bindings, inBody, thread(let.body, out, inBody, rest))
                bound(rewritten, dropped, body, let.flags, let.anns)
            else
                def lines(bindings: scala.List[Binding], out: AnnotatedSIR, scope: Scope): SIR =
                    bindings match
                        case scala.Nil => thread(let.body, out, scope, rest)
                        case b :: tail =>
                            val after = scope.hides(scala.List(b.name))
                            def bind(value: SIR, tp: SIRType, next: SIR): SIR =
                                SIR.Let(
                                  scala.List(Binding(b.name, tp, value)),
                                  next,
                                  let.flags,
                                  let.anns
                                )
                            if !mentions(b.value, scope.effects) then
                                val rewritten =
                                    scala.List(Binding(b.name, b.tp, plain(b.value, scope)))
                                val dropped = droppedOf(rewritten, scope)
                                val inside = withDefinitions(after, scala.List(b))
                                val inBody = inside.copy(dropped = inside.dropped ++ dropped)
                                val body =
                                    withSecond(scala.List(b), inBody, lines(tail, out, inBody))
                                bound(rewritten, dropped, body, let.flags, let.anns)
                            else if b.value.isInstanceOf[SIR.LamAbs] then
                                val withValue = returnsValue(b)
                                val value = threadedFunction(b.value, withValue, scope)
                                val arity = lambda(b.value)._1.length
                                bind(
                                  value,
                                  value.tp,
                                  lines(
                                    tail,
                                    out,
                                    after.copy(functions =
                                        after.functions +
                                            (b.name -> Threaded(arity, value.tp, withValue))
                                    )
                                  )
                                )
                            else
                                thread(
                                  b.value,
                                  out,
                                  scope,
                                  Rest(
                                    (value, next) => bind(value, b.tp, lines(tail, next, after)),
                                    small = false
                                  )
                                )
                lines(let.bindings, out, scope)
        }

        /** An arm of a `match` that several places call, with an operation in it, and the `match`.
          * Every place that calls it is an end of the `match`, so the arm goes on with the lines
          * after the `match`, and gives what they give.
          */
        private def threadArm(let: SIR.Let, out: AnnotatedSIR, scope: Scope, rest: Rest): SIR =
            let.bindings match
                case scala.List(b)
                    if b.value.isInstanceOf[SIR.LamAbs] && !SIR.LetFlags.isRec(let.flags) =>
                    branches(let.tp, out, scope, rest, let.anns) { after =>
                        val (lambdas, body) = lambda(b.value)
                        val armOut = SIR.Var(fresh("out"), outType, none)
                        val inner = scope.hides(lambdas.map(_.param.name))
                        val lines: AnnotatedSIR =
                            SIR.LamAbs(armOut, thread(body, armOut, inner, after), scala.Nil, none)
                        val value = lambdas.foldRight(lines)((lam, term) =>
                            SIR.LamAbs(lam.param, term, lam.typeParams, lam.anns)
                        )
                        val tp = lambdas.foldRight(SIRType.Fun(outType, scope.result): SIRType)(
                          (lam, result) => SIRType.Fun(lam.param.tp, result)
                        )
                        val hidden = scope.hides(scala.List(b.name))
                        val inBody = hidden.copy(arms =
                            hidden.arms + (b.name -> Arm(lambdas.length, tp, after))
                        )
                        SIR.Let(
                          scala.List(Binding(b.name, tp, value)),
                          thread(let.body, out, inBody, after),
                          let.flags,
                          let.anns
                        )
                    }
                case _ => unsupported("an operation of a step in a lazy value", let.anns)

        /** A function with an operation in it: it takes an `Out` after its parameters, and returns
          * the `Out` after it, with its value where `withValue`.
          */
        private def threadedFunction(sir: SIR, withValue: Boolean, scope: Scope): AnnotatedSIR = {
            val (lambdas, body) = lambda(sir)
            val out = SIR.Var(fresh("out"), outType, none)
            val inner = scope
                .hides(lambdas.map(_.param.name))
                .copy(result = returnedOrOut(body.tp, withValue))
            val threaded: AnnotatedSIR = SIR.LamAbs(
              out,
              thread(body, out, inner, end(body.tp, withValue)),
              scala.Nil,
              none
            )
            lambdas.foldRight(threaded)((lam, term) =>
                SIR.LamAbs(lam.param, term, lam.typeParams, lam.anns)
            )
        }

        private def isContext(sir: SIR, scope: Scope): Boolean = sir match
            case SIR.Var(name, _, _)  => scope.contexts(name)
            case SIR.Cast(term, _, _) => isContext(term, scope)
            case _                    => false

        private def threadCall(
            apply: SIR.Apply,
            out: AnnotatedSIR,
            scope: Scope,
            rest: Rest
        ): SIR = {
            val (head, applies) = call(apply)
            val args = applies.map(_.arg)
            val anns = apply.anns
            refName(head) match
                case Some(name) if name.startsWith(Ops) =>
                    val operation = name.stripPrefix(Ops)
                    if args.isEmpty || !isContext(args.head, scope) then
                        unsupported(
                          s"the operation $operation is not given the context of its step",
                          anns
                        )
                    valuesOf(args.tail, out, scope, anns)((values, after) =>
                        operation match
                            case "requireThat" =>
                                val next = annotated(rest.build(SIR.Const.unit(anns), after))
                                SIR.IfThenElse(
                                  values.head,
                                  next,
                                  SIR.Error("the step is rejected", anns),
                                  next.tp,
                                  anns
                                )
                            case "observe" =>
                                val env = scope.env.getOrElse(
                                  unsupported("a read in a function outside the step", anns)
                                )
                                rest.build(applied(form("observe"), values :+ env), after)
                            case "requireAuthorizedBy" | "requireBefore" | "requireAfter" |
                                "transfer" =>
                                next(
                                  applied(form(operation), values :+ after),
                                  SIRType.Unit,
                                  withValue = false,
                                  rest,
                                  scope,
                                  anns
                                )
                            case other => unsupported(s"the operation $other", anns)
                    )
                case Some(name) if statementClauses(name) && args.length == 1 =>
                    rest.build(
                      SIR.Apply(head, condition(args.head, scope), apply.tp, apply.anns),
                      out
                    )
                case Some(EraseSpecifications.Ensuring) if args.length == 2 =>
                    // the lines of the body, whose value is given with the guarantee
                    val guarantee = condition(args(1), scope)
                    thread(
                      args.head,
                      out,
                      scope,
                      Rest(
                        (value, after) =>
                            rest.build(
                              SIR.Apply(
                                SIR.Apply(head, value, applies(0).tp, applies(0).anns),
                                guarantee,
                                applies(1).tp,
                                applies(1).anns
                              ),
                              after
                            ),
                        rest.small
                      )
                    )
                case Some(name) if scope.arms.contains(name) =>
                    val arm = scope.arms(name)
                    if args.length != arm.arity || !(arm.rest eq rest) then
                        unsupported(
                          "an arm or a guard of a `match`, with an operation, is used in several places that are not the end of the `match`",
                          anns
                        )
                    valuesOf(args, out, scope, anns)((values, after) =>
                        applied(SIR.Var(name, arm.tp, head.anns), values :+ after)
                    )
                case Some(name) if scope.functions.contains(name) =>
                    val function = scope.functions(name)
                    if args.length != function.arity then
                        unsupported(
                          s"the function $name, with an operation, is given ${args.length} of its ${function.arity} arguments",
                          anns
                        )
                    args.find(isThreaded(_, scope)).foreach { arg =>
                        val what =
                            if isContext(arg, scope) then "the context"
                            else "a function with an operation"
                        unsupported(
                          s"the function $name is given $what, and also uses the context, or a function with an operation, from around it: make all of these its parameters, the context with `(using StepContext)`",
                          anns
                        )
                    }
                    val types = applies.zipWithIndex.map((node, i) =>
                        threadedType(node.tp, function.arity - i - 1, function.withValue, anns)
                    )
                    valuesOf(args, out, scope, anns)((values, after) =>
                        next(
                          appliedTo(
                            SIR.Var(name, function.tp, head.anns),
                            values.zip(types),
                            after,
                            returnedOrOut(apply.tp, function.withValue)
                          ),
                          apply.tp,
                          function.withValue,
                          rest,
                          scope,
                          anns
                        )
                    )
                case Some(name)
                    if scope.definitions.contains(name) && args.exists(isThreaded(_, scope)) =>
                    val binding = scope.definitions(name)
                    val lambdas = lambda(binding.value)._1
                    if lambdas.length != args.length then
                        unsupported(
                          s"the function $name of ${lambdas.length} parameters is given ${args.length} arguments, one of them with an operation",
                          anns
                        )
                    val withValue = returnsValue(binding)
                    val kinds = args
                        .zip(lambdas)
                        .map((arg, lam) => threadedArg(arg, lam.param.tp, scope, anns))
                    val second = asked.getOrElseUpdate((name, kinds), fresh(name))
                    val tp = secondType(head.tp, kinds, withValue, anns)
                    val secondRef = head match
                        case SIR.ExternalVar(module, _, _, at) =>
                            SIR.ExternalVar(module, second, tp, at)
                        case _ => SIR.Var(second, tp, head.anns)
                    val parameters = applies.zip(kinds)
                    // making a function has no effect, so only the other arguments are lines
                    val lines = parameters.collect { case (node, Arg.Plain) => annotated(node.arg) }
                    valuesOf(lines, out, scope, anns) { (values, last) =>
                        val value = values.iterator
                        val passed = parameters.zipWithIndex.flatMap { case ((node, kind), i) =>
                            val arg = kind match
                                case Arg.Context => None
                                case Arg.Plain   => Some(value.next())
                                case Arg.Function(_, paramWithValue) =>
                                    Some(function(node.arg, paramWithValue, scope))
                            arg.map(_ -> secondType(node.tp, kinds.drop(i + 1), withValue, anns))
                        }
                        next(
                          appliedTo(secondRef, passed, last, returnedOrOut(apply.tp, withValue)),
                          apply.tp,
                          withValue,
                          rest,
                          scope,
                          anns
                        )
                    }
                case _ =>
                    if isContext(head, scope) || args.exists(isContext(_, scope)) then
                        unsupported(
                          "the context of a step is given to a function with no definition in the program",
                          anns
                        )
                    // a call with an operation in an argument: the arguments are lines
                    valuesOf(head :: args, out, scope, anns)((values, after) =>
                        rest.build(
                          applies
                              .zip(values.tail)
                              .foldLeft(values.head)((f, pair) =>
                                  SIR.Apply(f, pair._2, pair._1.tp, pair._1.anns)
                              ),
                          after
                        )
                    )
        }

        /** The lines after a call of a threaded function, which gives the next `Out`, and a value
          * of type `tp` where `withValue`. A call that ends a function is what that function
          * returns, so that a recursion in the last place, as in `foldLeft`, stays there.
          */
        private def next(
            call: AnnotatedSIR,
            tp: SIRType,
            withValue: Boolean,
            rest: Rest,
            scope: Scope,
            anns: AnnotationsDecl
        ): SIR = {
            val out = SIR.Var(fresh("out"), outType, none)
            if !withValue then
                SIR.Let(
                  scala.List(Binding(out.name, outType, call)),
                  rest.build(SIR.Const.unit(anns), out),
                  SIR.LetFlags.None,
                  anns
                )
            else if rest.returns.exists(Types.equal(_, tp)) then call
            else
                val value = SIR.Var(fresh("value"), tp, none)
                SIR.Match(
                  call,
                  scala.List(
                    SIR.Case(
                      SIR.Pattern.Constr(
                        returnedDecl,
                        scala.List(value.name, out.name),
                        scala.List(tp)
                      ),
                      rest.build(if tp == SIRType.Unit then SIR.Const.unit(anns) else value, out),
                      anns
                    )
                  ),
                  scope.result,
                  anns
                )
        }

        /** Whether an argument is the context, or a function with an operation. */
        private def isThreaded(arg: AnnotatedSIR, scope: Scope): Boolean = arg match
            case SIR.Var(name, _, _) if scope.functions.contains(name) => true
            case lam: SIR.LamAbs => mentions(lam, scope.effects)
            case _               => isContext(arg, scope)

        /** How an argument of a call of a function with a definition is threaded. `param` is the
          * type of its parameter in the definition.
          */
        private def threadedArg(
            arg: AnnotatedSIR,
            param: SIRType,
            scope: Scope,
            at: AnnotationsDecl
        ): Arg = {
            def function(arity: Int): Arg =
                Arg.Function(arity, resultOf(param, arity, at) != SIRType.Unit)
            arg match
                case _ if !isThreaded(arg, scope) => Arg.Plain
                case SIR.Var(name, _, _) if scope.functions.contains(name) =>
                    function(scope.functions(name).arity)
                case lam: SIR.LamAbs => function(lambda(lam)._1.length)
                case _               => Arg.Context
        }

        /** An argument that is a function with an operation, threaded. It returns a value where
          * `withValue`.
          */
        private def function(
            arg: AnnotatedSIR,
            withValue: Boolean,
            scope: Scope
        ): AnnotatedSIR =
            arg match
                case v @ SIR.Var(name, _, anns) =>
                    val threaded = scope.functions(name)
                    if threaded.withValue == withValue then SIR.Var(name, threaded.tp, anns)
                    else
                        // it returns `Unit`, and is given where the type is a parameter, or it
                        // returns a value that is not used
                        threadedFunction(expanded(v, threaded.arity), withValue, scope)
                case lam: SIR.LamAbs => threadedFunction(lam, withValue, scope)
                case other => unsupported("a function with an operation in this form", other.anns)

        /** `f`, a function of `arity` parameters, written as a lambda. */
        private def expanded(f: SIR.Var, arity: Int): AnnotatedSIR = {
            def lambdas(tp: SIRType, left: Int, body: AnnotatedSIR): AnnotatedSIR = tp match
                case SIRType.Fun(in, out) if left > 0 =>
                    val param = SIR.Var(fresh("arg"), in, none)
                    SIR.LamAbs(
                      param,
                      lambdas(out, left - 1, SIR.Apply(body, param, out, f.anns)),
                      scala.Nil,
                      none
                    )
                case _ => body
            lambdas(f.tp, arity, f)
        }

        /** The type of the second definition of a function of type `tp`. */
        private def secondType(
            tp: SIRType,
            args: scala.List[Arg],
            withValue: Boolean,
            at: AnnotationsDecl
        ): SIRType =
            (tp, args) match
                case (SIRType.TypeLambda(params, body), _) =>
                    SIRType.TypeLambda(params, secondType(body, args, withValue, at))
                case (SIRType.Fun(in, out), Arg.Plain :: tail) =>
                    SIRType.Fun(in, secondType(out, tail, withValue, at))
                case (SIRType.Fun(_, out), Arg.Context :: tail) =>
                    secondType(out, tail, withValue, at)
                case (SIRType.Fun(in, out), Arg.Function(arity, paramWithValue) :: tail) =>
                    SIRType.Fun(
                      threadedType(in, arity, paramWithValue, at),
                      secondType(out, tail, withValue, at)
                    )
                case (other, scala.Nil) => SIRType.Fun(outType, returnedOrOut(other, withValue))
                case (other, _) =>
                    unsupported(
                      s"a function of type ${other.show} is given the context, or a function with an operation, as an argument it does not have",
                      at
                    )
    }
}
