package scalus.verify

import scalus.compiler.sir.{AnnotatedSIR, AnnotationsDecl, ConstrDecl, DataDecl, SIR, SIRType, TypeBinding}
import scalus.compiler.sir.linking.Wrappers
import scalus.compiler.sir.transform.EraseSpecifications
import scalus.uplc.Constant

/** Reads the contract a function's body states with [[scalus.cardano.onchain.plutus.prelude.Spec]],
  * from the function's SIR.
  *
  * The clauses are at the head of the body, and on its last expression or around the whole of it:
  *
  * {{{
  * def f(x: A): R = {            def f(x: A): R = {
  *     Spec.expects(c1)              Spec.expects(c1)
  *     Spec.ensures(p)               ...
  *     (e).ensuring(r => q)      }.ensuring(r => q)
  * }
  * }}}
  *
  * The contract is the one `Props.contract` builds from the same conditions (prop-semantics.md §6):
  * over the function's parameters, the conjunction of the `expects` conditions is the precondition,
  * each `ensures` and the `ensuring` a guarantee, `whenReturns(f, parameters)(r => q)`, and each
  * `returnsWhen(c)` the guarantee that the function returns where `c` holds, as
  * `FunctionContract.returnsWhen` states it. A clause further inside the body, in a branch or after
  * a local value, is not part of the contract; [[Verifier.guarantees]] reads it.
  *
  * A contract stated around a loop is the loop's: the `ensuring` and the head clauses of an
  * expression that is a walk, as an inline function's code is where it is inlined
  * ([[loopClauses]]). Its clauses are no guarantee of the function they are inlined into, as those
  * of a function it calls are not. A walk is a loop, or a call of a definition that loops
  * ([[isWalk]]), as `List.findUniqueOrFail`'s code is a call of `findUniqueOrElse`.
  */
private[verify] object Specifications {

    private val annotations = AnnotationsDecl.empty

    private def constant(value: Boolean): AnnotatedSIR =
        SIR.Const(Constant.Bool(value), SIRType.Boolean, annotations)

    /** The clauses written as statements that a body starts with, and what follows them: the
      * conditions of `expects`, and the unused parameter and the condition of each `ensures` and
      * `returnsWhen`.
      */
    private final case class Head(
        expected: List[AnnotatedSIR],
        ensured: List[(SIR.Var, SIR)],
        returning: List[(SIR.Var, SIR)],
        rest: SIR
    ) {
        def ++(further: Head): Head =
            Head(
              expected ++ further.expected,
              ensured ++ further.ensured,
              returning ++ further.returning,
              further.rest
            )
    }

    private def noHead(rest: SIR): Head = Head(Nil, Nil, Nil, rest)

    /** A clause written as a statement. */
    private enum Statement {
        case Expected(condition: AnnotatedSIR)
        case Ensured(unit: SIR.Var, condition: SIR)
        case Returning(unit: SIR.Var, condition: SIR)
    }

    /** How many `Spec.expects` clauses of the body `term` are part of the contract [[read]] makes
      * of it: those the body starts with, also inside what `ensuring` is applied to.
      */
    def expected(term: SIR, name: String): Int = {
        val head = statements(term)
        val (inner, ofResult) = ensuring(head.rest, name)
        val within = if ofResult.isEmpty then Nil else statements(inner).expected
        head.expected.size + within.size
    }

    /** The contract the body `term` of the function `name` states, as [[read]] reads it, in SIR:
      * the preconditions, over the parameters; the guarantees of the parameters, each with the
      * unused parameter of its `Spec.ensures`; the guarantee of the result, with its variable; the
      * conditions where the function returns, each with the unused parameter of its
      * `Spec.returnsWhen`; and the clauses that state them. `None` where the body states no
      * guarantee: a precondition alone says nothing of what a call returns.
      */
    final case class Stated(
        preconditions: List[AnnotatedSIR],
        ofParameters: List[(SIR.Var, SIR)],
        ofResult: Option[(SIR.Var, SIR)],
        returning: List[(SIR.Var, SIR)],
        clauses: List[Clause]
    )

    def stated(term: SIR, name: String): Option[Stated] = {
        val head = statements(term)
        // A postcondition that is no function literal, as `body.ensuring(predicate)`, is no
        // contract this reads: [[read]] refuses it, and a function stated so has none here.
        Option.when(literal(head.rest))(ensuring(head.rest, name)).flatMap { (inner, ofResult) =>
            val within = if ofResult.isEmpty then noHead(inner) else statements(inner)
            val ofParameters = head.ensured ++ within.ensured
            val returning = head.returning ++ within.returning
            Option.when(ofParameters.nonEmpty || ofResult.nonEmpty || returning.nonEmpty)(
              Stated(
                head.expected ++ within.expected,
                ofParameters,
                ofResult,
                returning,
                clauses(term, name).filter(_.kind != Clause.Kind.Expects)
              )
            )
        }
    }

    /** What follows the contract that `term` states, where it states one: the code of the body
      * under its head clauses and its `ensuring`.
      */
    def code(term: SIR): SIR = {
        val head = statements(term)
        val (inner, ofResult) = ensuring(head.rest, "")
        if ofResult.isEmpty then head.rest else statements(inner).rest
    }

    def read[A, R](function: FunctionDef[A, R]): Option[FunctionContract[A, R]] = {
        val body = Obligations.body(function, function(Representation.Sir))
        val head = statements(body.term)
        // The postcondition of the result is on what follows the clauses, or around them all.
        val (inner, ofResult) = ensuring(head.rest, function.name)
        val within = if ofResult.isEmpty then noHead(inner) else statements(inner)
        val preconditions = head.expected ++ within.expected
        val ofParameters = head.ensured ++ within.ensured
        val returning = head.returning ++ within.returning
        Option.when(
          preconditions.nonEmpty || ofParameters.nonEmpty || ofResult.nonEmpty ||
              returning.nonEmpty
        ) {
            // A condition is an expression of the function's body, so the definitions around the
            // function are around it too.
            def expression[T](sir: SIR): PropExpr[T] = PropExpr.SIRExpr[T](body.wrapped(sir))
            val variables = body.variables
            def guarantee(result: SIR.Var, condition: SIR): Prop =
                Prop.Call[A, R](
                  function.ref,
                  argument(variables),
                  new PropExpr.Ident[R](result.name, variables.size.toLong, result.tp),
                  total = false,
                  Prop.Bool(expression(condition))
                )
            // A condition of the parameters alone holds wherever the function returns, whatever
            // it returns.
            val returned = SIR.Var("$result", inner.tp, annotations)
            // Where a condition holds of the parameters, the function returns: a total call, of
            // whatever it returns.
            def returnsWhere(unit: SIR.Var, condition: SIR): Prop =
                Prop.Implies(
                  Prop.Bool(
                    expression(Obligations.bind(unit, Obligations.unit, condition))
                  ),
                  Prop.Call[A, R](
                    function.ref,
                    argument(variables),
                    new PropExpr.Ident[R](returned.name, variables.size.toLong, returned.tp),
                    total = true,
                    Prop.Bool(PropExpr.SIRExpr(constant(true)))
                  )
                )
            val guarantees =
                ofParameters.map((unit, condition) =>
                    guarantee(returned, Obligations.bind(unit, Obligations.unit, condition))
                ) ++ ofResult.map(guarantee(_, _)) ++ returning.map(returnsWhere(_, _))
            FunctionContract.of[A, R](
              function.ref,
              variables,
              Prop.Bool(
                expression(
                  preconditions.reduceOption(SIR.And(_, _, annotations)).getOrElse(constant(true))
                )
              ),
              if guarantees.isEmpty then List(Prop.Bool(PropExpr.SIRExpr(constant(true))))
              else guarantees,
              clauses(body.term, function.name)
            )
        }
    }

    /** The clauses of the contract [[read]] makes of the body `term`, where the code states them:
      * the `Spec.expects` and `Spec.ensures` the body starts with, also inside what `ensuring` is
      * applied to, and the `ensuring` of its result.
      */
    private def clauses(term: SIR, name: String): List[Clause] = {
        def leading(term: SIR): List[Clause] = term match
            case SIR.Decl(_, inner)    => leading(inner)
            case SIR.Cast(inner, _, _) => leading(inner)
            case SIR.Let(bindings, body, _, _) =>
                val stated = bindings.map(binding => clauseAt(binding.value, name))
                val here = stated.takeWhile(_.nonEmpty).flatten
                if here.size < bindings.size then here else here ++ leading(body)
            case _ => Nil
        val head = statements(term)
        val (inner, ofResult) = ensuring(head.rest, name)
        val ofTheResult =
            if ofResult.isEmpty then Nil
            else ensuringNode(head.rest).map(Clause.at(_, Clause.Kind.Ensuring, name, 1)).toList
        leading(term) ++ (if ofResult.isEmpty then Nil else leading(inner)) ++ ofTheResult
    }

    /** The clause a statement of the body is, where it is one, at its call. */
    private def clauseAt(sir: SIR, name: String): Option[Clause] = sir match
        case SIR.Cast(inner, _, _) => clauseAt(inner, name)
        case apply @ SIR.Apply(SIR.ExternalVar(_, function, _, _), _, _, _) =>
            Clause
                .kindOf(function)
                .filter(_ != Clause.Kind.Ensuring)
                .map(Clause.at(apply, _, name, 1))
        case _ => None

    /** Whether the `ensuring` that `term` is, where it is one, has a function literal for its
      * condition, as [[ensuring]] needs.
      */
    private def literal(term: SIR): Boolean = ensuringNode(term) match
        case Some(SIR.Apply(_, SIR.LamAbs(_, _, Nil, _), _, _)) => true
        case Some(_)                                            => false
        case None                                               => true

    /** The call of `ensuring` that `term` is, where it is one. */
    private def ensuringNode(term: SIR): Option[SIR] = term match
        case SIR.Decl(_, inner)    => ensuringNode(inner)
        case SIR.Cast(inner, _, _) => ensuringNode(inner)
        case apply @ SIR.Apply(
              SIR.Apply(SIR.ExternalVar(_, EraseSpecifications.Ensuring, _, _), _, _, _),
              _,
              _,
              _
            ) =>
            Some(apply)
        case _ => None

    /** `Spec.expects(c)`, `Spec.ensures(c)` and `Spec.returnsWhen(c)` statements at the start of
      * `term`, in order.
      */
    private def statements(term: SIR): Head = term match
        case SIR.Decl(_, inner)    => statements(inner)
        case SIR.Cast(inner, _, _) => statements(inner)
        case SIR.Let(bindings, body, flags, anns) =>
            val clauses = bindings.map(binding => clause(binding.value))
            val leading = clauses.takeWhile(_.nonEmpty).flatten
            val here = Head(
              leading.collect { case Statement.Expected(condition) => condition },
              leading.collect { case Statement.Ensured(unit, condition) => unit -> condition },
              leading.collect { case Statement.Returning(unit, condition) => unit -> condition },
              term
            )
            if leading.size < bindings.size then
                // What follows is the rest of this let, clauses removed.
                here.copy(rest = SIR.Let(bindings.drop(leading.size), body, flags, anns))
            else here ++ statements(body)
        case other => noHead(other)

    /** A clause written as a statement. */
    private def clause(sir: SIR): Option[Statement] = sir match
        case SIR.Apply(SIR.ExternalVar(_, EraseSpecifications.Expects, _, _), condition, _, _) =>
            Some(Statement.Expected(condition))
        case SIR.Apply(
              SIR.ExternalVar(_, EraseSpecifications.Ensures, _, _),
              SIR.LamAbs(unit, condition, Nil, _),
              _,
              _
            ) =>
            Some(Statement.Ensured(unit, condition))
        case SIR.Apply(
              SIR.ExternalVar(_, EraseSpecifications.ReturnsWhen, _, _),
              SIR.LamAbs(unit, condition, Nil, _),
              _,
              _
            ) =>
            Some(Statement.Returning(unit, condition))
        case SIR.Cast(inner, _, _) => clause(inner)
        case _                     => None

    /** Whether `sir` is a walk: a loop, or a call that loops ([[callsLoop]]). `loops` are the
      * definitions linked around the code that loop, with the number of their parameters
      * ([[looping]]).
      */
    def isWalk(sir: SIR, loops: Map[String, Int]): Boolean = isLoop(sir) || callsLoop(sir, loops)

    /** Whether `sir` is a call that loops: behind the `let`s with which an inlining binds the
      * arguments of the function it inlines, a call of a definition of `loops` on all its
      * parameters, as an inline function's call of `List.findUniqueOrElse` is.
      */
    def callsLoop(sir: SIR, loops: Map[String, Int]): Boolean = sir match
        case SIR.Decl(_, inner)                         => callsLoop(inner, loops)
        case SIR.Cast(inner, _, _)                      => callsLoop(inner, loops)
        case SIR.Let(_, body, flags, _) if !flags.isRec => callsLoop(body, loops)
        case SIR.Apply(_, _, _, _) =>
            val (head, arguments) = spine(sir)
            val name = head match
                case SIR.Var(name, _, _)            => Some(name)
                case SIR.ExternalVar(_, name, _, _) => Some(name)
                case _                              => None
            name.flatMap(loops.get).contains(arguments.size)
        case _ => false

    /** The definitions of `definitions` that loop, each with the number of its parameters: a
      * recursive one, one whose code has a recursive `let`, and one that calls one of those. Each
      * is given by its name, its code, and whether the `let` that binds it is recursive. A
      * definition's clauses are no part of its code: a walk in a condition makes no loop of it.
      */
    def looping(definitions: List[(String, SIR, Boolean)]): Map[String, Int] = {
        val code = definitions.map((name, value, recursive) =>
            (name, EraseSpecifications(value), recursive)
        )
        val names = code.map(_._1).toSet
        val direct = code.filter((_, value, recursive) => recursive || hasRecursiveLet(value))
        val calls = code.map((name, value, _) => name -> referenced(value, names)).toMap
        var loops = direct.map(_._1).toSet
        var changed = true
        while changed do
            val more = names.filter(name => !loops(name) && calls(name).exists(loops))
            changed = more.nonEmpty
            loops ++= more
        code.collect { case (name, value, _) if loops(name) => name -> arity(value) }.toMap
    }

    /** [[looping]] of the definitions that linking put around a function's code. */
    def loopingAround(wrappers: Wrappers): Map[String, Int] =
        looping(wrappers.layers.flatMap {
            case Wrappers.Let(bindings, flags, _) =>
                bindings.map(binding => (binding.name, binding.value, flags.isRec))
            case _: Wrappers.Decl => Nil
        })

    private def hasRecursiveLet(sir: SIR): Boolean =
        SIR.accumulate[Boolean](
          sir,
          false,
          Set.empty,
          (node, _, found) =>
              found || (node match
                  case SIR.Let(_, _, flags, _) => flags.isRec
                  case _                       => false)
        )

    /** The definitions of `names` that `sir` refers to, and not a local value of one's name. */
    private def referenced(sir: SIR, names: Set[String]): Set[String] =
        SIR.accumulate[Set[String]](
          sir,
          Set.empty,
          Set.empty,
          (node, locals, found) =>
              node match
                  case SIR.Var(name, _, _) if names(name) && !locals(name) => found + name
                  case SIR.ExternalVar(_, name, _, _) if names(name)       => found + name
                  case _                                                   => found
        )

    /** The parameters of a function's value, through a declaration or a cast around it. */
    private def arity(value: SIR): Int = value match
        case SIR.Decl(_, term)    => arity(term)
        case SIR.Cast(term, _, _) => arity(term)
        case lambda: SIR.LamAbs   => lambdas(lambda)
        case _                    => 0

    /** The lambdas `sir` begins with. */
    private def lambdas(sir: SIR): Int = sir match
        case SIR.LamAbs(_, term, _, _) => 1 + lambdas(term)
        case _                         => 0

    private def spine(sir: SIR): (SIR, List[SIR]) = sir match
        case SIR.Apply(f, arg, _, _) =>
            val (head, arguments) = spine(f)
            (head, arguments :+ arg)
        case other => (other, Nil)

    /** Whether `sir` is a loop: a recursive local function applied to all its parameters. */
    def isLoop(sir: SIR): Boolean = sir match
        case SIR.Decl(_, inner)    => isLoop(inner)
        case SIR.Cast(inner, _, _) => isLoop(inner)
        case SIR.Let(List(binding), body, flags, _) if flags.isRec =>
            def parameters(value: SIR): Int = value match
                case SIR.LamAbs(_, inner, _, _) => 1 + parameters(inner)
                case _                          => 0
            def applied(term: SIR, arguments: Int): Boolean = term match
                case SIR.Apply(f, _, _, _) => applied(f, arguments + 1)
                case SIR.Var(name, _, _)   => name == binding.name && arguments > 0
                case SIR.Cast(inner, _, _) => applied(inner, arguments)
                case _                     => false
            parameters(binding.value) > 0 && applied(body, 0)
        case _ => false

    /** The calls of the clauses of the contracts stated around walks inside `term`, by identity: an
      * `ensuring` whose body, under its head clauses, is a walk ([[isWalk]], of the definitions
      * `loops`), and those head clauses; or head clauses that a walk follows. They are the walks'
      * contracts, as an inline function's is where it is inlined, and no part of the contract of
      * the function `term` is the body of: the contract `term` states itself, at its head, is left
      * out.
      */
    def loopClauses(term: SIR, loops: Map[String, Int]): java.util.Set[SIR] = {
        val found = java.util.Collections.newSetFromMap(
          new java.util.IdentityHashMap[SIR, java.lang.Boolean]
        )
        // The calls of the clause statements a term starts with, and what follows them.
        def leading(term: SIR): (List[SIR], SIR) = term match
            case SIR.Decl(_, inner)    => leading(inner)
            case SIR.Cast(inner, _, _) => leading(inner)
            case SIR.Let(bindings, body, flags, anns) =>
                val here = bindings.takeWhile(binding => clause(binding.value).nonEmpty)
                // The call itself, as `Obligations.sites` finds it.
                def call(value: SIR): SIR = value match
                    case SIR.Cast(inner, _, _) => call(inner)
                    case other                 => other
                if here.size < bindings.size then
                    here.map(b => call(b.value)) -> SIR.Let(
                      bindings.drop(here.size),
                      body,
                      flags,
                      anns
                    )
                else
                    val (further, rest) = leading(body)
                    (here.map(b => call(b.value)) ++ further, rest)
            case other => Nil -> other
        // The clause calls of the contract `sir` states, and the code under it.
        def contract(sir: SIR): (List[SIR], SIR) = {
            val (head, rest) = leading(sir)
            ensuringNode(rest) match
                case Some(node @ SIR.Apply(SIR.Apply(_, body, _, _), _, _, _)) =>
                    val (within, code) = leading(body)
                    (head ++ (node :: within), code)
                case _ => head -> rest
        }
        def visit(sir: SIR, own: Boolean): Unit = {
            val (calls, code) = contract(sir)
            if !own && calls.nonEmpty && isWalk(code, loops) then calls.foreach(found.add)
            children(sir).foreach(visit(_, own = false))
        }
        val (own, code) = contract(term)
        // The code under the function's own contract is visited, and so are the conditions of its
        // clauses: an `ensuring`'s body is that code.
        def condition(call: SIR): SIR = call match
            case SIR.Apply(_, argument, _, _) => argument
            case other                        => other
        visit(code, own = true)
        own.foreach(call => visit(condition(call), own = false))
        found
    }

    /** The terms `sir` is made of. */
    private def children(sir: SIR): List[SIR] = sir match
        case SIR.Decl(_, term)                 => List(term)
        case SIR.Let(bindings, body, _, _)     => bindings.map(_.value) :+ body
        case SIR.LamAbs(_, term, _, _)         => List(term)
        case SIR.Apply(f, arg, _, _)           => List(f, arg)
        case SIR.Select(scrutinee, _, _, _)    => List(scrutinee)
        case SIR.And(a, b, _)                  => List(a, b)
        case SIR.Or(a, b, _)                   => List(a, b)
        case SIR.Not(a, _)                     => List(a)
        case SIR.IfThenElse(c, t, f, _, _)     => List(c, t, f)
        case SIR.Error(message, _, _)          => List(message)
        case SIR.Constr(_, _, arguments, _, _) => arguments
        case SIR.Match(scrutinee, cases, _, _) => scrutinee :: cases.map(_.body)
        case SIR.Cast(term, _, _)              => List(term)
        case _                                 => Nil

    /** What `ensuring` is applied to, and the result variable and condition of that clause; or
      * `term` itself, when it is no `ensuring`.
      */
    private def ensuring(term: SIR, name: String): (SIR, Option[(SIR.Var, SIR)]) = term match
        case SIR.Decl(_, inner)    => ensuring(inner, name)
        case SIR.Cast(inner, _, _) => ensuring(inner, name)
        case SIR.Apply(
              SIR.Apply(SIR.ExternalVar(_, EraseSpecifications.Ensuring, _, _), body, _, _),
              condition,
              _,
              _
            ) =>
            condition match
                case SIR.LamAbs(result, post, Nil, _) => body -> Some(result -> post)
                case other =>
                    throw new IllegalArgumentException(
                      s"the postcondition of $name must be a function literal, as in " +
                          s"body.ensuring(r => ...): $other"
                    )
        case other => other -> None

    /** A function's argument from its parameters: the parameter itself, or the tuple of several, as
      * a call written out passes them. A tactic takes the tuple apart again, and never builds it.
      */
    private def argument[A](variables: List[PropExpr.Ident[Any]]): PropExpr[A] = variables match
        case List(one) => one.asInstanceOf[PropExpr[A]]
        case several =>
            val name = s"scala.Tuple${several.size}"
            val constructor = ConstrDecl(
              name,
              several.zipWithIndex.map((variable, index) =>
                  TypeBinding(s"_${index + 1}", variable.tp)
              ),
              Nil,
              Nil,
              annotations
            )
            PropExpr.SIRExpr[A](
              SIR.Constr(
                name,
                DataDecl(name, List(constructor), Nil, annotations),
                several.map(variable => SIR.Var(variable.name, variable.tp, annotations)),
                SIRType.CaseClass(constructor, Nil, None),
                annotations
              )
            )
}
