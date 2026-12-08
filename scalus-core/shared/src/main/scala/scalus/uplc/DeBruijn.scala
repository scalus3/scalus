package scalus.uplc
import Term.*
import scalus.uplc.internal.TermTraversal.mapChildren

import scala.collection.mutable

object DeBruijn:
    def deBruijnProgram(p: Program): DeBruijnedProgram =
        val term = DeBruijn.deBruijnTerm(p.term)
        DeBruijnedProgram(version = p.version, term = term)

    def fromDeBruijnProgram(p: DeBruijnedProgram): Program =
        val term = DeBruijn.fromDeBruijnTerm(p.term)
        Program(version = p.version, term = term)

    /** Converts a term with named variables to a term with De Bruijn indices. We use unique
      * negative indices to represent free variables.
      * @param term
      *   the term with named variables
      * @return
      *   the term with De Bruijn indices
      */
    def deBruijnTerm(term: Term): Term =
        deBruijnTerm(term, false)

    def deBruijnTerm(term: Term, throwOnFreeVariable: Boolean): Term =
        var unique = 0
        // Level (count of enclosing binders, from 1) of the innermost binder of each name in scope,
        // so a variable resolves in O(1) rather than by searching the enclosing binders.
        val levels = mutable.HashMap.empty[String, Int]

        def process(term: Term, level: Int): Term =
            term match
                case Var(name, ann) =>
                    val binderLevel = levels.getOrElse(name.name, 0)
                    if binderLevel == 0 then
                        if throwOnFreeVariable then
                            val inScope = levels.toSeq.sortBy(-_._2).map(_._1) // innermost first
                            throw new IllegalArgumentException(
                              s"Unresolved variable '${name.name}' in De Bruijn conversion. Available variables in scope: [${inScope.mkString(", ")}]"
                            )
                        else
                            unique -= 1
                            Var(name.copy(index = unique), ann) // free variable
                    else Var(name.copy(index = level - binderLevel + 1), ann) // 1-based index
                case LamAbs(name, body, ann) =>
                    val shadowed = levels.getOrElse(name, 0)
                    levels(name) = level + 1
                    val processed = process(body, level + 1)
                    if shadowed == 0 then levels.remove(name) else levels(name) = shadowed
                    LamAbs(name, processed, ann)
                case _ => term.mapChildren(process(_, level))

        process(term, 0)

    /** Converts a term with De Bruijn indices to a term with named variables. Binders get the names
      * `i0`, `i1`, ... in the order they occur, and a bound variable gets the name of its binder.
      *
      * A variable with no binder stays free and keeps its index, so [[Term.α_==]] still compares
      * it:
      *   - one with a negative index, as [[deBruijnTerm]] makes, keeps its name;
      *   - one with index 0, or an index past the enclosing binders, gets the name `free<k>`, where
      *     `k` is how far past the binders the index points (0 for index 0). Every occurrence of
      *     the same free variable gets the same name, and no binder `i<n>` captures it.
      *
      * An evaluation result can hold such a variable: like Plutus, the ledger scope check does not
      * look inside `Constr` or `Case`, and discharging a value leaves a free variable as it is
      * (https://github.com/scalus3/scalus/issues/474).
      */
    def fromDeBruijnTerm(term: Term): Term =
        var idx = 0
        // Binder names in scope, innermost on top: De Bruijn index i names binders(i - 1).
        val binders = new mutable.Stack[String](64)

        def go(term: Term): Term = term match
            case Var(name, ann) =>
                val index = name.index
                if index > 0 && index <= binders.size then
                    Var(name.copy(name = binders(index - 1)), ann) // 1-based index
                else if index < 0 then term // free variable keeps its name
                else
                    val k = if index == 0 then 0 else index - binders.size
                    Var(name.copy(name = "free" + k), ann)
            case LamAbs(_, term, ann) =>
                val binderName = "i" + idx
                idx += 1
                binders.push(binderName)
                val body = go(term)
                binders.pop()
                LamAbs(binderName, body, ann)
            // Hand-written, not mapChildren: every Var is renamed, so every node above one is
            // rebuilt and the identity checks only cost time (JMH: 2% slower on auction_1-1).
            case Apply(f, arg, ann) => Apply(go(f), go(arg), ann)
            case Force(term, ann)   => Force(go(term), ann)
            case Delay(term, ann)   => Delay(go(term), ann)
            case Constr(tag, args, ann) =>
                Constr(tag, args.map(go), ann)
            case Case(arg, cases, ann) =>
                Case(go(arg), cases.map(go), ann)
            case _: Const   => term
            case _: Builtin => term
            case _: Error   => term

        go(term)

    /** Checks that a De Bruijn term is closed, as the Cardano ledger checks a script before running
      * it before protocol version 12: see the overload that takes the protocol version.
      *
      * It does not look inside `Constr` or `Case`: an out-of-scope index there passes, and fails
      * only if evaluation reaches it.
      *
      * @return
      *   the first variable out of scope, or `None` if there is none
      */
    def checkScope(term: Term): Option[NamedDeBruijn] =
        checkScope(term, lookInsideCaseConstr = false)

    /** Checks that a De Bruijn term is closed, exactly as the Cardano ledger checks a script before
      * running it at `protocolVersion` (Plutus `mkTermToEvaluate` runs
      * `UntypedPlutusCore.Check.Scope.checkScope`).
      *
      * Every variable must have an index from 1 to the number of enclosing binders. Before Dijkstra
      * (protocol version 12) the check does not look inside `Constr` or `Case` (`NoCaseConstr`): an
      * out-of-scope index there passes, and fails only if evaluation reaches it, a Plutus quirk the
      * ledger rules depend on (https://github.com/IntersectMBO/plutus/issues/7965). From protocol
      * version 12 it looks inside them too (`Full`, plutus 1.72,
      * https://github.com/IntersectMBO/plutus/pull/7968): the fields of a `Constr`, and the
      * scrutinee and then the branches of a `Case`.
      *
      * @return
      *   the first variable out of scope, in the order Plutus checks them, or `None` if there is
      *   none
      */
    def checkScope(
        term: Term,
        protocolVersion: scalus.cardano.ledger.MajorProtocolVersion
    ): Option[NamedDeBruijn] =
        checkScope(
          term,
          lookInsideCaseConstr =
              protocolVersion >= scalus.cardano.ledger.MajorProtocolVersion.dijkstraPV
        )

    private def checkScope(term: Term, lookInsideCaseConstr: Boolean): Option[NamedDeBruijn] = {
        def first(terms: Iterable[Term], level: Int): Option[NamedDeBruijn] =
            terms.iterator.map(go(_, level)).collectFirst { case Some(name) => name }
        def go(term: Term, level: Int): Option[NamedDeBruijn] = term match
            case Var(name, _) =>
                if name.index > 0 && name.index <= level then None else Some(name)
            case LamAbs(_, body, _) => go(body, level + 1)
            case Apply(f, arg, _) =>
                val inF = go(f, level)
                if inF.isDefined then inF else go(arg, level)
            case Force(term, _)                             => go(term, level)
            case Delay(term, _)                             => go(term, level)
            case Constr(_, args, _) if lookInsideCaseConstr => first(args, level)
            case Case(scrutinee, cases, _) if lookInsideCaseConstr =>
                first(scrutinee :: cases, level)
            case _ => None
        go(term, 0)
    }
