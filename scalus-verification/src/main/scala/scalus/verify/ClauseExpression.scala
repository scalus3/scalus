package scalus.verify

import scalus.compiler.sir.{Binding, PrettyPrinter, SIR}
import scalus.compiler.sir.linking.Wrappers
import scalus.utils.Style

/** A clause of a function's specification, found by its condition as a test writes it
  * ([[Props.clause]], docs/design/verification-details/readable-proofs.md).
  *
  * The test writes the condition of a `Spec.ensures` clause over the function's parameters. The
  * clause is the one whose condition has the same normal form: the same term, with its variables
  * named by where they are bound and not by their names, and without source positions, types and
  * casts. A `let` that binds a variable to another, as the inliner's proxies do, is the other
  * variable. The form is not semantic: `a > 0` and `0 < a` differ, and so do a call of a function
  * and its body.
  */
object ClauseExpression {

    /** A term in its normal form: a node with what it is and its subterms. Two forms are equal
      * where these are; `source`, the term it is of, is for a report.
      */
    final case class Form(label: String, children: List[Form])(val source: SIR) {

        /** How many nodes of this form and `other`, in pre-order, are equal before the first that
          * is not, and that pair; no pair where the two are equal.
          */
        def firstDifference(other: Form): (Int, Option[(Form, Form)]) =
            if label != other.label || children.size != other.children.size then
                0 -> Some(this -> other)
            else
                children.zip(other.children).foldLeft(1 -> Option.empty[(Form, Form)]) {
                    case ((equal, None), (mine, theirs)) =>
                        val (more, difference) = mine.firstDifference(theirs)
                        (equal + more) -> difference
                    case (found, _) => found
                }
    }

    /** The `Spec.ensures` clause of `function`, a function of `arity` parameters, whose condition
      * is `condition`'s body, a function of as many parameters, the same ones. It throws where
      * there is none, with the function's clauses and where the nearest differs.
      */
    def find(function: SIR, arity: Int, condition: SIR): Clause = {
        val (parameters, body) = code(function, arity)
        val (written, writtenBody) = code(condition, arity)
        val wanted = canonical(writtenBody, written)
        val clauses = conditions(body)
        clauses.find((_, stated) => canonical(stated, parameters) == wanted) match
            case Some((clause, _)) => clause
            case None =>
                throw new IllegalArgumentException(
                  notFound(
                    clauses.map((clause, stated) => clause -> canonical(stated, parameters)),
                    wanted
                  )
                )
    }

    /** The parameters and the body of the function `sir` is the code of: the lambda itself, or,
      * where the lambda only calls a definition of a module on its parameters, that definition.
      */
    private def code(sir: SIR, arity: Int): (List[SIR.Var], SIR) = {
        val (wrappers, root) = Wrappers.of(sir)
        val (parameters, body) = lambda(root, arity)
        // `f` of a method of a `@Compile` object is a lambda that calls it, and its code is among
        // the definitions around it.
        def called(term: SIR, arguments: List[String]): Option[String] = term match
            case SIR.Apply(f, SIR.Var(name, _, _), _, _) => called(f, name :: arguments)
            case SIR.ExternalVar(_, name, _, _) if arguments == parameters.map(_.name) =>
                Some(name)
            case _ => None
        called(body, Nil).flatMap(name => wrappers.bindings.find(_.name == name)) match
            case Some(definition) => lambda(definition.value, arity)
            case None             => parameters -> body
    }

    private def lambda(sir: SIR, arity: Int): (List[SIR.Var], SIR) =
        if arity == 0 then Nil -> sir
        else
            sir match
                case SIR.LamAbs(parameter, term, Nil, _) =>
                    val (rest, body) = lambda(term, arity - 1)
                    (parameter :: rest) -> body
                case SIR.Decl(_, term) => lambda(term, arity)
                case other =>
                    throw new IllegalArgumentException(
                      s"not a function of $arity parameters: " +
                          PrettyPrinter.pretty(other, Style.Normal).render(100)
                    )

    /** The `Spec.ensures` clauses in `body`, outside function values, each with its condition. */
    private def conditions(body: SIR): List[(Clause, SIR)] = {
        val seen = scala.collection.mutable.Map.empty[(String, Int, Int), Int]
        Obligations
            .sites(body, Map(Obligations.Ensures -> 1))
            .collect { case (site, false) => site }
            .flatMap { site =>
                site.arguments match
                    case List(SIR.LamAbs(_, condition, Nil, _)) =>
                        val first = Clause.at(site.node, Clause.Kind.Ensures, "clause", 1)
                        val place = (first.file, first.line, first.column)
                        val occurrence = seen.getOrElse(place, 0) + 1
                        seen(place) = occurrence
                        Some(first.copy(occurrence = occurrence) -> condition)
                    case _ => None
            }
    }

    /** `term` in its normal form, with `parameters` named by their places. */
    private[verify] def canonical(term: SIR, parameters: List[SIR.Var]): Form = {
        var bound = 0
        def fresh(): String = {
            bound += 1
            s"b$bound"
        }
        def variable(name: String, names: Map[String, String]): String =
            names.getOrElse(name, s"free $name")
        def go(sir: SIR, names: Map[String, String]): Form = sir match
            case SIR.Decl(_, term)              => go(term, names)
            case SIR.Cast(term, _, _)           => go(term, names)
            case SIR.Var(name, _, _)            => Form(variable(name, names), Nil)(sir)
            case SIR.ExternalVar(_, name, _, _) => Form(name, Nil)(sir)
            case SIR.Const(constant, _, _)      => Form(s"const $constant", Nil)(sir)
            case SIR.Builtin(builtin, _, _)     => Form(s"builtin $builtin", Nil)(sir)
            // A variable bound to another: the other.
            case SIR.Let(List(Binding(name, _, SIR.Var(other, _, _))), body, flags, _)
                if !flags.isRec =>
                go(body, names + (name -> variable(other, names)))
            case SIR.Let(List(Binding(name, _, SIR.ExternalVar(_, other, _, _))), body, flags, _)
                if !flags.isRec =>
                go(body, names + (name -> other))
            case SIR.Let(bindings, body, flags, _) =>
                val renamed = bindings.map(binding => binding.name -> fresh())
                val inside = names ++ renamed
                val values =
                    bindings.map(binding =>
                        go(binding.value, if flags.isRec then inside else names)
                    )
                val kind =
                    (if flags.isRec then " rec" else "") + (if flags.isLazy then " lazy" else "")
                Form(s"let$kind ${renamed.map(_._2).mkString(" ")}", values :+ go(body, inside))(
                  sir
                )
            case SIR.LamAbs(parameter, term, _, _) =>
                val name = fresh()
                Form(s"λ $name", List(go(term, names + (parameter.name -> name))))(sir)
            case SIR.Apply(f, argument, _, _) =>
                Form("apply", List(go(f, names), go(argument, names)))(sir)
            case SIR.Select(scrutinee, field, _, _) =>
                Form(s"select $field", List(go(scrutinee, names)))(sir)
            case SIR.And(left, right, _) => Form("&&", List(go(left, names), go(right, names)))(sir)
            case SIR.Or(left, right, _)  => Form("||", List(go(left, names), go(right, names)))(sir)
            case SIR.Not(inner, _)       => Form("!", List(go(inner, names)))(sir)
            case SIR.IfThenElse(condition, ifTrue, ifFalse, _, _) =>
                Form("if", List(go(condition, names), go(ifTrue, names), go(ifFalse, names)))(sir)
            case SIR.Error(message, _, _) => Form("error", List(go(message, names)))(sir)
            case SIR.Constr(name, _, arguments, _, _) =>
                Form(s"constr $name", arguments.map(go(_, names)))(sir)
            case SIR.Match(scrutinee, cases, _, _) =>
                val branches = cases.map { caze =>
                    caze.pattern match
                        case SIR.Pattern.Constr(constructor, bindings, _) =>
                            val renamed = bindings.map(_ -> fresh())
                            Form(
                              s"case ${constructor.name} ${renamed.map(_._2).mkString(" ")}",
                              List(go(caze.body, names ++ renamed))
                            )(caze.body)
                        case SIR.Pattern.Const(value) =>
                            Form(s"case ${value.uplcConst}", List(go(caze.body, names)))(caze.body)
                        case SIR.Pattern.Wildcard =>
                            Form("case _", List(go(caze.body, names)))(caze.body)
                }
                Form("match", go(scrutinee, names) :: branches)(sir)
        go(
          term,
          parameters.zipWithIndex.map((parameter, index) => parameter.name -> s"p$index").toMap
        )
    }

    private def shown(sir: SIR): String = {
        val lines = PrettyPrinter.pretty(sir, Style.Normal).render(96).linesIterator.toList
        val kept = if lines.size > 12 then lines.take(12) :+ "..." else lines
        kept.mkString("\n      ")
    }

    private def notFound(clauses: List[(Clause, Form)], wanted: Form): String = {
        val written =
            s"no Spec.ensures of the function has the condition written:\n      ${shown(wanted.source)}"
        if clauses.isEmpty then s"$written\nthe function states no Spec.ensures"
        else
            val listed = clauses
                .map((clause, form) => s"  ${clause.where}:\n      ${shown(form.source)}")
                .mkString("\n")
            val (nearest, (_, difference)) =
                clauses.map((clause, form) => clause -> form.firstDifference(wanted)).maxBy(_._2._1)
            val where = difference.fold("") { (inCode, inTest) =>
                s"\nthe nearest, ${nearest.where}, differs at:\n" +
                    s"  in the code:\n      ${shown(inCode.source)}\n" +
                    s"  written:\n      ${shown(inTest.source)}"
            }
            s"$written\nits clauses:\n$listed$where"
    }
}
