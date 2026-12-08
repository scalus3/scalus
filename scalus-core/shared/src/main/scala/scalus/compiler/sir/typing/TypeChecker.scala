package scalus.compiler.sir.typing

import scalus.compiler.sir.*
import scalus.compiler.sir.SIRType.{CaseClass, Fun, SumCaseClass, TypeLambda, TypeVar}
import scalus.compiler.sir.linking.SIRLinker
import scalus.compiler.sir.typing.Category.{Depth, ForallMove, Instantiation, Partial, Upcast}

import scala.annotation.tailrec
import scala.collection.mutable

/** What the checker gives for one input.
  *
  * @param findings
  *   the findings of the declarations first, then those of the terms in the order of the walk
  * @param declarations
  *   the declarations of the input, with their measures
  * @param matches
  *   the number of matches
  * @param uncoveredMatches
  *   the number of matches with no wildcard case and no case for a constructor of the declaration
  *   of the scrutinee type, `[sir-types.measure.coverage]`
  * @param uncoveredOnConstructor
  *   the number of those matches whose scrutinee has a constructor type. Such a match has no case
  *   for another constructor of the declaration, and its scrutinee is never one.
  * @param trustedCasts
  *   the number of unsafe casts in a listed module, `[sir-types.measure.trusted-casts]`
  */
private[scalus] final case class Report(
    findings: Seq[Finding],
    declarations: Declarations,
    matches: Int,
    uncoveredMatches: Int,
    uncoveredOnConstructor: Int,
    trustedCasts: Int
) {

    /** The violations and the pinned steps of this report that `input` does not have: depth flows,
      * partial flows and forall moves, [[Category.pinned]]. For a SIR pass, this is the report of
      * its output and `input` is the report of its input. A pinned step is an implicit step that
      * can hide an unsound cast, so a pass must not add one. An instantiation and an upcast are
      * sound steps.
      *
      * Two findings are the same when they have one rule, one verdict, one category, one position,
      * one variable and two types that are equal by [[Types.equal]]. `show` is no key: it prints a
      * type variable with no id. The name of the definition does not count, because a pass can move
      * a term to another definition. The number of findings does not count, because a pass can copy
      * a term.
      *
      * A finding of a declaration is the same by its rule and the name of the declaration. Its
      * position and its types are those of the first copy of the declaration that the walk meets.
      * The plugin makes a copy at each constructor application, with its own type variables, so a
      * change of order changes them.
      *
      * spec [sir-types.test.pass-adds-none]
      */
    def gatedNotIn(input: Report): Seq[Finding] = {
        def gated(finding: Finding): Boolean =
            finding.verdict == Verdict.Violation ||
                finding.category.exists(_.pinned)
        def gatedOf(report: Report): Seq[Finding] = report.findings.filter(gated)
        def sameType(a: Option[SIRType], b: Option[SIRType]): Boolean = (a, b) match
            case (Some(a), Some(b)) => Types.equal(a, b)
            case _                  => a.isEmpty && b.isEmpty
        def place(finding: Finding): Any =
            if finding.isDeclaration then finding.definition
            else finding.pos
        // Two copies of a declaration have their own type variables, so the types of a finding of
        // a declaration are no key.
        def same(a: Finding, b: Finding): Boolean =
            a.verdict == b.verdict && a.category == b.category && a.variable == b.variable &&
                (a.isDeclaration ||
                    sameType(a.actual, b.actual) && sameType(a.expected, b.expected))
        val known = gatedOf(input).groupBy(f => (f.rule, place(f)))
        gatedOf(this).filterNot { finding =>
            known.getOrElse((finding.rule, place(finding)), Nil).exists(same(_, finding))
        }
    }
}

/** The checker of the SIR type system: sections 8.5 to 8.7 and 9.2 of the design
  * `docs/superpowers/specs/2026-11-24-sir-type-system-design.md`.
  *
  * A test tool: no code of the compiler or of the plugin calls it.
  *
  * spec [sir-types.build.no-product-change] [sir-types.build.not-in-plugin]
  *
  * The type of a term is its stored type. For a term with no stored type, the `tp` of its SIR class
  * gives the type of the table of section 8.5.
  *
  * spec [sir-types.term.type-of]
  *
  * The walk checks the stored types of a node first, then its parts in source order. It applies a
  * rule as soon as it has checked the parts that the rule compares. A finding has the position of
  * the part that its rule compares, or of the node.
  */
private[scalus] object TypeChecker {

    /** A given module of this package is a listed module. The name of a definition alone does not
      * make it a definition of a listed module.
      */
    private val listedPackage = "scalus.compiler.intrinsics."

    /** The listed cast functions. The plugin writes each of their applications with one argument;
      * the representation argument of `typeProxyRepr` is an annotation of the application.
      */
    private val castFunctions: Set[String] = Set(
      "scalus.compiler.intrinsics.IntrinsicHelpers$.typeProxy",
      "scalus.compiler.intrinsics.IntrinsicHelpers$.typeProxyRepr"
    )

    /** The types of the conversion functions. The linker links no definition for them.
      *
      * spec [sir-types.prim.from-data] [sir-types.prim.to-data]
      */
    private val conversions: Map[String, SIRType] = {
        val module = "scalus.uplc.builtin.internal.UniversalDataConversion$"
        val t = TypeVar("T")
        val data = SIRType.Data.tp
        Map(
          s"$module.fromData" -> TypeLambda(List(t), Fun(data, t)),
          s"$module.toData" -> TypeLambda(List(t), Fun(t, data))
        )
    }

    /** Checks a term, for example a linked program.
      *
      * @param name
      *   the definition name of each finding outside a linked definition
      * @param definitions
      *   the given modules: an external variable can name each of their definitions
      */
    def checkTerm(name: String, term: SIR, definitions: Seq[Module]): Report =
        checkTerm(name, term, definitions, listed = false)

    /** Checks a term as the value of the definition `name`.
      *
      * @param listed
      *   the term is the value of a definition of a listed module. A term with the name of such a
      *   definition is not that definition: the caller says so, and a module of `definitions` must
      *   define `name`.
      */
    def checkTerm(name: String, term: SIR, definitions: Seq[Module], listed: Boolean): Report = {
        val run = new Run(List(term), Nil, definitions)
        run.check(term, Scope(name, Map.empty, Set.empty, listed && run.isListed(name)))
        run.report
    }

    /** Checks each definition of `modules`.
      *
      * @param definitions
      *   the given modules: an external variable can name each of their definitions, and each
      *   definition of `modules`
      */
    def checkModules(modules: Seq[Module], definitions: Seq[Module]): Report = {
        val bindings = modules.flatMap(_.defs)
        val run = new Run(bindings.map(_.value), bindings.map(_.tp), modules ++ definitions)
        for module <- modules; binding <- module.defs do
            run.definition(binding, listed = module.name.startsWith(listedPackage))
        run.report
    }

    /** What is in scope at a term.
      *
      * @param definition
      *   the name of the definition that holds the term
      * @param variables
      *   the type of the binder of each name
      * @param typeVariables
      *   the type variables that a binder binds
      * @param listed
      *   the definition is a definition of a listed module
      */
    private final case class Scope(
        definition: String,
        variables: Map[String, SIRType],
        typeVariables: Set[TypeVar],
        listed: Boolean
    ) {
        def bind(name: String, tp: SIRType): Scope = copy(variables = variables + (name -> tp))
        def bindTypes(params: List[TypeVar]): Scope = copy(typeVariables = typeVariables ++ params)
    }

    /** The equality rules. spec [sir-types.verdict.order] */
    private enum Kind {

        /** A strict rule: an instance is an implicit step. */
        case Strict

        /** An instance rule: the stored instance is an explicit type argument. */
        case Instance

        /** `[sir-types.term.apply.result]`: an instance rule that also has the partial flow. */
        case Result
    }

    /** The variables of the outer `∀` of `tp`. */
    private def bound(tp: SIRType): List[TypeVar] = Types.unfold(tp) match
        case TypeLambda(params, _) => params
        case _                     => Nil

    @tailrec
    private def position(term: SIR): SIRPosition = term match
        case annotated: AnnotatedSIR => annotated.anns.pos
        case SIR.Decl(_, inner)      => position(inner)

    /** One run of the checker. It reports each finding of its input, not only the first.
      *
      * spec [sir-types.verdict.all]
      *
      * @param terms
      *   the terms of the input
      * @param types
      *   the declared types of the input
      * @param modules
      *   the modules whose definitions an external variable can name
      */
    private final class Run(terms: Seq[SIR], types: Seq[SIRType], modules: Seq[Module]) {

        /** The type of each definition that an external variable can name. */
        private val global: Map[String, SIRType] =
            modules.flatMap(_.defs.map(definition => definition.name -> definition.tp)).toMap

        /** The type of each definition of a listed module. */
        private val listedDefinitions: Map[String, SIRType] = modules
            .filter(_.name.startsWith(listedPackage))
            .flatMap(_.defs.map(definition => definition.name -> definition.tp))
            .toMap

        def isListed(name: String): Boolean = listedDefinitions.contains(name)

        /** A listed module defines `name` as a cast function. */
        private def listedCastFunction(name: String): Boolean =
            castFunctions(name) && isListed(name)

        /** `term` is a variable that names a listed cast function: the binder that it names has the
          * type of that function. A local binder of the same name and another type shadows it.
          */
        private def isCastFunction(term: SIR, at: Scope): Boolean = {
            // The binder of a variable: a binder in scope first, then a definition.
            // spec [sir-types.term.external.binder-first]
            val named = term match
                case SIR.Var(name, _, _) => Some(name -> at.variables.get(name))
                case SIR.ExternalVar(_, name, _, _) =>
                    Some(name -> at.variables.get(name).orElse(global.get(name)))
                case _ => None
            named.exists { (name, binder) =>
                castFunctions(name) &&
                binder.exists(tp => listedDefinitions.get(name).exists(Types.equal(_, tp)))
            }
        }

        /** Each declaration and each stored type of the input. The checker collects them from its
          * whole input before it reports: `[sir-types.decl.unique]` and
          * `[sir-types.type.parent-present]` need each declaration.
          */
        private val declarations: Declarations = {
            val met = mutable.Buffer.empty[DataDecl]
            val stored = mutable.Buffer.empty[SIRType]
            val patterns = mutable.Buffer.empty[ConstrDecl]
            def visit(term: SIR): Unit = term match {
                case SIR.Decl(data, inner) =>
                    met += data
                    visit(inner)
                case SIR.Var(_, tp, _)            => stored += tp
                case SIR.ExternalVar(_, _, tp, _) => stored += tp
                case SIR.Const(_, tp, _)          => stored += tp
                case SIR.Builtin(_, tp, _)        => stored += tp
                case SIR.LamAbs(param, body, _, _) =>
                    stored += param.tp
                    visit(body)
                case SIR.Let(bindings, body, _, _) =>
                    for binding <- bindings do
                        stored += binding.tp
                        visit(binding.value)
                    visit(body)
                case SIR.Apply(function, argument, tp, _) =>
                    stored += tp
                    visit(function)
                    visit(argument)
                case SIR.Select(scrutinee, _, tp, _) =>
                    stored += tp
                    visit(scrutinee)
                case SIR.And(a, b, _) =>
                    visit(a)
                    visit(b)
                case SIR.Or(a, b, _) =>
                    visit(a)
                    visit(b)
                case SIR.Not(a, _) => visit(a)
                case SIR.IfThenElse(condition, whenTrue, whenFalse, tp, _) =>
                    stored += tp
                    visit(condition)
                    visit(whenTrue)
                    visit(whenFalse)
                case SIR.Error(message, _, _) => visit(message)
                case SIR.Constr(_, data, args, tp, _) =>
                    met += data
                    stored += tp
                    args.foreach(visit)
                case SIR.Match(scrutinee, cases, tp, _) =>
                    stored += tp
                    visit(scrutinee)
                    for SIR.Case(pattern, body, _) <- cases do
                        pattern match
                            case SIR.Pattern.Constr(constr, _, typeArgs) =>
                                patterns += constr
                                stored ++= typeArgs
                                stored ++= constr.params.map(_.tp)
                            case SIR.Pattern.Const(constant) => stored += constant.tp
                            case SIR.Pattern.Wildcard        => ()
                        visit(body)
                case SIR.Cast(inner, tp, _) =>
                    stored += tp
                    visit(inner)
            }
            terms.foreach(visit)
            Declarations.collect(met, stored ++ types ++ global.values, patterns)
        }

        private val found = Vector.newBuilder[Finding]
        private var matches = 0
        private var uncoveredMatches = 0
        private var uncoveredOnConstructor = 0
        private var trustedCasts = 0

        def report: Report = Report(
          declarations.findings ++ found.result(),
          declarations,
          matches,
          uncoveredMatches,
          uncoveredOnConstructor,
          trustedCasts
        )

        private def violation(
            rule: String,
            at: Scope,
            pos: SIRPosition,
            actual: Option[SIRType] = None,
            expected: Option[SIRType] = None,
            variable: Option[String] = None
        ): Unit =
            found +=
                Finding(
                  rule,
                  Verdict.Violation,
                  None,
                  at.definition,
                  pos,
                  actual,
                  expected,
                  Nil,
                  variable
                )

        private def implicitStep(
            rule: String,
            category: Category,
            at: Scope,
            pos: SIRPosition,
            actual: SIRType,
            expected: SIRType
        ): Unit = {
            // spec [sir-types.measure.flow-path]
            val paths =
                if category == Depth || category == Partial then
                    Types.flowPaths(actual, expected, declarations.isCovariant)
                else Nil
            val step = Some(category)
            found +=
                Finding(
                  rule,
                  Verdict.ImplicitStep,
                  step,
                  at.definition,
                  pos,
                  Some(actual),
                  Some(expected),
                  paths
                )
        }

        /** The rules of section 8.1 for a stored type. */
        private def wellFormed(
            tp: SIRType,
            at: Scope,
            pos: SIRPosition,
            castFunction: Boolean = false
        ): Unit = {
            val defects =
                Types.defects(tp, at.typeVariables, declarations.sumConstructors, castFunction)
            for defect <- defects do violation(defect.rule, at, pos, Some(defect.part))
        }

        /** The verdict of an equality rule: equal, instance, upcast, partial flow, depth flow.
          *
          * spec [sir-types.verdict.order]
          */
        private def compare(
            rule: String,
            actual: SIRType,
            expected: SIRType,
            at: Scope,
            pos: SIRPosition,
            kind: Kind
        ): Unit =
            if Types.equal(actual, expected) then ()
            else if Inference.isInstance(expected, of = actual) then
                // spec [sir-types.implicit.instance]
                if kind == Kind.Strict then
                    implicitStep(rule, Instantiation, at, pos, actual, expected)
            // spec [sir-types.implicit.forall-move]
            else if Types.isForallMove(actual, expected) then
                implicitStep(rule, ForallMove, at, pos, actual, expected)
            // spec [sir-types.implicit.upcast]
            else if Types.hasUpcast(actual, expected) then
                implicitStep(rule, Upcast, at, pos, actual, expected)
            // spec [sir-types.implicit.partial]
            else if kind == Kind.Result && Types.isPartialFlow(actual, expected) then
                implicitStep(rule, Partial, at, pos, actual, expected)
            // spec [sir-types.implicit.depth]
            else if Types.isDepthFlow(actual, expected) then
                implicitStep(rule, Depth, at, pos, actual, expected)
            // spec [sir-types.verdict.violation]
            else violation(rule, at, pos, Some(actual), Some(expected))

        /** Checks a binding of a let or of a module: its type, its value under the variables of the
          * outer `∀` of its type, and that the value has the type of the binding, or the
          * generalized form of that type. `rule` reports a value of another type.
          *
          * spec [sir-types.term.let.value] [sir-types.module.definition]
          * [sir-types.term.let.generalize] [sir-types.module.generalize]
          */
        private def checkBinding(rule: String, binding: Binding, at: Scope): Unit = {
            val pos = position(binding.value)
            val isCast = at.listed && listedCastFunction(binding.name)
            wellFormed(binding.tp, at, pos, isCast)
            val scope = abstraction(bound(binding.tp), at, pos)
            if isCast then castFunction(binding.value, scope) else check(binding.value, scope)
            if !Types.equal(binding.value.tp, Types.monotype(binding.tp)) then
                compare(rule, binding.value.tp, binding.tp, at, pos, Kind.Strict)
        }

        /** The scope under a binder of the type variables `params`. A type variable that is free in
          * the type of a variable in scope is that variable, not a new one: a binder of it would
          * let a value of the type `A` get each type.
          *
          * spec [sir-types.term.forall-fresh]
          */
        private def abstraction(params: List[TypeVar], at: Scope, pos: SIRPosition): Scope = {
            // A free variable of a type in scope need not be bound in scope: a constructor
            // pattern binds a field whose type has a free variable (a review of 2026-12-12).
            if params.nonEmpty then
                val inScope = at.variables.valuesIterator.flatMap(Types.freeVariables).toSet
                for variable <- params.filter(inScope) do
                    violation("sir-types.term.forall-fresh", at, pos, Some(variable))
            at.bindTypes(params)
        }

        /** Checks the definition of a listed cast function. Its first parameter can have the type
          * `FreeUnificator`, so the outer lambda gets no report for it.
          *
          * spec [sir-types.type.no-wildcard]
          */
        private def castFunction(term: SIR, at: Scope): Unit = term match
            case SIR.LamAbs(param, body, typeParams, anns)
                if Types.unfold(param.tp) == SIRType.FreeUnificator =>
                check(body, abstraction(typeParams, at, anns.pos).bind(param.name, param.tp))
            case _ => check(term, at)

        /** spec [sir-types.module.definition]
          *
          * @param listed
          *   the module of the definition is a listed module. A listed module that has the name of
          *   the definition does not make it a definition of a listed module.
          */
        def definition(binding: Binding, listed: Boolean): Unit = {
            val at = Scope(binding.name, Map.empty, Set.empty, listed)
            checkBinding("sir-types.module.definition", binding, at)
        }

        def check(term: SIR, at: Scope): Unit = term match {
            case SIR.Decl(_, inner) => check(inner, at)

            case SIR.Var(name, tp, anns) =>
                wellFormed(tp, at, anns.pos, isCastFunction(term, at))
                at.variables.get(name) match
                    // spec [sir-types.term.var.bound]
                    case None =>
                        violation("sir-types.term.var.bound", at, anns.pos, variable = Some(name))
                    case Some(binder) =>
                        compare("sir-types.term.var.type", binder, tp, at, anns.pos, Kind.Instance)

            case SIR.ExternalVar(_, name, tp, anns) =>
                wellFormed(tp, at, anns.pos, isCastFunction(term, at))
                // spec [sir-types.term.external.binder-first]
                at.variables.get(name).orElse(conversions.get(name)).orElse(global.get(name)) match
                    // spec [sir-types.term.external.defined]
                    case None =>
                        violation(
                          "sir-types.term.external.defined",
                          at,
                          anns.pos,
                          variable = Some(name)
                        )
                    case Some(definition) =>
                        val rule = "sir-types.term.external.type"
                        compare(rule, definition, tp, at, anns.pos, Kind.Instance)

            case SIR.Const(constant, tp, anns) =>
                wellFormed(tp, at, anns.pos)
                // spec [sir-types.term.const.type]
                val universe = SIRType.fromDefaultUni(constant.tpe)
                if !Types.equal(universe, tp) then
                    violation("sir-types.term.const.type", at, anns.pos, Some(universe), Some(tp))

            case SIR.Builtin(function, tp, anns) =>
                wellFormed(tp, at, anns.pos)
                val table = SIRBuiltins.fromUplc(function).tp
                compare("sir-types.term.builtin.type", table, tp, at, anns.pos, Kind.Instance)

            case SIR.LamAbs(param, body, typeParams, anns) =>
                // spec [sir-types.term.lam.scope]
                val inner = abstraction(typeParams, at, anns.pos)
                wellFormed(param.tp, inner, param.anns.pos)
                check(body, inner.bind(param.name, param.tp))

            case SIR.Let(bindings, body, flags, anns) =>
                // spec [sir-types.term.let.rec] [sir-types.term.let.seq]
                var scope =
                    if flags.isRec then bindings.foldLeft(at)((s, b) => s.bind(b.name, b.tp))
                    else at
                for binding <- bindings do
                    // A let of the linker binds a definition. It is the definition of a listed
                    // module only if that module is given and has the definition at this type.
                    val inner =
                        if SIRLinker.isDefinition(binding) then
                            val listed = listedDefinitions
                                .get(binding.name)
                                .exists(Types.equal(_, binding.tp))
                            scope.copy(definition = binding.name, listed = listed)
                        else scope
                    checkBinding("sir-types.term.let.value", binding, inner)
                    scope = scope.bind(binding.name, binding.tp)
                // spec [sir-types.term.let.body]
                check(body, scope)

            case application @ SIR.Apply(function, argument, tp, anns) =>
                wellFormed(tp, at, anns.pos)
                check(function, at)
                check(argument, at)
                // spec [sir-types.prim.cast-fn] [sir-types.prim.cast-fn-only]
                if isCastFunction(function, at) then unsafeCast(argument.tp, tp, at, anns.pos)
                else applied(application, at)

            case SIR.Select(scrutinee, field, tp, anns) =>
                wellFormed(tp, at, anns.pos)
                check(scrutinee, at)
                def reject(rule: String): Unit = violation(rule, at, anns.pos, Some(scrutinee.tp))
                record(scrutinee.tp) match
                    // spec [sir-types.term.select.scrutinee]
                    case None => reject("sir-types.term.select.scrutinee")
                    // spec [sir-types.term.select.field]
                    case Some((constr, _)) if !constr.params.exists(_.name == field) =>
                        reject("sir-types.term.select.field")
                    // spec [sir-types.term.select.args]
                    case Some((_, None)) => reject("sir-types.term.select.args")
                    // A wrong number of type arguments of a constructor type is a report of
                    // [sir-types.type.arity-constructor].
                    case Some((constr, Some(args))) =>
                        val index = constr.params.indexWhere(_.name == field)
                        for fields <- fieldTypes(constr, args) do
                            val rule = "sir-types.term.select.type"
                            compare(rule, fields(index), tp, at, anns.pos, Kind.Strict)

            case SIR.And(a, b, _) =>
                operand(a, at)
                operand(b, at)
            case SIR.Or(a, b, _) =>
                operand(a, at)
                operand(b, at)
            case SIR.Not(a, _) => operand(a, at)

            case SIR.IfThenElse(condition, whenTrue, whenFalse, tp, anns) =>
                wellFormed(tp, at, anns.pos)
                check(condition, at)
                val boolean = SIRType.Boolean
                val conditionRule = "sir-types.term.if.condition"
                compare(conditionRule, condition.tp, boolean, at, condition.anns.pos, Kind.Strict)
                for branch <- List(whenTrue, whenFalse) do
                    check(branch, at)
                    val rule = "sir-types.term.if.branch"
                    compare(rule, branch.tp, tp, at, branch.anns.pos, Kind.Strict)

            case SIR.Error(message, _, _) =>
                check(message, at)
                val rule = "sir-types.term.error.message"
                compare(rule, message.tp, SIRType.String, at, message.anns.pos, Kind.Strict)

            case constructed: SIR.Constr => construction(constructed, at)

            case matched: SIR.Match => matching(matched, at)

            case SIR.Cast(inner, tp, anns) =>
                wellFormed(tp, at, anns.pos)
                // spec [sir-types.term.abstraction.scope]
                check(inner, abstraction(bound(tp), at, anns.pos))
                val source = inner.tp
                val body = Types.monotype(tp)
                // spec [sir-types.term.cast.upcast]
                if Types.equal(source, tp) || Types.hasUpcast(source, tp) then ()
                // spec [sir-types.term.cast.abstraction]
                else if Types.equal(source, body) || Types.hasUpcast(source, body) then ()
                // spec [sir-types.term.cast.depth]
                else if Types.isDepthFlow(source, tp) then
                    implicitStep("sir-types.term.cast.depth", Depth, at, anns.pos, source, tp)
                // spec [sir-types.term.cast.unsafe]
                else unsafeCast(source, tp, at, anns.pos)
        }

        /** spec [sir-types.cast.listed-only] */
        private def unsafeCast(
            source: SIRType,
            target: SIRType,
            at: Scope,
            pos: SIRPosition
        ): Unit =
            // spec [sir-types.measure.trusted-casts]
            if at.listed then trustedCasts += 1
            else violation("sir-types.cast.listed-only", at, pos, Some(source), Some(target))

        /** spec [sir-types.term.bool-op.operand] */
        private def operand(term: AnnotatedSIR, at: Scope): Unit = {
            check(term, at)
            val rule = "sir-types.term.bool-op.operand"
            compare(rule, term.tp, SIRType.Boolean, at, term.anns.pos, Kind.Strict)
        }

        /** The rules of an application, for the instance of the function type that the inference
          * gives.
          *
          * spec [sir-types.infer.apply-instance]
          */
        private def applied(application: SIR.Apply, at: Scope): Unit = {
            val pos = application.anns.pos
            val argument = application.arg
            val function = Types.unfold(application.f.tp)
            val instance = function match
                case polymorphic @ TypeLambda(_, _: Fun) =>
                    val inferred = Inference.instantiate(polymorphic, argument.tp, application.tp)
                    // spec [sir-types.implicit.instantiation]
                    val rule = "sir-types.term.apply.function"
                    implicitStep(rule, Instantiation, at, pos, function, inferred.tp)
                    // spec [sir-types.infer.mono]
                    for solution <- inferred.polymorphic do
                        violation("sir-types.infer.mono", at, pos, Some(solution))
                    inferred.tp
                case monomorphic => monomorphic
            instance match
                case Fun(parameter, result) =>
                    val argumentRule = "sir-types.term.apply.argument"
                    val argumentPos = argument.anns.pos
                    compare(argumentRule, argument.tp, parameter, at, argumentPos, Kind.Strict)
                    val resultRule = "sir-types.term.apply.result"
                    compare(resultRule, result, application.tp, at, pos, Kind.Result)
                // spec [sir-types.term.apply.function]
                case _ => violation("sir-types.term.apply.function", at, pos, Some(function))
        }

        /** The constructor of a record type, and its type arguments when the type gives them. For a
          * datatype type of a declaration with one constructor, they are the type arguments that
          * give this datatype type: the design says so for a constructor application only.
          */
        private def record(tp: SIRType): Option[(ConstrDecl, Option[List[SIRType]])] =
            Types.unfold(tp) match
                case CaseClass(constr, typeArgs, _) => Some((constr, Some(typeArgs)))
                case SumCaseClass(decl, args) =>
                    decl.constructors match
                        case List(constr) =>
                            Some((constr, Declarations.constructorArguments(decl, constr, args)))
                        case _ => None
                case _ => None

        /** The field types of `constr` under `typeArgs`. `None` when the number of type arguments
          * is wrong: `[sir-types.type.arity-constructor]` reports that.
          */
        private def fieldTypes(constr: ConstrDecl, typeArgs: List[SIRType]): Option[List[SIRType]] =
            Option.when(typeArgs.length == constr.typeParams.length) {
                val arguments = constr.typeParams.zip(typeArgs).toMap
                constr.params.map { param =>
                    SIRType.substitute(Types.unfold(param.tp), arguments, Map.empty)
                }
            }

        private def construction(term: SIR.Constr, at: Scope): Unit = {
            val SIR.Constr(name, data, args, tp, anns) = term
            wellFormed(tp, at, anns.pos)
            // A constructor application with a polymorphic stored type is a type abstraction.
            val stored = Types.monotype(tp)
            // spec [sir-types.term.abstraction.scope]
            val inner = abstraction(bound(tp), at, anns.pos)
            data.constructors.find(_.name == name) match
                case None =>
                    // spec [sir-types.term.constr.member]
                    violation("sir-types.term.constr.member", at, anns.pos)
                    args.foreach(check(_, inner))
                case Some(constr) =>
                    // spec [sir-types.term.constr.arity]
                    if args.length != constr.params.length then
                        violation("sir-types.term.constr.arity", at, anns.pos)
                    val fields = constructorArguments(data, constr, stored, at, anns.pos)
                        .flatMap(fieldTypes(constr, _))
                    for (arg, index) <- args.zipWithIndex do
                        check(arg, inner)
                        val rule = "sir-types.term.constr.argument"
                        val pos = position(arg)
                        for fieldType <- fields.flatMap(_.lift(index)) do
                            compare(rule, arg.tp, fieldType, inner, pos, Kind.Strict)
        }

        /** The type arguments of the constructor of a constructor application, from its stored type
          * or its body type.
          *
          * spec [sir-types.term.constr.type]
          */
        private def constructorArguments(
            data: DataDecl,
            constr: ConstrDecl,
            stored: SIRType,
            at: Scope,
            pos: SIRPosition
        ): Option[List[SIRType]] = {
            val rule = "sir-types.term.constr.type"
            stored match
                case CaseClass(other, typeArgs, _) if other.name == constr.name => Some(typeArgs)
                // The stored type is the parent type: an implicit upcast of the constructor type
                // whose type arguments give this parent type. A constructor type of a product
                // declaration has no parent type.
                case SumCaseClass(decl, args)
                    if decl.name == data.name && !Declarations.isProduct(data) =>
                    val typeArgs = Declarations.constructorArguments(data, constr, args)
                    typeArgs match
                        case Some(found) =>
                            val constructorType = CaseClass(constr, found, Some(data.tp))
                            implicitStep(rule, Upcast, at, pos, constructorType, stored)
                        case None => violation(rule, at, pos, None, Some(stored))
                    typeArgs
                case _ =>
                    violation(rule, at, pos, None, Some(stored))
                    None
        }

        private def matching(term: SIR.Match, at: Scope): Unit = {
            val SIR.Match(scrutinee, cases, tp, anns) = term
            wellFormed(tp, at, anns.pos)
            check(scrutinee, at)
            for SIR.Case(pattern, body, caseAnns) <- cases do
                val inner = pattern match
                    case constructorPattern: SIR.Pattern.Constr =>
                        patternScope(constructorPattern, scrutinee.tp, at, caseAnns.pos)
                    case SIR.Pattern.Const(constant) =>
                        check(constant, at)
                        val rule = "sir-types.term.match.const"
                        val pos = constant.anns.pos
                        compare(rule, constant.tp, scrutinee.tp, at, pos, Kind.Strict)
                        at
                    case SIR.Pattern.Wildcard => at
                check(body, inner)
                val rule = "sir-types.term.match.branch"
                compare(rule, body.tp, tp, at, position(body), Kind.Strict)
            coverage(Types.unfold(scrutinee.tp), cases.map(_.pattern))
        }

        /** Counts a match with no wildcard case and no case for a constructor of the declaration of
          * its scrutinee type.
          *
          * spec [sir-types.measure.coverage]
          */
        private def coverage(scrutineeType: SIRType, patterns: List[SIR.Pattern]): Unit = {
            matches += 1
            val declaration = Types.declarationOfType(scrutineeType)
            val cased = patterns.collect { case SIR.Pattern.Constr(constr, _, _) => constr.name }
            // A match with no case has a value of each type, so it is never covered.
            val uncovered = !patterns.contains(SIR.Pattern.Wildcard) && (patterns.isEmpty ||
                declaration.exists(_.constructors.exists(constr => !cased.contains(constr.name))))
            if uncovered then
                uncoveredMatches += 1
                if scrutineeType.isInstanceOf[CaseClass] then uncoveredOnConstructor += 1
        }

        /** The rules of a constructor pattern, and the scope of the body of its case. */
        private def patternScope(
            pattern: SIR.Pattern.Constr,
            scrutinee: SIRType,
            at: Scope,
            pos: SIRPosition
        ): Scope = {
            val SIR.Pattern.Constr(constr, names, typeArgs) = pattern
            val scrutineeType = Types.unfold(scrutinee)
            // The constructor of the pattern is the constructor of the scrutinee type.
            val isConstructor = scrutineeType match
                case constructorType: CaseClass => constructorType.constrDecl.name == constr.name
                case _                          => false
            val owner = Types
                .declarationOfType(scrutineeType)
                .filter(_.constructors.exists(_.name == constr.name))
            // The pattern type is a type of the checker, so only its type arguments get the rules
            // of section 8.1. Its stored parent is the declaration of the scrutinee type.
            val withoutParent = CaseClass(constr, typeArgs, None)
            for defect <- Types.defects(withoutParent, at.typeVariables, Set.empty, false) do
                violation(defect.rule, at, pos, Some(defect.part))
            // A tuple constructor of a sum has no parent type: `[sir-types.decl.tuple-product]`.
            val parent = owner
                .filterNot(decl =>
                    Declarations.isProduct(decl) || Declarations.isTupleName(constr.name)
                )
                .map(_.tp)
            val patternType = CaseClass(constr, typeArgs, parent)
            val isMember = isConstructor || owner.nonEmpty
            // spec [sir-types.term.match.member]
            if !isMember then
                val rule = "sir-types.term.match.member"
                violation(rule, at, pos, Some(patternType), Some(scrutinee))
            // spec [sir-types.term.match.pattern-arity]
            if names.length != constr.params.length then
                violation("sir-types.term.match.pattern-arity", at, pos)
            // spec [sir-types.term.match.pattern-args]
            if isMember && typeArgs.length == constr.typeParams.length &&
                !Types.equal(patternType, scrutineeType) &&
                !Types.hasUpcast(patternType, scrutineeType)
            then
                val rule = "sir-types.term.match.pattern-args"
                violation(rule, at, pos, Some(patternType), Some(scrutinee))
            // spec [sir-types.term.match.binding]
            val fields = fieldTypes(constr, typeArgs).getOrElse(constr.params.map(_.tp))
            names.zip(fields).foldLeft(at) { case (scope, (name, fieldType)) =>
                scope.bind(name, fieldType)
            }
        }
    }
}
