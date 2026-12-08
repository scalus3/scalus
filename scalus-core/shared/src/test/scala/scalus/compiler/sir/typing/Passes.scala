package scalus.compiler.sir.typing

import scalus.compiler.Options
import scalus.compiler.sir.lowering.UplcPipeline
import scalus.compiler.sir.lowering.simple.BaseSimpleLowering
import scalus.compiler.sir.{Module, SIR}

/** The SIR passes, for the tests that no pass adds a violation.
  *
  * spec [sir-types.test.after-pass]
  */
object Passes {

    /** A SIR pass with its name. */
    type Pass = (String, SIR => SIR)

    /** The SIR passes that a simple backend runs in `lower`, each name with the prefix `lower: `.
      * `lower` runs `MutualRecursionElimination` again, for a backend that a caller constructs
      * directly, so a name with no prefix is not one pass.
      *
      * spec [sir-types.test.pipeline-list] [sir-types.test.pass-has-work]
      */
    val lowered: Seq[Pass] =
        BaseSimpleLowering.sirPasses.map((name, pass) => s"lower: $name" -> pass)

    /** The SIR passes of `UplcPipeline.run`, in its order, with each pass that an option can turn
      * off turned on, then the SIR passes that a simple backend runs in `lower`.
      *
      * spec [sir-types.test.pipeline-list]
      */
    val pipeline: Seq[Pass] = UplcPipeline.sirPasses(
      Options.default.copy(removeTraces = true, optimizeUplc = true),
      optimizeBooleans = true
    ) ++ lowered

    /** The runs of passes from a linked term: the whole pipeline, and the passes of `lower` alone,
      * as a backend that a caller constructs directly runs them.
      *
      * spec [sir-types.test.pipeline-list]
      */
    val runs: Seq[Seq[Pass]] = Seq(pipeline, lowered)

    /** The report of `modules`, which [[linkerAdded]] and [[body]] compare a linked term with. A
      * test that checks many programs of the same modules computes it once.
      *
      * The linker makes a `let` of each definition, so the rule that reports a value of a
      * definition with another type is `[sir-types.term.let.value]` in the linked term and
      * `[sir-types.module.definition]` in the module. The report reads the second as the first.
      */
    def moduleReport(modules: Seq[Module]): Report = {
        val fromModules = TypeChecker.checkModules(modules, Nil)
        val asLets = fromModules.findings.map { finding =>
            if finding.rule == "sir-types.module.definition" then
                finding.copy(rule = "sir-types.term.let.value")
            else finding
        }
        fromModules.copy(findings = asLets)
    }

    /** The violations and the flows inside the linked definitions of `linked` that the modules it
      * was linked from do not have: the ones that the linker made. See [[Report.gatedNotIn]].
      *
      * The body of `linked`, with the definition name `name`, is no output of the linker: the
      * plugin makes it where the program is compiled, and no module has it. For a validator that
      * extends a `Validator` trait the plugin leaves the module of the object empty, so all the
      * code of the validator is in the body. [[body]] gives its findings, and the findings of each
      * declaration that the modules do not have.
      *
      * spec [sir-types.test.after-pass]
      *
      * @param modules
      *   the modules of each definition that the linker can put into `linked`
      * @param fromModules
      *   the [[moduleReport]] of `modules`
      */
    def linkerAdded(
        name: String,
        linked: SIR,
        modules: Seq[Module],
        fromModules: Report
    ): Seq[Finding] =
        TypeChecker
            .checkTerm(name, linked, modules)
            .gatedNotIn(fromModules)
            .filter(finding => finding.definition != name && !finding.isDeclaration)

    def linkerAdded(name: String, linked: SIR, modules: Seq[Module]): Seq[Finding] =
        linkerAdded(name, linked, modules, moduleReport(modules))

    /** The violations, the depth flows, the partial flows and the forall moves of the body of the
      * linked term `linked`: the part outside each linked definition, with the definition name
      * `name`. Also each violation of a declaration that `fromModules` does not have. A finding of
      * a declaration has the name of the declaration, not `name`.
      *
      * spec [sir-types.test.program-body]
      *
      * @param fromModules
      *   the [[moduleReport]] of `modules`
      */
    def body(name: String, linked: SIR, modules: Seq[Module], fromModules: Report): Seq[Finding] = {
        val report = TypeChecker.checkTerm(name, linked, modules)
        val inBody = report.findings.filter { finding =>
            finding.definition == name && (finding.verdict == Verdict.Violation ||
                Baseline.flowKey(finding).nonEmpty)
        }
        inBody ++ report.gatedNotIn(fromModules).filter(_.isDeclaration)
    }

    def body(name: String, linked: SIR, modules: Seq[Module]): Seq[Finding] =
        body(name, linked, modules, moduleReport(modules))

    /** The name of each pass of `passes` that changes its input, when `passes` run in order from
      * `linked`. A pass with no work in any program of a test cannot fail that test.
      *
      * spec [sir-types.test.pass-has-work]
      */
    def withWork(linked: SIR, passes: Seq[Pass]): Seq[String] = {
        val terms = passes.scanLeft(linked) { case (term, (_, transform)) => transform(term) }
        for ((pass, _), (before, after)) <- passes.zip(terms.zip(terms.tail)) if before != after
        yield pass
    }

    /** The name of each pass that changes its input in one of the [[runs]] from `linked`. */
    def withWork(linked: SIR): Seq[String] = runs.flatMap(withWork(linked, _)).distinct

    /** Runs `passes` in order from the linked term `linked`, each pass on the output of the pass
      * before it, and checks the term after each pass. Gives the name of each pass whose output has
      * a violation, a depth flow, a partial flow or a forall move that its input does not have,
      * with them.
      *
      * spec [sir-types.test.pass-adds-none]
      *
      * @param name
      *   the definition name of each finding outside a linked definition
      * @param definitions
      *   the given modules: an external variable can name each of their definitions
      */
    def added(
        name: String,
        linked: SIR,
        definitions: Seq[Module],
        passes: Seq[Pass]
    ): Seq[(String, Seq[Finding])] = {
        val terms = passes.scanLeft(linked) { case (term, (_, transform)) => transform(term) }
        val reports = terms.map(TypeChecker.checkTerm(name, _, definitions))
        for
            ((pass, _), (before, after)) <- passes.zip(reports.zip(reports.tail))
            findings = after.gatedNotIn(before)
            if findings.nonEmpty
        yield pass -> findings
    }

    /** [[added]] for each of the [[runs]] from `linked`. */
    def added(name: String, linked: SIR, definitions: Seq[Module]): Seq[(String, Seq[Finding])] =
        runs.flatMap(added(name, linked, definitions, _))

    /** One line for each finding of the body of `linked` that `inBody` keeps, each finding that the
      * linker adds and each finding that a pass adds: the message of a test that fails.
      *
      * spec [sir-types.test.pass-adds-none] [sir-types.test.program-body]
      *
      * @param fromModules
      *   the [[moduleReport]] of `modules`
      * @param definitions
      *   the given modules of [[added]]
      */
    def describeAdded(
        name: String,
        linked: SIR,
        modules: Seq[Module],
        fromModules: Report,
        definitions: Seq[Module],
        inBody: Finding => Boolean
    ): Seq[String] = {
        val bodyLines = body(name, linked, modules, fromModules)
            .filter(inBody)
            .map(f => s"the body: ${f.rule} at ${f.pos.showSingle}")
        val linkerLines = linkerAdded(name, linked, modules, fromModules)
            .map(f => s"the linker: ${f.rule} in ${f.definition} at ${f.pos.showSingle}")
        val passLines = for
            (pass, findings) <- added(name, linked, definitions)
            f <- findings
        yield s"$pass: ${f.rule} in ${f.definition} at ${f.pos.showSingle}"
        bodyLines ++ linkerLines ++ passLines
    }
}
