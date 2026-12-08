package scalus.compiler.sir.typing

/** The measures of section 9.4 of the design, as text for a corpus test to print. */
object Measures {

    /** One line for each measure of `report`.
      *
      * spec [sir-types.measure.by-rule]
      */
    def lines(report: Report): Seq[String] = {
        val findings = report.findings
        val (violations, steps) = findings.partition(_.verdict == Verdict.Violation)
        val byRule = findings
            .groupBy(f => (f.rule, verdict(f.verdict), f.category.fold("-")(_.label)))
            .toSeq
            .sortBy(_._1)
            .map { case ((rule, verdict, category), group) =>
                s"$rule | $verdict | $category | ${group.length}"
            }
        val depth = steps.filter(_.category.contains(Category.Depth))
        val partial = steps.count(_.category.contains(Category.Partial))
        // spec [sir-types.measure.depth-variance]
        val notCovariant = depth.count(_.paths.flatten.exists {
            case Step.TypeParameter(_, _, covariant) => !covariant
            case _                                   => false
        })
        val throughParameter = depth.count(_.paths.flatten.contains(Step.FunctionParameter))

        val declarations = report.declarations
        // spec [sir-types.measure.variance]
        val parameters = for
            name <- declarations.names
            (covariant, index) <- declarations.covariant(name).zipWithIndex
        yield (s"$name#$index", covariant)
        val invariant = parameters.collect { case (parameter, false) => parameter }
        // spec [sir-types.measure.positivity]
        val notPositive = declarations.names.filterNot(declarations.strictlyPositive)

        Seq(s"findings: ${findings.length}, violations: ${violations.length}") ++ byRule ++ Seq(
          s"depth flows: ${depth.length}, with a parameter that is not covariant: $notCovariant, " +
              s"with a function parameter: $throughParameter",
          s"partial flows: $partial",
          s"declarations: ${declarations.names.length}, type parameters: ${parameters.length}, " +
              s"not covariant: ${invariant.length}${names(invariant)}",
          s"not strictly positive: ${notPositive.length}${names(notPositive)}",
          // spec [sir-types.measure.coverage]
          s"matches: ${report.matches}, with no wildcard case and no case for a constructor: " +
              s"${report.uncoveredMatches}, of them with a scrutinee of a constructor type: " +
              s"${report.uncoveredOnConstructor}",
          // spec [sir-types.measure.trusted-casts]
          s"unsafe casts in a listed module: ${report.trustedCasts}"
        )
    }

    private def names(items: Seq[String]): String =
        if items.isEmpty then "" else items.mkString(" (", ", ", ")")

    private def verdict(verdict: Verdict): String = verdict match
        case Verdict.ImplicitStep => "implicit step"
        case Verdict.Violation    => "violation"
}
