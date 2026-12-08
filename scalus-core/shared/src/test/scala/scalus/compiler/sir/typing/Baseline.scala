package scalus.compiler.sir.typing

/** The known violations of one corpus test: section 9.5 of the design.
  *
  * A baseline is a text. Each line that is not empty and does not start with `#` is one entry:
  *
  * {{{
  * name of the definition or declaration | rule ID | number of findings | reason
  * }}}
  *
  * spec [sir-types.baseline.file] [sir-types.baseline.key] [sir-types.baseline.reason]
  */
final class Baseline private (entries: Vector[Baseline.Entry]) {
    import Baseline.{Difference, Mismatch}

    /** The violations of `findings` that the baseline does not list, and the entries that no
      * violation matches. An implicit step matches no entry.
      *
      * spec [sir-types.baseline.new] [sir-types.baseline.stale] [sir-types.baseline.no-implicit]
      */
    def compare(findings: Seq[Finding]): Difference =
        compare(
          findings,
          finding => Option.when(finding.verdict == Verdict.Violation)(finding.rule)
        )

    /** As the other `compare`, for the findings to which `key` gives the text of the rule column. A
      * file of flows lists each depth flow, partial flow and forall move with the rule column
      * `rule ID/depth`, `rule ID/partial` or `rule ID/forall-move`: see [[flowKey]].
      *
      * spec [sir-types.test.flows-pinned]
      */
    def compare(findings: Seq[Finding], key: Finding => Option[String]): Difference = {
        val found = findings
            .flatMap(finding => key(finding).map(rule => (finding.definition, rule)))
            .groupMapReduce(identity)(_ => 1)(_ + _)
        val listed = entries.map(entry => (entry.name, entry.rule) -> entry.count).toMap
        val unlisted = found.toSeq.sortBy(_._1).collect {
            case ((name, rule), count) if count > listed.getOrElse((name, rule), 0) =>
                Mismatch(name, rule, count, listed.getOrElse((name, rule), 0))
        }
        val stale = entries.flatMap { entry =>
            val count = found.getOrElse((entry.name, entry.rule), 0)
            Option.when(count < entry.count)(Mismatch(entry.name, entry.rule, count, entry.count))
        }
        Difference(unlisted, stale)
    }
}

object Baseline {

    /** The rule column of a depth flow, a partial flow or a forall move in a file of flows, for
      * example `sir-types.term.let.value/depth`. Another finding has none.
      *
      * spec [sir-types.test.flows-pinned]
      */
    def flowKey(finding: Finding): Option[String] =
        finding.category.filter(_.pinned).map(category => s"${finding.rule}/${category.label}")

    private final case class Entry(name: String, rule: String, count: Int, reason: String)

    /** A violation whose number of findings is not the number that the baseline lists. */
    final case class Mismatch(name: String, rule: String, found: Int, listed: Int)

    /** @param unlisted
      *   the violations with more findings than the baseline lists
      * @param stale
      *   the entries with fewer findings than they list
      */
    final case class Difference(unlisted: Seq[Mismatch], stale: Seq[Mismatch]) {
        def isEmpty: Boolean = unlisted.isEmpty && stale.isEmpty

        /** The difference as text: a baseline line with no reason for each violation that is not
          * listed, and the entries that no violation matches.
          */
        def message: String = {
            def line(m: Mismatch): String =
                s"  ${m.name} | ${m.rule} | ${m.found} |    (the baseline lists ${m.listed})"
            (Seq(s"${unlisted.length} findings that the baseline does not list:") ++
                unlisted.map(line) ++
                Seq(s"${stale.length} entries of the baseline that no finding matches:") ++
                stale.map(line)).mkString("\n")
        }
    }

    /** Reads a baseline. A line that is no entry, an entry with no reason and a violation that is
      * listed twice are errors of the file: they throw.
      */
    def parse(text: String): Baseline = {
        val entries = text.linesIterator
            .map(_.trim)
            .filter(line => line.nonEmpty && !line.startsWith("#"))
            .map(entry)
            .toVector
        val keys = entries.map(entry => (entry.name, entry.rule))
        require(
          keys.distinct.length == keys.length,
          s"the baseline lists a violation twice: ${keys.diff(keys.distinct).mkString(", ")}"
        )
        new Baseline(entries)
    }

    private def entry(line: String): Entry = line.split("\\|", 4).map(_.trim) match
        case Array(name, rule, count, reason)
            if name.nonEmpty && rule.nonEmpty && reason.nonEmpty && count.toIntOption.exists(
              _ > 0
            ) =>
            Entry(name, rule, count.toInt, reason)
        case _ =>
            throw IllegalArgumentException(
              s"not a baseline entry `name | rule | number of findings | reason`: $line"
            )
}
