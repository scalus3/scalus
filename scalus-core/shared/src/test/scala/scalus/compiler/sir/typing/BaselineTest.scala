package scalus.compiler.sir.typing

import org.scalatest.funsuite.AnyFunSuite
import scalus.compiler.sir.SIRPosition
import scalus.compiler.sir.typing.Baseline.Mismatch

/** Section 9.5 of the design: the baseline of known violations. */
class BaselineTest extends AnyFunSuite {

    private val argument = "sir-types.term.apply.argument"
    private val productParams = "sir-types.decl.product-params"

    private def violation(name: String, rule: String): Finding =
        Finding(rule, Verdict.Violation, None, name, SIRPosition.empty, None, None, Nil)

    private def step(name: String, rule: String, category: Category): Finding = {
        val pos = SIRPosition.empty
        Finding(rule, Verdict.ImplicitStep, Some(category), name, pos, None, None, Nil)
    }

    private val baseline = Baseline.parse(
      """# the known violations of a test
        |
        |test.M$.f | sir-types.term.apply.argument | 2 | lower bound [B >: A], open question 2
        |test.D | sir-types.decl.product-params | 1 | a reason with a | in it
        |""".stripMargin
    )

    private val known =
        Seq(
          violation("test.M$.f", argument),
          violation("test.M$.f", argument),
          violation("test.D", productParams)
        )

    test(
      "an entry names a known violation by its name, its rule and its number of findings [sir-types.baseline.key]"
    ) {
        assert(baseline.compare(known).isEmpty)
    }

    test("a violation that the baseline does not list is a difference [sir-types.baseline.new]") {
        val other = baseline.compare(known :+ violation("test.M$.g", argument))
        assert(other.unlisted == Seq(Mismatch("test.M$.g", argument, found = 1, listed = 0)))
        assert(other.stale == Nil)
        val more = baseline.compare(known :+ violation("test.M$.f", argument))
        assert(more.unlisted == Seq(Mismatch("test.M$.f", argument, found = 3, listed = 2)))
    }

    test("an entry that no violation matches is a difference [sir-types.baseline.stale]") {
        val difference = baseline.compare(known.tail)
        assert(difference.stale == Seq(Mismatch("test.M$.f", argument, found = 1, listed = 2)))
        assert(difference.unlisted == Nil)
        assert(baseline.compare(Nil).stale.map(_.name) == Seq("test.M$.f", "test.D"))
    }

    test("an implicit step matches no entry [sir-types.baseline.no-implicit]") {
        val upcast = step("test.M$.f", argument, Category.Upcast)
        val steps = Seq(upcast, upcast)
        val difference = baseline.compare(steps :+ violation("test.D", productParams))
        assert(difference.stale == Seq(Mismatch("test.M$.f", argument, found = 0, listed = 2)))
        assert(difference.unlisted == Nil)
    }

    test("an entry with no reason is rejected [sir-types.baseline.reason]") {
        intercept[IllegalArgumentException](Baseline.parse(s"test.M$$.f | $argument | 1 | "))
        intercept[IllegalArgumentException](Baseline.parse(s"test.M$$.f | $argument | 1"))
    }

    test("a line that is no entry is rejected [sir-types.baseline.file]") {
        intercept[IllegalArgumentException](
          Baseline.parse(s"test.M$$.f | $argument | many | a reason")
        )
        intercept[IllegalArgumentException](
          Baseline.parse(s"test.M$$.f | $argument | 0 | a reason")
        )
        val twice =
            s"test.M$$.f | $argument | 1 | a reason\ntest.M$$.f | $argument | 2 | another reason"
        intercept[IllegalArgumentException](Baseline.parse(twice))
    }

    test(
      "the message of a difference has a baseline line for each violation that is not listed [sir-types.baseline.new]"
    ) {
        val message = baseline.compare(known :+ violation("test.M$.g", argument)).message
        assert(message.contains(s"test.M$$.g | $argument | 1 | "))
    }

    test(
      "a file of flows lists each depth flow and each partial flow by its category [sir-types.test.flows-pinned]"
    ) {
        def flow(category: Category): Finding =
            step("test.M$.f", "sir-types.term.let.value", category)
        val flows = Baseline.parse("test.M$.f | sir-types.term.let.value/depth | 1 | depth flow")
        val listed = Seq(flow(Category.Depth), violation("test.M$.f", argument))
        assert(flows.compare(listed, Baseline.flowKey).isEmpty)
        val partial = flows.compare(Seq(flow(Category.Partial)), Baseline.flowKey)
        val key = "sir-types.term.let.value/partial"
        assert(partial.unlisted == Seq(Mismatch("test.M$.f", key, found = 1, listed = 0)))
        assert(partial.stale.map(_.rule) == Seq("sir-types.term.let.value/depth"))
        assert(flows.compare(Seq(flow(Category.Upcast)), Baseline.flowKey).unlisted == Nil)
        // A review of 2026-12-11: no file pinned a forall move, so a new one passed each test.
        val move = flows.compare(Seq(flow(Category.ForallMove)), Baseline.flowKey).unlisted
        assert(move.map(_.rule) == Seq("sir-types.term.let.value/forall-move"))
    }
}
