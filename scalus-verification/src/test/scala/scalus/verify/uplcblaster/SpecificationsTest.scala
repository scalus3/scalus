package scalus.verify.uplcblaster

import org.scalatest.funsuite.AnyFunSuite
import scalus.*
import scalus.cardano.onchain.plutus.prelude.{fail as failWith, require, List as PList, Spec}
import scalus.cardano.onchain.plutus.prelude.Spec.ensuring
import scalus.compiler.Compile
import scalus.compiler.sir.SIRType
import scalus.uplc.builtin.ByteString
import scalus.verify.*

import scala.util.chaining.*

/** Functions that state their contracts in their bodies, and callers of one of them. */
@Compile
object SpecifiedExamples {

    def clamp(x: BigInt, lo: BigInt, hi: BigInt): BigInt = {
        Spec.expects(lo <= hi)
        if x < lo then lo else if x > hi then hi else x
    }.ensuring(r => lo <= r && r <= hi)

    def increment(x: BigInt): BigInt = (x + BigInt(1)).ensuring(r => r > x)

    /** A postcondition that does not hold. */
    def wrong(x: BigInt): BigInt = (x + BigInt(1)).ensuring(r => r < x)

    def plain(x: BigInt): BigInt = x + BigInt(1)

    def violates(x: BigInt): BigInt = clamp(x, BigInt(10), BigInt(0))

    def guarded(x: BigInt, lo: BigInt, hi: BigInt): BigInt =
        if lo <= hi then clamp(x, lo, hi) else lo

    /** The distance between two bounds given in order. Where it calls itself, it passes them the
      * other way round, exactly where they are in order.
      */
    def span(lo: BigInt, hi: BigInt): BigInt = {
        Spec.expects(lo <= hi)
        if lo < hi then span(hi, lo) else hi - lo
    }

    /** The same, exchanging them only where they are not in order. */
    def spanOrdered(lo: BigInt, hi: BigInt): BigInt = {
        Spec.expects(lo <= hi)
        if hi < lo then spanOrdered(hi, lo) else hi - lo
    }

    /** A caller that hands the precondition on to its own callers. */
    def passes(x: BigInt, lo: BigInt, hi: BigInt): BigInt = {
        Spec.expects(lo <= hi)
        clamp(x, lo, hi)
    }

    /** A function whose specification, not its code, calls `clamp`. */
    def mentions(x: BigInt): BigInt = {
        Spec.ensures(clamp(x, BigInt(10), BigInt(0)) == BigInt(10))
        x
    }

    /** Every clause at the head of the body, with the postcondition on its last expression. */
    def clampAtHead(x: BigInt, lo: BigInt, hi: BigInt): BigInt = {
        Spec.expects(lo <= hi)
        (if x < lo then lo else if x > hi then hi else x) .ensuring(r => lo <= r && r <= hi)
    }

    /** Every element of a list is positive where it returns: it walks the list to its end, which a
      * symbolic run reaches only on lists of a bounded length.
      */
    def positives(xs: PList[BigInt]): Unit = {
        Spec.ensures(xs.forall(x => x > BigInt(0)))
        require(xs.forall(x => x > BigInt(0)))
    }

    /** A check returns nothing: it states what holds of its parameters where it returns. */
    def checked(x: BigInt, limit: BigInt): Unit = {
        Spec.ensures(x <= limit)
        require(x <= limit)
    }

    /** It returns at the limit, where the stated condition does not hold. */
    def checkedWrongly(x: BigInt, limit: BigInt): Unit = {
        Spec.ensures(x < limit)
        require(x <= limit)
    }

    /** A clause in one branch. */
    def branch(x: BigInt): BigInt =
        if x > BigInt(0) then (x + BigInt(1)).ensuring(r => r > BigInt(1)) else x

    def branchWrongly(x: BigInt): BigInt =
        if x > BigInt(0) then (x + BigInt(1)).ensuring(r => r > BigInt(2)) else x

    /** Two clauses: what holds of the parameters where it returns, and what holds of its result. */
    def bounded(x: BigInt, limit: BigInt): BigInt = {
        Spec.ensures(x <= limit)
        require(x <= limit)
        (x + BigInt(1)).ensuring(r => r <= limit + BigInt(1))
    }

    /** The second of its clauses does not hold at the limit. */
    def boundedWrongly(x: BigInt, limit: BigInt): BigInt = {
        Spec.ensures(x <= limit)
        require(x <= limit)
        (x + BigInt(1)).ensuring(r => r <= limit)
    }

    /** The head of a list, stated where it returns: where the list is not empty. */
    def headOf(xs: PList[BigInt]): BigInt = {
        Spec.returnsWhen(!xs.isEmpty)
        xs.head
    }

    /** It does not return where it says it does: of the empty list it fails. */
    def headOfWrongly(xs: PList[BigInt]): BigInt = {
        Spec.returnsWhen(true)
        xs.head
    }

    /** A lookup that fails where nothing is found, with its contract around its loop, inline as
      * `TxInfo.findInputOrFail` is.
      */
    inline def firstPositive(xs: PList[BigInt]): BigInt = {
        Spec.returnsWhen(xs.exists(_ > BigInt(0)))
        def go(ys: PList[BigInt]): BigInt = ys match
            case PList.Nil             => failWith("no positive element")
            case PList.Cons(y, others) => if y > BigInt(0) then y else go(others)
        go(xs)
    }.ensuring(found => found > BigInt(0))

    /** A caller of the lookup: the lookup's contract is its loop's, and no guarantee of this. */
    def afterFirstPositive(xs: PList[BigInt]): BigInt = firstPositive(xs) + BigInt(1)

    /** The one positive element, with its contract around its walk: the code under its clauses is a
      * call of the library's `findUniqueOrElse`, which loops, as
      * `TxInfo.findContinuingOutputOrFail`'s code is.
      */
    inline def onlyPositive(xs: PList[BigInt]): BigInt = {
        Spec.returnsWhen(xs.count(_ > BigInt(0)) == BigInt(1))
        xs.findUniqueOrFail(_ > BigInt(0), "not exactly one positive element")
    }.ensuring(found => found > BigInt(0))

    /** A caller of it: its contract is its walk's, and no guarantee of this. */
    def afterOnlyPositive(xs: PList[BigInt]): BigInt = onlyPositive(xs) + BigInt(1)

    /** Clauses around a call of a function that does not loop: no walk's contract. */
    inline def incremented(x: BigInt): BigInt = {
        Spec.ensures(x > BigInt(0))
        plain(x)
    }.ensuring(r => r > x)

    /** A caller of it: `incremented`'s clauses are guarantees of this, as a handler's are. */
    def afterIncremented(x: BigInt): BigInt = incremented(x) + BigInt(1)

    /** The one positive element, after a check the call does not read: the code under the clauses
      * is no walk, so they are guarantees of the code it is inlined into.
      */
    inline def checkedOnlyPositive(xs: PList[BigInt]): BigInt = {
        require(xs.nonEmpty, "no element")
        xs.findUniqueOrFail(_ > BigInt(0), "not exactly one positive element")
    }.ensuring(found => found > BigInt(0))

    def afterCheckedOnlyPositive(xs: PList[BigInt]): BigInt =
        checkedOnlyPositive(xs) + BigInt(1)

    /** A clause the function writes in its own code, around a call of the library that loops: a
      * guarantee of the function, which no inlining put there.
      */
    def sumOfSquaresPlusOne(xs: PList[BigInt]): BigInt = {
        val total = xs
            .foldLeft(BigInt(0))((acc, x) => acc + x * x)
            .ensuring(t => t >= BigInt(0))
        total + BigInt(1)
    }

    /** A clause the function writes in an argument of an inline call, around a call of the library
      * that loops: the argument is the function's code, so the clause is its own.
      */
    def requiredSumOfSquares(xs: PList[BigInt]): Unit =
        require(
          xs.foldLeft(BigInt(0))((acc, x) => acc + x * x).ensuring(t => t >= BigInt(0)) >=
              BigInt(0),
          "negative"
        )

    /** A local function whose own contract is around a call of the library that loops: the contract
      * is the local function's, as a function value's.
      */
    def withLocalSumOfSquares(xs: PList[BigInt]): BigInt = {
        def sumOfSquares(ys: PList[BigInt]): BigInt =
            ys.foldLeft(BigInt(0))((acc, y) => acc + y * y).ensuring(t => t >= BigInt(0))
        sumOfSquares(xs) + BigInt(1)
    }

    /** Calls itself only in its clause, which is no part of its code: no loop. */
    def settled(x: BigInt): BigInt =
        (x + BigInt(0)).ensuring(r => r == x || settled(r) == r)

    /** Calls itself: a loop. */
    def countDown(n: BigInt): BigInt =
        if n <= BigInt(0) then BigInt(0) else countDown(n - BigInt(1))

    /** Call each other: both loop. */
    def isEven(n: BigInt): Boolean = if n == BigInt(0) then true else isOdd(n - BigInt(1))

    def isOdd(n: BigInt): Boolean = if n == BigInt(0) then false else isEven(n - BigInt(1))

    /** Its precondition is written after another statement, where it is part of no contract. */
    def expectsLate(x: BigInt, limit: BigInt): BigInt = {
        val doubled = x + x
        Spec.expects(doubled <= limit)
        doubled
    }
}

/** An entry point that calls an `inline` handler, as a validator's `validate` calls `spend`. */
@Compile
trait SpecifiedEntry {
    inline def entry(x: BigInt): Unit = if x > BigInt(100) then handle(x - BigInt(100)) else ()
    inline def handle(x: BigInt): Unit
}

@Compile
object SpecifiedHandler extends SpecifiedEntry {
    inline override def handle(x: BigInt): Unit = {
        Spec.ensures(x >= BigInt(5))
        require(x >= BigInt(5))
    }
}

/** Contracts written in a function's body with `Spec`, read from its SIR by
  * [[FunctionContract.inSource]].
  */
class SpecificationsTest extends AnyFunSuite with LeanProofsSuite {
    import proofs.*

    /** The functions here state clauses for the tests of reading specifications, which prove some
      * of them and refute others, on purpose.
      */
    override protected def checksSpecifications: Boolean = false

    private val clamp = FunctionDef(SpecifiedExamples.clamp)
    private val positives = FunctionDef(SpecifiedExamples.positives)
    private val increment = FunctionDef(SpecifiedExamples.increment)
    private val wrong = FunctionDef(SpecifiedExamples.wrong)
    private val plain = FunctionDef(SpecifiedExamples.plain)
    private val violates = FunctionDef(SpecifiedExamples.violates)
    private val guarded = FunctionDef(SpecifiedExamples.guarded)
    private val passes = FunctionDef(SpecifiedExamples.passes)
    private val span = FunctionDef(SpecifiedExamples.span)
    private val spanOrdered = FunctionDef(SpecifiedExamples.spanOrdered)
    private val clampAtHead = FunctionDef(SpecifiedExamples.clampAtHead)
    private val mentions = FunctionDef(SpecifiedExamples.mentions)
    private val checked = FunctionDef(SpecifiedExamples.checked)
    private val checkedWrongly = FunctionDef(SpecifiedExamples.checkedWrongly)
    private val branch = FunctionDef(SpecifiedExamples.branch)
    private val branchWrongly = FunctionDef(SpecifiedExamples.branchWrongly)
    private val bounded = FunctionDef(SpecifiedExamples.bounded)
    private val boundedWrongly = FunctionDef(SpecifiedExamples.boundedWrongly)
    private val expectsLate = FunctionDef(SpecifiedExamples.expectsLate)
    private val entry = FunctionDef.named("entry", (x: BigInt) => SpecifiedHandler.entry(x))
    private val headOf = FunctionDef(SpecifiedExamples.headOf)
    private val headOfWrongly = FunctionDef(SpecifiedExamples.headOfWrongly)
    private val afterFirstPositive = FunctionDef(SpecifiedExamples.afterFirstPositive)
    private val firstPositive = FunctionDef.named(
      "first_positive",
      (xs: PList[BigInt]) => SpecifiedExamples.firstPositive(xs)
    )

    private val afterOnlyPositive = FunctionDef(SpecifiedExamples.afterOnlyPositive)
    private val onlyPositive = FunctionDef.named(
      "only_positive",
      (xs: PList[BigInt]) => SpecifiedExamples.onlyPositive(xs)
    )
    private val afterIncremented = FunctionDef(SpecifiedExamples.afterIncremented)
    private val afterCheckedOnlyPositive = FunctionDef(SpecifiedExamples.afterCheckedOnlyPositive)
    private val sumOfSquaresPlusOne = FunctionDef(SpecifiedExamples.sumOfSquaresPlusOne)
    private val requiredSumOfSquares = FunctionDef(SpecifiedExamples.requiredSumOfSquares)
    private val withLocalSumOfSquares = FunctionDef(SpecifiedExamples.withLocalSumOfSquares)

    /** The definitions that loop, of those linked around a function's code. */
    private def loopsAround(function: FunctionDef[?, ?]): Set[String] =
        Specifications
            .loopingAround(scalus.compiler.sir.linking.Wrappers.of(function(Representation.Sir))._1)
            .keySet
            .map(_.split('.').last)

    private def inSource[A, R](function: FunctionDef[A, R]): FunctionContract[A, R] =
        FunctionContract.inSource(function).getOrElse(fail(s"${function.name} states no contract"))

    test("a function's contract is read from its body") {
        val contract = inSource(clamp)
        assert(contract.function == clamp.ref)
        assert(contract.variables.map(_.tp) == List.fill(3)(SIRType.Integer))
        assert(contract.expects.isInstanceOf[Prop.Bool])
        contract.guarantees match
            case List(Prop.Call(function, _, result, false, Prop.Bool(_))) =>
                assert(function == clamp.ref && result.tp == SIRType.Integer)
            case other => fail(s"expected a partial call with a test, got $other")
        // A postcondition alone, a precondition alone, and neither.
        assert(inSource(increment).guarantees.head.isInstanceOf[Prop.Call[?, ?]])
        assert(inSource(passes).guarantees == List(inSource(passes).guarantees.head))
        assert(inSource(passes).guarantees.head.isInstanceOf[Prop.Bool])
        assert(FunctionContract.inSource(plain).isEmpty)
        // The clauses at the head of the body are the same contract.
        val atHead = inSource(clampAtHead)
        assert(atHead.variables.map(_.tp) == contract.variables.map(_.tp))
        assert(atHead.guarantees.size == 1 && atHead.guarantees.head.isInstanceOf[Prop.Call[?, ?]])
        // `Spec.ensures` is a guarantee of the parameters, where the function returns.
        inSource(checked).guarantees match
            case List(Prop.Call(function, _, _, false, Prop.Bool(_))) =>
                assert(function == checked.ref)
            case other => fail(s"expected a partial call with a test, got $other")
        // A clause further inside is no part of the contract.
        assert(FunctionContract.inSource(branch).isEmpty)
    }

    test("a function states where it returns, which its contract guarantees") {
        // `returnsWhen(c)` is `c ==>: succeeds(f, parameters)`, as `FunctionContract.returnsWhen`
        // states it.
        inSource(headOf).guarantees match
            case List(Prop.Implies(Prop.Bool(_), Prop.Call(function, _, _, true, Prop.Bool(_)))) =>
                assert(function == headOf.ref)
            case other => fail(s"expected a condition and a total call, got $other")
        assert(inSource(headOf).clauses.map(_.kind) == List(Clause.Kind.ReturnsWhen))
        proven(inSource(headOf).prop, 80, headOf)
        // negative control: of the empty list it fails
        refuted(inSource(headOfWrongly).prop, 80, headOfWrongly)
    }

    test(
      "a contract stated around a loop is the loop's, no guarantee of the code it is inlined in"
    ) {
        // `firstPositive` is inline: in its caller's code, its clauses are around its loop. They
        // are the lookup's contract, and the caller states none, as of a function it calls.
        val verifier = Verifier.empty
        verifier.addFunction(afterFirstPositive)
        assert(verifier.specifications.isEmpty, verifier.specifications.map(_.describe))
        assert(verifier.guarantees(afterFirstPositive.ref).statements.isEmpty)
        // Of the lookup itself, they are its own contract.
        val contract = inSource(firstPositive)
        assert(
          contract.clauses.map(_.kind).toSet == Set(Clause.Kind.ReturnsWhen, Clause.Kind.Ensuring),
          contract.clauses
        )
        verifier.addFunction(firstPositive)
        assert(
          verifier.specifications.map(_.clause).toSet == contract.clauses.toSet,
          verifier.specifications.map(_.describe)
        )
        // An inline handler's clauses, which are around no loop, are still its entry's guarantees.
        val handled = Verifier.empty
        handled.addFunction(entry)
        assert(handled.specifications.nonEmpty)
    }

    test(
      "a contract stated around a call of a definition that loops is the call's, no guarantee of " +
          "the code it is inlined in"
    ) {
        // `onlyPositive` is inline, and its code is a call of the library's `findUniqueOrElse`,
        // which loops: in its caller's code, its clauses are around that call. They are the call's
        // contract, as those around a loop are, and the caller states none.
        val verifier = Verifier.empty
        verifier.addFunction(afterOnlyPositive)
        assert(verifier.specifications.isEmpty, verifier.specifications.map(_.describe))
        assert(verifier.guarantees(afterOnlyPositive.ref).statements.isEmpty)
        // Of the function itself, they are its own contract.
        val contract = inSource(onlyPositive)
        assert(
          contract.clauses.map(_.kind).toSet == Set(Clause.Kind.ReturnsWhen, Clause.Kind.Ensuring),
          contract.clauses
        )
        verifier.addFunction(onlyPositive)
        assert(
          verifier.specifications.map(_.clause).toSet == contract.clauses.toSet,
          verifier.specifications.map(_.describe)
        )
        // Clauses around a call of a definition that does not loop are no walk's contract: they
        // are the guarantees of the code they are inlined in, as a handler's are.
        val around = Verifier.empty
        around.addFunction(afterIncremented)
        assert(
          around.specifications.map(_.clause.kind).toSet ==
              Set(Clause.Kind.Ensures, Clause.Kind.Ensuring),
          around.specifications.map(_.describe)
        )
    }

    test("a clause a function writes around a walk is its guarantee, not the walk's contract") {
        // Only an inline function's clauses are a walk's contract: the plugin records the inline
        // calls a clause was inlined through, and these were inlined through none, in the code
        // and in an argument of `require`, which is the caller's code.
        for function <- List(sumOfSquaresPlusOne, requiredSumOfSquares) do
            val verifier = Verifier.empty
            verifier.addFunction(function)
            assert(
              verifier.specifications.map(_.clause.kind) == List(Clause.Kind.Ensuring),
              (function.name, verifier.specifications.map(_.describe))
            )
            assert(verifier.guarantees(function.ref).statements.nonEmpty, function.name)
    }

    test("clauses around code that does more than call a walk are guarantees of their caller") {
        // The check before the call is no argument of it: the code is no walk.
        val verifier = Verifier.empty
        verifier.addFunction(afterCheckedOnlyPositive)
        assert(
          verifier.specifications.map(_.clause.kind) == List(Clause.Kind.Ensuring),
          verifier.specifications.map(_.describe)
        )
    }

    test("a function value's own contract around a walk is its own, and so is not dropped") {
        // A local function's `ensuring` around its call of `foldLeft` is the local function's
        // contract, not a walk's: the verifier lists it, and says it is inside a function value.
        val verifier = Verifier.empty
        verifier.addFunction(withLocalSumOfSquares)
        assert(
          verifier.specifications.map(_.clause.kind) == List(Clause.Kind.Ensuring),
          verifier.specifications.map(_.describe)
        )
        assert(
          verifier.guarantees(withLocalSumOfSquares.ref).unsupported.nonEmpty,
          "the clause is inside a function value"
        )
    }

    test("a definition loops by its code, not by its clauses") {
        assert(!loopsAround(FunctionDef(SpecifiedExamples.settled)).contains("settled"))
        assert(loopsAround(FunctionDef(SpecifiedExamples.countDown)).contains("countDown"))
        val parity = loopsAround(FunctionDef(SpecifiedExamples.isEven))
        assert(Set("isEven", "isOdd").subsetOf(parity), parity)
    }

    test("a contract read from the body is proved about the compiled function") {
        proven(inSource(clamp).prop, 120, clamp)
        proven(inSource(clamp).returnsWhen((x, lo, hi) => true).prop, 120, clamp)
        proven(inSource(increment).prop, 60, increment)
        // negative control: a postcondition that does not hold
        refuted(inSource(wrong).prop, 60, wrong)
        proven(inSource(clampAtHead).prop, 120, clampAtHead)
        proven(inSource(checked).prop, 80, checked)
        // negative control: it returns at the limit
        refuted(inSource(checkedWrongly).prop, 80, checkedWrongly)
    }

    test("the guarantees of a function of a list are of the lists that meet limits") {
        val verifier = Verifier.empty
        verifier.addFunction(positives)
        val parameter = Props.limitedData[PList[BigInt]](xs => xs.length <= 2)
        val List(limited) = verifier.guarantees(positives.ref, parameter).statements
        // Its variable is a forAllDataLimited one: over the lists' Data encodings, with the limits.
        limited.prop match
            case Prop.Forall(variable, _) =>
                assert(DataEncoding.encoded(variable.tp).isDefined, variable.tp.show)
                assert(DataEncoding.limits(variable.tp).all.nonEmpty, variable.tp.show)
            case other => fail(s"expected a forAll, got $other")
        // Without limits, a forAllData variable, which is one of the lists, as without a
        // parameter.
        val unlimited = Verifier.empty.tap(_.addFunction(positives))
        unlimited.guarantees(positives.ref, Props.unlimitedData[PList[BigInt]]).statements match
            case List(statement) =>
                statement.prop match
                    case Prop.Forall(variable, _) =>
                        assert(DataEncoding.encoded(variable.tp).isEmpty, variable.tp.show)
                    case other => fail(s"expected a forAll, got $other")
                val plain = Verifier.empty.tap(_.addFunction(positives))
                assert(
                  plain.guarantees(positives.ref).statements.map(_.prop) == List(statement.prop)
                )
            case other => fail(s"expected one guarantee, got $other")
        // Limits of another type than the parameter's are refused.
        assertThrows[IllegalArgumentException](
          Verifier.empty
              .tap(_.addFunction(positives))
              .guarantees(positives.ref, Props.limitedData[PList[ByteString]](_.length <= 2))
        )
        // Lean proves it: each run checks the limits first, and walks two elements at most.
        requireLean()
        val proved = verifier.verify(limited, UplcBlaster(Budget.Auto, lean))
        assert(proved.isInstanceOf[VerificationResult.Proven], proved)
    }

    /** `statement` taken as proved, as a theorem imported is: the record of clauses has a proof of
      * it, of no tactic.
      */
    private def provedAs(verifier: Verifier, statement: Statement): Unit =
        verifier.addTheorem(
          new Theorem(statement, Proof(new ProofArtifact { def kind = ProofKind.Blaster }))
        )

    private def onlyStatus(verifier: Verifier, kind: Clause.Kind): ClauseStatus =
        verifier.specifications.filter(_.clause.kind == kind).map(_.status) match
            case List(status) => status
            case other        => fail(s"expected one clause of kind $kind, got $other")

    test("the statements over a named set of values are named after it, beside the plain ones") {
        val verifier = Verifier.empty
        verifier.addFunction(positives)
        val owner = positives.ref.displayName
        val List(everyList) =
            verifier.guarantees(positives.ref, Props.unlimitedData[PList[BigInt]]).statements
        val few = Props.limitedData[PList[BigInt]](xs => xs.length <= 2).named("few")
        val List(ofFew) = verifier.guarantees(positives.ref, few).statements
        assert(everyList.name == s"$owner/ensures#1")
        assert(ofFew.name == s"$owner[few]/ensures#1")
        onlyStatus(verifier, Clause.Kind.Ensures) match
            case ClauseStatus.Unchecked(candidates, _) =>
                assert(candidates.toSet == Set(everyList.name, ofFew.name), candidates)
            case other => fail(s"expected an unchecked clause, got $other")
    }

    test("a clause is checked by its proof of every value before one within limits") {
        // Named so that the limited statement's name comes first: the names say nothing of which
        // proof is stronger.
        val verifier = Verifier.empty
        verifier.addFunction(positives)
        val few = Props.limitedData[PList[BigInt]](xs => xs.length <= 2).named("a_few")
        val List(ofFew) = verifier.guarantees(positives.ref, few).statements
        val every = Props.unlimitedData[PList[BigInt]].named("every")
        val List(everyList) = verifier.guarantees(positives.ref, every).statements
        assert(ofFew.name < everyList.name)
        provedAs(verifier, ofFew)
        onlyStatus(verifier, Clause.Kind.Ensures) match
            case ClauseStatus.Checked(List(by), _, _, within) =>
                assert(by == ofFew.name && within.nonEmpty, within)
            case other => fail(s"expected a clause checked within limits, got $other")
        provedAs(verifier, everyList)
        onlyStatus(verifier, Clause.Kind.Ensures) match
            case ClauseStatus.Checked(List(by), _, _, within) =>
                assert(by == everyList.name && within.isEmpty, within)
            case other => fail(s"expected a clause checked of every value, got $other")
    }

    test("a function's statements over one set of values twice are refused, and named are not") {
        val verifier = Verifier.empty
        verifier.addFunction(positives)
        val first = verifier.guarantees(positives.ref)
        val error = intercept[IllegalArgumentException](
          verifier.guarantees(positives.ref, Props.unlimitedData[PList[BigInt]])
        )
        assert(error.getMessage.contains("LimitedData.named"), error.getMessage)
        val again = Props.unlimitedData[PList[BigInt]].named("again")
        assert(verifier.guarantees(positives.ref, again).statements.size == first.statements.size)
    }

    test("the name of a set of values is ASCII letters, digits and _") {
        val values = Props.unlimitedData[PList[BigInt]]
        assert(values.named("few_inputs_2").name.contains("few_inputs_2"))
        for name <- List("", "a]/b", "x#1", "über") do
            assertThrows[IllegalArgumentException](values.named(name))
    }

    test("a call's obligation over two sets of values is met by either, and open where one is") {
        // violates calls clamp(x, 10, 0): these statements are not proved, but taken as proved,
        // to see what the record of clauses makes of them.
        def stated(): (Verifier, Statement, Statement) = {
            val verifier = Verifier.empty
            verifier.addFunction(clamp)
            verifier.addFunction(violates)
            verifier.contract("clamp_in_range", inSource(clamp))
            val List(every) =
                verifier.obligations(violates.ref, Props.unlimitedData[BigInt]).statements
            val again = Props.unlimitedData[BigInt].named("again")
            val List(ofAgain) = verifier.obligations(violates.ref, again).statements
            (verifier, every, ofAgain)
        }
        val (neither, _, _) = stated()
        assert(onlyStatus(neither, Clause.Kind.Expects).isInstanceOf[ClauseStatus.Unchecked])
        val (oneProved, _, ofAgain) = stated()
        provedAs(oneProved, ofAgain)
        onlyStatus(oneProved, Clause.Kind.Expects) match
            case ClauseStatus.Checked(List(by), _, _, _) => assert(by == ofAgain.name)
            case other => fail(s"expected the clause checked, got $other")
        val (oneOpen, every, _) = stated()
        oneOpen.open(every, "Lean does not finish it")
        assert(
          onlyStatus(oneOpen, Clause.Kind.Expects) ==
              ClauseStatus.Open(every.name, "Lean does not finish it")
        )
    }

    test("a clause anywhere on a path states what holds where the function returns through it") {
        requireLean()
        def stated(function: FunctionDef[?, ?]): (Verifier, Statement) = {
            val verifier = Verifier.empty
            verifier.addFunction(function)
            verifier.guarantees(function.ref) match
                case StatedGuarantees(List(statement), Nil, Some(together)) =>
                    // one clause is all of them
                    assert(together eq statement)
                    verifier -> statement
                case other => fail(s"expected one guarantee of ${function.name}, got $other")
        }
        def prove(function: FunctionDef[?, ?]): VerificationResult = {
            val (verifier, statement) = stated(function)
            verifier.verify(statement, UplcBlaster(Budget.LeanSteps(120), lean))
        }
        // in a branch
        val (_, inBranch) = stated(branch)
        assert(inBranch.name == "branch/ensures#1")
        inBranch.origin match
            case Origin.Guarantee(function, line) => assert(function == branch.ref && line > 0)
            case other => fail(s"expected a guarantee's origin, got $other")
        assert(prove(branch).isInstanceOf[VerificationResult.Proven])
        assert(prove(branchWrongly).isInstanceOf[VerificationResult.Refuted])
        // at the head of a function
        assert(prove(checked).isInstanceOf[VerificationResult.Proven])
        assert(prove(checkedWrongly).isInstanceOf[VerificationResult.Refuted])
        // in the code of an inline handler, inside the entry point that calls it
        assert(prove(entry).isInstanceOf[VerificationResult.Proven])
        // a function without clauses states nothing
        val none = Verifier.empty
        none.addFunction(plain)
        assert(none.guarantees(plain.ref) == StatedGuarantees(Nil, Nil, None))
    }

    test("a precondition that is not at the start of a body is reported") {
        // It is erased from the script like every clause, and the contract that is read from
        // the source does not have it: no caller would owe it, and nothing would check it.
        assert(FunctionContract.inSource(expectsLate).isEmpty)
        val verifier = Verifier.empty
        verifier.addFunction(expectsLate)
        val stated = verifier.guarantees(expectsLate.ref)
        assert(stated.statements.isEmpty)
        stated.unsupported match
            case List(reason) =>
                assert(reason.startsWith("the precondition of "), reason)
                assert(reason.contains("is not at the start of the body"), reason)
            case other => fail(s"expected the precondition to be reported, got $other")
        // One that the body starts with is the contract's, and is not reported.
        val atStart = Verifier.empty
        atStart.addFunction(clamp)
        assert(FunctionContract.inSource(clamp).nonEmpty)
        assert(atStart.guarantees(clamp.ref).unsupported.isEmpty)
    }

    test("the clauses of a function are also stated together, about one run of its body") {
        requireLean()
        def stated(function: FunctionDef[?, ?]): (Verifier, StatedGuarantees, Statement) = {
            val verifier = Verifier.empty
            verifier.addFunction(function)
            val guarantees = verifier.guarantees(function.ref)
            assert(guarantees.unsupported.isEmpty, guarantees.unsupported)
            (verifier, guarantees, guarantees.together.getOrElse(fail("no statement of them all")))
        }
        val (verifier, each, together) = stated(bounded)
        assert(each.statements.map(_.name) == List("bounded/ensures#1", "bounded/ensures#2"))
        assert(together.name == "bounded/ensures")
        together.origin match
            case Origin.Guarantees(function, lines) =>
                assert(function == bounded.ref && lines.size == 2 && lines.forall(_ > 0))
            case other => fail(s"expected the origin of several guarantees, got $other")
        // Each statement claims a clause where the function returns: in the rejecting form, a
        // program for the clause and one that runs the body where the clause is false. Together
        // they have the body's program once, with both clauses one claim.
        def programs(statement: Statement): Int =
            UplcBlaster.lower(statement.prop, FunctionTable(bounded)) match
                case Right(lowered) => lowered.leaves.size
                case Left(reason)   => fail(reason)
        assert(each.statements.map(programs) == List(2, 2))
        assert(programs(together) == 2)
        assert(
          verifier
              .verify(together, UplcBlaster(Budget.LeanSteps(120), lean))
              .isInstanceOf[VerificationResult.Proven]
        )
        // negative control: one clause that does not hold refutes them together
        val (wrong, _, both) = stated(boundedWrongly)
        assert(
          wrong
              .verify(both, UplcBlaster(Budget.LeanSteps(120), lean))
              .isInstanceOf[VerificationResult.Refuted]
        )
    }

    test("a clause that relies on the function's precondition holds under its contract") {
        requireLean()
        val verifier = Verifier.empty
        verifier.addFunction(clampAtHead)
        def prove(statement: Statement): VerificationResult =
            verifier.verify(statement, UplcBlaster(Budget.LeanSteps(120), lean))
        // The function returns for lo > hi as well, with a result that is not between them: its
        // `Spec.expects` is no check.
        val List(alone) = verifier.guarantees(clampAtHead.ref).statements
        assert(alone.name == "clampAtHead/ensures#1")
        assert(prove(alone).isInstanceOf[VerificationResult.Refuted])
        val contract = verifier.contract("clamp_at_head", inSource(clampAtHead))
        val List(assumed) = verifier.guarantees(contract).statements
        assert(assumed.name == "clamp_at_head/ensures#1")
        assert(assumed.origin == alone.origin)
        assert(prove(assumed).isInstanceOf[VerificationResult.Proven])
        // only a contract has a precondition to assume
        assertThrows[IllegalArgumentException](verifier.guarantees(alone))
    }

    test("callers owe a precondition stated in the callee's body") {
        requireLean()
        def verifierWith(caller: FunctionDef[?, ?]): Verifier = {
            val verifier = Verifier.empty
            verifier.addFunction(clamp)
            verifier.addFunction(caller)
            verifier.contract("clamp_in_range", inSource(clamp))
            verifier
        }
        def prove(verifier: Verifier, owed: Statement): VerificationResult =
            verifier.verify(owed, UplcBlaster(Budget.LeanSteps(120), lean))

        // clamp(x, 10, 0)
        val violating = verifierWith(violates)
        val List(violated) = violating.obligations(violates.ref).statements
        assert(prove(violating, violated).isInstanceOf[VerificationResult.Refuted])

        // if lo <= hi then clamp(x, lo, hi) else lo
        val branching = verifierWith(guarded)
        val List(established) = branching.obligations(guarded.ref).statements
        assert(prove(branching, established).isInstanceOf[VerificationResult.Proven])

        // A function that calls itself owes its own precondition there. The contract's variables
        // are then the parameters the call's arguments are written in: span(hi, lo) must be
        // checked with the caller's `hi` and `lo`, not with `lo` as the call has just bound it.
        def owedToItself(function: FunctionDef[?, ?]): VerificationResult = {
            val verifier = Verifier.empty
            verifier.addFunction(function)
            verifier.contract(s"${function.name}_ordered", inSource(function))
            val List(owed) = verifier.obligations(function.ref).statements
            prove(verifier, owed)
        }
        owedToItself(span) match
            case VerificationResult.Refuted(proof) =>
                val values = proof.artifact
                    .asInstanceOf[UplcBlaster.Artifact]
                    .counterexample
                    .map((name, value) => name.takeWhile(_ != '-') -> integer(value))
                    .toMap
                assert(values("lo") < values("hi"), values)
            case other => fail(s"expected a refutation, got $other")
        assert(owedToItself(spanOrdered).isInstanceOf[VerificationResult.Proven])

        // A call in a clause is not a call of the function: it owes nothing.
        val specifying = verifierWith(mentions)
        assert(specifying.obligations(mentions.ref) == CallObligations(Nil, Nil))

        // clamp(x, lo, hi) in a function whose own body expects lo <= hi: not established by the
        // function alone, and established under its contract. Its `Spec.expects` is no check.
        val assuming = verifierWith(passes)
        val List(alone) = assuming.obligations(passes.ref).statements
        assert(prove(assuming, alone).isInstanceOf[VerificationResult.Refuted])
        val assumes = assuming.contract("passes_expects", inSource(passes))
        val List(assumed) = assuming.obligations(assumes).statements
        assert(prove(assuming, assumed).isInstanceOf[VerificationResult.Proven])
    }
}
