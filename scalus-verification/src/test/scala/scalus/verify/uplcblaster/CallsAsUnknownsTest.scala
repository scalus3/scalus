package scalus.verify.uplcblaster

import org.scalatest.funsuite.AnyFunSuite
import scalus.*
import scalus.cardano.onchain.plutus.prelude
import scalus.cardano.onchain.plutus.prelude.{fail as failWith, require}
import scalus.cardano.onchain.plutus.prelude.Spec
import scalus.cardano.onchain.plutus.prelude.Spec.ensuring
import scalus.compiler.Compile
import scalus.compiler.sir.SIR
import scalus.verify.*
import scalus.verify.Props.*
import scalus.verify.lean.LeanServer.{Message, Result, Severity}

import java.nio.file.{Files, Path}
import scala.concurrent.duration.*

/** A helper of a contract's own, and not of the library: the rewrite inlines it. */
@Compile
object CallsAsUnknownsHelpers {
    def size(xs: prelude.List[BigInt]): BigInt = xs.length

    /** A helper that does not loop: the rewrite leaves its call, and its key is that of its code.
      */
    def firstList(xss: prelude.List[prelude.List[BigInt]]): prelude.List[BigInt] = xss match
        case prelude.List.Cons(head, _) => head
        case prelude.List.Nil           => prelude.List.Nil

    /** A helper that does not loop and does not read its parameter. */
    def one(p: BigInt): BigInt = BigInt(1)

    /** Whether a list's head is positive: no walk. */
    def headIsPositive(xs: prelude.List[BigInt]): Boolean = xs match
        case prelude.List.Cons(head, _) => head > BigInt(0)
        case prelude.List.Nil           => false

    /** A function value that does not read its parameter, which a program can bind to a name. */
    val constantOne: BigInt => BigInt = p => BigInt(1)

    /** The length of a list that begins with `constantOne` of a value that fails where `c` is not
      * positive, called by a name bound to it, as an inline instance's `self`. It loops and is no
      * library's, so the rewrite writes its code into the program, the name among it.
      */
    def lengthWithOne(c: BigInt, xs: prelude.List[BigInt]): BigInt = {
        val g = constantOne
        prelude.List.Cons({ val x = { require(c > BigInt(0)); BigInt(0) }; g(x) }, xs).length
    }
}

/** Functions whose code states a contract: the rewrite assumes it of the unknowns of their calls.
  */
@Compile
object CallsAsUnknownsContracts {

    /** A walk with a contract. */
    def count(xs: prelude.List[BigInt]): BigInt = xs.length.ensuring(n => n >= BigInt(0))

    /** A function whose code is a call of one with a contract: it has that contract. */
    def counted(xs: prelude.List[BigInt]): BigInt = count(xs)

    /** A function with a contract that does not loop, whose contract speaks of a walk. */
    def prepend(x: BigInt, xs: prelude.List[BigInt]): prelude.List[BigInt] =
        prelude.List.Cons(x, xs).ensuring(ys => ys.length == xs.length + BigInt(1))

    /** A contract that `UplcBlaster` proves without unknowns. */
    def twice(x: BigInt): BigInt = (x + x).ensuring(r => r == x * BigInt(2))

    /** A contract that nothing here proves. */
    def thrice(x: BigInt): BigInt = (x + x + x).ensuring(r => r == x * BigInt(3))

    /** A contract proved from that of `thrice`, which it calls. */
    def ninefold(x: BigInt): BigInt = thrice(thrice(x)).ensuring(r => r == x * BigInt(9))

    /** A precondition that reads the list's head: it fails on the empty list, where the function,
      * whose precondition is no part of its code, returns 0, and its guarantee is false.
      */
    def lengthOfSome(xs: prelude.List[BigInt]): BigInt = {
        Spec.expects(xs.head == xs.head)
        xs.length
    }.ensuring(n => n >= BigInt(1))

    /** A contract through two functions whose code calls the next: `outer` has `swapped`'s, which
      * has `difference`'s, of its arguments the other way round.
      */
    def difference(a: BigInt, b: BigInt): BigInt = (a - b).ensuring(r => r == a - b)

    def swapped(a: BigInt, b: BigInt): BigInt = difference(b, a)

    def outer(a: BigInt, b: BigInt): BigInt = swapped(a, b)

    /** The head of a list, stated where it returns. */
    def headOf(xs: prelude.List[BigInt]): BigInt = {
        Spec.returnsWhen(!xs.isEmpty)
        xs.head
    }

    /** A lookup with its contract around its loop, inline as `TxInfo.findInputOrFail` is. */
    inline def firstPositive(xs: prelude.List[BigInt]): BigInt = {
        Spec.returnsWhen(xs.exists(_ > BigInt(0)))
        def go(ys: prelude.List[BigInt]): BigInt = ys match
            case prelude.List.Nil             => failWith("no positive element")
            case prelude.List.Cons(y, others) => if y > BigInt(0) then y else go(others)
        go(xs)
    }.ensuring(found => found > BigInt(0))

    private val notNegative: BigInt => Boolean = n => n >= BigInt(0)

    /** A postcondition that is no function literal: no contract the rewrite reads. */
    def countedBy(xs: prelude.List[BigInt]): BigInt = xs.length.ensuring(notNegative)

    /** A walk of what `firstPositive` returns, in a definition, whose code the rewrite reads
      * without its clauses, as vesting's `lockedBy` reads its input's lovelace.
      */
    def droppedToFirstPositive(xs: prelude.List[BigInt]): prelude.List[BigInt] =
        xs.drop(firstPositive(xs))

    /** What `firstPositive` returns, bound in a definition, whose code the rewrite reads without
      * its clauses: the loop's unknown is made there.
      */
    def firstPositivePlusOne(xs: prelude.List[BigInt]): BigInt = {
        val found = firstPositive(xs)
        found + BigInt(1)
    }

    /** The one positive element, with its contract around its walk: the code under its clauses is a
      * call of the library's `findUniqueOrElse`, which loops, as `List.findUniqueOrFail`'s is.
      */
    inline def onlyPositive(xs: prelude.List[BigInt]): BigInt = {
        Spec.returnsWhen(xs.count(_ > BigInt(0)) == BigInt(1))
        xs.findUniqueOrFail(_ > BigInt(0), "not exactly one positive element")
    }.ensuring(found => found > BigInt(0))

    /** What `onlyPositive` returns, bound in a definition, whose code the rewrite reads without its
      * clauses: the call's unknown is made there.
      */
    def onlyPositivePlusOne(xs: prelude.List[BigInt]): BigInt = {
        val found = onlyPositive(xs)
        found + BigInt(1)
    }
}

/** The tactic of calls as unknowns ([[CallsAsUnknowns]]): what it makes unknowns of, and that a
  * statement of every list, which Lean does not finish with the walk, it proves with the walk as an
  * unknown.
  */
class CallsAsUnknownsTest extends AnyFunSuite with LeanProofsSuite {

    /** `modules`, each by its name and its text, as one text that Lean checks as one file: the
      * imports of them all, but of the modules themselves, and then each module without its own, in
      * order. A module and the module of its check are checked so, where no workspace has them.
      */
    private def asOneFile(modules: (String, String)*): String = {
        val names = modules.map(_._1).toSet
        val (imports, bodies) = modules.map { (_, text) =>
            val (imported, body) = text.linesIterator.toList.partition(_.startsWith("import "))
            (imported, body.mkString("\n"))
        }.unzip
        val hoisted = imports.flatten.distinct
            .filterNot(line => names.contains(line.stripPrefix("import ").trim))
        hoisted.mkString("\n") + "\n\n" + bodies.mkString("\n\n")
    }
    import proofs.*

    private val longerThanNothing =
        forAll[prelude.List[BigInt]](xs => (xs.length > BigInt(0)) ==>: (xs.length >= BigInt(1)))

    private def unknownsOf(prop: Prop): List[String] =
        CallsAsUnknowns
            .rewrite(prop, CallsAsUnknowns.inLibrary)
            .fold(reason => fail(reason), _.unknowns.map(_.written))

    test("the premise's and the claim's walk of one list are one unknown") {
        assert(
          unknownsOf(longerThanNothing) == List(
            "scalus.cardano.onchain.plutus.prelude.List$.length"
          )
        )
    }

    test("a helper of the contract is inlined, so that its walk is the claim's") {
        val prop = forAll[prelude.List[BigInt]](xs =>
            (CallsAsUnknownsHelpers.size(xs) > BigInt(0)) ==>: (xs.length >= BigInt(1))
        )
        assert(unknownsOf(prop) == List("scalus.cardano.onchain.plutus.prelude.List$.length"))
    }

    test("a walk of a helper's result is the walk of the helper's code written out") {
        // Vesting's clause reads its datum with `configOf(datum)`, and the validator with that
        // code written out: the two signature checks are one walk.
        val prop = forAll[prelude.List[prelude.List[BigInt]]](xss =>
            (CallsAsUnknownsHelpers.firstList(xss).length > BigInt(0)) ==>: (xss match {
                case prelude.List.Cons(head, _) => head
                case prelude.List.Nil           => prelude.List.Nil
            }).length >= BigInt(1)
        )
        assert(unknownsOf(prop) == List("scalus.cardano.onchain.plutus.prelude.List$.length"))
    }

    test("a helper's argument that may fail stays in the key of a walk of its result") {
        // `firstList({ require(...); xss })` fails where `firstList(xss)` returns.
        val prop = forAll[BigInt, prelude.List[prelude.List[BigInt]]]((x, xss) =>
            (CallsAsUnknownsHelpers.firstList(xss).length >= BigInt(0)) ==>: (
              CallsAsUnknownsHelpers.firstList { require(x > BigInt(0)); xss }.length >= BigInt(0)
            )
        )
        assert(unknownsOf(prop).size == 2)
    }

    test("walks of two lists are two unknowns") {
        val prop = forAll[prelude.List[BigInt], prelude.List[BigInt]]((xs, ys) =>
            (xs.length > ys.length) ==>: (xs.length >= BigInt(1))
        )
        assert(unknownsOf(prop).size == 2)
    }

    test("a walk whose argument may fail is not one with an argument that cannot") {
        // `{ require(...); xs }.length` fails where `xs.length` returns: the two calls have two
        // unknowns, or one unknown's `None` would stand for both.
        val prop = forAll[BigInt, prelude.List[BigInt]]((x, xs) =>
            (xs.length >= BigInt(0)) ==>: ({ require(x > BigInt(0)); xs }.length >= BigInt(0))
        )
        assert(unknownsOf(prop).size == 2)
    }

    test("a walk of constants is no unknown") {
        // It has one value, which Lean computes: an unknown of it would lose it.
        val prop =
            forAll[BigInt](x => prelude.List.Cons(BigInt(1), prelude.List.Nil).length + x > x)
        assert(unknownsOf(prop).isEmpty)
    }

    private def assumedOf(prop: Prop): List[Clause] =
        CallsAsUnknowns
            .rewrite(prop, CallsAsUnknowns.inLibrary)
            .fold(reason => fail(reason), _.assumed)

    // A contract stated with `ensuring` is partial: it says nothing where the call fails, and the
    // unknown of a call may be `None`. So these statements are of the calls that return.
    private val countIsNotNegative =
        forAll[prelude.List[BigInt]](xs =>
            succeeds(CallsAsUnknownsContracts.count(xs)) ==>:
                (CallsAsUnknownsContracts.count(xs) >= BigInt(0))
        )

    test("a call of a function with a contract is an unknown, of which the contract is assumed") {
        assert(
          unknownsOf(countIsNotNegative) ==
              List("scalus.verify.uplcblaster.CallsAsUnknownsContracts$.count")
        )
        val assumed = assumedOf(countIsNotNegative)
        assert(assumed.map(_.kind) == List(Clause.Kind.Ensuring), assumed)
        assert(assumed.head.file.endsWith("CallsAsUnknownsTest.scala"), assumed)
    }

    test("a function whose code calls one with a contract has its contract") {
        val prop =
            forAll[prelude.List[BigInt]](xs => CallsAsUnknownsContracts.counted(xs) >= BigInt(0))
        assert(assumedOf(prop) == assumedOf(countIsNotNegative))
    }

    test("a call with a contract in the arguments of another gets a premise of its own") {
        // The unknown of `count(prepend(x, xs))` stands for the call of `prepend` too: its
        // premise binds the argument, and so makes an unknown of `prepend` with its premise, which
        // speaks of the walks `length` of both lists.
        val prop = forAll[BigInt, prelude.List[BigInt]]((x, xs) =>
            CallsAsUnknownsContracts.count(CallsAsUnknownsContracts.prepend(x, xs)) >= BigInt(0)
        )
        assert(assumedOf(prop).size == 2, assumedOf(prop))
        assert(unknownsOf(prop).size == 4, unknownsOf(prop))
    }

    test("a premise does not make the statement hold where the arguments of its call fail") {
        // `count({ require(x > 0); xs })`: the argument fails where `x` is not positive, and the
        // call with it. The premise reads it only where the call returned, and holds elsewhere: so
        // the statement that the call fails there is not proved by a premise that fails there.
        val prop = forAll[BigInt, prelude.List[BigInt]]((x, xs) =>
            CallsAsUnknownsContracts.count { require(x > BigInt(0)); xs } >= BigInt(0)
        )
        val rewritten = CallsAsUnknowns.rewrite(prop, CallsAsUnknowns.inLibrary).toOption.get
        def premises(p: Prop): List[SIR] = p match
            case Prop.Forall(_, body) => premises(body)
            case Prop.Implies(Prop.Bool(PropExpr.SIRExpr(premise)), body) =>
                premise :: premises(body)
            case _ => Nil
        val List(premise) = premises(rewritten.prop): @unchecked
        def unwrapped(sir: SIR): SIR = sir match
            case SIR.Decl(_, term) => unwrapped(term)
            case SIR.Let(bindings, body, _, _) if bindings.forall(_.name.contains("$.")) =>
                unwrapped(body)
            case other => other
        unwrapped(premise) match
            case SIR.Match(SIR.Var(unknown, _, _), _, _, _) =>
                assert(unknown == rewritten.unknowns.head.ident.name)
            case other => fail(s"the premise is no match of its unknown: $other")
    }

    test("a contract's precondition is a premise of its own, under which the guarantee is") {
        // So where the precondition fails, as on the empty list here, the guarantee is not
        // assumed, and the premise does not fail with it.
        val prop = forAll[prelude.List[BigInt]](xs =>
            succeeds(CallsAsUnknownsContracts.lengthOfSome(xs)) ==>:
                (CallsAsUnknownsContracts.lengthOfSome(xs) >= BigInt(1))
        )
        def body(p: Prop): Prop = p match
            case Prop.Forall(_, inner) => body(inner)
            case other                 => other
        body(CallsAsUnknowns.rewrite(prop, CallsAsUnknowns.inLibrary).toOption.get.prop) match
            case Prop.Implies(Prop.Implies(Prop.Bool(_), Prop.Bool(_)), _) => ()
            case other => fail(s"the premise is no implication of two tests: $other")
    }

    test("a `let` that may fail stays in the key of a call written out into its code") {
        // `one` does not read its parameter: the key of `{ val x = ...; one(x) }` is that of its
        // code, a constant, and keeps the `let`, which `one(0)` has not. So the two walks of lists
        // that begin with them are two unknowns, as one of them fails where `c` is not positive.
        val prop = forAll[BigInt, prelude.List[BigInt]]((c, xs) =>
            (prelude.List
                .Cons(
                  {
                      val x = { require(c > BigInt(0)); BigInt(0) }
                      CallsAsUnknownsHelpers.one(x)
                  },
                  xs
                )
                .length >= BigInt(0)) ==>:
                (prelude.List.Cons(CallsAsUnknownsHelpers.one(BigInt(0)), xs).length >= BigInt(0))
        )
        assert(unknownsOf(prop).size == 2, unknownsOf(prop))
    }

    test("a `let` that may fail stays in the key of a call of a name for a definition") {
        // As the test above, where the function is called by a name the program binds to it, as
        // an inline instance's `self`: the name is the definition, whose code drops the argument.
        val prop = forAll[BigInt, prelude.List[BigInt]]((c, xs) =>
            (CallsAsUnknownsHelpers.lengthWithOne(c, xs) >= BigInt(0)) ==>: (prelude.List
                .Cons(CallsAsUnknownsHelpers.constantOne(BigInt(0)), xs)
                .length >= BigInt(0))
        )
        assert(unknownsOf(prop).size == 2, unknownsOf(prop))
    }

    test("a call whose arguments read a lambda's parameter gets no premise") {
        // `one(p)` drops `p` from the key of the call of `count`, which is of the statement's
        // variable only, and an unknown; its arguments read `p`, which a premise does not bind.
        val prop = forAll[prelude.List[BigInt]](xs => {
            val f = (p: BigInt) =>
                CallsAsUnknownsContracts.count(prelude.List.Cons(CallsAsUnknownsHelpers.one(p), xs))
            f(BigInt(0)) >= BigInt(0)
        })
        assert(
          unknownsOf(prop) == List("scalus.verify.uplcblaster.CallsAsUnknownsContracts$.count"),
          unknownsOf(prop)
        )
        assert(assumedOf(prop).isEmpty, assumedOf(prop))
    }

    test("without assumptions, a statement assumes no contract") {
        val rewritten = CallsAsUnknowns
            .rewrite(countIsNotNegative, CallsAsUnknowns.inLibrary, substituteAssumptions = false)
            .fold(reason => fail(reason), identity)
        assert(rewritten.assumed.isEmpty, rewritten.assumed)
        assert(
          rewritten.unknowns.map(_.written) ==
              List("scalus.cardano.onchain.plutus.prelude.List$.length")
        )
    }

    test("a postcondition that is no function literal is no contract") {
        val prop =
            forAll[prelude.List[BigInt]](xs => CallsAsUnknownsContracts.countedBy(xs) >= BigInt(0))
        assert(assumedOf(prop).isEmpty)
        assert(unknownsOf(prop) == List("scalus.cardano.onchain.plutus.prelude.List$.length"))
    }

    test("a statement with no walk is left as it is") {
        val prop = forAll[BigInt](x => x + BigInt(0) == x)
        assert(CallsAsUnknowns.rewrite(prop, CallsAsUnknowns.inLibrary).map(_.prop) == Right(prop))
    }

    private val unknowns = new CallsAsUnknowns(UplcBlaster(Budget.Auto, lean, 5.minutes))

    private val longerThanNothingStatement =
        verifier.statement("calls_as_unknowns.longer_than_nothing", longerThanNothing)

    test("with its walk as an unknown, a statement of every list is proved") {
        val result = verify(VerificationRequest(longerThanNothingStatement, unknowns))
        assert(
          result.meets(longerThanNothingStatement),
          result.show
        )
    }

    test("a statement of every function that only passes it to a walk is proved, as of none") {
        // The walk's unknown is all the programs read of the function, whose code Blaster does
        // not have: they use it no more, and its quantifier is left out (FunctionVariables). A
        // function may fail, and the walk with it, so `exists || !exists` is no such statement:
        // it is false where `p` fails.
        val passed = verifier.statement(
          "calls_as_unknowns.passed_function",
          forAll[BigInt => Boolean, prelude.List[BigInt]]((p, xs) => xs.exists(p) ==>: xs.exists(p))
        )
        val result = verify(VerificationRequest(passed, unknowns))
        assert(result.meets(passed), result.show)
        // Its module states it as written, of every lambda, as a proof by hand reads it, and
        // proves it from its check, which has no function: the walk is an unknown there.
        val artifact = proofOf(result).artifact match
            case artifact: UplcBlaster.Artifact => artifact
            case other                          => fail(s"not Blaster's proof: $other")
        val module = "Scalus.CallsAsUnknownsTest.passed_function"
        val check = s"$module.${UplcBlaster.checkModuleName}"
        val directory = Files.createTempDirectory("scalus-unknowns-function")
        try {
            val goal = verifier.goalOf(passed)
            assert(
              unknowns.inner.statementModule(goal, artifact, module, directory.toString).isLeft,
              "the module of a proof with calls as unknowns is assembled"
            )
            val written = unknowns.inner
                .assembledModule(
                  goal,
                  artifact,
                  module,
                  directory.toString,
                  UplcBlaster.Assembly(check, Nil)
                )
                .fold(reason => fail(reason), identity)
            val checked = unknowns
                .checkModule(goal, artifact, check, directory.resolve("Checked").toString, module)
                .fold(reason => fail(reason), identity)
            Files.createDirectories(directory.resolve("Checked"))
            (written.programs ++ checked.programs).foreach((path, program) =>
                Files.writeString(Path.of(path), UplcBlaster.programHex(program))
            )
            assert(written.text.contains("(x0 : Term)"), written.text)
            assert(written.text.contains("Term.Lam x0"), written.text)
            assert(written.text.contains("\ntheorem proved : statement :=\n"), written.text)
            assert(!checked.text.contains("(x0 : Term)"), checked.text)
            val axioms = s"#print axioms $module.proved\n"
            leanServer.check(
              asOneFile(check -> checked.text, module -> written.text) + "\n" + axioms,
              Some(5.minutes)
            ) match
                case Result.Finished(messages) =>
                    val errors = messages.filter(_.severity == Severity.Error)
                    assert(errors.isEmpty, errors.map((m: Message) => s"${m.line}: ${m.text}"))
                    assert(
                      messages.exists(m =>
                          m.text.contains(s"$module.tie") && m.text.contains(s"$check.proved")
                      ),
                      messages.map((m: Message) => s"${m.line}: ${m.text}")
                    )
                case other => fail(s"Lean did not check the statement: $other")
        } finally scalus.verify.lean.Directories.remove(directory)
    }

    test("a refutation of every function with calls as unknowns is not replayed, and says why") {
        // False where `p` fails, as Blaster finds with the walk's unknown. The statement as
        // written applies `p`, whose code no replay has.
        val either = verifier.statement(
          "calls_as_unknowns.either_function",
          forAll[BigInt => Boolean, prelude.List[BigInt]]((p, xs) => xs.exists(p) || !xs.exists(p))
        )
        verify(VerificationRequest(either, unknowns)) match
            case VerificationResult.Inconclusive(reason) =>
                assert(
                  reason.contains(
                    "which is not lowered: p is a function, and the statement uses it at " +
                        "CallsAsUnknownsTest.scala:461"
                  ),
                  reason
                )
            case other => fail(s"expected no result, got ${other.show}")
    }

    test("a statement proved with calls as unknowns is written of its programs, of any run") {
        // The proof is of the programs with unknowns, at a budget. The statement's own programs
        // walk lists longer than any budget reaches, so the module states it of runs of any
        // number of steps, and a proof by hand can cite it.
        val lowered =
            UplcBlaster.lower(longerThanNothing, FunctionTable.empty).fold(fail(_), identity)
        val module = "Scalus.CallsAsUnknownsTest.longer_than_nothing"
        val check = s"$module.${UplcBlaster.checkModuleName}"
        // A module of a proof with calls as unknowns is assembled, and of no other writer.
        assertThrows[IllegalArgumentException](
          UplcBlaster.statementModule(
            lowered,
            120,
            Some(ProofKind.BlasterOfUnknowns),
            400000,
            module,
            "programs"
          )
        )
        // In a workspace the programs are at paths from its directory; here, in a directory of
        // the test, by their whole paths.
        val directory = Files.createTempDirectory("scalus-unknowns-module")
        val written = UplcBlaster.assembledModule(
          lowered,
          400000,
          module,
          directory.toString,
          UplcBlaster.Assembly(check, Nil)
        )
        val prepared = unknowns
            .prepare(Goal(longerThanNothingStatement, verifier.functions, Nil))
            .fold(report => fail(report.toString), identity)
        val checked = UplcBlaster.checkModule(
          prepared.lowered,
          120,
          400000,
          check,
          directory.resolve("Checked").toString,
          module
        )
        Files.createDirectories(directory.resolve("Checked"))
        (written.programs ++ checked.programs).foreach((path, program) =>
            Files.writeString(Path.of(path), UplcBlaster.programHex(program))
        )
        assert(written.programs.map(_._2) == lowered.leaves, "the programs as written")
        assert(written.text.contains("at any number of steps of the machine"), written.text)
        assert(!written.text.contains("#prep_uplc_run"), written.text)
        assert(written.text.contains("(ScalusProofs.Runs.returns "), written.text)
        assert(written.text.contains("\nimport ScalusProofs.Runs\n"), written.text)
        assert(UplcBlaster.statementModuleOf(written.text).isEmpty, "no budget in the header")
        assert(written.text.contains("\ntheorem proved : statement :=\n"), written.text)
        assert(written.text.contains("a proof of the kind `BlasterOfUnknowns`"), written.text)
        assert(written.text.contains("UplcBlaster.assembledModule"), written.text)

        requireLean()
        val cited = s"theorem longer_than_nothing_cited : $module.statement := $module.proved\n" +
            "#print axioms longer_than_nothing_cited\n"
        leanServer.check(
          asOneFile(check -> checked.text, module -> written.text) + "\n" + cited,
          Some(5.minutes)
        ) match
            case Result.Finished(messages) =>
                val errors = messages.filter(_.severity == Severity.Error)
                assert(errors.isEmpty, errors.map((m: Message) => s"${m.line}: ${m.text}"))
                // What the theorem rests on: the tie and Blaster's verdict on the check.
                assert(
                  messages.exists(m =>
                      m.text.contains("longer_than_nothing_cited' depends on axioms") &&
                          m.text.contains(s"$module.tie") && m.text.contains(s"$check.proved")
                  ),
                  messages.map((m: Message) => s"${m.line}: ${m.text}")
                )
            case other => fail(s"Lean did not check the statement: $other")
    }

    test("the check of a proof with calls as unknowns is a module of its own, at its budget") {
        // The statement's module is of the programs as written; what Blaster closed is the goal of
        // the programs with unknowns, which its own module states at the budget of the check, so
        // that it can be read, and built, as the module of any check.
        val prepared = unknowns
            .prepare(Goal(longerThanNothingStatement, verifier.functions, Nil))
            .fold(report => fail(report.toString), identity)
        val asWritten =
            UplcBlaster.lower(longerThanNothing, FunctionTable.empty).fold(fail(_), identity)
        val statementModule = "Scalus.CallsAsUnknownsTest.longer_than_nothing"
        val module = s"$statementModule.${UplcBlaster.checkModuleName}"
        val directory = Files.createTempDirectory("scalus-unknowns-check")
        try {
            val written = UplcBlaster.checkModule(
              prepared.lowered,
              120,
              400000,
              module,
              directory.toString,
              statementModule
            )
            written.programs.foreach((path, program) =>
                Files.writeString(Path.of(path), UplcBlaster.programHex(program))
            )
            assert(
              written.programs.map(_._2) == prepared.lowered.leaves,
              "the programs of the check"
            )
            assert(prepared.lowered.leaves != asWritten.leaves, "not the programs as written")
            assert(
              written.text.contains(
                "The check of the statement `calls_as_unknowns.longer_than_nothing`, at 120 steps"
              ),
              written.text
            )
            assert(written.text.contains(s"is `$statementModule`."), written.text)
            // Not the module of the statement itself, which a module is claimed by.
            assert(UplcBlaster.statementModuleName(written.text).isEmpty, written.text)
            assert(
              UplcBlaster.statementModuleOf(written.text) ==
                  Some(120 -> prepared.lowered.programHashes)
            )
            assert(written.text.contains("#prep_uplc_run"), written.text)
            assert(written.text.contains("\naxiom proved : statement\n"), written.text)
            assert(
              written.text.contains(s"`$statementModule.proved`, the statement of the"),
              written.text
            )
            // The statement's module imports the module of its check, and proves the statement
            // from its axiom.
            val ofStatement = UplcBlaster.assembledModule(
              asWritten,
              400000,
              statementModule,
              directory.toString,
              UplcBlaster.Assembly(module, Nil)
            )
            assert(ofStatement.text.contains(s"\nimport $module\n"), ofStatement.text)
            assert(ofStatement.text.contains(s"\n    _root_.$module.proved"), ofStatement.text)

            requireLean()
            val cited =
                s"theorem longer_than_nothing_checked : $module.statement := $module.proved\n" +
                    "#print axioms longer_than_nothing_checked\n"
            leanServer.check(written.text + "\n" + cited, Some(5.minutes)) match
                case Result.Finished(messages) =>
                    val errors = messages.filter(_.severity == Severity.Error)
                    assert(errors.isEmpty, errors.map((m: Message) => s"${m.line}: ${m.text}"))
                    assert(
                      messages.exists(m =>
                          m.text.contains("longer_than_nothing_checked' depends on axioms") &&
                              m.text.contains(s"$module.proved")
                      ),
                      messages.map((m: Message) => s"${m.line}: ${m.text}")
                    )
                case other => fail(s"Lean did not check the module of the check: $other")
        } finally scalus.verify.lean.Directories.remove(directory)
    }

    test(
      "a statement proved with calls as unknowns is a theorem, from its check, citations and tie"
    ) {
        // Lean puts the proof together: the tie takes the goal of the check and the statement of
        // each theorem cited to the statement, and `proved` applies it to their proofs, a
        // statement's `proved` or a theorem written by hand, whose modules it imports. That Lean
        // builds such a module is checked of vesting's (scalus-examples' LinearVesting workspace).
        val asWritten =
            UplcBlaster.lower(longerThanNothing, FunctionTable.empty).fold(fail(_), identity)
        val module = "Scalus.Generated.longer_than_nothing"
        val check = s"$module.${UplcBlaster.checkModuleName}"
        val written = UplcBlaster.assembledModule(
          asWritten,
          400000,
          module,
          "programs",
          UplcBlaster.Assembly(
            check,
            List(
              UplcBlaster.Citation(
                "Scalus.Generated.count_returns.statement",
                "Scalus.Generated.count_returns.proved",
                List("Scalus.Generated.count_returns")
              ),
              UplcBlaster.Citation(
                "Scalus.Generated.length_contract.statement",
                "Scalus.Proofs.Length.length_contract",
                List("Scalus.Generated.length_contract", "Scalus.Proofs.Length")
              )
            )
          )
        )
        val text = written.text
        assert(written.programs.map(_._2) == asWritten.leaves, "the programs as written")
        for imported <- List(
              check,
              "Scalus.Generated.count_returns",
              "Scalus.Generated.length_contract",
              "Scalus.Proofs.Length"
            )
        do assert(text.contains(s"\nimport $imported\n"), text)
        assert(
          text.contains(
            s"\naxiom tie :\n    _root_.$check.statement →\n" +
                "    _root_.Scalus.Generated.count_returns.statement →\n" +
                "    _root_.Scalus.Generated.length_contract.statement →\n    statement\n"
          ),
          text
        )
        assert(
          text.contains(
            s"\ntheorem proved : statement :=\n  tie\n    _root_.$check.proved\n" +
                "    _root_.Scalus.Generated.count_returns.proved\n" +
                "    _root_.Scalus.Proofs.Length.length_contract\n"
          ),
          text
        )
        assert(!text.contains("axiom proved"), text)
        // Still of runs of any number of steps, and with no budget in the header.
        assert(text.contains("at any number of steps of the machine"), text)
        assert(UplcBlaster.statementModuleOf(text).isEmpty, "no budget in the header")
    }

    private val countIsNotNegativeStatement =
        verifier.statement("calls_as_unknowns.count_not_negative", countIsNotNegative)

    test("with the contract of its call, a statement of every list is proved assuming it") {
        // Without its contract, the unknown of `count` could be negative, as that of `length` is
        // below: the contract is what the proof rests on, and no proof here proves it. So the
        // statement is proved only where the contract holds, which is no theorem.
        val result = verify(VerificationRequest(countIsNotNegativeStatement, unknowns))
        assert(result.isProvenAssuming, result.show)
        assert(!result.meets(countIsNotNegativeStatement))
        val premises = proofOf(result).premises
        assert(premises == assumedOf(countIsNotNegative), premises)
        assert(result.show.contains("assuming the contracts of ensuring at"), result.show)
        assert(!verifier.theorems.exists(_.statement eq countIsNotNegativeStatement))
    }

    private val twice = FunctionDef(CallsAsUnknownsContracts.twice)
    verifier.addFunction(twice)

    private val twiceContract = verifier.statement(
      "calls_as_unknowns.twice_contract",
      FunctionContract.inSource(twice).getOrElse(fail("twice states no contract"))
    )

    private val twiceIsEven = verifier.statement(
      "calls_as_unknowns.twice_is_even",
      forAll[BigInt](x =>
          succeeds(CallsAsUnknownsContracts.twice(x)) ==>:
              (CallsAsUnknownsContracts.twice(x) - x == x)
      )
    )

    test("a proof cites the contract it assumes as a lemma, where the verifier has proved it") {
        val contract = verify(twiceContract)
        assert(contract.meets(twiceContract), contract.show)
        val result = verify(VerificationRequest(twiceIsEven, unknowns))
        assert(result.meets(twiceIsEven), result.show)
        val proof = proofOf(result)
        assert(proof.premises.isEmpty, proof.premises)
        assert(proof.usedLemmas.map(_.statement.name) == List(twiceContract.name))
    }

    private val lengthOfSomeIsPositive = verifier.refute(
      "calls_as_unknowns.length_of_some_is_positive",
      forAll[prelude.List[BigInt]](xs =>
          succeeds(CallsAsUnknownsContracts.lengthOfSome(xs)) ==>:
              (CallsAsUnknownsContracts.lengthOfSome(xs) >= BigInt(1))
      )
    )

    test("where a contract's precondition fails, the statement is refuted, not assumed") {
        // The guarantee holds where the precondition does, and the precondition fails on the
        // empty list, where the call returns 0: the statement is false there, and its premise
        // does not hide it.
        val result = verifyWithoutKeeping(lengthOfSomeIsPositive, unknowns)
        assert(result.meets(lengthOfSomeIsPositive), result.show)
    }

    private val outerIsTheDifference = verifier.statement(
      "calls_as_unknowns.outer_is_the_difference",
      forAll[BigInt, BigInt]((x, y) =>
          succeeds(CallsAsUnknownsContracts.outer(x, y)) ==>:
              (CallsAsUnknownsContracts.outer(x, y) == y - x)
      )
    )

    test("a contract through two functions whose code calls the next binds each one's arguments") {
        // Proved assuming the contract of `difference`, which nothing here proves.
        val result = verify(VerificationRequest(outerIsTheDifference, unknowns))
        assert(result.isProvenAssuming, result.show)
        assert(proofOf(result).premises == assumedOf(outerIsTheDifference.prop))
    }

    private val ninefold = FunctionDef(CallsAsUnknownsContracts.ninefold)
    verifier.addFunction(ninefold)

    private val ninefoldHolds = verifier.guarantees(ninefold.ref)

    private val ninefoldMinusOne = verifier.statement(
      "calls_as_unknowns.ninefold_minus_one",
      forAll[BigInt](x =>
          succeeds(CallsAsUnknownsContracts.ninefold(x)) ==>:
              (CallsAsUnknownsContracts.ninefold(x) - x == x * BigInt(8))
      )
    )

    private val thrice = FunctionDef(CallsAsUnknownsContracts.thrice)
    verifier.addFunction(thrice)

    private val thriceContract = verifier.statement(
      "calls_as_unknowns.thrice_contract",
      FunctionContract.inSource(thrice).getOrElse(fail("thrice states no contract"))
    )

    test("a proof that rests on a contract no theorem proves is no lemma, until one proves it") {
        // `ninefold`'s guarantee is proved assuming the contract of `thrice`: no theorem, so a
        // statement that assumes `ninefold`'s contract cannot cite it, and rests on that contract.
        val List(guarantee) = ninefoldHolds.statements: @unchecked
        val assuming = verify(VerificationRequest(guarantee, unknowns))
        assert(assuming.isProvenAssuming, assuming.show)
        val ofThrice = proofOf(assuming).premises
        assert(
          ofThrice.size == 1 &&
              ofThrice
                  .collect { case c: Clause => c.file }
                  .exists(_.endsWith("CallsAsUnknownsTest.scala")),
          ofThrice
        )
        val before = verify(VerificationRequest(ninefoldMinusOne, unknowns))
        assert(before.isProvenAssuming, before.show)
        assert(proofOf(before).usedLemmas.isEmpty)
        assert(!proofOf(before).premises.contains(ofThrice.head), proofOf(before).premises)
        // The clause of `ninefold` is not checked: its statement is proved only assuming another.
        val ninefolds =
            verifier.specifications.filter(_.functions.contains(ninefold.ref.displayName))
        assert(
          ninefolds.exists(_.status match
              case ClauseStatus.Unchecked(_, missing) => missing.contains(ofThrice.head.where)
              case _                                  => false),
          ninefolds.map(_.describe)
        )
        // With `thrice`'s contract proved, the guarantee cites it and is a theorem, and so is the
        // statement that cites the guarantee.
        val contract = verify(thriceContract)
        assert(contract.meets(thriceContract), contract.show)
        val proved = verify(VerificationRequest(guarantee, unknowns))
        assert(proved.meets(guarantee), proved.show)
        assert(proofOf(proved).usedLemmas.map(_.statement.name) == List(thriceContract.name))
        val after = verify(VerificationRequest(ninefoldMinusOne, unknowns))
        assert(after.meets(ninefoldMinusOne), after.show)
        assert(proofOf(after).usedLemmas.map(_.statement.name) == List(guarantee.name))
    }

    /** `ninefold`'s contract as a statement of its own, beside the guarantee of its clause, and
      * after it by name.
      */
    private val ninefoldContract = verifier.statement(
      "the_contract_of_ninefold",
      FunctionContract.inSource(ninefold).getOrElse(fail("ninefold states no contract"))
    )

    private val ninefoldMinusTwo = verifier.statement(
      "calls_as_unknowns.ninefold_minus_two",
      forAll[BigInt](x =>
          succeeds(CallsAsUnknownsContracts.ninefold(x)) ==>:
              (CallsAsUnknownsContracts.ninefold(x) - x - x == x * BigInt(7))
      )
    )

    test(
      "of a clause that a contract and a guarantee both state, the contract's theorem is cited"
    ) {
        // Which of the two is proven depends on which tests ran: a suite proves a contract first
        // where a proof assumes it, and a guarantee in a test of its own. Of the theorems that rest
        // on as few contracts, the contract's is cited, though the guarantee is first by name: a
        // proof cites the same lemma whatever ran, and its module is the same.
        if !verifier.theorems.exists(_.statement.name == thriceContract.name) then
            assert(verify(thriceContract).meets(thriceContract))
        val List(guarantee) = ninefoldHolds.statements: @unchecked
        if !verifier.theorems.exists(_.statement.name == guarantee.name) then
            assert(verify(VerificationRequest(guarantee, unknowns)).meets(guarantee))
        val contract = verify(VerificationRequest(ninefoldContract, unknowns))
        assert(contract.meets(ninefoldContract), contract.show)
        assert(guarantee.name < ninefoldContract.name, (guarantee.name, ninefoldContract.name))
        val proved = verify(VerificationRequest(ninefoldMinusTwo, unknowns))
        assert(proved.meets(ninefoldMinusTwo), proved.show)
        assert(proofOf(proved).usedLemmas.map(_.statement.name) == List(ninefoldContract.name))
    }

    // A statement given as a premise: a fact that no contract states, as a ledger's rule of a valid
    // context, of which a lookup's contract says it returns.

    /** A list whose head is positive has a positive element: no contract of `exists` says it. */
    private val headPositiveHasPositive = verifier.statement(
      "calls_as_unknowns.head_positive_has_positive",
      forAll[prelude.List[BigInt]](xs =>
          CallsAsUnknownsHelpers.headIsPositive(xs) ==>: xs.exists(_ > BigInt(0))
      )
    )

    /** Of such a list, `firstPositive` returns: where `exists` holds, its contract says. */
    private val firstPositiveOfPositiveHead = verifier.statement(
      "calls_as_unknowns.first_positive_of_positive_head",
      forAll[prelude.List[BigInt]](xs =>
          CallsAsUnknownsHelpers.headIsPositive(xs) ==>:
              succeeds(CallsAsUnknownsContracts.firstPositive(xs))
      )
    )

    test("a statement given as a premise is said of the statement's variables and unknowns") {
        // The premise's `exists` is the walk of the lookup's contract, of one key: one unknown.
        val prop = Verifier
            .premised(firstPositiveOfPositiveHead, List(headPositiveHasPositive))
            .fold(reason => fail(reason), _.prop)
        val unknowns = CallsAsUnknowns
            .rewrite(prop, CallsAsUnknowns.inLibrary)
            .fold(reason => fail(reason), _.unknowns.map(_.written))
        assert(
          unknowns.count(_ == "scalus.cardano.onchain.plutus.prelude.List$.exists") == 1,
          unknowns
        )
        // A premise of other variables is none.
        val ofOthers = verifier.statement(
          "calls_as_unknowns.of_other_variables",
          forAll[BigInt](x => x + BigInt(0) == x)
        )
        assert(Verifier.premised(firstPositiveOfPositiveHead, List(ofOthers)).isLeft)
        // Nor is a statement a premise of its own.
        assert(
          Verifier
              .premised(firstPositiveOfPositiveHead, List(firstPositiveOfPositiveHead))
              .isLeft
        )
    }

    test(
      "a statement given as a premise makes a lookup's unknown a value, and is cited once proved"
    ) {
        // Without it, `exists` is any value: the lookup's unknown may be none.
        val without = verify(VerificationRequest(firstPositiveOfPositiveHead, unknowns))
        assert(
          !without.meets(firstPositiveOfPositiveHead) && !without.isProvenAssuming,
          without.show
        )
        // With it, not proved yet: the proof rests on it, and says so.
        val premised =
            VerificationRequest(firstPositiveOfPositiveHead, unknowns).assuming(
              headPositiveHasPositive
            )
        val assuming = verify(premised)
        assert(assuming.isProvenAssuming, assuming.show)
        val stated = Assumption.Stated(headPositiveHasPositive)
        assert(proofOf(assuming).premises.contains(stated), proofOf(assuming).premises)
        assert(assuming.show.contains("the statements " + headPositiveHasPositive.name))
        // Proved, it is cited as a lemma, and the proof rests on the lookup's contract only.
        val premise = verify(headPositiveHasPositive, 100)
        assert(premise.meets(headPositiveHasPositive), premise.show)
        val cited = verify(premised)
        assert(!proofOf(cited).premises.contains(stated), proofOf(cited).premises)
        assert(
          proofOf(cited).usedLemmas.exists(_.statement.name == headPositiveHasPositive.name),
          cited.show
        )
    }

    private def proofOf(result: VerificationResult): Proof = result match
        case VerificationResult.Proven(proof)         => proof
        case VerificationResult.ProvenAssuming(proof) => proof
        case other                                    => fail(s"no proof: $other")

    private val firstPositiveReturns =
        forAll[prelude.List[BigInt]](xs =>
            xs.exists(_ > BigInt(0)) ==>: succeeds(CallsAsUnknownsContracts.firstPositive(xs))
        )

    test("a contract stated around a loop, as an inline function's, is assumed of its unknown") {
        // The loop is an unknown, and so is `exists`, of the claim and of the clause alike: where
        // it holds, the loop's unknown is a value, and where that is a value, it is positive.
        assert(unknownsOf(firstPositiveReturns).size == 2, unknownsOf(firstPositiveReturns))
        val assumed = assumedOf(firstPositiveReturns)
        assert(
          assumed.map(_.kind).toSet == Set(Clause.Kind.ReturnsWhen, Clause.Kind.Ensuring),
          assumed
        )
        assert(assumed.forall(_.file.endsWith("CallsAsUnknownsTest.scala")), assumed)
        // Without assumptions, none.
        val bare = CallsAsUnknowns
            .rewrite(firstPositiveReturns, CallsAsUnknowns.inLibrary, substituteAssumptions = false)
            .fold(reason => fail(reason), identity)
        assert(bare.assumed.isEmpty, bare.assumed)
    }

    test("code inlined with its clauses has the key of the code without them") {
        // The claim has `firstPositive` inlined with its clauses, a definition has it without
        // them: what each walks of its result is one walk, as the validator's input and the one
        // vesting's clause reads with `lockedBy` are.
        val prop = forAll[prelude.List[BigInt]](xs =>
            CallsAsUnknownsContracts.droppedToFirstPositive(xs).isEmpty ==>: {
                val found = CallsAsUnknownsContracts.firstPositive(xs)
                xs.drop(found).isEmpty
            }
        )
        for substituteAssumptions <- List(true, false) do
            val rewritten = CallsAsUnknowns
                .rewrite(prop, CallsAsUnknowns.inLibrary, substituteAssumptions)
                .fold(reason => fail(reason), identity)
            val unknowns = rewritten.unknowns.map(_.written)
            assert(
              unknowns.count(_ == "scalus.cardano.onchain.plutus.prelude.List$.drop") == 1,
              unknowns
            )
            if substituteAssumptions then
                assert(
                  rewritten.assumed.map(_.kind).toSet ==
                      Set(Clause.Kind.ReturnsWhen, Clause.Kind.Ensuring),
                  rewritten.assumed
                )
            else
                // Without assumptions, the clause's `exists` is no unknown: no program reads it.
                assert(
                  !unknowns.contains("scalus.cardano.onchain.plutus.prelude.List$.exists"),
                  unknowns
                )
    }

    test("a contract stated around a loop is assumed where a site without it made the unknown") {
        // The premise reads the loop without its clauses, from a definition, and makes its
        // unknown; the claim, which states them, has that unknown, and its contract still.
        val prop = forAll[prelude.List[BigInt]](xs =>
            (CallsAsUnknownsContracts.firstPositivePlusOne(xs) > BigInt(1)) ==>:
                (CallsAsUnknownsContracts.firstPositive(xs) > BigInt(0))
        )
        val rewritten = CallsAsUnknowns
            .rewrite(prop, CallsAsUnknowns.inLibrary)
            .fold(reason => fail(reason), identity)
        assert(rewritten.unknowns.count(_.written.startsWith("a loop")) == 1, rewritten.unknowns)
        assert(
          rewritten.assumed.map(_.kind).toSet == Set(Clause.Kind.ReturnsWhen, Clause.Kind.Ensuring),
          rewritten.assumed
        )
    }

    /** The library's lookup of the one element of which a predicate holds. */
    private val findUniqueOrElse = "scalus.cardano.onchain.plutus.prelude.List$.findUniqueOrElse"

    private val onlyPositiveReturns =
        forAll[prelude.List[BigInt]](xs =>
            (xs.count(_ > BigInt(0)) == BigInt(1)) ==>:
                succeeds(CallsAsUnknownsContracts.onlyPositive(xs))
        )

    test("a contract stated around a call of a definition that loops is assumed of its unknown") {
        // `onlyPositive`'s code is a call of `findUniqueOrElse`, whose code loops: the call is an
        // unknown, and so is `count`, of the claim and of the clause alike.
        val written = unknownsOf(onlyPositiveReturns)
        assert(written.count(_ == findUniqueOrElse) == 1, written)
        assert(
          written.count(_ == "scalus.cardano.onchain.plutus.prelude.List$.count") == 1,
          written
        )
        val assumed = assumedOf(onlyPositiveReturns)
        assert(
          assumed.map(_.kind).toSet == Set(Clause.Kind.ReturnsWhen, Clause.Kind.Ensuring),
          assumed
        )
        assert(assumed.forall(_.file.endsWith("CallsAsUnknownsTest.scala")), assumed)
        // Without assumptions, none.
        val bare = CallsAsUnknowns
            .rewrite(onlyPositiveReturns, CallsAsUnknowns.inLibrary, substituteAssumptions = false)
            .fold(reason => fail(reason), identity)
        assert(bare.assumed.isEmpty, bare.assumed)
    }

    test("a call that loops, inlined with its clauses, has the key of the call without them") {
        // The premise reads the call without its clauses, from a definition, and makes its
        // unknown; the claim, which states them, has that unknown, and its contract still.
        val prop = forAll[prelude.List[BigInt]](xs =>
            (CallsAsUnknownsContracts.onlyPositivePlusOne(xs) > BigInt(1)) ==>:
                (CallsAsUnknownsContracts.onlyPositive(xs) > BigInt(0))
        )
        val rewritten = CallsAsUnknowns
            .rewrite(prop, CallsAsUnknowns.inLibrary)
            .fold(reason => fail(reason), identity)
        val written = rewritten.unknowns.map(_.written)
        assert(written.count(_ == findUniqueOrElse) == 1, written)
        assert(
          rewritten.assumed.map(_.kind).toSet == Set(Clause.Kind.ReturnsWhen, Clause.Kind.Ensuring),
          rewritten.assumed
        )
    }

    test("a contract the statement's own code states around a walk is not assumed") {
        // The `ensuring` is the statement's own code, an argument of `forAll`, and no inline
        // function's: it is no contract of the walk.
        val prop = forAll[prelude.List[BigInt]](xs =>
            xs.foldLeft(BigInt(0))((acc, x) => acc + x * x).ensuring(t => t >= BigInt(0)) >=
                BigInt(0)
        )
        val rewritten = CallsAsUnknowns
            .rewrite(prop, CallsAsUnknowns.inLibrary)
            .fold(reason => fail(reason), identity)
        assert(rewritten.assumed.isEmpty, rewritten.assumed)
    }

    private val onlyPositiveReturnsStatement =
        verifier.statement("calls_as_unknowns.only_positive_returns", onlyPositiveReturns)

    test(
      "where the contract around a call that loops says it returns, a statement that it does is " +
          "proved assuming it"
    ) {
        val result = verify(VerificationRequest(onlyPositiveReturnsStatement, unknowns))
        assert(result.isProvenAssuming, result.show)
        assert(
          proofOf(result).premises
              .collect { case c: Clause => c.kind }
              .contains(Clause.Kind.ReturnsWhen),
          proofOf(result).premises
        )
    }

    private val firstPositiveReturnsStatement =
        verifier.statement("calls_as_unknowns.first_positive_returns", firstPositiveReturns)

    test(
      "where a loop's contract says it returns, a statement that it does is proved assuming it"
    ) {
        val result = verify(VerificationRequest(firstPositiveReturnsStatement, unknowns))
        assert(result.isProvenAssuming, result.show)
        assert(
          proofOf(result).premises
              .collect { case c: Clause => c.kind }
              .contains(Clause.Kind.ReturnsWhen),
          proofOf(result).premises
        )
    }

    private val headOf = FunctionDef(CallsAsUnknownsContracts.headOf)
    verifier.addFunction(headOf)

    private val headOfContract = verifier.statement(
      "calls_as_unknowns.head_of_contract",
      FunctionContract.inSource(headOf).getOrElse(fail("headOf states no contract"))
    )

    private val headOfReturns = verifier.statement(
      "calls_as_unknowns.head_of_returns",
      forAll[prelude.List[BigInt]](xs =>
          !xs.isEmpty ==>: succeeds(CallsAsUnknownsContracts.headOf(xs))
      )
    )

    test("a call's unknown is a value where its contract says the call returns, and cites it") {
        // Where the list is not empty, the unknown of `headOf` is a value: the premise of its
        // `returnsWhen`. With the contract proved, the proof cites it, and is a theorem.
        val assuming = verify(VerificationRequest(headOfReturns, unknowns))
        assert(assuming.isProvenAssuming, assuming.show)
        assert(
          proofOf(assuming).premises.size == 1 &&
              proofOf(assuming).premises.collect { case c: Clause => c.kind } ==
              List(Clause.Kind.ReturnsWhen),
          proofOf(assuming).premises
        )
        val contract = verify(headOfContract)
        assert(contract.meets(headOfContract), contract.show)
        val proved = verify(VerificationRequest(headOfReturns, unknowns))
        assert(proved.meets(headOfReturns), proved.show)
        assert(proofOf(proved).usedLemmas.map(_.statement.name) == List(headOfContract.name))
    }

    test("a refutation whose unknown is no value its walk returns is spurious") {
        // A length is never negative, but an unknown of it can be: the replay on the statement as
        // written says that the refutation is of no list.
        val result = verifyWithoutKeeping(
          verifier.statement(
            "calls_as_unknowns.length_not_negative",
            forAll[prelude.List[BigInt]](xs => xs.length >= BigInt(0))
          ),
          unknowns
        )
        assert(result.isInconclusive, result.show)
        val reason = result.why.getOrElse("")
        assert(reason.contains("values that their walks do not return"), reason)
    }
}
