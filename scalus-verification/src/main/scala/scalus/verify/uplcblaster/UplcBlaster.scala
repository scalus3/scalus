package scalus.verify.uplcblaster

import com.github.plokhotnyuk.jsoniter_scala.core.{readFromString, writeToString, JsonReaderException, JsonValueCodec}
import com.github.plokhotnyuk.jsoniter_scala.macros.JsonCodecMaker
import scalus.*
import scalus.cardano.ledger.ExUnits
import scalus.cardano.onchain.plutus.prelude.List as PList
import scalus.compiler.Options
import scalus.compiler.sir.{AnnotatedSIR, AnnotationsDecl, Binding, ConstrDecl, DataDecl, SIR, SIRBuiltins, SIRType}
import scalus.compiler.sir.linking.Wrappers
import scalus.compiler.sir.lowering.{LoweringContext, ProductCaseClassRepresentation, SumCaseClassRepresentation}
import scalus.compiler.sir.lowering.typegens.SirTypeUplcGenerator
import scalus.uplc.{Constant, DeBruijn, DefaultFun, DefaultUni, NamedDeBruijn, Program, Term}
import scalus.uplc.builtin.{ByteString, Data}
import scalus.uplc.eval.{MachineError, NoLogger, OutOfExBudgetError, PlutusVM, RestrictingBudgetSpender}
import scalus.utils.{Hex, Utils}
import scalus.verify.*
import scalus.verify.SirTypes.*
import scalus.verify.lean.{Directories, LeanServer, LeanServerProvider, LeanTypeBinding, LeanWorkspace, LeanWorkspaceTool}
import scalus.verify.uplcblaster.MappingPlan.Quantifier

import java.nio.file.{Files, Path}
import scala.collection.mutable.ArrayBuffer
import scala.concurrent.duration.{Deadline, Duration, DurationInt, FiniteDuration, SECONDS}

/** How far a check lets the program of each test run.
  *
  * The steps are those of Lean's CEK machine, which counts a term it evaluates and a value it
  * returns alike: about 1.85 times the steps Plutus counts. A proof at any budget holds without the
  * budget. A budget that is too small gives a counterexample that is spurious, and one that is
  * larger than the runs the statement is about only costs: the programs are followed further,
  * through a loop for instance.
  */
enum Budget {

    /** The tactic finds the budget. It starts small, and where Lean's counterexample is spurious it
      * has Lean's machine count the steps the statement needs on that counterexample, and goes on
      * from there. The result names the budget it came to ([[UplcBlaster.Artifact]]). The tactic's
      * time limit is that of the whole search.
      */
    case Auto

    /** `steps` steps of Lean's machine. */
    case LeanSteps(steps: Int)

    /** A bounded check at `steps` steps of Lean's machine: of the statement on the inputs on which
      * each test's program ends within the budget. A run the budget cuts is read in the statement's
      * favour, and a proof is a [[scalus.verify.VerificationResult.ProvenWithin]], no theorem. A
      * counterexample is one where the runs the statement rests on ended, and is replayed as any
      * other. It is for a statement whose quantifiers all stand for every value: a run that is cut
      * is no witness of an `exists`.
      */
    case Within(steps: Int)
}

/** Proves [[scalus.verify.Prop]] statements about their compiled UPLC with Lean Blaster.
  *
  * The supported fragment has universal and existential quantifiers over `BigInt`, `Boolean`,
  * `ByteString`, `String`, `Data`, lists and maps, and case classes and enums of them, with tests,
  * calls, `denotes`, `equal` and the connectives. An `existsLet` is eliminated by applying its body
  * to the supplied witness. Every test is compiled to its own closed UPLC predicate over the
  * quantified values in its scope (see [[UplcBlaster.lower]]). The Lean CEK model runs each
  * predicate for at most `budget` steps, keeping a failing program apart from an exhausted budget,
  * and Blaster decides the resulting proposition. Each test is read according to its polarity
  * (design doc §6.2), so a proof at any budget holds without the budget, and a statement that a
  * program fails can be proved. A closed statement, without quantified variables, has nothing to
  * search for: Lean decides it by running its predicates, with `native_decide`
  * ([[ProofKind.LeanNative]]). A counterexample is replayed on the Scalus CEK before it is reported
  * as a refutation. Other statement shapes are rejected during preparation.
  *
  * The checks run in a Lean server, one after another: the server loads the workspace once, and a
  * check is an edit of its document (docs/design/verification-details/lean-server.md). The tactic
  * asks its provider for the server before every check, and so needs no Lean to be made, or to
  * prepare a statement.
  */
final class UplcBlaster private (
    val budget: Budget,
    val servers: LeanServerProvider,
    val timeout: Option[FiniteDuration],
    val attemptTimeout: Option[FiniteDuration],
    val maxHeartbeats: Int,
    val checksKeptIn: Option[Path],
    lastChecksOnly: Boolean,
    fixedPlan: MappingPlan.Fixed,
    /** How the tactic prefers to map the variables' nodes ([[VariableMapping]]), or none where it
      * was not said: [[VariableMapping.default]], unless whoever runs the tactic says otherwise for
      * itself, as a suite of proofs does for its checks ([[withMappingUnlessSet]]).
      */
    val mapping: Option[VariableMapping] = None
) extends Tactic {
    override type Prepared = UplcBlaster.Lowered

    budget match
        case Budget.LeanSteps(steps) =>
            require(steps > 0, "the UPLC Blaster budget must be positive")
        case Budget.Within(steps) =>
            require(steps > 0, "the UPLC Blaster budget must be positive")
        case Budget.Auto =>
    require(timeout.forall(_.length > 0), "the UPLC Blaster timeout must be positive")
    require(
      attemptTimeout.forall(_.length > 0),
      "the UPLC Blaster timeout of an attempt must be positive"
    )
    require(maxHeartbeats >= 0, "Lean's limit of work must not be negative")

    /** The same tactic with another limit on the work Lean does for one command of a check, in
      * place of [[UplcBlaster.defaultMaxHeartbeats]]. `0` is no limit: a check then runs until it
      * ends, or until the tactic's time limit.
      */
    def withMaxHeartbeats(limit: Int): UplcBlaster =
        new UplcBlaster(
          budget,
          servers,
          timeout,
          attemptTimeout,
          limit,
          checksKeptIn,
          lastChecksOnly,
          fixedPlan,
          mapping
        )

    /** The same tactic with each variable named in `names` one `Data`, whatever the rules would map
      * it as, and the other nodes as before: the unknowns of [[CallsAsUnknowns]] whose values have
      * lists, which Lean would otherwise have as lists it builds terms of.
      */
    private[uplcblaster] def withVariablesAsData(names: Set[String]): UplcBlaster =
        if names.isEmpty then this
        else
            new UplcBlaster(
              budget,
              servers,
              timeout,
              attemptTimeout,
              maxHeartbeats,
              checksKeptIn,
              lastChecksOnly,
              new MappingPlan.Fixed(
                fixedPlan.paths ++ names,
                (variable, path, tp) =>
                    if names(path) then Some(MappingPlan.Mapping.AsData)
                    else fixedPlan.mapping(variable, path, tp)
              ),
              mapping
            )

    /** The same tactic with no time limit, of the whole run or of one attempt. A check then runs
      * until it ends or Lean gives it up at its limit of work, and one that does neither until its
      * thread is interrupted or the server closed.
      */
    def withoutTimeout: UplcBlaster =
        new UplcBlaster(
          budget,
          servers,
          None,
          None,
          maxHeartbeats,
          checksKeptIn,
          lastChecksOnly,
          fixedPlan,
          mapping
        )

    /** The same tactic with a time limit for one attempt, beside that of the whole run. A tactic
      * that finds its budget ([[Budget.Auto]]) makes one check after the other, and its time limit
      * is for them all: without this, one check that follows a program through a loop takes all the
      * time that is left. A search can also go on from one quick check to the next without an end,
      * which only the limit of the whole run ends. A tactic whose budget is given makes one check,
      * which gets the shorter of the two.
      */
    def withAttemptTimeout(limit: FiniteDuration): UplcBlaster =
        new UplcBlaster(
          budget,
          servers,
          timeout,
          Some(limit),
          maxHeartbeats,
          checksKeptIn,
          lastChecksOnly,
          fixedPlan,
          mapping
        )

    /** The same tactic, writing every check it runs into `directory` as well, each in a directory
      * of its own: the check's `Check.lean` and the files of its leaves, to read or to run by hand
      * with `lake lean Check.lean` in the workspace. It is set here in place of the environment
      * variable `SCALUS_LEAN_KEEP_CHECKS`, which a tactic otherwise follows.
      */
    def withChecksKeptIn(directory: Path): UplcBlaster =
        new UplcBlaster(
          budget,
          servers,
          timeout,
          attemptTimeout,
          maxHeartbeats,
          Some(directory),
          false,
          fixedPlan,
          mapping
        )

    /** [[withChecksKeptIn]], keeping only the checks of the tactic's last run in `directory`: a run
      * removes what an earlier one wrote there before it writes its own. A run is what one
      * statement asks of the tactic, its search for a budget included; a statement whose kept
      * result is taken runs nothing, and leaves the directory as it is.
      */
    def withLastChecksKeptIn(directory: Path): UplcBlaster =
        new UplcBlaster(
          budget,
          servers,
          timeout,
          attemptTimeout,
          maxHeartbeats,
          Some(directory),
          true,
          fixedPlan,
          mapping
        )

    /** Where the tactic writes the checks it runs: the directory it was told
      * ([[withChecksKeptIn]]), or the one the environment variable `SCALUS_LEAN_KEEP_CHECKS` names.
      */
    def keptChecks: Option[Path] = checksKeptIn.orElse(UplcBlaster.keptChecksFromEnvironment)

    /** The same tactic, mapping the variables' nodes that `plan` fixes as it says, in place of its
      * own decisions ([[MappingPlan.Fixed]]): for the tactic's tests, and for measuring its rules.
      * Given any plan but [[MappingPlan.Fixed.none]], it keeps no results ([[fingerprint]]).
      */
    private[verify] def withFixedPlan(plan: MappingPlan.Fixed): UplcBlaster =
        new UplcBlaster(
          budget,
          servers,
          timeout,
          attemptTimeout,
          maxHeartbeats,
          checksKeptIn,
          lastChecksOnly,
          plan,
          mapping
        )

    /** The same tactic, mapping the variables' nodes as `preferred` prefers for their types
      * ([[VariableMapping]]): `VariableMapping.rules.preferLeanTypes` passes a script context as
      * CardanoLedgerApi's typed one. The mapping is part of every check's text, and so of what a
      * kept result rests on.
      */
    def withMapping(preferred: VariableMapping): UplcBlaster =
        new UplcBlaster(
          budget,
          servers,
          timeout,
          attemptTimeout,
          maxHeartbeats,
          checksKeptIn,
          lastChecksOnly,
          fixedPlan,
          Some(preferred)
        )

    /** [[withMapping]] of `preferred` where no mapping was said, as a suite's default. */
    def withMappingUnlessSet(preferred: VariableMapping): UplcBlaster =
        if mapping.isDefined then this else withMapping(preferred)

    override val name: String = "uplc-blaster"

    /** The statement lowered for Blaster: without its quantifiers over functions that it does not
      * use, and refused where it uses one, whose code Blaster does not have
      * ([[FunctionVariables]]).
      */
    override def prepare(goal: Goal): Either[CompatibilityReport, Prepared] =
        FunctionVariables.forBlaster(goal.statement.prop) match
            case Left(reason) => Left(UplcBlaster.unsupported(goal, reason))
            case Right(prop)  => lowered(goal, prop)

    /** `goal`, lowered with `prop` for its statement: its variables of a function type included, as
      * a proof by hand reads them ([[LeanManual]]).
      */
    private[uplcblaster] def lowered(
        goal: Goal,
        prop: Prop
    ): Either[CompatibilityReport, Prepared] = {
        UplcBlaster
            .lower(
              prop,
              goal.functions,
              fixedPlan,
              // Within a budget a run the budget cuts counts for the statement, and where the
              // claim is false the rejecting program runs the premise after it: a proof in the
              // rejecting form would not be of the inputs on which the premise and the claim end
              // within the budget. The statement is checked as written.
              rejecting = UplcBlaster.rejectable(goal.statement.origin) && !budget.isInstanceOf[
                Budget.Within
              ],
              mapping.getOrElse(VariableMapping.default),
              expectsRefutation = goal.statement.expected == ExpectedOutcome.Falsified
            )
            .flatMap(lowered =>
                budget match
                    case Budget.Within(_) if lowered.hasExistential =>
                        Left(
                          "a check within a budget reads a run the budget cuts in the " +
                              "statement's favour, and such a run is no witness: it is of a " +
                              "statement whose quantifiers all stand for every value, a forAll in " +
                              "a positive position or an exists in a negative one"
                        )
                    case Budget.Within(steps) => Right(lowered.copy(within = Some(steps)))
                    case _                    => Right(lowered)
            )
            .map(UplcBlaster.named(_, goal.statement.name))
            .left
            .map(UplcBlaster.unsupported(goal, _))
    }

    /** The Lean module `module` that states `goal`, which `artifact` proved, as it was proved: at
      * the artifact's budget, and as written where that decided ([[UplcBlaster.statementModule]]).
      * A proof with calls as unknowns ([[ProofKind.BlasterOfUnknowns]]) is refused: its module is
      * assembled from its check ([[assembledModule]]). The reason where the goal is not in the
      * tactic's language.
      */
    def statementModule(
        goal: Goal,
        artifact: UplcBlaster.Artifact,
        module: String,
        directory: String
    ): Either[String, UplcBlaster.StatementModule] = {
        if artifact.kind == ProofKind.BlasterOfUnknowns then
            Left(
              s"${goal.statement.name} is proved with calls as unknowns: its module is assembled " +
                  "from its check (assembledModule)"
            )
        else
            prepare(goal).left
                .map(report => s"${goal.statement.name} is not in the tactic's language: $report")
                .map { prepared =>
                    UplcBlaster.statementModule(
                      if artifact.asWritten then prepared.asWritten else prepared,
                      artifact.budget,
                      Some(artifact.kind),
                      maxHeartbeats,
                      module,
                      directory
                    )
                }
    }

    /** The Lean module `module` that states `goal`, which `artifact` proved with calls as unknowns
      * ([[ProofKind.BlasterOfUnknowns]]), and proves it as `assembly` says
      * ([[UplcBlaster.assembledModule]]). The proof is of other programs: the module states `goal`,
      * which this tactic lowers as written, of runs of any number of steps: of every function where
      * it uses a variable of one, as a proof by hand reads it, though Blaster took the statement
      * only with the walks the function was passed to as unknowns ([[FunctionVariables]]). A proof
      * of another kind is refused ([[statementModule]]). The reason where the goal is not in the
      * tactic's language.
      */
    def assembledModule(
        goal: Goal,
        artifact: UplcBlaster.Artifact,
        module: String,
        directory: String,
        assembly: UplcBlaster.Assembly
    ): Either[String, UplcBlaster.StatementModule] = {
        if artifact.kind != ProofKind.BlasterOfUnknowns then
            Left(
              s"${goal.statement.name} is proved by a proof of the kind ${artifact.kind}, not with " +
                  "calls as unknowns: its module is not assembled (statementModule)"
            )
        else
            lowered(goal, FunctionVariables.withoutUnused(goal.statement.prop)).left
                .map(report => s"${goal.statement.name} is not in the tactic's language: $report")
                .map { prepared =>
                    UplcBlaster.assembledModule(
                      if artifact.asWritten then prepared.asWritten else prepared,
                      maxHeartbeats,
                      module,
                      directory,
                      assembly
                    )
                }
    }

    /** `goal`, which `artifact` proved, as a statement of the Universal Annotation Language whose
      * functions are named after `id` ([[UplcBlaster.ualStatement]]), as it was proved. The
      * language has no form of a proof with calls as unknowns: the statement at its budget is of
      * the programs with unknowns, and of the programs as written it does not hold at that budget.
      */
    def ualStatement(
        goal: Goal,
        artifact: UplcBlaster.Artifact,
        id: String
    ): Either[String, UplcBlaster.UalStatement] =
        if artifact.kind == ProofKind.BlasterOfUnknowns then
            Left(
              s"${goal.statement.name} is proved with its walks as unknowns, which the Universal " +
                  "Annotation Language has no form of"
            )
        else
            prepare(goal).left
                .map(report => s"${goal.statement.name} is not in the tactic's language: $report")
                .flatMap { lowered =>
                    val proved = if artifact.asWritten then lowered.asWritten else lowered
                    UplcBlaster.ualStatement(proved, artifact.budget, id)
                }

    /** A search starts at the budget that was kept, also with another revision of Blaster or of the
      * library, or for another statement of its name: where the statement is still decided there,
      * that is one check.
      */
    override def run(prepared: Prepared, earlier: Option[Kept]): ExecutionResult = {
        val first = earlier.flatMap(_.notes.get(UplcBlaster.budgetNote)).flatMap(_.toIntOption)
        // Where the statement as written decided before, the rejecting form decided nothing then:
        // the statement as written is checked first, and the rejecting form after it, where it
        // decides nothing now.
        val decidedAsWritten =
            earlier.exists(_.notes.get(UplcBlaster.formNote).contains(UplcBlaster.asWrittenForm))
        checkOrSearch(prepared, first, asWrittenFirst = decidedAsWritten)
    }

    /** Runs the check, or the search for its budget, which starts at `first` where that is given.
      */
    private def checkOrSearch(
        prepared: Prepared,
        first: Option[Int],
        asWrittenFirst: Boolean
    ): ExecutionResult = {
        val kept = keptChecks
        if lastChecksOnly then kept.foreach(Directories.remove)
        budget match
            case Budget.LeanSteps(steps) =>
                checkAt(prepared, steps, kept, asWrittenFirst)
            case Budget.Within(steps) =>
                checkAt(prepared, steps, kept, asWrittenFirst)
            // A search makes several checks, and asks for the server before each.
            case Budget.Auto =>
                UplcBlaster.search(
                  prepared,
                  maxHeartbeats,
                  servers,
                  timeout,
                  attemptTimeout,
                  kept,
                  first,
                  asWrittenFirst
                )
    }

    /** One check of `prepared` at `steps`. */
    private def checkAt(
        prepared: Prepared,
        steps: Int,
        kept: Option[Path],
        asWrittenFirst: Boolean
    ): ExecutionResult =
        servers.server() match
            case Left(reason) => VerificationResult.Failed(reason)
            case Right(server) =>
                val shorter = (timeout ++ attemptTimeout).minOption
                UplcBlaster.check(
                  prepared,
                  steps,
                  maxHeartbeats,
                  server,
                  shorter,
                  kept,
                  asWrittenFirst
                )

    /** What a result rests on: the statement as Lean is given it, the programs, and Lean's side,
      * which is read from the workspace of the tactic's servers. A tactic whose provider does not
      * say which workspace that is, or names a directory that is none, keeps no results, nor does
      * one with a fixed plan ([[withFixedPlan]]).
      */
    override def fingerprint(prepared: Prepared): Option[Fingerprint] =
        // A check under a fixed plan is a test or a measurement. A statement keeps one result,
        // which the check under the tactic's own plan would have.
        if fixedPlan ne MappingPlan.Fixed.none then None
        else
            servers.workspace
                .filter(workspace => Files.isRegularFile(workspace.resolve("lean-toolchain")))
                .map(UplcBlaster.fingerprint(prepared, _))

    /** What a statement is, as its fingerprint has it, without hashing the workspace: under the
      * tactic's own plan only, as [[fingerprint]].
      */
    override def identity(prepared: Prepared): Option[(String, List[String])] =
        Option.when(fixedPlan eq MappingPlan.Fixed.none)(UplcBlaster.identity(prepared))

    override def keep(prepared: Prepared, result: ExecutionResult): Option[Kept] =
        UplcBlaster.kept(prepared, result)

    override def restore(prepared: Prepared, kept: Kept): Either[String, ExecutionResult] =
        UplcBlaster.restored(prepared, kept)

    /** A refutation whose Lean predicates Lean evaluated is none with another side of the backend:
      * the predicates, as the ledger's rules, are of that side, and may give another verdict now.
      */
    override def restoreOnAnotherSide(
        prepared: Prepared,
        kept: Kept
    ): Either[String, ExecutionResult] =
        UplcBlaster.restoredOnAnotherSide(prepared, kept)
}

object UplcBlaster {

    /** The report that `goal` is not in the tactic's language, for `reason`. */
    private[uplcblaster] def unsupported(goal: Goal, reason: String): CompatibilityReport = {
        CompatibilityReport(
          List(CompatibilityIssue.UnsupportedFeature(List(goal.statement.name), reason))
        )
    }

    /** What Lean reported about a statement, and which compiled programs it was about.
      *
      * @param programHashes
      *   the SHA-256 of each leaf's program CBOR, in the order of [[Lowered.leaves]]
      * @param budget
      *   the steps of Lean's machine the check ran with: those the tactic was given, or those it
      *   found ([[Budget.Auto]])
      * @param counterexample
      *   for a refutation, the value of each quantified variable, by name, as replayed on the
      *   Scalus CEK; empty otherwise
      * @param read
      *   how the counterexample was read from `output`, where the solver's values had characters
      *   that are none of their type (`UplcBlaster.renaming`); empty otherwise
      * @param kind
      *   [[ProofKind.Blaster]] for a statement with quantified variables, and
      *   [[ProofKind.LeanNative]] for a closed statement, which Lean decides by evaluation
      * @param kept
      *   whether the result is one that was kept, and this run did not ask Lean
      *   ([[scalus.verify.KeptResults]]). A proof is then the word of the run that kept it, and
      *   `output` is empty; a refutation was replayed on the Scalus CEK as any other.
      */
    final case class Artifact(
        programHashes: List[String],
        budget: Int,
        output: String,
        counterexample: List[(String, Constant)],
        read: String,
        kind: ProofKind,
        kept: Boolean,
        /** Whether the statement as written decided, where the rejecting form decided nothing
          * ([[Lowered.unrewritten]]).
          */
        asWritten: Boolean = false,
        /** Of a refutation, what Lean evaluated the statement's Lean predicates to on the
          * counterexample, in the order they are in the statement ([[LeafFormula.Satisfies]]).
          */
        verdicts: List[Boolean] = Nil
    ) extends ProofArtifact {
        override def shownCounterexample: List[String] =
            counterexample.map((variable, value) => s"$variable = $value")
    }

    /** A lowered statement over its leaves, retaining its quantifiers and connectives.
      *
      * The leaves of a statement are the nodes of its [[Prop]] tree that are not connectives:
      * tests, calls, `denotes` and `equal`. [[lower]] compiles each leaf into a closed UPLC program
      * in [[Lowered.leaves]], and a `LeafFormula` keeps the connectives around them, with each leaf
      * replaced by its index there. `<=>` is already split into two implications, and a partial
      * call `whenReturns(f, a)(k)` is already `denotes(f(a)) ==>: call(f, a)(k)`, two leaves. Both
      * the Lean proposition (`renderFormula`) and the replay of a counterexample (`holds`) are read
      * from it.
      */
    enum LeafFormula {

        /** The predicate returns `true`. */
        case Test(leaf: Int)

        /** The predicate returns without an error. */
        case Denotes(leaf: Int)
        case And(left: LeafFormula, right: LeafFormula)
        case Or(left: LeafFormula, right: LeafFormula)
        case Not(inner: LeafFormula)
        case Implies(premise: LeafFormula, conclusion: LeafFormula)
        case Forall(binders: List[Int], body: LeafFormula)
        case Exists(binders: List[Int], body: LeafFormula)

        /** A Lean predicate holds of a `Data` ([[Prop.Satisfies]]): no program, so no budget cuts
          * it, and Lean reads it the same in a positive and in a negative position.
          */
        case Satisfies(predicate: LeanPredicate, argument: LeanArgument)
    }

    /** The `Data` a Lean predicate of a statement is of ([[LeafFormula.Satisfies]]): a binder, a
      * variable passed as one `Data`, or a constant.
      */
    enum LeanArgument {

        /** The binder at `index`, of the Lean type `typed` where it has one, else of `Data`. */
        case Binder(index: Int, typed: Option[LeanTypeBinding] = None)
        case Constant(data: Data)

        /** Its `Data` among `values`, the values of the binders. */
        def dataOf(values: List[scalus.uplc.Constant]): Either[String, Data] = this match
            case Binder(index, _) =>
                values.lift(index) match
                    case Some(scalus.uplc.Constant.Data(data)) => Right(data)
                    case other => Left(s"the binder x$index has the value $other, no Data")
            case Constant(data) => Right(data)
    }

    /** A statement lowered for Lean: its primitive binders, its body, and one closed UPLC program
      * per leaf of the body. Every program takes the values of its in-scope binders in order.
      */
    final case class Lowered(
        binders: List[PropExpr.Ident[?]],
        body: LeafFormula,
        leaves: Vector[Program],
        private[uplcblaster] val leafBinders: Vector[List[Int]],
        /** For each binder, the Lean predicate its values satisfy, where Lean's variable has more
          * values than its type: a function to `Bool`, applied to the variable in the quantifier.
          */
        private[uplcblaster] val predicates: Vector[Option[String]] = Vector.empty,
        /** The budget it is checked within ([[Budget.Within]]), where it is: a run the budget cuts
          * is read in the statement's favour, and a proof is one within the budget.
          */
        private[uplcblaster] val within: Option[Int] = None,
        /** How the variables reach Lean ([[MappingPlan]]): each case class and enum of a variable
          * by fields or as `Data`, by the rules of the plan, and the root of a variable with
          * limits, whatever its type, as `Data`, but for the nodes a fixed plan maps otherwise
          * ([[MappingPlan.Fixed]]).
          */
        plan: MappingPlan = MappingPlan.empty,
        /** The recursive Lean definitions that [[predicates]] use, each once: the walks of the
          * lists and maps in the variables' types, and the blocks of the types among them that
          * contain themselves ([[DataEncoding.leanRecursions]]).
          */
        private[uplcblaster] val recursions: List[String] = Nil,
        /** The statement lowered as written, where the rejecting form rewrote an implication of it
          * ([[UplcBlaster.lower]]), over the same binders: the replay of a counterexample decides
          * by it, and a check falls back to it where the rejecting form decides nothing.
          */
        private[uplcblaster] val unrewritten: Option[Lowered] = None,
        /** The statement's name, which the trace says ([[UplcBlaster.tracing]]). */
        private[uplcblaster] val name: String = "",
        /** For each binder, the Lean type it has where it is mapped as one
          * ([[MappingPlan.Mapping.AsLeanType]]): its programs are given the value's `Data`, and no
          * premise restricts it.
          */
        private[uplcblaster] val typed: Vector[Option[LeanTypeBinding]] = Vector.empty,
        /** The binders that stand for every value Lean has, of their type or not: a value of one is
          * read as it is, and is never outside the type ([[CallsAsUnknowns]]'s unknowns, which have
          * no premise of their type).
          */
        private[uplcblaster] val unrestricted: Set[Int] = Set.empty
    ) {

        /** The Lean type of the binder at `index`, where it has one. */
        private[uplcblaster] def typedAt(index: Int): Option[LeanTypeBinding] =
            typed.lift(index).flatten

        /** The SHA-256 of each leaf's program CBOR, in the order of [[leaves]]. */
        def programHashes: List[String] = leaves.toList.map(UplcBlaster.programHash)

        /** The statement as written ([[unrewritten]]) under this lowering's name, which a module of
          * it names in its header and is claimed by: the lowering as written is named for the
          * trace, "<name> (as written)". This lowering where the statement is lowered as written.
          */
        private[uplcblaster] def asWritten: Lowered =
            unrewritten.map(_.copy(name = name)).getOrElse(this)

        /** Whether a quantifier of the statement asks for a witness: an `exists` in a positive
          * position, or a `forAll` in a negative one, under `!` or in the premise of `==>:`. Either
          * side of `<=>` is in both.
          *
          * Without one, every variable ranges over all its values, and the statement is false where
          * its body is false of one assignment. With one, an assignment shows nothing: the witness
          * may be another value.
          */
        def hasExistential: Boolean = quantifiers(body).exists((_, universal) => !universal)
    }

    /** The Scalus CEK budget for replaying a counterexample: a hundred times the mainnet
      * per-transaction limit. It only guards against a predicate that does not terminate.
      */
    private val replayBudget = ExUnits(memory = 1_400_000_000L, steps = 1_000_000_000_000L)

    private lazy val replayVm: PlutusVM = PlutusVM.makePlutusV3VM()

    /** Compile configuration supported by the current PlutusCoreBlaster model. */
    val options: Options = Options.releaseUntagged.copy(valueBuiltins = false)

    /** A tactic that runs its checks in the Lean server `servers` gives it: one for a workspace
      * that has this module's Lean library. Whoever made the provider ends its servers. A check is
      * given up after [[defaultTimeout]].
      */
    def apply(budget: Budget, servers: LeanServerProvider): UplcBlaster = {
        new UplcBlaster(
          budget,
          servers,
          Some(defaultTimeout),
          None,
          defaultMaxHeartbeats,
          None,
          false,
          MappingPlan.Fixed.none
        )
    }

    def apply(budget: Budget, servers: LeanServerProvider, timeout: FiniteDuration): UplcBlaster = {
        new UplcBlaster(
          budget,
          servers,
          Some(timeout),
          None,
          defaultMaxHeartbeats,
          None,
          false,
          MappingPlan.Fixed.none
        )
    }

    /** The time a check gets unless told otherwise: ten minutes by the clock, from the moment the
      * tactic runs it. A check that takes longer is given up, and the tactic is inconclusive.
      *
      * Some statements Lean does not finish, such as one whose program loops over a list of unknown
      * length. Lean's own limit is one of work ([[defaultMaxHeartbeats]]), and it does not end
      * every such check: it is looked at only at some points of Lean's code, and the solver's time
      * is not counted. This limit ends them all. [[UplcBlaster.withoutTimeout]] lifts it.
      */
    val defaultTimeout: FiniteDuration = 10.minutes

    /** Lean's own default for `maxHeartbeats`, its limit on the work of one command. A heartbeat is
      * a unit of that work, a thousand small allocations, counted the same on every machine.
      */
    val leanMaxHeartbeats: Int = 200000

    /** The limit a tactic sets unless told otherwise ([[UplcBlaster.withMaxHeartbeats]]): twice
      * Lean's own.
      *
      * Lean gives a command of a check up when it has done this much work, and the check is then
      * inconclusive. A command is the symbolic run of one leaf, or Blaster's translation of the
      * statement. The time the solver takes is none of Lean's work, and is not counted.
      */
    val defaultMaxHeartbeats: Int = 2 * leanMaxHeartbeats

    /** Where the checks that run are also written, for looking into one, where code says nothing
      * ([[UplcBlaster.withChecksKeptIn]]): the directory the environment variable
      * `SCALUS_LEAN_KEEP_CHECKS` names, where it is set.
      */
    private[uplcblaster] def keptChecksFromEnvironment: Option[Path] =
        sys.env.get("SCALUS_LEAN_KEEP_CHECKS").filter(_.nonEmpty).map(Path.of(_))

    /** Whether the tactic says what it does, a line at a time on the standard output, where the
      * environment variable `SCALUS_BLASTER_TRACE` is set: the lowering of each statement, the
      * rejecting form's attempt and the check of the statement as written after it, each check of
      * Lean's with its budget, its time and what it came to, and on each replay what each program
      * did on the values. A line names its statement, and `(as written)` its lowering as written.
      */
    private[uplcblaster] val tracing: Boolean =
        sys.env.get("SCALUS_BLASTER_TRACE").exists(_.nonEmpty)

    /** Says `message` of `goal`, where the tactic traces ([[tracing]]). */
    private[uplcblaster] def trace(goal: Lowered, message: => String): Unit =
        if tracing then println(s"[uplc-blaster] ${goal.name}: $message")

    /** `lowered`, named `name`, and its lowering as written too; the trace says both. */
    private[uplcblaster] def named(lowered: Lowered, name: String): Lowered = {
        val result = lowered.copy(
          name = name,
          unrewritten = lowered.unrewritten.map(_.copy(name = s"$name (as written)"))
        )
        (result :: result.unrewritten.toList).foreach(goal =>
            trace(goal, s"${goal.leaves.size} programs, ${goal.body}")
        )
        result
    }

    /** ", in" a time limit, for the trace, where there is one. */
    private def limited(wait: Option[FiniteDuration]): String =
        wait.fold("")(time => s", in ${time.toSeconds} s")

    /** `time` as a reason says it: in whole seconds from a second on, and in its own unit below. */
    private def roughly(time: FiniteDuration): FiniteDuration =
        if time >= 1.second then FiniteDuration(time.toSeconds, SECONDS) else time

    /** The time since `started`, a `System.nanoTime`, for the trace. */
    private def since(started: Long): String =
        f"after ${(System.nanoTime() - started) / 1e9}%.1f s"

    /** What a check came to, for the trace. */
    private def described(probe: Probe): String = probe match
        case Probe.Decided(result)           => described(result)
        case Probe.Spurious(_, _, reason, _) => reason
        case Probe.Unreplayed(reason)        => s"unreplayed: $reason"
        case Probe.ClaimFails(reason)        => s"the claim fails: $reason"

    private def described(result: ExecutionResult): String = result match
        case _: VerificationResult.Proven            => "proved"
        case _: VerificationResult.ProvenWithin      => "proved within the budget"
        case _: VerificationResult.ProvenAssuming    => "proved assuming contracts"
        case _: VerificationResult.Refuted           => "refuted"
        case VerificationResult.Inconclusive(reason) => s"inconclusive: $reason"
        case VerificationResult.Failed(reason)       => s"failed: $reason"

    /** What each program did on a replay, by its place among the leaves, for the trace. */
    private def ran(outcomes: Vector[Outcome]): String =
        outcomes.zipWithIndex
            .map { (outcome, leaf) =>
                val what = outcome match
                    case Outcome.Returned(Term.Const(Constant.Bool(value), _)) => value.toString
                    case Outcome.Returned(_)                                   => "returned"
                    case Outcome.Failed                                        => "failed"
                    case Outcome.Exhausted => "exhausted the replay budget"
                s"#$leaf $what"
            }
            .mkString(", ")

    /** Lowers a statement in the supported fragment, or explains why it is outside it.
      *
      * The fragment has universal and existential quantifiers over `BigInt`, `Boolean`,
      * `ByteString`, `String`, `Data`, lists and maps, and case classes and enums of them. A
      * variable of a case class becomes one variable per field in [[Lowered.binders]], and one of
      * an enum a constructor's number and the fields of every constructor; each test builds it from
      * them. A list or a map is one variable, in the form it is passed, and only where it stands
      * for every value ([[Variable.isLarger]]). A function is any lambda, and also only where it
      * stands for every value ([[Variable.Function]]). `existsLet` applies its body to the supplied
      * witness and introduces no Lean quantifier. Leaves are Boolean tests, calls whose
      * continuation is a test or another total call, `denotes`, and `equal` over `BigInt`,
      * `Boolean`, `ByteString`, `String` and `Data`. A call's arguments and result, and the operand
      * of `denotes`, can have any type. Its connectives are `&&`, `||`, `!`, `==>:` and `<=>`.
      * `<=>` becomes two implications, because its operands occur in both polarities. A partial
      * call, `whenReturns(f, a)(r => p)`, becomes `denotes(f(a)) ==>: call(f, a)(r => p)`: its two
      * leaves run the function's program each.
      *
      * A call of a function in `functions` is linked to that function's compiled program, so the
      * function's bytes appear unchanged in the predicate. A function of several parameters is
      * called with a tuple written out as `(a, b, ...)`, and its program is applied to each value
      * in turn. Other `@Compile` definitions a test uses are compiled together with the test.
      *
      * Where the statement claims that a success implies tests, of values it quantifies over, that
      * implication is in the rejecting form ([[rejectable]]), and [[Lowered.unrewritten]] is the
      * statement lowered as written: the replay of a counterexample decides by it, and a check
      * falls back to it where the rejecting form decides nothing
      * (docs/design/verification-details/uplc-blaster.md, "The rejecting form").
      */
    def lower(prop: Prop, functions: FunctionTable): Either[String, Lowered] =
        lower(prop, functions, MappingPlan.Fixed.none)

    /** [[lower]], with the nodes that `fixed` maps mapped as it says, in place of the tactic's own
      * decisions ([[MappingPlan.Fixed]]). A node of a case class or an enum mapped as `Data` is one
      * Lean `Data` variable, named by its path, restricted to the encodings of its type's values as
      * a [[Props.forAllDataLimited]] variable is, and decoded in the value each test builds.
      */
    private[verify] def lower(
        prop: Prop,
        functions: FunctionTable,
        fixed: MappingPlan.Fixed
    ): Either[String, Lowered] = lower(prop, functions, fixed, rejecting = true)

    /** [[lower]], with the rejecting form where `rejecting`. Without it, every implication is
      * lowered as written, and there is no [[Lowered.unrewritten]]. The variables are mapped as a
      * check maps them where nothing says otherwise ([[VariableMapping.default]]).
      */
    private[verify] def lower(
        prop: Prop,
        functions: FunctionTable,
        fixed: MappingPlan.Fixed,
        rejecting: Boolean
    ): Either[String, Lowered] =
        lower(prop, functions, fixed, rejecting, VariableMapping.default)

    /** [[lower]], with the nodes of the variables mapped as `mapping` prefers for their types,
      * where the plan `fixed` does not map them ([[VariableMapping]]).
      */
    private[verify] def lower(
        prop: Prop,
        functions: FunctionTable,
        fixed: MappingPlan.Fixed,
        rejecting: Boolean,
        mapping: VariableMapping
    ): Either[String, Lowered] =
        lower(prop, functions, fixed, rejecting, mapping, expectsRefutation = false)

    /** [[lower]] of a statement that is expected to be refuted, a negative control, where
      * `expectsRefutation`: [[VariableMapping.Choice.Auto]] maps its variables by that.
      */
    private[verify] def lower(
        prop: Prop,
        functions: FunctionTable,
        fixed: MappingPlan.Fixed,
        rejecting: Boolean,
        mapping: VariableMapping,
        expectsRefutation: Boolean
    ): Either[String, Lowered] =
        lowering(prop, functions, fixed, rejecting, mapping, expectsRefutation).flatMap {
            (lowered, rewritten) =>
                if !rewritten then Right(lowered)
                else
                    // The implications the rejecting form rewrites quantify over nothing, so the
                    // statement as written has the same binders, and a counterexample's values are
                    // values of both.
                    lowering(prop, functions, fixed, rejecting = false, mapping, expectsRefutation)
                        .map { (unrewritten, _) =>
                            if unrewritten.binders != lowered.binders then
                                throw new IllegalStateException(
                                  s"the statement as written has the binders ${unrewritten.binders}, and " +
                                      s"its rejecting form ${lowered.binders}"
                                )
                            lowered.copy(unrewritten = Some(unrewritten))
                        }
        }

    /** [[lower]] without [[Lowered.unrewritten]]: with the rejecting form where `rejecting`, and
      * with every implication as written where not; and whether the rejecting form rewrote one.
      */
    private def lowering(
        prop: Prop,
        functions: FunctionTable,
        fixed: MappingPlan.Fixed,
        rejecting: Boolean,
        mapping: VariableMapping,
        expectsRefutation: Boolean
    ): Either[String, (Lowered, Boolean)] =
        checkSignatures(prop, functions).flatMap { _ =>
            // How each variable reaches Lean: its decided nodes, each recorded as it is mapped, and
            // the number of variables quantified so far, which tells the nodes of each apart.
            val planned = ArrayBuffer.empty[MappingPlan.Node]
            var quantifiedSoFar = 0
            val binders = ArrayBuffer.empty[PropExpr.Ident[?]]
            // The predicate of each binder, in the order of `binders`, and the encodings they are of.
            val predicates = ArrayBuffer.empty[Option[String]]
            val restricted = ArrayBuffer.empty[DataEncoding]
            // The binders whose predicate is not exact, which may stand only for every value.
            val inexact = scala.collection.mutable.Set.empty[Int]
            // The binders of a function type, by their position: any lambda, so inexact too.
            val functionBinders = scala.collection.mutable.Set.empty[Int]
            // The Lean type of each binder mapped as one ([[VariableMapping.Choice.LeanType]]), by
            // its position.
            val typed = scala.collection.mutable.Map.empty[Int, LeanTypeBinding]
            // The binders whose quantifier asks for a witness, by its position.
            val asking = scala.collection.mutable.Set.empty[Int]
            val leaves = ArrayBuffer.empty[Program]
            val leafBinders = ArrayBuffer.empty[List[Int]]
            // Leaves that are one program over the same variables share it, as the calls of two
            // clauses of a contract do. The variable indices matter: equal program bytes under two
            // different quantifiers are two differently scoped leaves.
            val indices = scala.collection.mutable.Map.empty[(String, List[Int]), Int]
            // The guard of each binder with limits ([[LimitGuards]]), by its position.
            val guards = scala.collection.mutable.Map.empty[Int, Term]
            // Whether the rejecting form rewrote an implication.
            var rewritten = false

            // An expression that goes inside another, as an operand of `==` or the claim and the
            // premise of a rejecting program, without the definitions of the functions in
            // `functions` that the compiler put around it ([[unlinkModuleDefinitions]]). Only
            // those around a whole program are taken off, and one left inside would be compiled
            // from its SIR, in place of the function's own program.
            def part(sir: SIR): SIR = unlinkModuleDefinitions(sir, functions)._1

            // A test in the scope of a binder with limits checks its guard first, and fails where
            // the binder's value does not meet them: there the guard, the premise of what the
            // binder's quantifier says, is false, and what the test does there says nothing. Its
            // `dropList`s of a constant are read as the steps of a list's tail, as the guard reads
            // a list, so that what the guard established holds for the test's reads ([[DropLists]]).
            // Another test keeps them: the steps take more of Lean's machine than `dropList` does.
            def leaf(term: Term, scope: List[Int]): Int = {
                val limited =
                    scope.zipWithIndex.flatMap((binder, at) => guards.get(binder).map(_ -> at))
                if limited.isEmpty then unguardedLeaf(term, scope)
                else
                    val names = scope.indices.map(at => s"scalus_limited_$at")
                    val call = names.foldLeft(term)((f, name) =>
                        Term.Apply(f, Term.Var(NamedDeBruijn(name)))
                    )
                    val meets = limited
                        .map((guard, at) => Term.Apply(guard, Term.Var(NamedDeBruijn(names(at)))))
                        .reduce(LimitGuards.and)
                    val guarded = LimitGuards.ifThenElse(meets, call, Term.Error())
                    unguardedLeaf(
                      DropLists.unrolled(names.foldRight(guarded)(Term.LamAbs(_, _))),
                      scope
                    )
            }

            def unguardedLeaf(term: Term, scope: List[Int]): Int = {
                val program = Program.plutusV3(term)
                indices.getOrElseUpdate(
                  Hex.bytesToHex(program.cborEncoded) -> scope, {
                      leaves += program
                      leafBinders += scope
                      leaves.size - 1
                  }
                )
            }

            /** The primitive Lean binders for one statement binder that `quantifier` introduces,
              * and a binding that rebuilds a case class from its fields in every leaf in its scope.
              * The binder is one `Data` where it has limits ([[Props.forAllDataLimited]]);
              * otherwise each of its nodes is mapped by fields or as `Data` by the rules of the
              * plan ([[Expansion.decide]]), but for the nodes `fixed` maps, whether the statement
              * quantifies over the values of its type or over their `Data` encodings, which is the
              * same. Its decided nodes are recorded in `planned` as they are mapped
              * ([[MappingPlan]]). `polarity` is the quantifier's position, which tells whether the
              * variable asks for a witness.
              *
              * A list's or a map's items are any `Data` to Lean: the quantifier restricts them to
              * the type's with a predicate derived from the type. Where the predicate is not exact,
              * the variable keeps more values than its type, and is checked to stand for every
              * value once the statement is lowered.
              */
            def quantified(
                ident: PropExpr.Ident[?],
                quantifier: Quantifier,
                polarity: Option[Boolean],
                body: Prop
            ): Either[String, (List[Int], List[Binding])] = {
                val variable = quantifiedSoFar
                quantifiedSoFar += 1
                // A variable stands for every value in a forAll in a positive position and in an
                // exists in a negative one; elsewhere it asks for a witness.
                val witness = quantifier match
                    case Quantifier.ForAll => !polarity.contains(true)
                    case Quantifier.Exists => !polarity.contains(false)
                // Where the mapping leaves it to the statement's form ([[VariableMapping.Choice.Auto]]):
                // a Lean type of a negative control, whose refutation is of a value of the Scala
                // type whatever the mapping, or of a variable the statement assumes valid, of which
                // a statement over the Lean type is exactly the one over its `Data`.
                def byForm(binding: LeanTypeBinding): Boolean =
                    expectsRefutation || assumesSatisfied(body, ident.name, binding)
                // The Lean type of a variable with limits, where one exists, the mapping prefers it,
                // and the variable stands for every value: a Lean type that has more values than the
                // Scala type is no witness.
                def leanTypeOf(tp: SIRType): Option[LeanTypeBinding] =
                    LeanTypeBinding
                        .of(tp)
                        .filter(binding =>
                            !witness && (mapping.choiceFor(tp) match
                                case VariableMapping.Choice.LeanType => true
                                case VariableMapping.Choice.Auto     => byForm(binding)
                                case _                               => false)
                        )
                val limits = DataEncoding.limits(ident.tp)
                val mapped = DataEncoding.encoded(ident.tp) match
                    case Some((valueType, decoder)) if limits.all.nonEmpty =>
                        // Its root is one variable, of `Data` or of the Lean type the mapping
                        // prefers for its type: either way the guards walk its `Data`.
                        val binding = leanTypeOf(valueType)
                        quantifiedData(ident, valueType, decoder, limits, binding).map { mapped =>
                            planned += MappingPlan.Node(
                              variable,
                              ident.name,
                              valueType,
                              binding.fold(MappingPlan.Mapping.AsData)(found =>
                                  MappingPlan.Mapping.AsLeanType(found.leanType)
                              ),
                              MappingPlan.Reason.Limited
                            )
                            mapped
                        }
                    // A variable over the Data encodings of its type's values without limits,
                    // which the macros make one of its values, states what one over the values
                    // does, and is mapped as one: its decoder is not read.
                    case encoded =>
                        val values =
                            if encoded.isEmpty then ident
                            else
                                new PropExpr.Ident[Any](
                                  ident.name,
                                  ident.id,
                                  DataEncoding.valueType(ident.tp)
                                )
                        val reason = MappingPlan.Reason.Quantified(quantifier)
                        quantifiedValues(
                          values,
                          new Expansion(
                            variable,
                            reason,
                            fixed,
                            witness,
                            sized = true,
                            None,
                            mapping,
                            Option.when(LeanTypeBinding.of(values.tp).exists(byForm))(values.name)
                          )
                        )
                mapped.foreach((positions, _) => if witness then asking ++= positions)
                mapped
            }

            /** A [[Props.forAllDataLimited]] variable, whose limits `limits` are: one Lean `Data`,
              * restricted to the encodings of its type's values, and the binding that decodes it in
              * every leaf in its scope. The decoder's data declarations go around the leaf with the
              * leaf's own ([[withBuilt]]).
              */
            def quantifiedData(
                ident: PropExpr.Ident[?],
                valueType: SIRType,
                decoder: SIR,
                limits: Limits,
                binding: Option[LeanTypeBinding]
            ): Either[String, (List[Int], List[Binding])] =
                val decoded = Props.openVariables(decoder, List(ident.name))
                val withoutForm = DataLayout.withoutDataForm(valueType)
                val unfit = limits.unfit(valueType)
                lazy val guard = LimitGuards.guard(DataLayout.of(valueType), limits)
                DataEncoding.of(valueType) match
                    case _ if unfit.isDefined =>
                        Left(
                          s"the limits of a binder of ${valueType.show} do not fit it: ${unfit.get}"
                        )
                    case _ if guard.isLeft =>
                        Left(
                          s"the limits of a binder of ${valueType.show} are not checked: " +
                              guard.left.toOption.mkString
                        )
                    case encoding if encoding.unknownReason.nonEmpty =>
                        Left(
                          s"a forAllDataLimited binder of ${valueType.show} is not supported: " +
                              encoding.unknownReason.mkString
                        )
                    // As of a node mapped as Data: such a value is the decoding of no Data.
                    case _ if withoutForm.nonEmpty =>
                        Left(
                          s"a forAllDataLimited binder of ${valueType.show} is not supported: its " +
                              s"part of type ${withoutForm.map(_.show).mkString} has no Data form"
                        )
                    // `d.to[A]` compiles to the compiler's own reading, whatever FromData is
                    // given. A decoder that is not would read other Data than the premise admits.
                    case _ if !decodesByRepresentation(decoded, ident.name) =>
                        Left(
                          s"a forAllDataLimited binder of ${valueType.show} is read otherwise than by " +
                              "the compiler's Data representation of the type, which its premise " +
                              "is derived from: a Data the premise admits could fail to decode, " +
                              "and count as a value of the type"
                        )
                    case _ =>
                        val restriction = variableRestriction(Variable.EncodedData, ident.tp)
                        val position = binders.size
                        binders += new PropExpr.Ident[Any](ident.name, 0L, ident.tp)
                        binding match
                            // Of a Lean type, which says which values it has, and may have more.
                            case Some(leanType) =>
                                predicates += None
                                typed(position) = leanType
                                inexact += position
                            case None =>
                                predicates += restriction.premise
                                restricted ++= restriction.uses
                                if !restriction.exact then inexact += position
                        // A guard that checks less than the limits say leaves the variable more
                        // values than they allow, as a predicate that is not exact does.
                        guard.foreach { checked =>
                            guards(position) = checked.program
                            if !checked.exact then inexact += position
                        }
                        Right(List(position) -> List(Binding(ident.name, valueType, decoded)))

            def quantifiedValues(
                ident: PropExpr.Ident[?],
                expansion: Expansion
            ): Either[String, (List[Int], List[Binding])] =
                // A function is a variable as the quantifier's own, and not inside a value, as a
                // field of a class: there it has no `Data`, and what Blaster takes of a statement
                // is read of its quantifiers' types ([[FunctionVariables]]).
                val expanded =
                    if SIRType.isPolyFunOrFun(ident.tp) then
                        expansion.variables += 1
                        Right(
                          List(new PropExpr.Ident[Any](ident.name, 0L, unwrap(ident.tp))) -> None
                        )
                    else expand(ident.name, ident.tp, Set.empty, expansion)
                expanded.map { (variables, built) =>
                    planned ++= expansion.nodes
                    // A node as a Lean type is one variable of that type, named by its path: Lean's
                    // type, not a premise, says which values it has.
                    val leanTyped = expansion.nodes.collect {
                        case MappingPlan.Node(_, path, tp, MappingPlan.Mapping.AsLeanType(_), _) =>
                            path -> LeanTypeBinding.of(tp).get
                    }.toMap
                    val restrictions = variables.map(v =>
                        if leanTyped.contains(v.name) then None
                        else
                            variableOf(v.tp)
                                .filter(_.isLarger)
                                .map(kind => variableRestriction(kind, v.tp))
                    )
                    val from = binders.size
                    binders ++= variables
                    predicates ++= restrictions.map(_.flatMap(_.premise))
                    restricted ++= restrictions.flatMap(_.flatMap(_.uses))
                    inexact ++= variables.indices
                        .filter(i => restrictions(i).exists(!_.exact))
                        .map(from + _)
                    // A Lean type may have more values than the Scala type, as a script context
                    // with parts that are any `Data`.
                    variables.zipWithIndex.foreach { (v, i) =>
                        leanTyped.get(v.name).foreach { binding =>
                            typed(from + i) = binding
                            inexact += from + i
                        }
                    }
                    val positions = (from until binders.size).toList
                    // Lean's lambda may return a value of no type of the function's result, as
                    // a Bool where it returns an Integer: no function of the type does.
                    if SIRType.isPolyFunOrFun(ident.tp) then
                        functionBinders ++= positions
                        inexact ++= positions
                    positions -> built.map(Binding(ident.name, ident.tp, _)).toList
                }

            // A test's program over the values in its quantifier scope, with each case-class
            // variable it uses built from those values.
            def compile(sir: SIR, scope: List[Int], built: List[Binding]): Either[String, Term] =
                compileSirFunction(
                  scope.map(index => binders(index)),
                  withBuilt(built, sir),
                  functions
                )

            // The `Data` a Lean predicate is of, as Lean has it: a binder in scope that is a
            // variable passed as one `Data`, as a script context is, or the constant the statement
            // computed. Lean has no term of an expression over the variables, which only a program
            // computes.
            def leanArgument(value: PropExpr[?], scope: List[Int]): Either[String, LeanArgument] =
                expressionSir(value) match
                    case SIR.Const(Constant.Data(data), _, _) => Right(LeanArgument.Constant(data))
                    case SIR.Var(name, _, _) =>
                        scope.reverse.find(index => binders(index).name == name) match
                            case Some(index)
                                if variableOf(binders(index).tp).contains(Variable.EncodedData) =>
                                Right(LeanArgument.Binder(index, typed.get(index)))
                            case Some(_) | None =>
                                Left(
                                  s"a Lean predicate is of ${PropIdentity.written(name)}, which " +
                                      "Lean does not have as one Data: it is passed by its fields. " +
                                      "A predicate is of a variable passed as one Data, as a " +
                                      "script context is"
                                )
                    case _ =>
                        Left(
                          "a Lean predicate is of a statement variable itself or of a constant, " +
                              "and not of an expression over the variables"
                        )

            // A test, compiled, as the leaf of the formula that `formula` makes of its index.
            def test(
                sir: SIR,
                scope: List[Int],
                built: List[Binding]
            )(formula: Int => LeafFormula): Either[String, LeafFormula] =
                compile(sir, scope, built).map(term => formula(leaf(term, scope)))

            // `polarity` is whether `current` is in a positive position: `true` in a conclusion,
            // which the statement claims; `false` in a negative one, under `!` or in a premise;
            // and none in both, inside `<=>`.
            def loop(
                current: Prop,
                scope: List[Int],
                built: List[Binding],
                polarity: Option[Boolean]
            ): Either[String, LeafFormula] = current match {
                case Prop.Call(fn, arg, result, false, body) =>
                    for
                        returns <- returnsSir(fn, arg, DataEncoding.valueType(result.tp), functions)
                        formula <- loop(
                          Prop.Implies(
                            Prop.Denotes(PropExpr.SIRExpr(returns)),
                            Prop.Call(fn, arg, result, true, body)
                          ),
                          scope,
                          built,
                          polarity
                        )
                    yield formula
                case _: Prop.Bool | _: Prop.Call[?, ?] =>
                    predicateSir(current, functions)
                        .flatMap(sir => test(sir, scope, built)(LeafFormula.Test(_)))
                case Prop.Equal(left, right) =>
                    equality(part(expressionSir(left)), part(expressionSir(right)))
                        .flatMap(sir => test(sir, scope, built)(LeafFormula.Test(_)))
                case Prop.Denotes(expr) =>
                    test(expressionSir(expr), scope, built)(LeafFormula.Denotes(_))
                case Prop.And(left, right) =>
                    for
                        l <- loop(left, scope, built, polarity)
                        r <- loop(right, scope, built, polarity)
                    yield LeafFormula.And(l, r)
                case Prop.Or(left, right) =>
                    for
                        l <- loop(left, scope, built, polarity)
                        r <- loop(right, scope, built, polarity)
                    yield LeafFormula.Or(l, r)
                case Prop.Not(inner) =>
                    loop(inner, scope, built, polarity.map(!_)).map(LeafFormula.Not(_))
                // Where the statement claims that a success implies tests, of values it
                // quantifies over, it is checked in the rejecting form ([[rejectingForm]]). A
                // closed statement, which Lean evaluates, has nothing to prune.
                case Prop.Implies(premise, claim)
                    if rejecting && scope.nonEmpty && polarity.contains(true) &&
                        rejectable(premise, claim) =>
                    rejectingForm(premise, claim, scope, built)
                case Prop.Implies(premise, conclusion) =>
                    for
                        p <- loop(premise, scope, built, polarity.map(!_))
                        c <- loop(conclusion, scope, built, polarity)
                    yield LeafFormula.Implies(p, c)
                case Prop.Rejects(premise, claim) => rejects(premise, claim, scope, built)
                case Prop.Satisfies(predicate, value) =>
                    leanArgument(value, scope).map(LeafFormula.Satisfies(predicate, _))
                case Prop.Iff(left, right) =>
                    for
                        l <- loop(left, scope, built, None)
                        r <- loop(right, scope, built, None)
                    yield LeafFormula.And(LeafFormula.Implies(l, r), LeafFormula.Implies(r, l))
                // A binder with limits stands for the values that meet them: its guard, a test of
                // its own, is the premise of the rest.
                case Prop.Forall(ident, body) =>
                    quantified(ident, Quantifier.ForAll, polarity, body).flatMap {
                        (introduced, bindings) =>
                            loop(body, scope ++ introduced, built ++ bindings, polarity).map {
                                inner =>
                                    val premises = introduced.flatMap(binder =>
                                        guards
                                            .get(binder)
                                            .map(guard =>
                                                LeafFormula.Test(unguardedLeaf(guard, List(binder)))
                                            )
                                    )
                                    LeafFormula.Forall(
                                      introduced,
                                      premises.foldRight(inner)(LeafFormula.Implies(_, _))
                                    )
                            }
                    }
                // The limits of a binder are the premise of a universal statement, and a
                // statement that asks for a witness has none.
                case Prop.Exists(ident, None, _) if DataEncoding.limits(ident.tp).all.nonEmpty =>
                    Left(
                      s"an exists over ${ident.name}, a binder with limits, is not supported: the " +
                          "limits of a binder are the premise of a forAll"
                    )
                case Prop.Exists(ident, None, body) =>
                    quantified(ident, Quantifier.Exists, polarity, body).flatMap {
                        (introduced, bindings) =>
                            loop(body, scope ++ introduced, built ++ bindings, polarity)
                                .map(LeafFormula.Exists(introduced, _))
                    }
                case Prop.Exists(ident, Some(witness), body) =>
                    loop(instantiate(body, ident, witness), scope, built, polarity)
            }

            // The programs of the rejecting form of `premise` and `claim`, a test: the claim's,
            // and the rejecting program `if claim then error else premise`. The rejecting program fails where the claim holds, and runs the premise where it does
            // not, failing where the premise does not hold: so it fails on every value where the
            // premise holds of none of the values the claim is false of, or the claim fails. Lean's
            // run of it ends where the claim holds, and on every other path at the step at which
            // the premise fails: it does not run the premise's paths where the claim holds.
            //
            // A conjunction of tests is one claim, `a && b`, which tests `b` only where `a` holds:
            // the premise is in one program. A premise is a success, of an expression or of a
            // total call, or a test, whose program fails where it is not `true`.
            def rejectingPrograms(premise: Prop, claim: Prop): Either[String, (SIR, SIR)] = {
                val annotations = AnnotationsDecl.empty
                def tested(test: Prop): Either[String, SIR] = test match
                    case Prop.Bool(expr) => Right(part(expressionSir(expr)))
                    case Prop.Equal(left, right) =>
                        equality(part(expressionSir(left)), part(expressionSir(right)))
                    case Prop.And(left, right) =>
                        for
                            l <- tested(left)
                            r <- tested(right)
                        yield withExpressions(l, r)(SIR.And(_, _, annotations))
                    case other => Left(s"the claim of a rejecting form is no test: $other")
                for
                    claimSir <- tested(claim)
                    premiseSir <- premise match
                        case Prop.Denotes(expr) => Right(part(expressionSir(expr)))
                        case call @ Prop.Call(_, _, _, true, _) =>
                            predicateSir(call, functions).map(part)
                        case test @ (Prop.Bool(_) | Prop.Equal(_, _)) => tested(test)
                        case other =>
                            Left(
                              "the premise of a rejecting form is a success or a test, of an " +
                                  s"expression or a total call: $other"
                            )
                    holds = premise match
                        case Prop.Denotes(_) => premiseSir
                        case _ =>
                            val (data, test) = declarations(premiseSir)
                            withDeclarations(
                              data,
                              SIR.IfThenElse(
                                test,
                                SIR.Const(Constant.Bool(true), SIRType.Boolean, annotations),
                                SIR.Error("the premise does not hold", annotations),
                                SIRType.Boolean,
                                annotations
                              )
                            )
                    rejectingSir = withExpressions(claimSir, holds)((test, run) =>
                        SIR.IfThenElse(
                          test,
                          SIR.Error("the claim holds", annotations),
                          run,
                          run.tp,
                          annotations
                        )
                    )
                yield (claimSir, rejectingSir)
            }

            // `premise ==>: claim`, a success that implies a test, in the rejecting form: its
            // rejecting program fails on every value, and the claim returns on every value, as a
            // claim that failed would fail the program whatever the premise does. The replay
            // decides by the statement as written ([[Lowered.unrewritten]]).
            def rejectingForm(
                premise: Prop,
                claim: Prop,
                scope: List[Int],
                built: List[Binding]
            ): Either[String, LeafFormula] =
                rejectingPrograms(premise, claim).flatMap { (claimSir, rejectingSir) =>
                    for
                        claimTerm <- compile(claimSir, scope, built)
                        rejectingTerm <- compile(rejectingSir, scope, built)
                    yield
                        rewritten = true
                        LeafFormula.And(
                          LeafFormula.Denotes(leaf(claimTerm, scope)),
                          LeafFormula.Not(LeafFormula.Denotes(leaf(rejectingTerm, scope)))
                        )
                }

            // `premise ==>?: claim`: its rejecting program fails on every value. That is what the
            // statement says, a claim that fails included, so it is the statement in any position.
            def rejects(
                premise: Prop,
                claim: Prop,
                scope: List[Int],
                built: List[Binding]
            ): Either[String, LeafFormula] =
                rejectingPrograms(premise, claim).flatMap { (_, rejectingSir) =>
                    compile(rejectingSir, scope, built).map(rejectingTerm =>
                        LeafFormula.Not(LeafFormula.Denotes(leaf(rejectingTerm, scope)))
                    )
                }

            // A variable with more values than its type is sound only where it stands for every
            // value: a statement that holds of all of them holds of the type's, but a value that
            // shows a statement of some value can be none of the type's.
            def standsForEvery(formula: LeafFormula): Either[String, LeafFormula] = {
                val (claimedFunctions, claimed) = binders.indices
                    .filter(at => inexact(at) && asking(at))
                    .toList
                    .partition(functionBinders)
                if claimedFunctions.nonEmpty then
                    Left(
                      s"${claimedFunctions.map(binders(_).name).mkString(", ")}: a function, " +
                          "which is any lambda as a variable, and a lambda may return a value of " +
                          "no type of the function's result, as a Bool where it returns an " +
                          "Integer. A statement that holds of every lambda holds of every " +
                          "function, but a lambda that shows a statement of some function can be " +
                          "no function of the type. So a function is a variable only where it " +
                          "stands for every value: in a forAll in a positive position, or an " +
                          "exists in a negative one, and not under <=>"
                    )
                else if claimed.isEmpty then Right(formula)
                else
                    Left(
                      s"${claimed.map(binders(_).name).mkString(", ")}: a list, a map, a " +
                          "case class or enum mapped as Data, or a forAllDataLimited variable, " +
                          "whose type cannot be told from Data exactly, as one with a string, or " +
                          "one that nests too deep, or a forAllDataLimited variable whose guard " +
                          "checks less than its limits say, as of the elements of a list that has " +
                          "no most, has more values as a variable than its type or its limits " +
                          "allow. A statement that holds of all of them holds of the type's, but a " +
                          "value that shows a statement of some value can be none of the type's. " +
                          "So such a variable is one only where it stands for every value: in a " +
                          "forAll in a positive position, or an exists in a negative one, and not " +
                          "under <=>"
                    )
            }

            // Each node the fixed plan names is one it mapped.
            def namesItsNodes(formula: LeafFormula): Either[String, LeafFormula] = {
                val mapped = planned
                    .filter(_.reason == MappingPlan.Reason.ByFixedPlan)
                    .map(node => PropIdentity.written(node.path))
                    .toSet
                val missed = fixed.paths -- mapped
                if missed.isEmpty then Right(formula)
                else
                    Left(
                      s"the fixed plan names ${missed.toList.sorted.mkString(", ")}, which it was " +
                          "not asked about: no case class or enum of the statement's variables is " +
                          "there, or it is inside a node that is one Data variable, which the plan " +
                          "maps as Data or the statement quantifies over its encodings"
                    )
            }

            loop(withDistinctNames(prop), Nil, Nil, Some(true))
                .flatMap(namesItsNodes)
                .flatMap(standsForEvery)
                .flatMap { formula =>
                    val utf8 =
                        leaves.flatMap(_.term.collectBuiltins).filter(utf8Builtins).distinct.sorted
                    if binders.nonEmpty && utf8.nonEmpty then
                        Left(
                          s"the programs apply ${utf8.map(builtinName).mkString(" and ")} to values " +
                              "of the statement's variables. These builtins see which characters a " +
                              "string has, and the solver's strings have other characters than " +
                              "Plutus's (input-output-hk/Lean-blaster#389), so a proof would not hold. " +
                              "A closed statement, which Lean evaluates, may apply them"
                        )
                    else
                        Right(
                          Lowered(
                            binders.toList,
                            formula,
                            leaves.toVector,
                            leafBinders.toVector,
                            predicates.toVector,
                            plan = MappingPlan(planned.toList),
                            recursions = DataEncoding.leanRecursions(restricted),
                            typed = binders.indices.map(typed.get).toVector
                          ) -> rewritten
                        )
                }
        }

    /** Whether a statement of `origin` may be checked in the rejecting form. A call obligation
      * ([[Origin.Obligation]]) is checked as written. Its premise is the caller's code up to the
      * call, and its claim is that code with the precondition at the call: the rejecting form would
      * prune nothing, would run that code once more, and its claim fails wherever that code fails,
      * as at a `require` before the call, so that it would decide nothing.
      */
    private[uplcblaster] def rejectable(origin: Origin): Boolean = origin match
        case _: Origin.Obligation => false
        case _                    => true

    /** Whether `prop`, the body of the quantifier of the variable `name`, assumes that a Lean
      * predicate holds of the variable that has its own form for `binding`'s type, as `isValid` of
      * a script context: as a conjunct of the premise of an implication, of the body or of a
      * conclusion of it, under other `forAll`s, and not under an `exists`
      * ([[VariableMapping.Choice.Auto]]).
      */
    private def assumesSatisfied(prop: Prop, name: String, binding: LeanTypeBinding): Boolean = {
        def premise(part: Prop): Boolean = part match
            case Prop.Satisfies(predicate, PropExpr.SIRExpr(SIR.Var(variable, _, _))) =>
                variable == name && predicate.typed.contains(binding.leanType)
            case Prop.And(left, right) => premise(left) || premise(right)
            case _                     => false
        prop match
            case Prop.Implies(left, right) =>
                premise(left) || assumesSatisfied(right, name, binding)
            case Prop.Forall(_, inner) => assumesSatisfied(inner, name, binding)
            case _                     => false
    }

    /** Whether `premise ==>: conclusion` is checked in the rejecting form: the premise is a
      * success, of an expression (`denotes`) or of a call (`succeeds`, a total call whose
      * continuation is `true`), and the conclusion is tests, a `Bool` or an `Equal` or a
      * conjunction of them. The rejecting form claims that the tests return on every value. So a
      * premise that is a test does not have it, as its conclusion may fail where it is false:
      * `(x != 0) ==>: (10 / x > 1)`. Nor does a call whose continuation is a test, for the same
      * reason. Neither does a conclusion that calls a function, as the expansion of `whenReturns`
      * has: the call need not return.
      */
    private def rejectable(premise: Prop, conclusion: Prop): Boolean = {
        def tests(prop: Prop): Boolean = prop match
            case _: Prop.Bool | _: Prop.Equal[?] => true
            case Prop.And(left, right)           => tests(left) && tests(right)
            case _                               => false
        val success = premise match
            case _: Prop.Denotes[?] => true
            case Prop.Call(_, _, _, true, Prop.Bool(PropExpr.SIRExpr(continuation))) =>
                declarations(continuation)._2 match
                    case SIR.Const(Constant.Bool(true), _, _) => true
                    case _                                    => false
            case _ => false
        success && tests(conclusion)
    }

    /** The builtins that see the characters of a string: Blaster cannot translate them today, and
      * where it can, the solver's characters would decide a statement about them.
      */
    private val utf8Builtins: Set[DefaultFun] = Set(DefaultFun.EncodeUtf8, DefaultFun.DecodeUtf8)

    /** A builtin's name as UPLC writes it, as `encodeUtf8`. */
    private def builtinName(builtin: DefaultFun): String = {
        val name = builtin.toString
        s"${name.head.toLower}${name.tail}"
    }

    /** A type a call can pass to a function that has no SIR, and take back from it: one whose
      * values have one form whatever their static type. It says nothing of quantified variables:
      * [[leanVariable]] does, and differs for one constructor of `Data`.
      */
    private def quantifiable(tp: SIRType): Boolean =
        tp == SIRType.Integer || tp == SIRType.Boolean || tp == SIRType.ByteString ||
            tp == SIRType.String || isData(tp)

    /** `Data`, or one of its constructors, such as the type of `Data.I(x)`. */
    private def isData(tp: SIRType): Boolean = tp match
        case SIRType.SumCaseClass(decl, _)         => decl.name == SIRType.Data.name
        case SIRType.CaseClass(_, _, Some(parent)) => isData(parent)
        case _                                     => false

    /** A type a quantified variable can have as it is: Lean has a variable of it, and builds its
      * values. `Data` is one, and a single constructor of `Data` is not. Lean's variable for
      * `Data.I` would be any `Data`, so a statement would be refuted by a value that is no `I`, and
      * an `exists` proved by one. Nor is a function, which is a variable only as a quantifier's
      * own, and not as the part of a value.
      */
    private def leanVariable(tp: SIRType): Boolean =
        variableOf(tp).exists(_ != Variable.Function)

    /** The kind of Lean variable that stands for a variable of type `tp` as it is, if one does.
      *
      * Besides the constants, a list or a map is one: the compiler passes it as a builtin list or
      * as one `Data.Map`, not through its constructors, so Lean has a variable of that form, and
      * the value reaches the programs as it would at run time. Which form is the lowering's default
      * representation of the type: a builtin list of `Data` for a `List` of a type that is `Data`,
      * a builtin list of pairs of `Data` for a list of pairs, and a `Data.Map` for `SortedMap`,
      * `AssocMap` and `Value`. Its elements are any `Data`, as the representation's are, and its
      * length is any length.
      */
    private def variableOf(tp: SIRType): Option[Variable] = unwrap(tp) match
        case _ if DataEncoding.encoded(tp).isDefined      => Some(Variable.EncodedData)
        case SIRType.Integer                              => Some(Variable.Integer)
        case SIRType.Boolean                              => Some(Variable.Boolean)
        case SIRType.ByteString                           => Some(Variable.ByteString)
        case SIRType.String                               => Some(Variable.String)
        case whole if isWholeData(whole)                  => Some(Variable.WholeData)
        case function if SIRType.isPolyFunOrFun(function) => Some(Variable.Function)
        // One constructor of a type, as `Data.I` or `List.Cons`: Lean's variable for it would be
        // one of the whole type, which has other values.
        case SIRType.CaseClass(_, _, Some(_)) => None
        case other if collectionTypes.contains(declarationName(other)) =>
            collections.getOrElseUpdate(typeKey(other), collection(other))
        case _ => None

    /** The types that are passed as a list or as a map: the only ones whose representation decides
      * the variable, and so the only ones whose representation is looked up.
      */
    private val collectionTypes = Set(
      "scalus.cardano.onchain.plutus.prelude.List",
      SIRType.PairList.DataDeclName,
      "scalus.cardano.onchain.plutus.prelude.SortedMap",
      "scalus.cardano.onchain.plutus.prelude.AssocMap",
      "scalus.cardano.onchain.plutus.v1.Value"
    )

    /** [[collection]] of each type it was asked about, by its [[SirTypes.typeKey]]. */
    private val collections = scala.collection.concurrent.TrieMap.empty[String, Option[Variable]]

    /** The context in which the tactic's programs are lowered, which chooses the representations of
      * their parameters.
      */
    private[verify] def representations: LoweringContext =
        UplcSignature.loweringContext(options, options.targetLanguage)

    /** [[variableOf]] for a type that is passed as a list or as a map. */
    private def collection(tp: SIRType): Option[Variable] = {
        given LoweringContext = representations
        SirTypeUplcGenerator.defaultRepresentation(tp) match
            case SumCaseClassRepresentation.SumBuiltinList(element) if element.isPackedData =>
                Some(Variable.DataList)
            case SumCaseClassRepresentation.SumPairBuiltinList(key, value)
                if key.isPackedData && value.isPackedData =>
                Some(Variable.PairList)
            case ProductCaseClassRepresentation.PackedDataMap => Some(Variable.DataMap)
            case ProductCaseClassRepresentation.OneElementWrapper(
                  ProductCaseClassRepresentation.PackedDataMap
                ) =>
                Some(Variable.DataMap)
            case _ => None
    }

    /** The binders of each quantifier of `formula`, and whether the quantifier stands for every
      * value: a `forAll` in a positive position, or an `exists` in a negative one. A side of `<=>`
      * occurs in both positions, so each of its quantifiers is listed twice.
      */
    private def quantifiers(formula: LeafFormula): List[(List[Int], Boolean)] = {
        def loop(formula: LeafFormula, polarity: Polarity): List[(List[Int], Boolean)] =
            formula match
                case LeafFormula.Forall(binders, body) =>
                    (binders -> (polarity == Polarity.Positive)) :: loop(body, polarity)
                case LeafFormula.Exists(binders, body) =>
                    (binders -> (polarity == Polarity.Negative)) :: loop(body, polarity)
                case LeafFormula.And(left, right) => loop(left, polarity) ++ loop(right, polarity)
                case LeafFormula.Or(left, right)  => loop(left, polarity) ++ loop(right, polarity)
                case LeafFormula.Not(inner)       => loop(inner, polarity.turned)
                case LeafFormula.Implies(premise, conclusion) =>
                    loop(premise, polarity.turned) ++ loop(conclusion, polarity)
                case _: LeafFormula.Test | _: LeafFormula.Denotes | _: LeafFormula.Satisfies => Nil
        loop(formula, Polarity.Positive)
    }

    /** Where a part of a statement is: in a positive position, which the statement claims, or in a
      * negative one, under a negation or in a premise.
      */
    private enum Polarity {
        case Positive, Negative

        /** The position under a negation or in a premise of a part in this one. */
        def turned: Polarity = this match
            case Positive => Negative
            case Negative => Positive
    }

    /** A kind of Lean variable: its Lean type, and the term that passes its value to a program, in
      * the form the compiled code takes.
      */
    private enum Variable(val leanType: String) {

        /** Whether the variable has values its type does not have: the items of a list or a map are
          * any `Data`, and so is a variable over the encodings of a type, of
          * [[Props.forAllDataLimited]] or a node mapped as `Data`, but for its premise. A statement
          * about all its values holds of the type's, and one that claims some value can be shown by
          * a value the type does not have.
          */
        def isLarger: Boolean = this match
            case DataList | PairList | DataMap | EncodedData => true
            case _                                           => false
        case Integer extends Variable("Integer")
        case Boolean extends Variable("Bool")
        case ByteString extends Variable("ByteString")
        case String extends Variable("String")
        case WholeData extends Variable("Data")

        /** A builtin list of `Data`. */
        case DataList extends Variable("List Data")

        /** A builtin list of pairs of `Data`. */
        case PairList extends Variable("List (Data × Data)")

        /** The entries of one `Data.Map`. */
        case DataMap extends Variable("List (Data × Data)")

        /** The `Data` encoding of a value of its type: of a [[Props.forAllDataLimited]] variable,
          * or of a node mapped as `Data` ([[asData]]).
          */
        case EncodedData extends Variable("Data")

        /** A function: the body of a lambda, any term, which the programs are given as
          * `Term.Lam body`. Every function of the type, which may fail, does where it is applied
          * what such a lambda does, and applied is all a program does with it. Not any term: a term
          * that fails where it is evaluated, as `Term.Error`, is no function, and a program given
          * it would fail before it called it. A lambda may be no function of the type, as one that
          * returns a Bool where the type's return an Integer: the variable has values its type does
          * not have, and stands only for every value, as one that [[isLarger]] does. Its code is
          * unknown, so only a proof by hand reads a statement that uses it ([[FunctionVariables]]).
          */
        case Function extends Variable("Term")

        /** The term that passes the value of the Lean variable `name`. The text is part of every
          * kept result's fingerprint ([[UplcBlaster.fingerprint]]): writing the same term another
          * way makes every kept result stale.
          */
        def argument(name: String): String = this match
            case Integer                 => s"Term.Const (Const.Integer $name)"
            case Boolean                 => s"Term.Const (Const.Bool $name)"
            case ByteString              => s"Term.Const (Const.ByteString $name)"
            case String                  => s"Term.Const (Const.String $name)"
            case WholeData | EncodedData => s"Term.Const (Const.Data $name)"
            case DataList                => s"Term.Const (Const.ConstDataList $name)"
            case PairList                => s"Term.Const (Const.ConstPairDataList $name)"
            case DataMap                 => s"Term.Const (Const.Data (Data.Map $name))"
            case Function                => s"Term.Lam $name"

        /** The Lean term a function of the Universal Annotation Language is given for the Lean
          * variable `name`: the variable, or the `Data` of the entries of a map.
          */
        def ualValue(name: String): String = this match
            case DataMap => s"(Data.Map $name)"
            case _       => name

        /** The value schema and the annotation type of the argument a function of the Universal
          * Annotation Language takes for the variable: native for a constant of another type than
          * `Data`, and raw `Data`, whose schema says nothing, for the rest. The reason where the
          * language has no value of the variable's kind: a function.
          */
        def ualArgument: Either[String, UalArgument] = this match
            case Integer =>
                Right(UalArgument("""{"dataType":"#integer"}""", "{ Integer : asNative }"))
            case Boolean => Right(UalArgument("""{"dataType":"#boolean"}""", "{ Bool : asNative }"))
            case ByteString =>
                Right(UalArgument("""{"dataType":"#bytes"}""", "{ BuiltinByteString : asNative }"))
            case String =>
                Right(UalArgument("""{"dataType":"#string"}""", "{ BuiltinString : asNative }"))
            case WholeData | EncodedData | DataMap =>
                Right(UalArgument("{}", "{ BuiltinData : asData }"))
            case DataList =>
                Right(
                  UalArgument(
                    """{"dataType":"#list","items":{}}""",
                    "{ [BuiltinData] : asNative }"
                  )
                )
            case PairList =>
                Right(
                  UalArgument(
                    """{"dataType":"#list","items":{"dataType":"#pair","left":{},"right":{}}}""",
                    "{ [(BuiltinData, BuiltinData)] : asNative }"
                  )
                )
            case Function =>
                Left(
                  "a statement of every function is not exported: the Universal Annotation " +
                      "Language has no value of a function"
                )
    }

    /** The variables Lean quantifies over for a statement's variable `name` of type `tp`, and the
      * variable's value built from them, when it is not one of them itself.
      *
      * A variable of a case class ranges over the values of its constructor (prop-semantics.md §1),
      * so it stands for one variable per field, named `name.field`, and its value is the
      * constructor applied to them. A field that is a case class or an enum is expanded in turn: a
      * `Config` with a `PubKeyHash` ends in the hash's `ByteString`.
      *
      * A variable of an enum, or of another type of several constructors, ranges over the values of
      * all of them. It stands for an integer `name.case`, which chooses the constructor, and for
      * the fields of every constructor, named `name.Constructor.field`. Its value is the
      * constructor the integer chooses, applied to that constructor's fields: the first for 0, the
      * second for 1, and so on, and the last for every other integer, so that each integer is some
      * value. A type that contains itself has values of every size, which no set of variables
      * stands for: where it repeats, its node is one `Data` variable ([[Expansion.decide]], rule
      * 1). `enclosing` names the types being expanded.
      *
      * A case class or an enum that the plan maps as `Data` is not expanded: it is one Lean `Data`
      * variable named `name`, and its value is decoded from it ([[asData]]).
      */
    private def expand(
        name: String,
        tp: SIRType,
        enclosing: Set[String],
        count: Expansion
    ): Either[String, (List[PropExpr.Ident[?]], Option[AnnotatedSIR])] = {
        count.parts += 1
        if count.parts > maxParts then
            Left(
              s"a ${tp.show} binder is not supported: it has more than $maxParts parts, as a " +
                  "type that contains itself under other arguments each time"
            )
        else if count.overLimit then Left(s"more than ${count.limit.mkString} Lean variables")
        else expandPart(name, tp, enclosing, count)
    }

    /** [[expand]] of one part, counted. */
    private def expandPart(
        name: String,
        tp: SIRType,
        enclosing: Set[String],
        count: Expansion
    ): Either[String, (List[PropExpr.Ident[?]], Option[AnnotatedSIR])] = unwrap(tp) match
        case plain if leanVariable(plain) =>
            count.variables += 1
            Right(List(new PropExpr.Ident[Any](name, 0L, plain)) -> None)
        case product @ SIRType.CaseClass(constructor, typeArguments, None) =>
            // The declaration of a class that is its own only constructor, as the compiler makes
            // it.
            val declaration = DataDecl(
              constructor.name,
              List(constructor),
              constructor.typeParams,
              constructor.annotations
            )
            // Decided before it is expanded: a node as Data is not, and so may be of a type that
            // contains itself.
            val node = count.decide(name, product, enclosing)
            node.mapping match
                case MappingPlan.Mapping.ByFields =>
                    nested(name, product, enclosing).flatMap { inner =>
                        constructed(
                          name,
                          declaration,
                          constructor,
                          typeArguments,
                          product,
                          inner,
                          count
                        )
                    }
                case MappingPlan.Mapping.AsData | MappingPlan.Mapping.AsLeanType(_) =>
                    count.variables += 1
                    asData(name, product, node.reason)
        case sum @ SIRType.SumCaseClass(declaration, _) if declaration.constructors.isEmpty =>
            Left(s"a ${sum.show} binder is not supported: the type has no constructors")
        case sum @ SIRType.SumCaseClass(declaration, typeArguments) =>
            val node = count.decide(name, sum, enclosing)
            node.mapping match
                case MappingPlan.Mapping.ByFields =>
                    nested(name, sum, enclosing).flatMap { inner =>
                        expandSum(name, sum, declaration, typeArguments, inner, count)
                    }
                case MappingPlan.Mapping.AsData | MappingPlan.Mapping.AsLeanType(_) =>
                    count.variables += 1
                    asData(name, sum, node.reason)
        case one @ SIRType.CaseClass(_, _, Some(parent)) =>
            Left(
              s"a ${one.show} binder is not supported: it is one constructor of ${parent.show}, " +
                  s"and Lean's variable for it would have the other values of ${parent.show}. " +
                  s"Quantify over ${parent.show}"
            )
        case function if SIRType.isPolyFunOrFun(function) =>
            Left(
              s"${PropIdentity.written(name)}: ${function.show}, a function inside a value, as " +
                  "a field of a class: a function is a variable only as a quantifier's own, as in " +
                  "forAll[A => B]"
            )
        case other =>
            Left(
              s"a ${other.show} binder is not supported, only BigInt, Boolean, ByteString, " +
                  "String, Data, lists and maps, and case classes and enums of them"
            )

    /** Whether `decoded`, the decoder of a [[Props.forAllDataLimited]] variable `name` applied to
      * it, is the compiler's own: `UniversalDataConversion.fromData`, which reads the `Data` as the
      * type's `Data` representation, the one its premise is derived from. Definitions the compiler
      * put around it do not change what it reads.
      */
    private def decodesByRepresentation(decoded: SIR, name: String): Boolean =
        Wrappers.of(decoded)._2 match
            case SIR.Apply(SIR.ExternalVar(_, function, _, _), SIR.Var(argument, _, _), _, _) =>
                function == fromDataName && argument == name
            case SIR.Apply(SIR.Var(function, _, _), SIR.Var(argument, _, _), _, _) =>
                function == fromDataName && argument == name
            case _ => false

        /** One statement variable, the `variable`-th the statement quantifies over, as [[expand]]
          * expands it: the parts expanded so far, its fields and theirs, whether they are Lean
          * variables or are expanded in turn; the Lean variables made so far; and its decided
          * nodes, each as it was decided ([[MappingPlan]]).
          *
          * `witness` is whether the variable asks for a witness, which its quantifier's position
          * tells. Where `sized`, a node is decided by its size by fields as well (rule 3). An
          * expansion with a `limit` only counts: it stops once it has made more Lean variables than
          * that.
          */
    private final class Expansion(
        variable: Int,
        reason: MappingPlan.Reason,
        fixed: MappingPlan.Fixed,
        witness: Boolean,
        sized: Boolean,
        val limit: Option[Int],
        preference: VariableMapping = VariableMapping.rules,
        /** The variable's root, by its path, where the statement's form makes it of a Lean type
          * under [[VariableMapping.Choice.Auto]].
          */
        autoRoot: Option[String] = None
    ) {
        var parts: Int = 0
        var variables: Int = 0
        val nodes: ArrayBuffer[MappingPlan.Node] = ArrayBuffer.empty

        /** Whether a counting expansion has made more Lean variables than its limit. */
        def overLimit: Boolean = limit.exists(variables > _)

        /** The node at `path`, of type `tp`, a case class or an enum, inside the types `enclosing`,
          * with its mapping and why, recorded (docs/design/verification-details/uplc-blaster.md,
          * "The plan"): where the type contains itself and repeats here, `Data`, as by fields it
          * would have no end (rule 1); else the mapping `fixed` gives; else, where by fields it
          * would be more Lean variables than [[MappingPlan.mostByFields]], `Data` (rule 3), but
          * where `Data` would lose what its fields have ([[notAsData]]); else by fields. A fixed
          * plan may map a repeating node as `Data`, as rule 1 does, but not by fields. As `Data` a
          * node of a type that contains itself has a recursive premise
          * ([[DataEncoding.Recursive]]), exact where the type's other parts are.
          *
          * The size is that of the node with every node below it by fields, but where a type
          * repeats: one count, of the whole node, so that the decision depends on the node's type
          * and the types around it only, and the highest node that is too large is the `Data` one.
          */
        def decide(path: String, tp: SIRType, enclosing: Set[String]): MappingPlan.Node = {
            val repeats = enclosing.contains(recursionKey(tp))
            lazy val chosen = preferred(path, tp)
            val (mapping, why) = fixed.mapping(variable, PropIdentity.written(path), tp) match
                case Some(chosen) if !(repeats && chosen == MappingPlan.Mapping.ByFields) =>
                    chosen -> MappingPlan.Reason.ByFixedPlan
                case _ if repeats => MappingPlan.Mapping.AsData -> MappingPlan.Reason.ContainsItself
                case _ if sized && chosen.isDefined => chosen.get
                // Counted as it will be mapped: one variable, where the preference makes it one.
                case _ if !sized && chosen.exists(_._1 != MappingPlan.Mapping.ByFields) =>
                    chosen.get
                case _ if sized && largerByFields(path, tp, enclosing) =>
                    notAsData(path, tp, enclosing) match
                        case None => MappingPlan.Mapping.AsData -> MappingPlan.Reason.Larger
                        case Some(cause) =>
                            MappingPlan.Mapping.ByFields -> MappingPlan.Reason.LargerByFields(cause)
                case _ => MappingPlan.Mapping.ByFields -> reason
            val node = MappingPlan.Node(variable, path, tp, mapping, why)
            nodes += node
            node
        }

        /** The mapping [[preference]] chooses for a node of type `tp`, where it chooses one that
          * can be taken: none for the rules. By fields is taken anywhere. `Data` and a Lean type
          * are taken where the type has a `Data` form, and a Lean type where one exists; neither
          * where the variable asks for a witness, which the solver finds over typed variables, and
          * which a variable with more values than its type cannot stand for.
          */
        private def preferred(
            path: String,
            tp: SIRType
        ): Option[(MappingPlan.Mapping, MappingPlan.Reason)] =
            preference.choiceFor(tp) match
                case VariableMapping.Choice.Rules => None
                case VariableMapping.Choice.ByFields =>
                    Some(MappingPlan.Mapping.ByFields -> MappingPlan.Reason.ByPreference)
                case VariableMapping.Choice.AsData =>
                    Option.when(!witness && withoutDataMapping(tp).isEmpty)(
                      MappingPlan.Mapping.AsData -> MappingPlan.Reason.ByPreference
                    )
                case VariableMapping.Choice.LeanType => leanType(tp)
                // Of the variable itself where its statement's form says so, and the rules else.
                case VariableMapping.Choice.Auto =>
                    if autoRoot.contains(path) then leanType(tp) else None

        private def leanType(tp: SIRType): Option[(MappingPlan.Mapping, MappingPlan.Reason)] =
            LeanTypeBinding
                .of(tp)
                .filter(_ => !witness && withoutDataMapping(tp).isEmpty)
                .map(binding =>
                    MappingPlan.Mapping
                        .AsLeanType(binding.leanType) -> MappingPlan.Reason.ByPreference
                )

        /** Whether the node at `path` would be more Lean variables than
          * [[MappingPlan.mostByFields]] with every node below it by fields but where its type
          * repeats. The count stops past the most. A node whose expansion fails otherwise is not
          * larger: its own expansion says why it fails.
          */
        private def largerByFields(path: String, tp: SIRType, enclosing: Set[String]): Boolean = {
            val counting =
                Expansion.counting(variable, Some(MappingPlan.mostByFields), preference, witness)
            expand(path, tp, enclosing, counting) match
                case Right((variables, _)) => variables.size > MappingPlan.mostByFields
                case Left(_)               => counting.overLimit
        }

        /** Why the node at `path`, of type `tp`, is not to be one `Data` variable, if it is not
          * ([[MappingPlan.NotAsData]]): it has no `Data` form, or no encoding that is told; the
          * variable asks for a witness, which the solver finds over typed variables and seldom
          * through a premise of `Data` (rule 2); or as `Data` it would have more values than its
          * type, while by fields it has not, as a class of a string that the compiler builds in its
          * own constructors.
          */
        private def notAsData(
            path: String,
            tp: SIRType,
            enclosing: Set[String]
        ): Option[MappingPlan.NotAsData] = {
            def exactByFields: Boolean = {
                val all = Expansion.counting(variable, None)
                expand(path, tp, enclosing, all).toOption.exists { (variables, _) =>
                    variables.forall(v =>
                        variableOf(v.tp)
                            .filter(_.isLarger)
                            .forall(kind => variableRestriction(kind, v.tp).exact)
                    )
                }
            }
            withoutDataMapping(tp)
                .map(_._1)
                .orElse(Option.when(witness)(MappingPlan.NotAsData.Witness))
                .orElse(
                  Option.when(!DataEncoding.of(tp).exact && exactByFields)(
                    MappingPlan.NotAsData.Inexact
                  )
                )
        }
    }

    private object Expansion {

        /** An expansion of the `variable`-th variable that only counts its Lean variables, every
          * node by fields but where a type repeats, and stops once it has made more than `limit`.
          */
        def counting(variable: Int, limit: Option[Int]): Expansion =
            counting(variable, limit, VariableMapping.rules, witness = false)

        /** [[counting]], with a node that `preference` maps as one variable, as `Data` or as a Lean
          * type, counted as one: as it will be mapped.
          */
        def counting(
            variable: Int,
            limit: Option[Int],
            preference: VariableMapping,
            witness: Boolean
        ): Expansion =
            new Expansion(
              variable,
              MappingPlan.Reason.ByFixedPlan,
              MappingPlan.Fixed.none,
              witness,
              sized = false,
              limit,
              preference
            )
    }

    /** Why a node of type `tp` cannot be one `Data` variable, with the reason in words, if it
      * cannot: a part of it has no `Data` form, as a function, so that some of its values are the
      * decoding of no `Data`; or its encoding is not told, so that its premise would hold of every
      * `Data`.
      */
    private def withoutDataMapping(tp: SIRType): Option[(MappingPlan.NotAsData, String)] =
        DataLayout.withoutDataForm(tp) match
            case Some(part) =>
                Some(
                  MappingPlan.NotAsData.NoDataForm -> s"its part of type ${part.show} has no Data form"
                )
            case None =>
                val encoding = DataEncoding.of(tp)
                Option.when(encoding.unknownReason.nonEmpty)(
                  MappingPlan.NotAsData.NotTold ->
                      s"its encoding is not told: ${encoding.unknownReason.mkString}"
                )

    /** The node at `path`, of type `tp`, a case class or an enum, as one Lean `Data` variable named
      * `path`, and its value decoded from it. The variable ranges over the encodings of the type's
      * values, as that of a [[Props.forAllDataLimited]] is: its type is marked so
      * ([[DataEncoding.encodedVariable]]) with its decoder, and the quantifier restricts it with
      * the premise of its type's encoding. The decoder is `UniversalDataConversion.fromData`, the
      * compiler's own reading of the type's `Data` representation, which the premise is derived
      * from, and which the compiler gives `d.to[A]`; the value is that decoder applied to the
      * variable. Nothing below the node is expanded, so the type may contain itself. `why` is why
      * the node is mapped so, which a refusal says.
      *
      * A type with a part that has no `Data` form, as a function, has values that are the decoding
      * of no `Data`, which the variable would not stand for: it is refused
      * ([[DataLayout.withoutDataForm]]). So is a type whose encoding is not told at all, whose
      * premise would hold of every `Data`. One whose encoding is told but not exactly, as of a
      * string field, is a variable with more values than its type, which the statement may quantify
      * over only where it stands for every value ([[lower]]). A type that contains itself has a
      * recursive premise, exact where its other parts are.
      */
    private def asData(
        path: String,
        tp: SIRType,
        why: MappingPlan.Reason
    ): Either[String, (List[PropExpr.Ident[?]], Option[AnnotatedSIR])] = {
        // A node of a type that contains itself has no other mapping, which the reason says.
        val repeating =
            if why == MappingPlan.Reason.ContainsItself then
                "the type contains itself and repeats here, so by fields it has no end, and it "
            else "it "
        def refused(reason: String) =
            Left(
              s"${PropIdentity.written(path)}: a ${tp.show} binder is not supported: " +
                  s"${repeating}cannot be mapped as Data: $reason"
            )
        withoutDataMapping(tp) match
            case Some((_, reason)) => refused(reason)
            case None              =>
                // The decoder the variable's type is marked with, and the value: one reading.
                def decoded(data: AnnotatedSIR): AnnotatedSIR =
                    SIR.Apply(fromDataOf(tp), data, tp, AnnotationsDecl.empty)
                val parameter = SIR.Var("data", SIRType.Data(), AnnotationsDecl.empty)
                val decoder = SIR.LamAbs(parameter, decoded(parameter), Nil, AnnotationsDecl.empty)
                val variable =
                    DataEncoding.encodedVariable(new PropExpr.Ident[Any](path, 0L, tp), decoder)
                val value = decoded(SIR.Var(path, SIRType.Data(), AnnotationsDecl.empty))
                Right(List(variable) -> Some(value))
    }

    /** The compiler's name of `UniversalDataConversion.fromData`, which its lowering reads by the
      * type's `Data` representation.
      */
    private val fromDataName = "scalus.uplc.builtin.internal.UniversalDataConversion$.fromData"

    /** `UniversalDataConversion.fromData` for values of `tp`, written as the linker writes it. */
    private def fromDataOf(tp: SIRType): SIR.ExternalVar =
        SIR.ExternalVar(
          fromDataName.stripSuffix(".fromData"),
          fromDataName,
          SIRType.Fun(SIRType.Data(), tp),
          AnnotationsDecl.empty
        )

    /** How many parts one statement variable may have: many more than a type of the ledger has, and
      * an end to a type that contains itself under other arguments each time, which [[nested]] does
      * not tell, and whose fields double at each level.
      */
    private val maxParts = 10_000

    /** The types being expanded, with `tp`, the type of the node at `path`, which is expanded by
      * fields inside them, or why it cannot be. A type is told by its arguments as well: an
      * `Option[Address]` holds an `Option` of another type, and does not contain itself.
      */
    private def nested(
        path: String,
        tp: SIRType,
        enclosing: Set[String]
    ): Either[String, Set[String]] = {
        val shown = tp.show
        val key = recursionKey(tp)
        val at = PropIdentity.written(path)
        if enclosing.contains(key) then
            Left(
              s"$at: a $shown binder is not supported: the type contains itself, so its values " +
                  "have no bound in size, and no set of variables stands for them"
            )
        else if enclosing.size >= maxNesting then
            Left(
              s"$at: a $shown binder is not supported: its types nest more than $maxNesting deep"
            )
        else Right(enclosing + key)
    }

    /** The variables of a constructor's fields, named `name.field`, and the constructor applied to
      * them. `tp` is the type of the value, and `typeArguments` are the constructor's own.
      */
    private def constructed(
        name: String,
        declaration: DataDecl,
        constructor: ConstrDecl,
        typeArguments: List[SIRType],
        tp: SIRType,
        enclosing: Set[String],
        count: Expansion
    ): Either[String, (List[PropExpr.Ident[?]], Option[AnnotatedSIR])] = {
        val fields = constructor.params.zip(fieldTypes(constructor, typeArguments)).map {
            (field, fieldType) =>
                val fieldName = s"$name.${field.name}"
                expand(fieldName, fieldType, enclosing, count).map { (binders, built) =>
                    val value: AnnotatedSIR =
                        built.getOrElse(SIR.Var(fieldName, binders.head.tp, AnnotationsDecl.empty))
                    binders -> value
                }
        }
        fields.collectFirst { case Left(reason) => reason } match
            case Some(reason) => Left(reason)
            case None =>
                val (binders, values) = fields.collect { case Right(field) => field }.unzip
                Right(
                  binders.flatten -> Some(
                    SIR.Constr(constructor.name, declaration, values, tp, AnnotationsDecl.empty)
                  )
                )
    }

    /** [[expand]] of a variable of a type of several constructors. */
    private def expandSum(
        name: String,
        sum: SIRType,
        declaration: DataDecl,
        typeArguments: List[SIRType],
        enclosing: Set[String],
        count: Expansion
    ): Either[String, (List[PropExpr.Ident[?]], Option[AnnotatedSIR])] = {
        val annotations = AnnotationsDecl.empty
        val variants = declaration.constructors.map { constructor =>
            ownArguments(constructor, typeArguments) match
                case None =>
                    Left(
                      s"a ${sum.show} binder is not supported: the type arguments of " +
                          s"${constructor.name} are not those of the type"
                    )
                case Some(own) =>
                    val tp = SIRType.typeApply(declaration.constrType(constructor.name), own)
                    constructed(
                      s"$name.${constructorLabel(constructor)}",
                      declaration,
                      constructor,
                      own,
                      tp,
                      enclosing,
                      count
                    )
        }
        variants.collectFirst { case Left(reason) => reason } match
            case Some(reason) => Left(reason)
            case None =>
                val (binders, values) = variants.collect { case Right(variant) => variant }.unzip
                val built = values.flatten
                if built.size == 1 then Right(binders.flatten -> built.headOption)
                else
                    val tag = new PropExpr.Ident[Any](s"$name.case", 0L, SIRType.Integer)
                    val tagVariable = SIR.Var(tag.name, SIRType.Integer, annotations)
                    def chosen(index: Int): AnnotatedSIR = {
                        val partial = SIR.Apply(
                          SIRBuiltins.equalsInteger,
                          tagVariable,
                          SIRType.Fun(SIRType.Integer, SIRType.Boolean),
                          annotations
                        )
                        val number = SIR.Const(
                          Constant.Integer(BigInt(index)),
                          SIRType.Integer,
                          annotations
                        )
                        SIR.Apply(partial, number, SIRType.Boolean, annotations)
                    }
                    val value = built.init.zipWithIndex.foldRight(built.last) {
                        case ((constructor, index), otherwise) =>
                            SIR.IfThenElse(chosen(index), constructor, otherwise, sum, annotations)
                    }
                    count.variables += 1
                    Right((tag :: binders.flatten) -> Some(value))
    }

    /** The name of a constructor in the path of a variable's part: `PubKeyCredential` in
      * `out.address.credential.PubKeyCredential.hash`.
      */
    private def constructorLabel(constructor: ConstrDecl): String =
        constructor.name.split('.').last.stripPrefix("$")

    /** `sir` with the variables in `built` that it uses bound to their values, inside its data
      * declarations.
      */
    private def withBuilt(built: List[Binding], sir: SIR): SIR = {
        val free = freeVariables(sir)
        val used = built.filter(binding => free.contains(binding.name))
        if used.isEmpty then sir
        else
            val (data, expression) = declarations(sir)
            // A value's own data declarations, as a decoder's, go around the leaf, with those of
            // the constructors it applies.
            val values = used.map(binding => binding -> declarations(binding.value))
            val constructed = values.flatMap { case (_, (own, value)) =>
                own ++ constructorDeclarations(value)
            }
            val bindings = values.map { case (binding, (_, value)) =>
                Binding(binding.name, binding.tp, value)
            }
            withDeclarations(
              constructed ++ data,
              SIR.Let(bindings, expression, SIR.LetFlags.None, AnnotationsDecl.empty)
            )
    }

    /** Applies the body of an `existsLet` to its explicit witness.
      *
      * Each expression in the proposition becomes `let ident = witness in expression`, a strict
      * binding. This preserves strict evaluation and failure: it is not a textual replacement that
      * could discard a failing witness when the body does not use it. The proposition structure
      * stays outside UPLC, so the binding is made independently in each leaf that the structure
      * evaluates.
      *
      * The binding is one more `let` around the expression, with the witness's module definitions
      * around it. So the expression keeps the shape the rest of the lowering reads: a call's
      * arguments are still a tuple written out, under its `let`s ([[tupleComponents]]), and the
      * definitions of registered functions are still where [[unlinkModuleDefinitions]] removes
      * them, in the witness as in the expression. The witness's own `let`s stay in the value that
      * is bound: only its module definitions, which have qualified names, are around the binding.
      *
      * The statement's variables have distinct names in every scope ([[withDistinctNames]]), so the
      * witness is bound for `ident` only, and what it reads is the variables of its own scope.
      */
    private def instantiate[A](
        prop: Prop,
        ident: PropExpr.Ident[A],
        witness: PropExpr[A]
    ): Prop = {
        def expression[T](expr: PropExpr[T]): PropExpr[T] = expr match
            case current: PropExpr.Ident[T]
                if current.id == ident.id && current.name == ident.name =>
                witness.asInstanceOf[PropExpr[T]]
            case PropExpr.SIRExpr(sir) =>
                val (witnessDeclarations, linkedWitness) = declarations(expressionSir(witness))
                val (definitions, witnessValue) = Wrappers.definitions(linkedWitness)
                val (bodyDeclarations, body) = declarations(sir)
                val bound = SIR.Let(
                  List(
                    Binding(
                      ident.name,
                      DataEncoding.valueType(ident.tp),
                      witnessValue
                    )
                  ),
                  body,
                  SIR.LetFlags.None,
                  AnnotationsDecl.empty
                )
                PropExpr.SIRExpr[T](
                  withDeclarations(witnessDeclarations ++ bodyDeclarations, definitions(bound))
                )
            case current => current

        def loop(current: Prop): Prop = current match
            case Prop.Bool(expr)         => Prop.Bool(expression(expr))
            case Prop.Denotes(expr)      => Prop.Denotes(expression(expr))
            case Prop.Equal(left, right) => Prop.Equal(expression(left), expression(right))
            case Prop.Call(fn, arg, result, total, body) =>
                Prop.Call(fn, expression(arg), result, total, loop(body))
            case Prop.Forall(bound, body) => Prop.Forall(bound, loop(body))
            case Prop.Exists(bound, supplied, body) =>
                Prop.Exists(bound, supplied.map(expression), loop(body))
            case Prop.And(left, right)     => Prop.And(loop(left), loop(right))
            case Prop.Or(left, right)      => Prop.Or(loop(left), loop(right))
            case Prop.Implies(left, right) => Prop.Implies(loop(left), loop(right))
            case Prop.Rejects(left, right) => Prop.Rejects(loop(left), loop(right))
            case Prop.Satisfies(predicate, value) =>
                Prop.Satisfies(predicate, expression(value))
            case Prop.Iff(left, right) => Prop.Iff(loop(left), loop(right))
            case Prop.Not(inner)       => Prop.Not(loop(inner))

        loop(prop)
    }

    /** `prop` with the variables of every scope named apart, as a lambda's parameter is from an
      * outer one, so that what a test, a witness or an argument reads is the innermost variable of
      * its name.
      *
      * A test's program takes the variables in its scope as parameters of their names, and builds,
      * decodes or binds the values of some of them under their names. The macros name a variable
      * after its lambda's parameter and the place of the lambda in its file, so one inline helper
      * nested in itself gives two variables one name, as do two files with a lambda of one
      * parameter name at one place, and a statement built by hand. So where a variable's name is
      * that of one in its scope, or one of the two names is that of a field of the other variable
      * (`x` and `x.amount`), the variable is renamed, and so are the uses of its name in its scope.
      * Its new name is written as its old one ([[PropIdentity.written]]): `_` and a number beyond
      * any place in a file. A statement without such a variable is as it was.
      */
    private def withDistinctNames(prop: Prop): Prop = {
        var renamed = 0L
        def clashes(name: String, inScope: Set[String]): Boolean =
            inScope.exists(outer =>
                outer == name || name.startsWith(s"$outer.") || outer.startsWith(s"$name.")
            )
        def expression[T](expr: PropExpr[T], renames: Map[String, String]): PropExpr[T] = {
            if renames.isEmpty then expr
            else
                expr match
                    case ident: PropExpr.Ident[T] =>
                        renames
                            .get(ident.name)
                            .fold(ident)(name => new PropExpr.Ident[T](name, ident.id, ident.tp))
                    case PropExpr.SIRExpr(sir) => PropExpr.SIRExpr(SIR.renameFreeVars(sir, renames))
        }
        // `ident`, renamed where its name clashes with one in scope, the names in scope with its
        // own, and the renames in its scope
        def bound[T](
            ident: PropExpr.Ident[T],
            inScope: Set[String],
            renames: Map[String, String]
        ): (PropExpr.Ident[T], Set[String], Map[String, String]) = {
            if clashes(ident.name, inScope) then
                renamed += 1
                val written = PropIdentity.written(ident.name).replace('.', '_')
                val fresh =
                    new PropExpr.Ident[T](
                      s"${written}_${freshNameNumbers + renamed}",
                      ident.id,
                      ident.tp
                    )
                (fresh, inScope + fresh.name, renames + (ident.name -> fresh.name))
            else (ident, inScope + ident.name, renames)
        }
        def loop(current: Prop, inScope: Set[String], renames: Map[String, String]): Prop = {
            current match
                case Prop.Bool(expr)    => Prop.Bool(expression(expr, renames))
                case Prop.Denotes(expr) => Prop.Denotes(expression(expr, renames))
                case Prop.Equal(left, right) =>
                    Prop.Equal(expression(left, renames), expression(right, renames))
                case Prop.Call(fn, arg, result, total, body) =>
                    val (variable, scope, inner) = bound(result, inScope, renames)
                    Prop.Call(
                      fn,
                      expression(arg, renames),
                      variable,
                      total,
                      loop(body, scope, inner)
                    )
                case Prop.Forall(ident, body) =>
                    val (variable, scope, inner) = bound(ident, inScope, renames)
                    Prop.Forall(variable, loop(body, scope, inner))
                case Prop.Exists(ident, witness, body) =>
                    // the witness is of the enclosing scope
                    val supplied = witness.map(expression(_, renames))
                    val (variable, scope, inner) = bound(ident, inScope, renames)
                    Prop.Exists(variable, supplied, loop(body, scope, inner))
                case Prop.And(left, right) =>
                    Prop.And(loop(left, inScope, renames), loop(right, inScope, renames))
                case Prop.Or(left, right) =>
                    Prop.Or(loop(left, inScope, renames), loop(right, inScope, renames))
                case Prop.Implies(premise, conclusion) =>
                    Prop.Implies(
                      loop(premise, inScope, renames),
                      loop(conclusion, inScope, renames)
                    )
                case Prop.Rejects(premise, claim) =>
                    Prop.Rejects(loop(premise, inScope, renames), loop(claim, inScope, renames))
                case Prop.Satisfies(predicate, value) =>
                    Prop.Satisfies(predicate, expression(value, renames))
                case Prop.Iff(left, right) =>
                    Prop.Iff(loop(left, inScope, renames), loop(right, inScope, renames))
                case Prop.Not(inner) => Prop.Not(loop(inner, inScope, renames))
        }
        loop(prop, Set.empty, Map.empty)
    }

    /** The numbers of the names [[withDistinctNames]] gives: beyond any place in a source file. */
    private val freshNameNumbers = 1_000_000_000_000L

    /** The data declarations of the constructors a built value applies. */
    private def constructorDeclarations(sir: SIR): List[DataDecl] = sir match
        case SIR.Constr(_, data, arguments, _, _) =>
            data :: arguments.flatMap(constructorDeclarations)
        case SIR.IfThenElse(_, ifTrue, ifFalse, _, _) =>
            constructorDeclarations(ifTrue) ++ constructorDeclarations(ifFalse)
        case _ => Nil

    /** A test, or a total call continuing with one, as one Boolean SIR expression over the
      * statement's variables. A call is `(result => continuation)(fn(arguments...))`, where `fn` is
      * an `ExternalVar` that [[compileSirFunction]] links to the function's own program.
      */
    private def predicateSir(prop: Prop, functions: FunctionTable): Either[String, SIR] =
        prop match
            case Prop.Bool(expr) =>
                val body = expressionSir(expr)
                require(body.tp == SIRType.Boolean, s"a test has type ${body.tp.show}")
                Right(body)
            case Prop.Call(fn, arg, result, true, body) =>
                for
                    arguments <- callArguments(expressionSir(arg), functions(fn).arity)
                    continuation <- predicateSir(body, functions)
                    call <- callSir(fn, arguments, result, continuation, functions)
                yield call
            case Prop.Call(_, _, _, false, _) =>
                Left("a whenReturns inside a call's continuation is not supported")
            case _ =>
                Left("a call's continuation must be a test or another total call")

    /** `(result => continuation)(fn(arguments...))`. The data declarations around the pieces move
      * outside the whole expression.
      */
    private def callSir(
        fn: FunctionRef[?, ?],
        arguments: List[SIR],
        result: PropExpr.Ident[?],
        continuation: SIR,
        functions: FunctionTable
    ): Either[String, SIR] = {
        val annotations = AnnotationsDecl.empty
        val (argumentDeclarations, values) = arguments.map(declarations).unzip
        val (continuationDeclarations, test) = declarations(continuation)
        val resultType = DataEncoding.valueType(result.tp)
        application(fn, values, resultType, functions).map { called =>
            val continued = SIR.Apply(
              SIR.LamAbs(SIR.Var(result.name, resultType, annotations), test, Nil, annotations),
              called,
              SIRType.Boolean,
              annotations
            )
            withDeclarations(argumentDeclarations.flatten ++ continuationDeclarations, continued)
        }
    }

    /** The call of a partial `whenReturns` on its own, `fn(arguments...)`, for the `denotes` that
      * guards its continuation. The data declarations around the arguments move outside it.
      */
    private def returnsSir(
        fn: FunctionRef[?, ?],
        arg: PropExpr[?],
        resultType: SIRType,
        functions: FunctionTable
    ): Either[String, SIR] = {
        for
            arguments <- callArguments(expressionSir(arg), functions(fn).arity)
            (argumentDeclarations, values) = arguments.map(declarations).unzip
            called <- application(fn, values, resultType, functions)
        yield withDeclarations(argumentDeclarations.flatten, called)
    }

    /** `expression` inside the data declarations collected from its pieces, each declared once. */
    private def withDeclarations(data: List[DataDecl], expression: SIR): SIR =
        data.distinctBy(_.name).foldRight(expression)((decl, body) => SIR.Decl(decl, body))

    /** `fn` applied to `values`, one at a time: a function's program is curried. `fn` is an
      * `ExternalVar` that [[compileSirFunction]] links to the function's own program.
      *
      * The variable has the function's declared type, from its SIR, so the lowering passes each
      * value as the function's program takes it: an enum's constructor, such as `Circle(r)`, is
      * passed as the enum. A function without SIR has no declared type, so its type comes from the
      * values and the result. Only `BigInt`, `Boolean`, `ByteString`, `String` and `Data` have one
      * form whatever their static type ([[quantifiable]]), so only those can be passed to it.
      */
    private def application(
        fn: FunctionRef[?, ?],
        values: List[AnnotatedSIR],
        resultType: SIRType,
        functions: FunctionTable
    ): Either[String, AnnotatedSIR] = {
        val annotations = AnnotationsDecl.empty
        val types = functions(fn).get(Representation.Sir) match
            case Some(sir) => curriedTypes(sir.tp, values.size, fn)
            case None =>
                val valueTypes = values.map(_.tp) :+ resultType
                valueTypes.find(tp => !quantifiable(tp)) match
                    case Some(tp) =>
                        Left(
                          s"${fn.displayName} has no SIR, so a call cannot pass a ${tp.show}: " +
                              "only BigInt, Boolean, ByteString, String and Data"
                        )
                    case None =>
                        val declared = valueTypes
                            .map(tp => if isData(tp) then SIRType.Data.tp else tp)
                            .reduceRight(SIRType.Fun(_, _))
                        Right(curriedTypesOf(declared, values.size))
        types.map { types =>
            val function: AnnotatedSIR = SIR.ExternalVar("", fn.name, types.head, annotations)
            values.zip(types.tail).foldLeft(function) { case (applied, (value, tp)) =>
                SIR.Apply(applied, value, tp, annotations)
            }
        }
    }

    /** A function's declared type and the types left after applying it to each of `arity` values,
      * or why it cannot be called that way.
      */
    private def curriedTypes(
        tp: SIRType,
        arity: Int,
        fn: FunctionRef[?, ?]
    ): Either[String, List[SIRType]] =
        unwrap(tp) match
            case SIRType.TypeLambda(_, _) =>
                Left(s"${fn.displayName} is polymorphic, which calls do not support yet")
            case _ if functionDepth(tp) < arity =>
                Left(s"${fn.displayName} has the type ${tp.show}, not one of $arity parameters")
            case _ => Right(curriedTypesOf(tp, arity))

    /** How many parameters a curried function type takes. */
    private def functionDepth(tp: SIRType): Int = unwrap(tp) match
        case SIRType.Fun(_, rest) => 1 + functionDepth(rest)
        case _                    => 0

    /** The types left after applying a curried function type to each of `arity` values. */
    private def curriedTypesOf(tp: SIRType, arity: Int): List[SIRType] =
        if arity == 0 then List(tp)
        else
            unwrap(tp) match
                case SIRType.Fun(_, rest) => tp :: curriedTypesOf(rest, arity - 1)
                case other =>
                    throw new IllegalStateException(s"expected a function type, got ${other.show}")

    /** The data declarations the compiler put around an expression, and the expression. */
    private def declarations(sir: SIR): (List[DataDecl], AnnotatedSIR) = sir match
        case SIR.Decl(data, term) =>
            val (inner, expression) = declarations(term)
            (data :: inner) -> expression
        case expression: AnnotatedSIR => Nil -> expression

    /** The arguments a call passes to a function of `arity` parameters, one per parameter. A
      * function of several parameters takes them in the statement as a tuple, written out as
      * `(a, b, ...)`.
      */
    private def callArguments(argument: SIR, arity: Int): Either[String, List[SIR]] =
        if arity == 1 then Right(List(argument)) else tupleComponents(argument, arity)

    /** The components of a tuple of `arity` values written out as `(a, b, ...)`. The definitions
      * the compiler put around the tuple stay around each component.
      */
    private def tupleComponents(sir: SIR, arity: Int): Either[String, List[SIR]] = {
        val (wrappers, tuple) = Wrappers.of(sir)
        tuple match
            case SIR.Constr(name, _, arguments, _, _)
                if name == s"scala.Tuple$arity" && arguments.size == arity =>
                Right(arguments.map(wrappers(_)))
            case other =>
                Left(
                  s"a function of $arity parameters takes a tuple of $arity values written out " +
                      s"as (a, b, ...), not an expression of type ${other.tp.show}"
                )
    }

    /** `left` and `right` evaluate to equal values. */
    private def equality(left: SIR, right: SIR): Either[String, SIR] = {
        val annotations = AnnotationsDecl.empty
        // `left` and `right` applied to the builtin `equals` over values of type `tp`.
        def applied(equals: SIR.Builtin, tp: SIRType): SIR =
            withExpressions(left, right) { (l, r) =>
                val partial =
                    SIR.Apply(equals, l, SIRType.Fun(tp, SIRType.Boolean), annotations)
                SIR.Apply(partial, r, SIRType.Boolean, annotations)
            }
        if isData(left.tp) && isData(right.tp) then
            Right(applied(SIRBuiltins.equalsData, SIRType.Data.tp))
        else if left.tp != right.tp then
            Left(s"cannot compare ${left.tp.show} with ${right.tp.show}")
        else
            left.tp match
                case SIRType.Integer => Right(applied(SIRBuiltins.equalsInteger, SIRType.Integer))
                case SIRType.ByteString =>
                    Right(applied(SIRBuiltins.equalsByteString, SIRType.ByteString))
                case SIRType.String => Right(applied(SIRBuiltins.equalsString, SIRType.String))
                case SIRType.Boolean =>
                    Right(withExpressions(left, right) { (l, r) =>
                        SIR.IfThenElse(l, r, SIR.Not(r, annotations), SIRType.Boolean, annotations)
                    })
                case other => Left(s"equality of ${other.show} values is not supported")
    }

    /** Combines two expressions, keeping the data declarations around them outside. */
    private def withExpressions(left: SIR, right: SIR)(
        combine: (AnnotatedSIR, AnnotatedSIR) => AnnotatedSIR
    ): SIR = (left, right) match
        case (SIR.Decl(data, term), _) => SIR.Decl(data, withExpressions(term, right)(combine))
        case (_, SIR.Decl(data, term)) => SIR.Decl(data, withExpressions(left, term)(combine))
        case (l: AnnotatedSIR, r: AnnotatedSIR) => combine(l, r)

    /** A test's program over `binders`, the variables in its scope, or why there is none: the test
      * uses a variable that is none of them, as the parameter of a lambda passed to an inline
      * helper, which the statement does not quantify over.
      */
    private def compileSirFunction(
        binders: List[PropExpr.Ident[?]],
        body: SIR,
        functions: FunctionTable
    ): Either[String, Term] = {
        val (unlinkedBody, free) = unlinkModuleDefinitions(body, functions)
        val external = externalVariables(unlinkedBody).distinctBy(_._1)
        val linked = external.filter((name, _) => functions.contains(name))
        // Other external references, such as the compiler's own support functions behind
        // `d.to[A]`, are resolved by the lowering, which reports one it does not know.
        val unbound = free -- binders.map(_.name) -- external.map(_._1)
        if unbound.nonEmpty then
            Left(
              s"a test uses ${unbound.toList.sorted.map(PropIdentity.written).mkString(", ")}, " +
                  "which is no variable of the statement in its scope: a test reads the " +
                  "statement's variables only, and the parameter of a lambda that is passed to an " +
                  "inline helper is none"
            )
        else
            // A variable over the `Data` encodings of its values takes the `Data`.
            val parameters = linked ++ binders.map(ident =>
                ident.name -> DataEncoding.encoded(ident.tp).fold(ident.tp)(_ => SIRType.Data())
            )
            val function = parameters.foldRight(unlinkedBody) { case ((name, tp), result) =>
                SIR.LamAbs(
                  SIR.Var(name, tp, AnnotationsDecl.empty),
                  result,
                  Nil,
                  AnnotationsDecl.empty
                )
            }
            Right(linked.foldLeft(function.toUplc(using options)()) { case (term, (name, _)) =>
                val definition = functions(FunctionRef[Any, Any](name))
                Term.Apply(term, definition(Representation.Uplc).term)
            })
    }

    /** Checks that the tests call each function the statement uses the way its program takes its
      * arguments, or explains the difference.
      *
      * A test calls a function as a variable of its declared type, and the lowering passes values
      * across that call in the representations [[UplcSignature.of]] gives for that type under the
      * tactic's options. The function's program records the ones its own options gave, which can
      * differ, as another lowering backend's do. Linking the two would compose programs that
      * disagree. Both sides are computed from the declared type, so they differ only by the
      * options.
      */
    private def checkSignatures(prop: Prop, functions: FunctionTable): Either[String, Unit] = {
        val names = usedFunctions(prop).filter(functions.contains).distinct
        names.iterator
            .flatMap { name =>
                val definition = functions(FunctionRef[Any, Any](name))
                for
                    sir <- definition.get(Representation.Sir)
                    signature <- definition.get(Representation.UplcSignature)
                    expected = UplcSignature.of(
                      sir.tp,
                      definition.arity,
                      options,
                      options.targetLanguage
                    )
                    if !expected.agrees(signature)
                yield s"the program of ${definition.ref.displayName} takes ${signature.show}, but " +
                    s"the tests call it as ${expected.show}; compile it with UplcBlaster.options"
            }
            .nextOption()
            .toLeft(())
    }

    /** The names of the functions a statement calls or refers to in its expressions. */
    private def usedFunctions(prop: Prop): List[String] = {
        def expression(expr: PropExpr[?]): List[String] = expr match
            case PropExpr.SIRExpr(sir) => externalVariables(sir).map(_._1)
            case _: PropExpr.Ident[?]  => Nil
        prop match
            case Prop.Bool(expr)                => expression(expr)
            case Prop.Denotes(expr)             => expression(expr)
            case Prop.Equal(left, right)        => expression(left) ++ expression(right)
            case Prop.Call(fn, arg, _, _, body) => fn.name :: expression(arg) ++ usedFunctions(body)
            case Prop.Forall(_, body)           => usedFunctions(body)
            case Prop.Exists(_, witness, body) =>
                witness.toList.flatMap(expression) ++ usedFunctions(body)
            case Prop.And(left, right)     => usedFunctions(left) ++ usedFunctions(right)
            case Prop.Or(left, right)      => usedFunctions(left) ++ usedFunctions(right)
            case Prop.Implies(left, right) => usedFunctions(left) ++ usedFunctions(right)
            case Prop.Rejects(left, right) => usedFunctions(left) ++ usedFunctions(right)
            case Prop.Satisfies(_, value)  => expression(value)
            case Prop.Iff(left, right)     => usedFunctions(left) ++ usedFunctions(right)
            case Prop.Not(inner)           => usedFunctions(inner)
    }

    private def expressionSir(expr: PropExpr[?]): SIR = expr match
        case PropExpr.SIRExpr(sir) => sir
        case PropExpr.Ident(name, _, tp) =>
            SIR.Var(name, DataEncoding.valueType(tp), AnnotationsDecl.empty)

    /** Removes the module definitions of functions in `functions` from around an expression.
      * `Compiler.compile` put them there; their remaining `ExternalVar` occurrences become explicit
      * parameters, filled with the functions' own UPLC programs. Definitions of other functions
      * stay, if the expression uses them, and are compiled together with it.
      *
      * The expression's own `let`s sit in the same place as the module definitions, so a binding is
      * dropped only when nothing uses it and its value cannot fail. A statement such as
      * `require(c)` is an unused binding of a value that can.
      *
      * It returns the free variables of the result as well. They are put together on the way out,
      * so the expression under a long chain of definitions is walked once, and not once for every
      * definition around it.
      */
    private def unlinkModuleDefinitions(
        sir: SIR,
        functions: FunctionTable
    ): (SIR, Set[String]) = sir match {
        case SIR.Let(bindings, body, flags, anns) =>
            val (unlinkedBody, bodyFree) = unlinkModuleDefinitions(body, functions)
            // Each binding with the free variables of its own value, found when they are asked
            // for: a definition that turns out dead is not walked.
            final class Candidate(val binding: Binding) {
                lazy val free: Set[String] = freeVariables(binding.value)
            }
            val candidates = bindings
                .filterNot(binding => functions.contains(binding.name))
                .map(new Candidate(_))
            @annotation.tailrec
            def live(names: Set[String]): Set[String] = {
                val next = names ++ candidates.iterator
                    .filter(candidate => names.contains(candidate.binding.name))
                    .flatMap(_.free)
                if next == names then names else live(next)
            }
            // A strict binding is evaluated where it stands. One whose value can fail, such as a
            // `require(...)` statement, stays whether or not anything uses it: only a value can be
            // dropped unused, as a module's function definitions are.
            val evaluated =
                if SIR.LetFlags.isLazy(flags) then Nil
                else candidates.filterNot(candidate => isValue(candidate.binding.value))
            val roots = bodyFree ++
                evaluated.flatMap(candidate => candidate.free + candidate.binding.name)
            val liveNames = live(roots)
            val kept = candidates.filter(candidate => liveNames.contains(candidate.binding.name))
            if kept.isEmpty then (unlinkedBody, bodyFree)
            else
                val free = freeOfLet(
                  kept.map(_.binding.name).toSet,
                  kept.iterator.flatMap(_.free).toSet,
                  bodyFree,
                  SIR.LetFlags.isRec(flags)
                )
                (SIR.Let(kept.map(_.binding), unlinkedBody, flags, anns), free)
        case SIR.Decl(data, term) =>
            val (unlinkedTerm, free) = unlinkModuleDefinitions(term, functions)
            (SIR.Decl(data, unlinkedTerm), free)
        case other => (other, freeVariables(other))
    }

    /** The free variables of a `let` that binds `bound`: those of its values, without its own names
      * where it is recursive, and those of its body that it does not bind.
      */
    private def freeOfLet(
        bound: Set[String],
        inValues: Set[String],
        inBody: Set[String],
        recursive: Boolean
    ): Set[String] = (if recursive then inValues -- bound else inValues) ++ (inBody -- bound)

    /** A term that evaluates to itself: it cannot fail, so an unused binding of it can be dropped.
      */
    private def isValue(sir: SIR): Boolean = sir match
        case _: SIR.LamAbs | _: SIR.Const | _: SIR.Var | _: SIR.ExternalVar | _: SIR.Builtin => true
        case SIR.Decl(_, term) => isValue(term)
        case _                 => false

    private def externalVariables(sir: SIR): List[(String, SIRType)] = sir match
        case SIR.ExternalVar(_, name, tp, _) => List(name -> tp)
        case SIR.Let(bindings, body, _, _) =>
            bindings.flatMap(binding => externalVariables(binding.value)) ++ externalVariables(body)
        case SIR.LamAbs(_, body, _, _) => externalVariables(body)
        case SIR.Apply(function, argument, _, _) =>
            externalVariables(function) ++ externalVariables(argument)
        case SIR.Select(scrutinee, _, _, _)             => externalVariables(scrutinee)
        case _: SIR.Var | _: SIR.Const | _: SIR.Builtin => Nil
        case SIR.And(left, right, _) => externalVariables(left) ++ externalVariables(right)
        case SIR.Or(left, right, _)  => externalVariables(left) ++ externalVariables(right)
        case SIR.Not(inner, _)       => externalVariables(inner)
        case SIR.IfThenElse(condition, ifTrue, ifFalse, _, _) =>
            externalVariables(condition) ++ externalVariables(ifTrue) ++ externalVariables(ifFalse)
        case SIR.Error(message, _, _)          => externalVariables(message)
        case SIR.Constr(_, _, arguments, _, _) => arguments.flatMap(externalVariables)
        case SIR.Match(scrutinee, cases, _, _) =>
            externalVariables(scrutinee) ++ cases.flatMap(caze => externalVariables(caze.body))
        case SIR.Cast(inner, _, _) => externalVariables(inner)
        case SIR.Decl(_, term)     => externalVariables(term)

    private[uplcblaster] def freeVariables(sir: SIR): Set[String] = sir match
        case SIR.Var(name, _, _)            => Set(name)
        case SIR.ExternalVar(_, name, _, _) => Set(name)
        case SIR.Let(bindings, body, flags, _) =>
            freeOfLet(
              bindings.map(_.name).toSet,
              bindings.iterator.flatMap(binding => freeVariables(binding.value)).toSet,
              freeVariables(body),
              SIR.LetFlags.isRec(flags)
            )
        case SIR.LamAbs(parameter, body, _, _) => freeVariables(body) - parameter.name
        case SIR.Apply(function, argument, _, _) =>
            freeVariables(function) ++ freeVariables(argument)
        case SIR.Select(scrutinee, _, _, _) => freeVariables(scrutinee)
        case _: SIR.Const                   => Set.empty
        case SIR.And(left, right, _)        => freeVariables(left) ++ freeVariables(right)
        case SIR.Or(left, right, _)         => freeVariables(left) ++ freeVariables(right)
        case SIR.Not(inner, _)              => freeVariables(inner)
        case SIR.IfThenElse(condition, ifTrue, ifFalse, _, _) =>
            freeVariables(condition) ++ freeVariables(ifTrue) ++ freeVariables(ifFalse)
        case _: SIR.Builtin                    => Set.empty
        case SIR.Error(message, _, _)          => freeVariables(message)
        case SIR.Constr(_, _, arguments, _, _) => arguments.iterator.flatMap(freeVariables).toSet
        case SIR.Match(scrutinee, cases, _, _) =>
            freeVariables(scrutinee) ++ cases.iterator.flatMap { caze =>
                val bound = caze.pattern match
                    case SIR.Pattern.Constr(_, bindings, _) => bindings.toSet
                    case _                                  => Set.empty[String]
                freeVariables(caze.body) -- bound
            }.toSet
        case SIR.Cast(inner, _, _) => freeVariables(inner)
        case SIR.Decl(_, term)     => freeVariables(term)

    /** Writes the Lean check of a lowered statement into `directory`: each leaf's program as
      * `Leaf<n>.flat`, which the check imports, and as text, `Leaf<n>.uplc`, to be read; and
      * `Check.lean`, whose path it returns. The tactic runs the same text in its server. A check
      * written with this can be read, or run by hand in a process of its own and with other
      * options: `lake lean Check.lean` in the workspace, which loads Blaster as the server does.
      * `lake env lean` loads no plugin, and runs Blaster interpreted.
      */
    def writeCheck(goal: Lowered, budget: Int, directory: Path): Path =
        writeCheck(goal, budget, defaultMaxHeartbeats, directory)

    /** [[writeCheck]], with the limit on Lean's own work the check sets. */
    def writeCheck(goal: Lowered, budget: Int, maxHeartbeats: Int, directory: Path): Path = {
        val source = directory.resolve("Check.lean")
        Files.writeString(source, checkSource(goal, budget, maxHeartbeats, directory))
        readable(goal.leaves, directory)
        source
    }

    /** Writes each program into `directory` as text, as `Leaf<n>.uplc`, beside its `Leaf<n>.flat`.
      */
    private def readable(programs: Vector[Program], directory: Path): Unit = {
        programs.zipWithIndex.foreach { (program, index) =>
            Files.writeString(directory.resolve(s"Leaf$index.uplc"), program.show)
        }
    }

    /** The text of the check of a lowered statement. Its leaves are written into `directory`, where
      * the text refers to them.
      */
    private def checkSource(
        goal: Lowered,
        budget: Int,
        maxHeartbeats: Int,
        directory: Path
    ): String = renderCheck(goal, written(goal.leaves, directory), budget, maxHeartbeats)

    /** Writes each program into `directory`, as `Leaf<n>.flat`. */
    private def written(programs: Vector[Program], directory: Path): Vector[Path] =
        programs.zipWithIndex.map { (program, index) =>
            val flat = directory.resolve(s"Leaf$index.flat")
            Files.writeString(flat, programHex(program))
            flat
        }

    /** What one check of a statement came to, at one budget. */
    private[uplcblaster] enum Probe {

        /** The statement's result, which another budget would not change, or would not help. */
        case Decided(result: ExecutionResult)

        /** Lean falsified the statement under the budget with `values`, on which it holds without
          * the budget on the Scalus CEK. Why, Lean's machine says on Lean's own values, `values`
          * with the `renaming` they were read with undone ([[counted]]): the program of a test
          * needs more steps, or the values are not those Lean falsified the statement with.
          */
        case Spurious(
            values: List[Constant],
            renaming: SmtValues.Renaming,
            reason: String,
            /** What the statement's Lean predicates came to on `values`. */
            verdicts: Verdicts
        )

        /** Lean falsified the statement under the budget, and gave no values to replay: the
          * statement asks for a witness, or the values are no values at all, or not Lean's own.
          * Nothing shows whether the statement or the budget is at fault.
          */
        case Unreplayed(reason: String)

        /** Lean falsified the statement in the rejecting form where a claim fails and its premise
          * does not hold, so the statement holds there: the rejecting form decides nothing, and the
          * check is of the statement as written ([[Lowered.unrewritten]]).
          */
        case ClaimFails(reason: String)

        /** The result where the budget was given: a falsification that the budget may be at fault
          * for decides nothing.
          */
        def toResult: ExecutionResult = this match
            case Decided(result)           => result
            case Spurious(_, _, reason, _) => VerificationResult.Inconclusive(reason)
            case Unreplayed(reason)        => VerificationResult.Inconclusive(reason)
            case ClaimFails(reason)        => VerificationResult.Inconclusive(reason)
    }

    /** Runs the check of a lowered statement in `server`, and reads what Lean reported.
      *
      * The leaves are in a directory of the server's for as long as the check runs. With `keep`,
      * the check is also written there, in a directory of its own, as [[writeCheck]] writes it.
      */
    private[uplcblaster] def check(
        goal: Lowered,
        budget: Int,
        maxHeartbeats: Int,
        server: LeanServer,
        timeout: Option[FiniteDuration],
        keep: Option[Path],
        asWrittenFirst: Boolean = false
    ): ExecutionResult =
        attempted(goal, timeout, asWrittenFirst)((lowered, time) =>
            checkOf(lowered, budget, maxHeartbeats, server, time, keep)
        )

    /** What `checked` comes to on `goal` in `timeout`. Where the rejecting form rewrote the
      * statement, its two forms are checked in turn: the first in half the time, and where it ends
      * inconclusive, the second in the time that is left. The rejecting form is first, and the
      * statement as written ([[Lowered.unrewritten]]) is, where it decided before
      * (`asWrittenFirst`). A result of the statement as written says so ([[Artifact.asWritten]]).
      * Where neither decides, the reason is both forms'. A check that failed, as on an error of
      * Lean's, is reported as it is. Without a time limit, the first check has none either, and the
      * second is made only where the first ends.
      */
    private def attempted(
        goal: Lowered,
        timeout: Option[FiniteDuration],
        asWrittenFirst: Boolean
    )(
        checked: (Lowered, Option[FiniteDuration]) => ExecutionResult
    ): ExecutionResult = {
        goal.unrewritten match
            case None              => checked(goal, timeout)
            case Some(unrewritten) =>
                // Each form, with whether it is the statement as written, in the order checked.
                val rejecting = goal -> false
                val written = unrewritten -> true
                val (first, second) =
                    if asWrittenFirst then (written, rejecting) else (rejecting, written)
                def form(asWritten: Boolean) =
                    if asWritten then "the statement as written" else "the rejecting form"
                def of(result: ExecutionResult, asWritten: Boolean) =
                    if asWritten then markedAsWritten(result) else result
                val deadline = timeout.map(_.fromNow)
                val started = System.nanoTime()
                trace(goal, s"${form(first._2)} first${limited(timeout.map(_ / 2))}")
                checked(first._1, timeout.map(_ / 2)) match {
                    case firstResult @ VerificationResult.Inconclusive(firstReason) =>
                        // In whole seconds, as the reasons say it.
                        val left = deadline.map(time =>
                            FiniteDuration(time.timeLeft.toSeconds max 1, SECONDS)
                        )
                        trace(
                          goal,
                          s"${form(first._2)} came to ${described(firstResult)}, " +
                              s"${since(started)}; ${form(second._2)} next${limited(left)}"
                        )
                        checked(second._1, left) match
                            case VerificationResult.Inconclusive(secondReason) =>
                                VerificationResult.Inconclusive(
                                  s"${form(first._2).capitalize}: $firstReason. Then " +
                                      s"${form(second._2)}: $secondReason"
                                )
                            case result => of(result, second._2)
                    case result =>
                        trace(
                          goal,
                          s"${form(first._2)} came to ${described(result)}, ${since(started)}"
                        )
                        of(result, first._2)
                }
    }

    /** `result`, decided by the statement as written ([[Artifact.asWritten]]). */
    private[uplcblaster] def markedAsWritten(result: ExecutionResult): ExecutionResult = {
        def marked(proof: Proof) = proof.artifact match
            case artifact: Artifact =>
                Proof(artifact.copy(asWritten = true), proof.usedLemmas, proof.premises)
            case _ => proof
        result match
            case VerificationResult.Proven(proof) => VerificationResult.Proven(marked(proof))
            case VerificationResult.ProvenWithin(proof, bound) =>
                VerificationResult.ProvenWithin(marked(proof), bound)
            case VerificationResult.Refuted(proof) => VerificationResult.Refuted(marked(proof))
            case other                             => other
    }

    /** One check of `goal` at `budget`, as it is lowered. */
    private def checkOf(
        goal: Lowered,
        budget: Int,
        maxHeartbeats: Int,
        server: LeanServer,
        timeout: Option[FiniteDuration],
        keep: Option[Path]
    ): ExecutionResult = {
        keep.foreach(keepCheck(goal, budget, maxHeartbeats, _))
        val started = System.nanoTime()
        val deadline = timeout.map(_.fromNow)
        val checked = server.check(checkSource(goal, budget, maxHeartbeats, _), timeout)
        val probe = probed(
          goal,
          budget,
          checked,
          timeout.mkString,
          Evaluation.in(server, maxHeartbeats, deadline)
        )
        trace(goal, s"at $budget steps${limited(timeout)}: ${described(probe)}, ${since(started)}")

        // The budget was given, so no other is tried. Lean's machine says whether the budget is
        // at fault for `values`, a spurious counterexample read with `renaming`: a counterexample
        // is spurious for another reason too.
        def explained(
            values: List[Constant],
            renaming: SmtValues.Renaming,
            reason: String,
            verdicts: Verdicts
        ): ExecutionResult = {
            keepCount(goal, values, renaming, maxHeartbeats, keep)
            val count = server.check(
              directory =>
                  measureSource(
                    goal,
                    written(goal.leaves, directory),
                    values,
                    maxHeartbeats,
                    renaming
                  ),
              timeout
            )
            val why = runs(goal, count).map(counted(goal, _, verdicts, budget, renaming)) match
                case Right(Right(more)) =>
                    s"On Lean's machine it holds there from $more steps on, so a test needs " +
                        s"more than $budget steps"
                case Right(Left(other)) => other.capitalize
                case Left(VerificationResult.Inconclusive(uncounted)) =>
                    s"A test may need more than $budget steps: $uncounted"
                case Left(VerificationResult.Failed(uncounted)) =>
                    s"A test may need more than $budget steps: $uncounted"
                case Left(_) => s"A test may need more than $budget steps"
            VerificationResult.Inconclusive(s"$reason. $why")
        }

        probe match
            // Within a budget a run the budget cuts counts for the statement, and a run that ends
            // within it ends so with more steps: the budget is not at fault.
            case Probe.Spurious(_, _, reason, _) if goal.within.isDefined =>
                VerificationResult.Inconclusive(
                  s"$reason. Within a budget a run the budget cuts counts for the statement, so " +
                      "more steps change nothing: the values read from Lean's counterexample do " +
                      "not show what Lean found" + unknownTo(goal)
                )
            // The rejecting form is an attempt ([[attempted]]): the statement as written is
            // checked next, and Lean's machine is asked about the budget there.
            case Probe.Spurious(_, _, reason, _) if goal.unrewritten.isDefined =>
                VerificationResult.Inconclusive(reason)
            case Probe.Spurious(values, renaming, reason, verdicts) =>
                explained(values, renaming, reason, verdicts)
            case probe => probe.toResult
    }

    /** A directory of its own under `kept`, for one check that is kept. */
    private def keptDirectory(kept: Path): Path =
        Files.createTempDirectory(Files.createDirectories(kept), "check-")

    /** Writes the check of a lowered statement at `budget` into a directory of its own under `kept`
      * ([[writeCheck]]), and says where on the standard output: a check is kept to be read, and the
      * line says which file is the one of a test that runs.
      */
    private def keepCheck(goal: Lowered, budget: Int, maxHeartbeats: Int, kept: Path): Unit = {
        val source = writeCheck(goal, budget, maxHeartbeats, keptDirectory(kept))
        println(s"Lean check at $budget steps: $source")
    }

    /** What a check at `budget` came to, from what the server returned. The reason of a check that
      * was given up names its time limit as `limit`.
      */
    private def probed(
        goal: Lowered,
        budget: Int,
        checked: LeanServer.Result,
        limit: String,
        evaluation: Evaluation
    ): Probe = checked match
        case LeanServer.Result.Finished(messages) =>
            probed(
              goal,
              budget,
              messages.exists(_.severity == LeanServer.Severity.Error),
              messages.map(_.text).mkString("\n"),
              evaluation
            )
        // Only a check with a time limit is given up for it.
        case LeanServer.Result.TimedOut(progress) =>
            Probe.Decided(
              VerificationResult.Inconclusive(
                s"Lean did not finish within $limit: " +
                    unfinished(goal.leaves.size, budget, progress)
              )
            )
        case LeanServer.Result.Failed(reason) => Probe.Decided(VerificationResult.Failed(reason))

    /** The budget a search starts at: a check at a small budget is cheap. */
    private val searchStart = 100

    /** The most steps of Lean's machine that a search counts on a counterexample, and so the
      * largest budget it comes to ([[Budget.Auto]]).
      */
    val maxSearchedBudget: Int = 100000

    /** The largest budget a search comes to by doubling, where a falsification gives it no values
      * to count on. A statement of that kind that is false is falsified at every budget.
      */
    val maxDoubledBudget: Int = 6400

    /** Finds a budget for a lowered statement, and returns its result at that budget
      * ([[Budget.Auto]], docs/design/verification-details/blaster-budget-search.md).
      *
      * A check at a budget that is too small gives a counterexample that is spurious: the statement
      * holds on it, and under the budget the program of a test had not ended. Lean's machine then
      * counts what each program does on that counterexample, and the next budget is the least at
      * which the statement, as Lean reads it under a budget, holds there. That is not the most
      * steps a program makes on it. A premise that is false need only be seen to be false, however
      * long the program of the conclusion runs: the budget of that run is the oversized one, at
      * which Lean follows the programs through every loop.
      *
      * A counterexample that may be no value of its variable's type, as a map whose keys' order the
      * tactic does not check, is replayed as any: where the statement holds there, it is counted so
      * too, as Lean's variable ranges over it; where it is false there, it refutes the statement
      * only if it is a value of the type, and no budget proves the statement. A falsification
      * without values to count on has the budget doubled, up to [[maxDoubledBudget]]. `timeout` is
      * the time of the whole search, and `attempt` that of one check of it. The server is asked for
      * before every check, as for any other. `first` is a budget an earlier search came to, which
      * is tried before the search begins.
      */
    private[uplcblaster] def search(
        goal: Lowered,
        maxHeartbeats: Int,
        servers: LeanServerProvider,
        timeout: Option[FiniteDuration],
        attempt: Option[FiniteDuration],
        keep: Option[Path],
        first: Option[Int],
        asWrittenFirst: Boolean = false
    ): ExecutionResult =
        attempted(goal, timeout, asWrittenFirst)((lowered, time) =>
            searchOf(lowered, maxHeartbeats, servers, time, attempt, keep, first)
        )

    /** The search for the budget of `goal`, as it is lowered. */
    private def searchOf(
        goal: Lowered,
        maxHeartbeats: Int,
        servers: LeanServerProvider,
        timeout: Option[FiniteDuration],
        attempt: Option[FiniteDuration],
        keep: Option[Path],
        first: Option[Int]
    ): ExecutionResult = {
        val deadline = timeout.map(_.fromNow)
        // The time the next check gets, with the name of that limit for the reason of a check
        // that is given up. Nothing where the time of the search has passed.
        def time(): Option[(Option[FiniteDuration], String)] = {
            val left = deadline.map(_.timeLeft)
            if left.exists(_ <= Duration.Zero) then None
            else
                attempt match
                    case Some(one) if left.forall(_ > one) =>
                        Some(Some(one) -> s"$one, the time of one attempt")
                    case _ => Some(left -> timeout.mkString)
        }
        // The programs are written once, where every check of the search imports them from: the
        // lines that import them are then the same in each, and the server elaborates them once.
        val directory = Files.createTempDirectory("scalus-search-")
        val flats = written(goal.leaves, directory)

        // A result that is no proof says which budgets were tried, and what the last gave.
        def inconclusive(
            reason: String,
            tried: List[Int],
            last: Option[String]
        ): ExecutionResult = {
            val sought =
                if tried.isEmpty then "The tactic sought the budget, and had not tried one"
                else
                    "The tactic sought the budget, and tried " +
                        s"${tried.reverse.mkString(", ")} steps"
            VerificationResult.Inconclusive(
              s"$reason. $sought" + last.fold("")(gave => s". The last counterexample: $gave")
            )
        }
        def outOfTime(tried: List[Int], last: Option[String]): ExecutionResult =
            inconclusive(s"Lean did not finish within ${timeout.mkString}", tried, last)

        // One check of the statement at `steps`.
        def probe(steps: Int, wait: Option[FiniteDuration], limit: String): Probe =
            servers.server() match
                case Left(reason) => Probe.Decided(VerificationResult.Failed(reason))
                case Right(server) =>
                    val text = renderCheck(goal, flats, steps, maxHeartbeats)
                    keep.foreach(keepCheck(goal, steps, maxHeartbeats, _))
                    val started = System.nanoTime()
                    val deadline = wait.map(_.fromNow)
                    val came = probed(
                      goal,
                      steps,
                      server.check(text, wait),
                      limit,
                      Evaluation.in(server, maxHeartbeats, deadline)
                    )
                    trace(
                      goal,
                      s"at $steps steps${limited(wait)}: ${described(came)}, ${since(started)}"
                    )
                    came

        // The budget after `steps`, whose check gave the spurious counterexample `values`, read
        // with `renaming`.
        def counted(
            values: List[Constant],
            renaming: SmtValues.Renaming,
            verdicts: Verdicts,
            steps: Int,
            tried: List[Int],
            reason: String
        ): Either[ExecutionResult, Int] =
            time() match
                case None => Left(outOfTime(tried, Some(reason)))
                case Some((wait, _)) =>
                    raised(
                      goal,
                      flats,
                      values,
                      renaming,
                      verdicts,
                      steps,
                      maxHeartbeats,
                      servers,
                      wait,
                      keep
                    ).left
                        .map {
                            case VerificationResult.Inconclusive(why) =>
                                inconclusive(why, tried, Some(reason))
                            case other => other
                        }

        @annotation.tailrec
        def at(steps: Int, tried: List[Int], last: Option[String]): ExecutionResult =
            time() match
                case None => outOfTime(tried, last)
                case Some((wait, limit)) =>
                    probe(steps, wait, limit) match
                        case Probe.Decided(VerificationResult.Inconclusive(reason)) =>
                            inconclusive(reason, steps :: tried, last)
                        case Probe.Decided(result) => result
                        // Of the rejecting form, values that are not Lean's, on which both forms
                        // hold, are of the solver's characters, which no budget changes: the
                        // statement as written is checked next.
                        case Probe.Unreplayed(reason) if goal.unrewritten.isDefined =>
                            inconclusive(reason, steps :: tried, last)
                        case Probe.Unreplayed(reason) =>
                            if steps * 2 <= maxDoubledBudget then
                                at(steps * 2, steps :: tried, last)
                            else inconclusive(reason, steps :: tried, last)
                        case Probe.Spurious(values, renaming, reason, verdicts) =>
                            counted(values, renaming, verdicts, steps, steps :: tried, reason) match
                                case Right(more) =>
                                    trace(
                                      goal,
                                      s"Lean's machine counted the runs: $more steps next"
                                    )
                                    at(more, steps :: tried, Some(reason))
                                case Left(result) => result
                        // The rejecting form decides nothing: another budget would not help.
                        case Probe.ClaimFails(reason) => inconclusive(reason, steps :: tried, last)

        // A budget that was kept is tried first. Where it does not decide the statement any
        // more, it says nothing about where to look, and the search is from the start. It gets
        // half of the time at most: the budget may be one that was given, not found, and too
        // large for the statement, and the search is to have its time after it.
        def kept: Option[ExecutionResult] =
            for
                steps <- first
                _ = trace(goal, s"the budget that was kept first, $steps steps")
                (wait, limit) <- time()
                half = wait.map(_ / 2)
                result <- probe(
                  steps,
                  half,
                  half.fold(limit)(time => s"${roughly(time)}, half of $limit")
                ) match
                    case Probe.Decided(proved: VerificationResult.Proven)   => Some(proved)
                    case Probe.Decided(refuted: VerificationResult.Refuted) => Some(refuted)
                    // The rejecting form decides nothing: the statement as written is checked.
                    case Probe.ClaimFails(reason) =>
                        Some(VerificationResult.Inconclusive(reason): ExecutionResult)
                    case _ => None
            yield result

        // A statement with limits starts where every test ends on the largest values that meet
        // them. Below, no run ends, the guard's neither: a counterexample would be of runs the
        // budget cuts, which the solver seldom finds, and the search would stop undetermined.
        //
        // The count gets a quarter of the time of an attempt, or of the search, at most, and is
        // written nowhere: it is of no counterexample. Where it does not end, or a run does not
        // end within what it counts, the search starts as any other: the count is a start, not
        // a result.
        def start: Int =
            (largestValues(goal), time()) match
                case (Some(values), Some((wait, _))) =>
                    measured(
                      goal,
                      flats,
                      values,
                      SmtValues.Renaming.none,
                      maxHeartbeats,
                      servers,
                      wait.map(_ / 4),
                      None
                    ) match
                        case Right(runs) if runs.forall(_.end != End.Running) =>
                            math.max(searchStart, (runs.map(_.steps).max * 5 + 3) / 4)
                        case _ => searchStart
                case _ => searchStart

        try kept.getOrElse(at(start, Nil, None))
        finally Directories.remove(directory)
    }

    /** The values the search counts the steps of a statement with limits on: for each variable with
      * limits, the largest value that meets them ([[Limits.largest]]), and for each other, the
      * value of a variable Lean leaves out of a counterexample. None for a statement without
      * limits.
      */
    private def largestValues(goal: Lowered): Option[List[Constant]] = {
        val limited = goal.binders.map(binder => DataEncoding.limits(binder.tp))
        if limited.forall(_.all.isEmpty) then None
        else
            val values = goal.binders.zip(limited).map { (binder, limits) =>
                if limits.all.isEmpty then unvalued(binder.tp)
                else
                    limits
                        .largest(DataLayout.of(DataEncoding.valueType(binder.tp)))
                        .map(Constant.Data(_))
            }
            Option.when(values.forall(_.isDefined))(values.flatten)
    }

    /** The value of a variable of type `tp` that Lean leaves out of a counterexample: `0`, `false`,
      * the empty string or list, `I 0`, or an example of the type of a variable over its `Data`.
      */
    private def unvalued(tp: SIRType): Option[Constant] = variableOf(tp).flatMap {
        case Variable.Integer    => Some(Constant.Integer(BigInt(0)))
        case Variable.Boolean    => Some(Constant.Bool(false))
        case Variable.ByteString => Some(Constant.ByteString(ByteString.empty))
        case Variable.String     => Some(Constant.String(""))
        case Variable.WholeData  => Some(Constant.Data(Data.I(0)))
        case Variable.EncodedData =>
            Some(Constant.Data(variableEncoding(tp).example.getOrElse(Data.I(0))))
        case Variable.DataList => Some(dataList(Nil))
        case Variable.PairList => Some(pairList(Nil))
        case Variable.DataMap  => Some(Constant.Data(Data.Map(PList.Nil)))
        // A function is no constant.
        case Variable.Function => None
    }

    /** The budget to go on with after `steps` gave the spurious counterexample `values`, read with
      * `renaming`, or the result where there is none. With `keep`, the count is also written there.
      */
    private def raised(
        goal: Lowered,
        flats: Vector[Path],
        values: List[Constant],
        renaming: SmtValues.Renaming,
        verdicts: Verdicts,
        steps: Int,
        maxHeartbeats: Int,
        servers: LeanServerProvider,
        wait: Option[FiniteDuration],
        keep: Option[Path]
    ): Either[ExecutionResult, Int] =
        measured(goal, flats, values, renaming, maxHeartbeats, servers, wait, keep).flatMap {
            runs =>
                counted(goal, runs, verdicts, steps, renaming).left
                    .map(VerificationResult.Inconclusive(_))
        }

    /** What the runs of the tests' programs on Lean's counterexample to a check at `steps` come to,
      * where the statement holds on it on the Scalus CEK, its values read with `renaming`: the
      * least budget at which it holds on Lean's machine too, or why there is none.
      */
    private def counted(
        goal: Lowered,
        runs: Vector[Run],
        verdicts: Verdicts,
        steps: Int,
        renaming: SmtValues.Renaming
    ): Either[String, Int] =
        // Lean falsified the statement at `steps`. Where the runs do not, the values read from
        // its model are not those it falsified the statement with.
        if holdsWithin(goal.body, runs, steps, positive = true, verdicts) then
            Left(
              s"on the values read from Lean's counterexample the statement holds within " +
                  s"$steps steps of Lean's machine, so they do not show what Lean found" +
                  unknownTo(goal)
            )
        else
            needed(goal.body, runs, steps, verdicts) match
                case Some(more) => Right(more)
                case None if runs.exists(_.end == End.Running) =>
                    Left(
                      s"on Lean's counterexample the statement takes more than " +
                          s"$maxSearchedBudget steps of Lean's machine, the most the tactic counts"
                    )
                // The CEK ran the solver's characters as bytes, and Lean's machine ran them as they
                // are, which no byte string has: they are what the two differ by.
                case None if !renaming.isEmpty =>
                    Left(
                      "on Lean's counterexample, with the solver's characters, which no byte " +
                          "string has, the statement holds at no budget on Lean's machine, though " +
                          "it holds on the Scalus CEK, where they are read as bytes: Lean's byte " +
                          "strings have more values than Plutus's, and no budget proves it"
                    )
                case None =>
                    Left(
                      s"on Lean's counterexample the statement holds at no budget on Lean's " +
                          "machine, though it holds on the Scalus CEK"
                    )

    /** The builtins whose functions Lean's library declares `opaque`: hashes, signatures and the
      * arithmetic of curves. A proof knows nothing of such a function but that equal arguments give
      * equal results, so a counterexample can take a result for one that it does not have.
      */
    private val opaqueBuiltins: Set[DefaultFun] = {
        import DefaultFun.*
        Set(
          Sha2_256,
          Sha3_256,
          Blake2b_224,
          Blake2b_256,
          Keccak_256,
          Ripemd_160,
          VerifyEd25519Signature,
          VerifyEcdsaSecp256k1Signature,
          VerifySchnorrSecp256k1Signature,
          ExpModInteger
        ) ++ DefaultFun.values.filter(_.toString.startsWith("Bls12_381"))
    }

    /** What may make values that do not show what Lean found: the builtins the programs of `goal`
      * apply of which Lean knows nothing ([[opaqueBuiltins]]). Empty where they apply none.
      */
    private def unknownTo(goal: Lowered): String = {
        val applied = goal.leaves
            .flatMap(_.term.collectBuiltins)
            .filter(opaqueBuiltins)
            .map(_.toString)
            .map(name => s"${name.head.toLower}${name.tail}")
            .distinct
            .sorted
        if applied.isEmpty then ""
        else
            s". The programs apply ${applied.mkString(", ")}, of which Lean knows only that equal " +
                "arguments give equal results: its counterexample can take a result for what " +
                "the builtin does not give, and no budget changes that. Write such a result in " +
                "a statement as the builtin applied to its arguments"
    }

    /** How the program of a test ended on Lean's machine. */
    private[uplcblaster] enum End {

        /** It returned: `true` or `false`, or a value that is neither. */
        case Returned(value: Option[Boolean])
        case Failed

        /** It had done neither within the steps that were counted. */
        case Running
    }

    /** What the program of a test did on concrete arguments on Lean's machine: the steps it made,
      * which is the least budget at which Lean sees how it ended.
      */
    private[uplcblaster] final case class Run(steps: Int, end: End)

    private val measurement = """"?(\d+) (true|false|returned|failed|running)"?""".r

    /** What the program of each test does on `values`, on Lean's machine (`measureRun`). */
    private def measured(
        goal: Lowered,
        flats: Vector[Path],
        values: List[Constant],
        renaming: SmtValues.Renaming,
        maxHeartbeats: Int,
        servers: LeanServerProvider,
        wait: Option[FiniteDuration],
        keep: Option[Path]
    ): Either[ExecutionResult, Vector[Run]] = {
        keepCount(goal, values, renaming, maxHeartbeats, keep)
        servers.server() match
            case Left(reason) => Left(VerificationResult.Failed(reason))
            case Right(server) =>
                val source = measureSource(goal, flats, values, maxHeartbeats, renaming)
                runs(goal, server.check(source, wait))
    }

    /** Writes the count of a counterexample that is kept into `keep`, with the programs beside it,
      * to be run by hand.
      */
    private def keepCount(
        goal: Lowered,
        values: List[Constant],
        renaming: SmtValues.Renaming,
        maxHeartbeats: Int,
        keep: Option[Path]
    ): Unit =
        keep.foreach { kept =>
            val directory = keptDirectory(kept)
            val text =
                measureSource(
                  goal,
                  written(goal.leaves, directory),
                  values,
                  maxHeartbeats,
                  renaming
                )
            val source = directory.resolve("Count.lean")
            Files.writeString(source, text)
            readable(goal.leaves, directory)
            println(s"Lean count of a spurious counterexample: $source")
        }

    /** The run of each test's program, from what Lean reported of a count ([[measureSource]]). */
    private def runs(
        goal: Lowered,
        reported: LeanServer.Result
    ): Either[ExecutionResult, Vector[Run]] = {
        def failed(reason: String): Either[ExecutionResult, Vector[Run]] =
            Left(VerificationResult.Failed(reason))
        reported match {
            case LeanServer.Result.Finished(messages) =>
                val read = messages
                    .map(_.text.trim)
                    .collect { case measurement(steps, end) => Run(steps.toInt, ended(end)) }
                    .toVector
                val errors = messages.exists(_.severity == LeanServer.Severity.Error)
                if !errors && read.size == goal.leaves.size then Right(read)
                else
                    val output = concise(messages.map(_.text).mkString("\n"))
                    failed(s"Lean did not count the steps of its counterexample: $output")
            case LeanServer.Result.TimedOut(_) =>
                Left(
                  VerificationResult.Inconclusive(
                    "Lean did not count the steps of its counterexample in the time it had"
                  )
                )
            case LeanServer.Result.Failed(reason) => failed(reason)
        }
    }

    /** What the Lean predicates of a statement ([[LeafFormula.Satisfies]]) come to on one
      * assignment of its variables, as Lean evaluated them.
      */
    private[uplcblaster] type Verdicts = Map[LeafFormula.Satisfies, Boolean]

    /** Lean's evaluation, for the replay of a counterexample, of what no program runs: each Lean
      * predicate's verdict on its `Data` ([[LeafFormula.Satisfies]]), and the `Data` of a value of
      * a Lean type ([[Lowered.typed]]). Only Lean evaluates them ([[Evaluation.in]]).
      */
    private[uplcblaster] trait Evaluation {

        /** The verdict of each predicate on its `Data`, in order, or why there is none. */
        def apply(predicates: List[(LeanPredicate, Data)]): Either[String, List[Boolean]]

        /** The `Data` of `term`, a Lean term of `binding`'s type, as its encoder gives it. */
        def encode(binding: LeanTypeBinding, term: String): Either[SmtValues.Unreadable, Data]
    }

    private[uplcblaster] object Evaluation {

        /** Where there is no Lean: a statement without Lean predicates or types needs none. */
        val none: Evaluation = new Evaluation {
            def apply(predicates: List[(LeanPredicate, Data)]): Either[String, List[Boolean]] = {
                if predicates.isEmpty then Right(Nil)
                else
                    Left(
                      "only Lean evaluates a Lean predicate, as isValid, and no Lean server " +
                          s"evaluated ${predicates.map(_._1.name).distinct.mkString(", ")} here"
                    )
            }
            def encode(
                binding: LeanTypeBinding,
                term: String
            ): Either[SmtValues.Unreadable, Data] = noEncoding(binding)
        }

        /** The verdicts a refutation kept, in the order of the statement's predicates
          * ([[Artifact.verdicts]]): what Lean evaluated them to when it found the counterexample.
          * Its values are kept as `Data`, so none is encoded.
          */
        def kept(verdicts: List[Boolean]): Evaluation = new Evaluation {
            def apply(predicates: List[(LeanPredicate, Data)]): Either[String, List[Boolean]] = {
                if predicates.size == verdicts.size then Right(verdicts)
                else
                    Left(
                      s"the refutation keeps ${verdicts.size} verdicts of Lean predicates, and " +
                          s"the statement has ${predicates.size}"
                    )
            }
            def encode(
                binding: LeanTypeBinding,
                term: String
            ): Either[SmtValues.Unreadable, Data] = noEncoding(binding)
        }

        private def noEncoding(binding: LeanTypeBinding): Either[SmtValues.Unreadable, Data] =
            Left(
              SmtValues.Unreadable.NotEncoded(
                s"only Lean encodes a value of ${binding.leanType}, and no Lean server is here"
              )
            )

        /** The evaluation by `#eval` in `server`, each in the time left until `deadline`, that of
          * the check whose counterexample it reads, and at least a second.
          */
        def in(
            server: LeanServer,
            maxHeartbeats: Int,
            deadline: Option[Deadline]
        ): Evaluation = new Evaluation {
            private def left: Option[FiniteDuration] =
                deadline.map(time => time.timeLeft max 1.second)
            def apply(predicates: List[(LeanPredicate, Data)]): Either[String, List[Boolean]] = {
                if predicates.isEmpty then Right(Nil)
                else
                    server.check(evaluationSource(predicates, maxHeartbeats), left) match
                        case LeanServer.Result.Finished(messages) =>
                            evaluated(predicates.size, messages)
                        case LeanServer.Result.TimedOut(_) =>
                            Left("Lean did not evaluate the Lean predicates in the time it had")
                        case LeanServer.Result.Failed(reason) =>
                            Left(s"Lean did not evaluate the Lean predicates: $reason")
            }
            def encode(
                binding: LeanTypeBinding,
                term: String
            ): Either[SmtValues.Unreadable, Data] = {
                def notEncoded(reason: String) = Left(SmtValues.Unreadable.NotEncoded(reason))
                server.check(encodingSource(binding, term, maxHeartbeats), left) match
                    case LeanServer.Result.Finished(messages) => encoded(messages)
                    case LeanServer.Result.TimedOut(_) =>
                        notEncoded(s"Lean did not encode a value of ${binding.leanType} in time")
                    case LeanServer.Result.Failed(reason) =>
                        notEncoded(s"Lean did not encode a value of ${binding.leanType}: $reason")
            }
        }
    }

    /** The Lean definitions that write a `Data` for [[readDataText]]: `(I n)`, `(B hex)`,
      * `(C tag d…)`, `(L d…)` and `(M (P k v)…)`. A character of a byte string that is no byte is
      * `!!`. Lean's own `toString` writes a byte string's characters as they are, which a reader
      * cannot tell from the rest.
      */
    private val dataTextDefinitions: String = List(
      "def scalusHexByte (c : Char) : String := " +
          "let n := c.toNat; " +
          "let digit := fun (d : Nat) => if d < 10 then Char.ofNat (48 + d) else Char.ofNat (87 + d); " +
          "if n < 256 then String.mk [digit (n / 16), digit (n % 16)] else \"!!\"",
      // One line each: the text of a check has a margin, which a line that begins with `|` loses.
      "partial def scalusDataText (d : Data) : String := match d with " +
          "| .Constr t fs => \"(C \" ++ toString t ++ " +
          "String.join (fs.map (fun x => \" \" ++ scalusDataText x)) ++ \")\" " +
          "| .Map ps => \"(M\" ++ String.join (ps.map (fun p => \" (P \" ++ scalusDataText p.1 ++ " +
          "\" \" ++ scalusDataText p.2 ++ \")\")) ++ \")\" " +
          "| .List xs => \"(L\" ++ String.join (xs.map (fun x => \" \" ++ scalusDataText x)) ++ \")\" " +
          "| .I i => \"(I \" ++ toString i ++ \")\" " +
          "| .B b => \"(B \" ++ String.join (b.data.toList.map scalusHexByte) ++ \")\""
    ).mkString("\n\n")

    /** The text that has Lean write the `Data` of `term`, a term of `binding`'s type. */
    private[uplcblaster] def encodingSource(
        binding: LeanTypeBinding,
        term: String,
        maxHeartbeats: Int
    ): String =
        document(
          Vector.empty,
          s"$dataTextDefinitions\n\n#eval scalusDataText " +
              binding.toData(s"($term : ${binding.leanType})"),
          maxHeartbeats,
          List(binding.module)
        )

    /** The `Data` Lean wrote of [[encodingSource]]. */
    private[uplcblaster] def encoded(
        messages: List[LeanServer.Message]
    ): Either[SmtValues.Unreadable, Data] = {
        val errors = messages.filter(_.severity == LeanServer.Severity.Error)
        val written =
            messages.map(_.text.trim).find(text => text.startsWith("\"(") && text.endsWith(")\""))
        written match
            case Some(text) if errors.isEmpty => readDataText(text.drop(1).dropRight(1))
            case _ =>
                Left(
                  SmtValues.Unreadable.NotEncoded(
                    "Lean did not encode the value: " + concise(messages.map(_.text).mkString("\n"))
                  )
                )
    }

    /** The `Data` that `text` writes as [[dataTextDefinitions]] does. A byte that is none is a
      * value of Lean's that no `Data` of Plutus has.
      */
    private[uplcblaster] def readDataText(text: String): Either[SmtValues.Unreadable, Data] = {
        def malformed(reason: String) = Left(SmtValues.Unreadable.Malformed(reason))
        def integer(text: String): Either[SmtValues.Unreadable, BigInt] =
            if text.matches("-?[0-9]+") then Right(BigInt(text))
            else Left(SmtValues.Unreadable.Malformed(s"no integer: $text"))
        val tokens =
            text.replace("(", " ( ").replace(")", " ) ").split("\\s+").filter(_.nonEmpty).toList
        // A value, and the tokens after it.
        def value(tokens: List[String]): Either[SmtValues.Unreadable, (Data, List[String])] =
            tokens match
                case "(" :: "I" :: number :: ")" :: rest =>
                    integer(number).map(Data.I(_) -> rest)
                case "(" :: "B" :: ")" :: rest => Right(Data.B(ByteString.empty) -> rest)
                case "(" :: "B" :: hex :: ")" :: rest =>
                    if hex.contains('!') then
                        Left(
                          SmtValues.Unreadable.OutsideType(
                            s"a byte string of Lean's has a character that is no byte: $hex"
                          )
                        )
                    else Right(Data.B(ByteString.fromHex(hex)) -> rest)
                case "(" :: "C" :: tag :: rest =>
                    integer(tag).flatMap(index =>
                        items(rest).map((fields, after) =>
                            Data.Constr(index, PList.from(fields)) -> after
                        )
                    )
                case "(" :: "L" :: rest =>
                    items(rest).map((elements, after) => Data.List(PList.from(elements)) -> after)
                case "(" :: "M" :: rest => entries(rest, Nil)
                case other              => malformed(s"no Data at ${other.take(4).mkString(" ")}")
        // Values up to a closing parenthesis, and the tokens after it.
        def items(tokens: List[String]): Either[SmtValues.Unreadable, (List[Data], List[String])] =
            tokens match
                case ")" :: rest => Right(Nil -> rest)
                case _ =>
                    value(tokens).flatMap { (first, rest) =>
                        items(rest).map((others, after) => (first :: others) -> after)
                    }
        def entries(
            tokens: List[String],
            found: List[(Data, Data)]
        ): Either[SmtValues.Unreadable, (Data, List[String])] = tokens match
            case ")" :: rest => Right(Data.Map(PList.from(found.reverse)) -> rest)
            case "(" :: "P" :: rest =>
                value(rest).flatMap { (key, afterKey) =>
                    value(afterKey).flatMap { (item, afterItem) =>
                        afterItem match
                            case ")" :: after => entries(after, (key, item) :: found)
                            case other =>
                                malformed(s"an entry not closed at ${other.take(4).mkString(" ")}")
                    }
                }
            case other => malformed(s"no entry at ${other.take(4).mkString(" ")}")
        value(tokens).flatMap {
            case (data, Nil) => Right(data)
            case (_, rest)   => malformed(s"text after the Data: ${rest.take(4).mkString(" ")}")
        }
    }

    /** The text that has Lean evaluate `predicates`, each of its `Data`, as one list of Booleans.
      */
    private[uplcblaster] def evaluationSource(
        predicates: List[(LeanPredicate, Data)],
        maxHeartbeats: Int
    ): String = {
        val terms = predicates.map((predicate, data) => s"${predicate.name} ${leanData(data)}")
        document(
          Vector.empty,
          s"#eval [${terms.mkString(", ")}]",
          maxHeartbeats,
          predicates.map(_._1.module).distinct.sorted
        )
    }

    private val evaluatedList = """\[((?:true|false)(?:, (?:true|false))*)\]""".r

    /** The `count` verdicts of an evaluation, from what Lean reported of [[evaluationSource]]. */
    private[uplcblaster] def evaluated(
        count: Int,
        messages: List[LeanServer.Message]
    ): Either[String, List[Boolean]] = {
        val errors = messages.exists(_.severity == LeanServer.Severity.Error)
        // Lean breaks a list wider than its line over lines: the reading is of one line.
        val read = messages.map(_.text.trim.replaceAll("""\s+""", " ")).collectFirst {
            case evaluatedList(list) => list.split(", ").toList.map(_ == "true")
        }
        read match
            case Some(verdicts) if !errors && verdicts.size == count => Right(verdicts)
            case _ =>
                Left(
                  "Lean did not evaluate the Lean predicates: " +
                      concise(messages.map(_.text).mkString("\n"))
                )
    }

    /** The Lean predicates of `goals`, each once, in the order a refutation keeps their verdicts.
      */
    private def satisfiedOf(goals: List[Lowered]): List[LeafFormula.Satisfies] =
        goals.flatMap(goal => satisfied(goal.body)).distinct

    /** What the Lean predicates of `goals` come to on `values`, the values of their binders, as
      * `evaluation` has Lean say. A statement without them asks for nothing.
      */
    private def verdictsOf(
        goals: List[Lowered],
        values: List[Constant],
        evaluation: Evaluation
    ): Either[String, Verdicts] = {
        val leaves = satisfiedOf(goals)
        val arguments = leaves.foldRight[Either[String, List[Data]]](Right(Nil)) { (leaf, rest) =>
            for
                data <- leaf.argument.dataOf(values)
                others <- rest
            yield data :: others
        }
        for
            data <- arguments
            truths <- evaluation(leaves.map(_.predicate).zip(data))
        yield leaves.zip(truths).toMap
    }

    /** How a run ended, from the word `measureRun` says it with. */
    private def ended(word: String): End = word match
        case "true"     => End.Returned(Some(true))
        case "false"    => End.Returned(Some(false))
        case "returned" => End.Returned(None)
        case "failed"   => End.Failed
        case _          => End.Running

    /** The text of a check that has Lean's machine say what the program of each test does on
      * `values`, within the most steps a search counts. The programs are those in `flats`. The
      * values are written as Lean's own: with the `renaming` they were read with undone.
      */
    private[uplcblaster] def measureSource(
        goal: Lowered,
        flats: Vector[Path],
        values: List[Constant],
        maxHeartbeats: Int,
        renaming: SmtValues.Renaming = SmtValues.Renaming.none
    ): String = {
        val counts = goal.leafBinders.zipWithIndex.map { (scope, leaf) =>
            val arguments =
                scope.map(index => s"Term.Const (${leanValue(values(index), renaming)})")
            s"#eval measureRun leaf$leaf.script [${arguments.mkString(", ")}] $maxSearchedBudget"
        }
        // The imports of the check, so that the server's header stays the one it has loaded.
        document(flats, counts.mkString("\n"), maxHeartbeats, leanImports(goal))
    }

    /** A value of a variable as a Lean constant, to give a counterexample back to Lean as the terms
      * it is made of. An encoded program would not carry every value of Lean's model: a `Data`
      * constructor with a tag of more than 64 bits is written by Scalus in a form that Lean's
      * library does not read.
      */
    private[uplcblaster] def leanValue(value: Constant): String =
        leanValue(value, SmtValues.Renaming.none)

    /** [[leanValue]] of a value read with `renaming`, as Lean's own: each renamed byte is the
      * solver's character again. A renamed byte is one that neither a value nor a constant uses, so
      * each is one character's. A character of a string renamed so was a surrogate, which no Lean
      * string has: such values are not counted ([[countable]]).
      */
    private[uplcblaster] def leanValue(value: Constant, renaming: SmtValues.Renaming): String = {
        // The solver's character of each renamed byte.
        val characters = renaming.bytes.map((character, byte) => byte -> character)
        value match
            case Constant.Integer(number) => s"Const.Integer ${leanInteger(number)}"
            case Constant.Bool(truth)     => s"Const.Bool $truth"
            case Constant.ByteString(string) =>
                s"Const.ByteString ${leanBytes(string, characters)}"
            case Constant.String(string) => s"Const.String \"${leanString(string)}\""
            case Constant.Data(tree)     => s"Const.Data ${leanData(tree, characters)}"
            case Constant.List(DefaultUni.Data, items) =>
                val values = items.map {
                    case Constant.Data(tree) => leanData(tree, characters)
                    case other =>
                        throw new IllegalArgumentException(s"a list of Data has the item $other")
                }
                s"Const.ConstDataList [${values.mkString(", ")}]"
            case Constant.List(element, items) if element == DataPair =>
                val pairs = items.map {
                    case Constant.Pair(Constant.Data(key), Constant.Data(value)) =>
                        s"(${leanData(key, characters)}, ${leanData(value, characters)})"
                    case other =>
                        throw new IllegalArgumentException(s"a list of pairs has the item $other")
                }
                s"Const.ConstPairDataList [${pairs.mkString(", ")}]"
            case other =>
                throw new IllegalArgumentException(
                  s"no variable of a statement has the value $other"
                )
    }

    /** A `Data` as a Lean term of PlutusCore's `Data`. */
    private[uplcblaster] def leanData(value: Data): String = leanData(value, Map.empty)

    /** [[leanData]] of a value whose renamed bytes are the solver's `characters`, as Lean's own
      * ([[leanValue]]).
      */
    private def leanData(value: Data, characters: Map[Int, Int]): String = {
        def of(data: Data): String = data match
            case Data.Constr(tag, fields) =>
                s"(Data.Constr ${leanInteger(tag)} [${fields.toScalaList.map(of).mkString(", ")}])"
            case Data.Map(entries) =>
                val pairs = entries.toScalaList.map((key, item) => s"(${of(key)}, ${of(item)})")
                s"(Data.Map [${pairs.mkString(", ")}])"
            case Data.List(items) => s"(Data.List [${items.toScalaList.map(of).mkString(", ")}])"
            case Data.I(number)   => s"(Data.I ${leanInteger(number)})"
            case Data.B(string)   => s"(Data.B ${leanBytes(string, characters)})"
        of(value)
    }

    private def leanInteger(value: BigInt): String =
        if value < 0 then s"($value)" else value.toString

    /** One character for a byte, as Lean's library holds a byte string, but for a byte the replay
      * read a character of the solver's as, which `characters` gives, and which is that character
      * again. Lean reads `\xHH` as the character of that code, and `\uHHHH` too; what it prints,
      * `\u{HH}`, it does not read.
      */
    private def leanBytes(value: ByteString, characters: Map[Int, Int]): String = {
        value.bytes
            .map { byte =>
                characters.get(byte & 0xff) match
                    case Some(character) if character <= 0xffff => SmtValues.leanEscape(character)
                    case Some(character)                        => Character.toString(character)
                    case None                                   => SmtValues.leanEscape(byte & 0xff)
            }
            .mkString("(ByteString.mk \"", "", "\")")
    }

    /** Whether values read with `renaming` can be written as Lean's own ([[leanValue]]): a string's
      * renamed character was a surrogate, which no Lean string has, and so may a byte string's be.
      */
    private def countable(renaming: SmtValues.Renaming): Boolean =
        renaming.text.isEmpty && !renaming.bytes.keys.exists(SmtValues.isSurrogate)

    /** The truth of a formula as Lean reads it under a budget (`renderFormula`), on the runs of its
      * leaves on one assignment. A program that has not ended within the budget counts against what
      * the formula claims of it, and for what the formula assumes.
      */
    private[uplcblaster] def holdsWithin(
        formula: LeafFormula,
        runs: Vector[Run],
        budget: Int,
        positive: Boolean,
        verdicts: Verdicts
    ): Boolean = {
        def end(leaf: Int): End = if runs(leaf).steps <= budget then runs(leaf).end else End.Running
        def within(inner: LeafFormula, positive: Boolean): Boolean =
            holdsWithin(inner, runs, budget, positive, verdicts)
        formula match
            case LeafFormula.Test(leaf) =>
                if positive then end(leaf) == End.Returned(Some(true))
                else end(leaf) != End.Returned(Some(false)) && end(leaf) != End.Failed
            case LeafFormula.Denotes(leaf) =>
                if positive then end(leaf).isInstanceOf[End.Returned] else end(leaf) != End.Failed
            case LeafFormula.And(left, right) => within(left, positive) && within(right, positive)
            case LeafFormula.Or(left, right)  => within(left, positive) || within(right, positive)
            case LeafFormula.Not(inner)       => !within(inner, !positive)
            case LeafFormula.Implies(premise, conclusion) =>
                !within(premise, !positive) || within(conclusion, positive)
            // One assignment, as in `holds`: a quantifier here ranges over all values.
            case LeafFormula.Forall(_, body) => within(body, positive)
            case LeafFormula.Exists(_, body) => within(body, positive)
            // No budget cuts a Lean predicate: it is what Lean evaluated it to.
            case leaf: LeafFormula.Satisfies =>
                verdicts.getOrElse(
                  leaf,
                  throw new IllegalStateException(
                    s"no verdict of the Lean predicate ${leaf.predicate.name}"
                  )
                )
    }

    /** The least budget above `above` at which the formula holds on `runs`, read as Lean reads it
      * under a budget. Its truth changes only where a program ends.
      */
    private[uplcblaster] def needed(
        formula: LeafFormula,
        runs: Vector[Run],
        above: Int,
        verdicts: Verdicts
    ): Option[Int] = {
        val ends = runs.collect {
            case Run(steps, end) if end != End.Running && steps > above => steps
        }
        ends.distinct.sorted.find(holdsWithin(formula, runs, _, positive = true, verdicts))
    }

    private val symbolicRun = """#prep_uplc_run prepared(\d+) .*""".r

    /** Where a check of `tests` programs was when its time passed, for the reason of an
      * inconclusive result.
      *
      * A check runs each test's program symbolically for the budget. Then Blaster simplifies the
      * statement, starts the solver, translates the statement for it and asks it. So what a check
      * was at tells what to do about it: a symbolic run that goes on follows a program through a
      * loop, and wants a smaller budget or a fixed shape of what is looped over.
      */
    private[uplcblaster] def unfinished(
        tests: Int,
        budget: Int,
        progress: LeanServer.Progress
    ): String = {
        import LeanServer.{Reached, Started}
        def seconds(time: FiniteDuration): String = s"${time.toSeconds} s"
        // What a check starts besides Lean's own processes, its worker and `lake`, is the solver.
        def solver: Option[Started] = progress.started.find { started =>
            !started.name.startsWith("lean") && !started.name.startsWith("lake")
        }
        progress.reached match
            case Reached.NotStarted => "the check had not started: its server was at another check"
            case Reached.Unreported => "Lean had not said how far the check had come"
            case Reached.End =>
                "Lean had run every command of the check, and had not finished checking what " +
                    "they define"
            case Reached.Command(line) =>
                line.trim match
                    case symbolicRun(test) =>
                        s"after ${seconds(progress.spent)} it was still running the program of " +
                            s"test ${test.toInt + 1} of $tests symbolically, for $budget steps, " +
                            "and had not come to the solver. A budget closer to the steps of " +
                            "the runs the statement is about may do"
                    case command if command.startsWith("#blaster") =>
                        solver match
                            case None =>
                                "Blaster had been simplifying the statement for " +
                                    s"${seconds(progress.spent)}, and had not started the solver"
                            // The solver waits while Blaster translates the statement for it.
                            case Some(Started(_, running, Some(working))) =>
                                s"Blaster had started the solver ${seconds(running)} before, " +
                                    s"and the solver had worked for ${seconds(working)} of them"
                            case Some(Started(_, running, None)) =>
                                s"Blaster had started the solver ${seconds(running)} before"
                    case command if command.startsWith("example") =>
                        s"Lean had been evaluating the statement for ${seconds(progress.spent)}"
                    case _ => "it was still loading the libraries and the programs"
    }

    /** The result that what Lean reported stands for: `output` is its messages, in the order of
      * their commands, and `errors` says whether one of them is an error.
      */
    private[uplcblaster] def verdict(
        goal: Lowered,
        budget: Int,
        errors: Boolean,
        output: String
    ): ExecutionResult = probed(goal, budget, errors, output, Evaluation.none).toResult

    /** [[verdict]], with what the check came to. */
    private[uplcblaster] def probed(
        goal: Lowered,
        budget: Int,
        errors: Boolean,
        output: String,
        evaluation: Evaluation
    ): Probe = {
        val closed = goal.binders.isEmpty
        val artifact = Artifact(
          goal.programHashes,
          budget,
          output.trim,
          Nil,
          "",
          if closed then ProofKind.LeanNative else ProofKind.Blaster,
          kept = false
        )
        // Lean gives a command up at its own limit of work, `maxHeartbeats`, and says so. The
        // statement is then not decided, as when the time limit passes: nothing went wrong.
        def failure: ExecutionResult =
            if errors && output.contains("(deterministic) timeout") then
                VerificationResult.Inconclusive(
                  s"Lean gave up at its own limit: ${concise(output)}"
                )
            else if errors then
                VerificationResult.Failed(s"Lean reported an error: ${concise(output)}")
            else VerificationResult.Failed(s"Lean reported no verdict: ${concise(output)}")
        def proved: ExecutionResult =
            if goal.within.isDefined then
                VerificationResult.ProvenWithin(Proof(artifact), withinBound(budget))
            else VerificationResult.Proven(Proof(artifact))
        if closed then
            if !errors then Probe.Decided(proved)
            else if output.contains("`native_decide` evaluated that the proposition") then
                replay(goal, artifact, evaluation)
            else Probe.Decided(failure)
        // Lean's server goes on after a command fails, so Blaster can call a goal valid in a
        // document with an error, such as a definition the goal uses that did not elaborate. Only
        // a document without errors proves the goal.
        else if !errors && output.contains("✅ Valid") then Probe.Decided(proved)
        else if output.contains("❌ Falsified") then
            if goal.hasExistential then
                Probe.Unreplayed(
                  "UPLC Blaster falsified a statement that asks for a witness, with an exists, " +
                      "or with a forAll under a negation or in a premise, but did not provide " +
                      "a finite certificate that the Scalus CEK can replay to establish that no " +
                      "witness exists"
                )
            else replay(goal, artifact, evaluation)
        else if output.contains("⚠️ Undetermined") then
            Probe.Decided(VerificationResult.Inconclusive("UPLC Blaster was undetermined"))
        else Probe.Decided(failure)
    }

    /** The inputs a proof within `budget` steps holds on ([[Budget.Within]]). */
    private[uplcblaster] def withinBound(budget: Int): String =
        s"every input on which each test's program ends within $budget steps of Lean's machine"

    /** What a predicate did on concrete arguments, on the Scalus CEK. */
    private enum Outcome {
        case Returned(value: Term)
        case Failed
        case Exhausted
    }

    /** Replays Lean's counterexample on the Scalus CEK, without Lean's step budget (§5.2).
      *
      * A falsification under the budget may be spurious: a strong reading of a test is false when
      * the predicate needs more steps. Only a counterexample under which the statement is false
      * without the budget is a refutation.
      */
    private def replay(goal: Lowered, artifact: Artifact, evaluation: Evaluation): Probe =
        counterexample(goal, artifact.output, evaluation) match
            case Left(SmtValues.Unreadable.Malformed(error)) =>
                Probe.Decided(
                  VerificationResult.Failed(s"cannot read Lean's counterexample: $error")
                )
            // Lean's model has more values than the variable's type, as a byte string of the
            // solver's characters, and this one is no value at all: it refutes nothing, and is
            // nothing to count on either.
            case Left(SmtValues.Unreadable.OutsideType(error)) =>
                Probe.Unreplayed(
                  s"Lean's counterexample is no value of its variable's type: $error"
                )
            // A value of a Lean type that Lean did not encode: the counterexample is not read, and
            // another budget would not read it either.
            case Left(SmtValues.Unreadable.NotEncoded(error)) =>
                Probe.Decided(
                  VerificationResult.Inconclusive(s"Lean's counterexample is not read: $error")
                )
            // A value of Lean's variable that may be none of its type's, as a map whose keys' order
            // is not checked, is replayed as any: the CEK says whether the budget is at fault.
            case Right(ReadValues(values, renaming, outside, repaired)) =>
                replayValues(goal, artifact, values, renaming, outside, evaluation, repaired)

    /** Replays `values` on the Scalus CEK. They were read from Lean's counterexample with
      * `renaming` for the characters that are none of their type. Where a value may be no value of
      * its variable's type, `outside` says why: the tactic cannot tell, as of a map whose keys'
      * order it does not check, or it is none. Such values refute nothing, but Lean's variable
      * ranges over them: where the statement holds there, the budget is at fault, as of any
      * spurious counterexample, and where it is false there, no budget proves the statement.
      *
      * The statement's Lean predicates no program runs: `evaluation` has Lean evaluate them on the
      * values, and where it cannot, the counterexample decides nothing.
      */
    private def replayValues(
        goal: Lowered,
        artifact: Artifact,
        values: List[Constant],
        renaming: SmtValues.Renaming,
        outside: Option[String],
        evaluation: Evaluation,
        repaired: List[String] = Nil
    ): Probe = {
        val renamedRead =
            if renaming.isEmpty then ""
            else
                val renamed = renaming.bytes.toList.sorted.map((from, to) =>
                    f"U+$from%04X as the byte 0x$to%02x"
                ) ++ renaming.text.toList.sorted.map((from, to) => f"U+$from%04X as U+$to%04X")
                s"reading the solver's ${renamed.mkString(", ")}, which no value of the type has"
        val repairedRead =
            if repaired.isEmpty then ""
            else
                s"with the parts of ${repaired.mkString(", ")} that no value of the type has, " +
                    "which its Lean type has, replaced by values of them"
        val read = List(renamedRead, repairedRead).filter(_.nonEmpty).mkString("; ")
        val shown = goal.binders
            .zip(values)
            .map((binder, value) => s"${binder.name} = ${display(value)}")
            .mkString(", ")
        val falsification =
            if shown.isEmpty then "Lean's falsification"
            else if read.isEmpty then s"Lean's counterexample ($shown)"
            else s"Lean's counterexample ($shown, $read)"
        def outcomes(lowered: Lowered) = lowered.leaves
            .zip(lowered.leafBinders)
            .map((program, scope) => evaluate(program, scope.map(values)))
        // Of values that may be none of the type's, what the tactic could not tell.
        val untold = outside.fold("")(why =>
            s"; it is no value of its variable's type, or one the tactic cannot tell is: $why"
        )
        // The statement's Lean predicates, which no program runs, as Lean evaluates them on the
        // values. The statement as written has the rejecting form's.
        val forms = goal :: goal.unrewritten.toList
        def replayedWith(verdicts: Verdicts, kept: List[Boolean]): Probe = {
            def decided(written: Option[Boolean]): Probe = written match
                case Some(false) if outside.isDefined =>
                    Probe.Decided(
                      VerificationResult.Inconclusive(
                        s"$falsification is false on the Scalus CEK$untold. It refutes the " +
                            "statement only if it is a value of the type; Lean's variable ranges " +
                            "over it, so no budget proves it"
                      )
                    )
                case Some(false) =>
                    Probe.Decided(
                      VerificationResult.Refuted(
                        Proof(
                          // A kept refutation says how its values were read when they were found.
                          artifact.copy(
                            counterexample = goal.binders.map(_.name).zip(values),
                            read = if read.isEmpty then artifact.read else read,
                            verdicts = kept
                          )
                        )
                      )
                    )
                // Renamed values are not those Lean ran: Lean's machine counts its own, with the
                // renaming undone, where they can be written. A surrogate cannot, and the search
                // goes on as for a falsification without values.
                // What else makes it spurious, as an opaque builtin, is said too.
                case Some(true) if !countable(renaming) || repaired.nonEmpty =>
                    Probe.Unreplayed(
                      s"$falsification is spurious: the statement holds there on the Scalus CEK" +
                          s"$untold, and values that are not Lean's say nothing of the budget" +
                          unknownTo(goal)
                    )
                case Some(true) =>
                    Probe.Spurious(
                      values,
                      renaming,
                      s"$falsification is spurious: the statement holds there on the Scalus " +
                          s"CEK$untold",
                      verdicts
                    )
                case None =>
                    Probe.Decided(
                      VerificationResult.Inconclusive(
                        s"replaying $falsification exhausted the replay budget"
                      )
                    )

            // The statement as written decides. Where the rejecting form rewrote it, Lean's reading
            // can be false where the statement holds: where a claim fails, and its premise does not
            // hold.
            val written = goal.unrewritten.getOrElse(goal)
            val writtenOutcomes = outcomes(written)
            val asWritten = holds(written.body, writtenOutcomes, verdicts)
            trace(
              written,
              s"replayed $falsification: ${ran(writtenOutcomes)}; it holds: $asWritten"
            )
            // Lean's reading, of the rejecting form: only where the statement as written holds is
            // it more than the statement's.
            def rewritten: Option[Boolean] = {
                val rewrittenOutcomes = outcomes(goal)
                val reading = holds(goal.body, rewrittenOutcomes, verdicts)
                trace(goal, s"replayed: ${ran(rewrittenOutcomes)}; it holds: $reading")
                reading
            }
            if goal.unrewritten.isDefined && asWritten.contains(true) && rewritten.contains(false)
            then
                Probe.ClaimFails(
                  s"$falsification: a claim does not return there, where the function it is " +
                      "claimed of does not succeed either, so the statement holds there. It is " +
                      "checked in the rejecting form, `if claim then error else function`, which " +
                      "fails wherever the claim fails: a claim that returns false where it does " +
                      "not hold makes it true of every value"
                )
            else decided(asWritten)
        }

        verdictsOf(forms, values, evaluation) match
            case Left(reason) =>
                Probe.Decided(
                  VerificationResult.Inconclusive(s"$falsification is not replayed: $reason")
                )
            case Right(verdicts) =>
                replayedWith(verdicts, satisfiedOf(forms).map(verdicts))
    }

    /** Whether `prop` holds on `values`, the values of its variables in the order it quantifies
      * over them, read with `==>:` for each `==>?:`: run on the Scalus CEK, as a replay runs a
      * counterexample. None where a program did not end within the replay budget.
      *
      * Stated with `==>?:`, a claim that fails says nothing, so a claim that failed wherever the
      * function returns would be proved of every value. Read with `==>:`, the statement holds on a
      * value the function accepts only where the claim returns `true` there: a sample the function
      * accepts shows that its claims are not vacuous.
      */
    private[verify] def holdsAsImplicationOn(
        prop: Prop,
        functions: FunctionTable,
        values: List[Constant]
    ): Either[String, Option[Boolean]] = {
        def implications(prop: Prop): Prop = prop match
            case Prop.Rejects(premise, claim) =>
                Prop.Implies(implications(premise), implications(claim))
            case Prop.Implies(a, b)             => Prop.Implies(implications(a), implications(b))
            case Prop.And(a, b)                 => Prop.And(implications(a), implications(b))
            case Prop.Or(a, b)                  => Prop.Or(implications(a), implications(b))
            case Prop.Iff(a, b)                 => Prop.Iff(implications(a), implications(b))
            case Prop.Not(a)                    => Prop.Not(implications(a))
            case Prop.Forall(ident, b)          => Prop.Forall(ident, implications(b))
            case Prop.Exists(ident, witness, b) => Prop.Exists(ident, witness, implications(b))
            case Prop.Call(fn, arg, result, total, body) =>
                Prop.Call(fn, arg, result, total, implications(body))
            case leaf => leaf
        lower(implications(prop), functions, MappingPlan.Fixed.none, rejecting = false).flatMap {
            lowered =>
                if lowered.binders.size != values.size then
                    Left(
                      s"the statement has ${lowered.binders.size} variables, and ${values.size} values were given"
                    )
                else if satisfied(lowered.body).nonEmpty then
                    Left(
                      "the statement has Lean predicates, as isValid, which only Lean evaluates, " +
                          "and not the Scalus CEK"
                    )
                else
                    val outcomes = lowered.leaves
                        .zip(lowered.leafBinders)
                        .map((program, scope) => evaluate(program, scope.map(values)))
                    Right(holds(lowered.body, outcomes))
        }
    }

    /** Whether `goal`, as written, holds on `values`, the values of its variables by name: run on
      * the Scalus CEK, as a replay runs a counterexample, with a claim of `==>?:` that fails saying
      * nothing. None where a program did not end within the replay budget. For the replay of a
      * counterexample of another statement over the same variables and more, as one with its walks
      * as unknowns ([[CallsAsUnknowns]]).
      */
    private[uplcblaster] def holdsAsWrittenOn(
        goal: Lowered,
        values: Map[String, Constant]
    ): Either[String, Option[Boolean]] = {
        val written = goal.unrewritten.getOrElse(goal)
        val missing = written.binders.map(_.name).filterNot(values.contains)
        if missing.nonEmpty then
            Left(s"the counterexample has no value of ${missing.mkString(", ")}")
        else if satisfied(written.body).nonEmpty then
            Left(
              "the statement has Lean predicates, as isValid, which only Lean evaluates, and not " +
                  "the Scalus CEK"
            )
        else
            val ordered = written.binders.map(binder => values(binder.name)).toVector
            val outcomes = written.leaves
                .zip(written.leafBinders)
                .map((program, scope) => evaluate(program, scope.map(ordered)))
            Right(holds(written.body, outcomes))
    }

    /** What the quantifier asks of the values of a list or a map variable: the Lean premise on the
      * variable, none where it says nothing, and whether it holds of exactly the type's values.
      */
    private final case class Restriction(
        premise: Option[String],
        exact: Boolean,
        uses: Option[DataEncoding]
    )

    /** The encoding of a variable of type `tp` that has more values than its type
      * ([[Variable.isLarger]]): a builtin list of items, a builtin list of pairs or a `Data.Map`,
      * which is the type's `Data` encoding, or the `Data` of a value of a node mapped as `Data` or
      * of a [[Props.forAllDataLimited]] variable.
      */
    private def variableEncoding(tp: SIRType): DataEncoding =
        DataEncoding.of(DataEncoding.valueType(tp))

    /** The restriction of a variable of `kind` and type `tp` to its type's values: of the items of
      * a list or a map, or of the `Data` of a node mapped as `Data` or of a
      * [[Props.forAllDataLimited]] variable.
      */
    private def variableRestriction(kind: Variable, tp: SIRType): Restriction = {
        val fresh = Iterator.from(0)
        def of(encoding: DataEncoding, premise: String) =
            Restriction(Some(premise), encoding.exact, Some(encoding))
        variableEncoding(tp) match
            case encoding if kind == Variable.EncodedData =>
                if encoding.isAnything then Restriction(None, exact = true, None)
                else of(encoding, encoding.leanPredicate(fresh))
            case DataEncoding.Items(items) if items.isAnything =>
                Restriction(None, exact = true, None)
            case DataEncoding.Entries(keys, values, DataEncoding.KeyOrder.Any)
                if keys.isAnything && values.isAnything =>
                Restriction(None, exact = true, None)
            case encoding @ DataEncoding.Items(items) =>
                of(encoding, DataEncoding.leanItems(items))
            case encoding @ DataEncoding.Entries(keys, values, order) =>
                of(encoding, DataEncoding.leanEntries(keys, values, order, fresh))
            // A list or a map whose type contains itself through it, as the children of a tree:
            // the predicate of its type, of the `Data` that the list or the map is.
            case encoding @ DataEncoding.Recursive(_, _) =>
                val wrap = if kind == Variable.DataList then "Data.List" else "Data.Map"
                of(encoding, s"(fun xs => ${encoding.leanPredicate(fresh)} ($wrap xs))")
            case other => Restriction(None, other.exact, None)
    }

    /** Why `value`, Lean's value for a variable of type `tp`, is no value of the type, or `None`
      * where it is one. Only a list, a map, a [[Props.forAllDataLimited]] variable or a node mapped
      * as `Data` has values its type does not have ([[Variable.isLarger]]): its items, or itself,
      * are any `Data`, unless the quantifier's predicate is exact. A value that cannot be checked
      * here counts as none of the type's, so that a refutation never rests on it.
      */
    private[uplcblaster] def outsideType(value: Constant, tp: SIRType): Option[String] =
        outsideEncoding(value, tp).orElse(outsideLimits(value, tp))

    /** Why `value` is outside the limits of a variable of type `tp` with limits
      * ([[Props.forAllDataLimited]]), or none where it is within them, or the variable has none. A
      * guard may check less than the limits say, so a value it lets through is checked here.
      */
    private def outsideLimits(value: Constant, tp: SIRType): Option[String] = {
        val limits = DataEncoding.limits(tp)
        value match
            case Constant.Data(data) if limits.all.nonEmpty =>
                limits
                    .outside(data, DataEncoding.valueType(tp))
                    .map(reason => s"it is outside the variable's limits: $reason")
            case _ => None
    }

    private def outsideEncoding(value: Constant, tp: SIRType): Option[String] =
        variableOf(tp).filter(_.isLarger).flatMap { kind =>
            (variableEncoding(tp), value) match
                case (DataEncoding.Items(items), Constant.List(_, values)) =>
                    values.iterator.zipWithIndex
                        .flatMap {
                            case (Constant.Data(item), index) =>
                                items.outside(item).map(reason => s"item $index: $reason")
                            case (other, index) => Some(s"item $index is $other, no Data")
                        }
                        .nextOption()
                case (DataEncoding.Entries(keys, values, order), Constant.List(_, items)) =>
                    val pairs = items.collect {
                        case Constant.Pair(Constant.Data(key), Constant.Data(value)) => key -> value
                    }
                    if pairs.size != items.size then Some(s"$value is no list of pairs of Data")
                    else DataEncoding.entriesOutside(keys, values, order, pairs)
                // A list or a map whose type contains itself through it: of the `Data` it is.
                case (recursive @ DataEncoding.Recursive(_, _), Constant.List(_, items)) =>
                    val data = items.collect { case Constant.Data(item) => item }
                    val pairs = items.collect {
                        case Constant.Pair(Constant.Data(key), Constant.Data(value)) => key -> value
                    }
                    if kind == Variable.DataList && data.size == items.size then
                        recursive.outside(Data.List(PList.from(data)))
                    else if kind != Variable.DataList && pairs.size == items.size then
                        recursive.outside(Data.Map(PList.from(pairs)))
                    else Some(s"$value is no list of Data or of pairs of Data")
                case (encoding, Constant.Data(data)) => encoding.outside(data)
                case (encoding, other)               => Some(s"$other is no value of a ${tp.show}")
        }

    /** The value of a variable of a builtin list of `Data`. */
    private def dataList(items: List[Data]): Constant =
        Constant.List(DefaultUni.Data, items.map(Constant.Data(_)))

    /** The type of a pair of `Data`, the items of a builtin list of pairs. */
    private val DataPair: DefaultUni = DefaultUni.Pair(DefaultUni.Data, DefaultUni.Data)

    /** The value of a variable of a builtin list of pairs of `Data`. */
    private def pairList(pairs: List[(Data, Data)]): Constant = {
        Constant.List(
          DataPair,
          pairs.map((key, value) => Constant.Pair(Constant.Data(key), Constant.Data(value)))
        )
    }

    private val counterexampleLine = """-\s+x(\d+):\s+(.+?)\s*$""".r.unanchored

    /** A counterexample as it is read: its values, in binder order; the renaming of the characters
      * that are none of their type ([[renaming]]); and, where a value is no value of its variable's
      * type though Lean's variable ranges over it, why.
      */
    private final case class ReadValues(
        values: List[Constant],
        renaming: SmtValues.Renaming,
        outside: Option[String],
        /** The variables of a Lean type whose values were repaired: the parts of Lean's value that
          * no value of the Scala type has, as a script context of CardanoLedgerApi's keeps as any
          * `Data`, replaced by examples of them ([[DataEncoding.repaired]]).
          */
        repaired: List[String] = Nil
    )

    /** The values of Blaster's counterexample to `goal` ([[ReadValues]]), or why they cannot be
      * read. A binder the model leaves unconstrained, which Blaster omits or Z3 names instead of
      * valuing, takes `0`, `false` or `I 0`; the replay checks the completed assignment.
      *
      * A value can span several lines: a `Data` value is printed as a term over the lines after
      * `- xN:`, up to the one that closes its parentheses. They are not all indented: Z3 starts a
      * nested `let` of a large value on a new line.
      */
    private def counterexample(
        goal: Lowered,
        output: String,
        evaluation: Evaluation
    ): Either[SmtValues.Unreadable, ReadValues] = {
        val binders = goal.binders
        val repairs = ArrayBuffer.empty[String]
        // The values found so far; the last one goes on while its term is not whole.
        val found = output.linesIterator.foldLeft(List.empty[(Int, String)]) { (found, line) =>
            line match
                case counterexampleLine(index, value) => (index.toInt -> value) :: found
                case _ =>
                    found match
                        case (index, value) :: earlier if !SmtValues.complete(value) =>
                            (index -> s"$value ${line.trim}") :: earlier
                        case _ => found
        }
        val reported = found.toMap
        // A value that is no term is reported as such when it is read. The programs' constants
        // are walked only where a character is to be renamed, which is seldom.
        val inValues = reported.values
            .flatMap(SmtValues.characters(_).toOption)
            .foldLeft(SmtValues.Characters.none)(_ ++ _)
        val renamed =
            if inValues.bytes.exists(_ > 255) || inValues.text.exists(SmtValues.isSurrogate) then
                renaming(inValues ++ constantCharacters(goal))
            else SmtValues.Renaming.none
        val read = binders.zipWithIndex
            .foldRight[Either[SmtValues.Unreadable, List[(Constant, Option[String])]]](Right(Nil)) {
                case ((binder, index), rest) =>
                    val text = reported.get(index)
                    // A value of a Lean type is a term of Lean's, which Lean encodes as its type's
                    // encoder does: a value Lean leaves out is any, and one of the type is taken.
                    def ofLeanType(
                        binding: LeanTypeBinding
                    ): Either[SmtValues.Unreadable, Constant] =
                        text match
                            case None =>
                                Right(
                                  Constant.Data(
                                    variableEncoding(binder.tp).example.getOrElse(Data.I(0))
                                  )
                                )
                            // A part of Lean's value that no value of the Scala type has is
                            // repaired: the replay is of a value of the type, or refutes nothing.
                            case Some(term) =>
                                SmtValues
                                    .leanTerm(term, renamed)
                                    // The solver's term of a Lean type is of that type's
                                    // sorts, which the reader knows some of: one it does not
                                    // read is a value it does not encode, not a malformed one.
                                    .left
                                    .map {
                                        case SmtValues.Unreadable.Malformed(reason) =>
                                            SmtValues.Unreadable.NotEncoded(
                                              s"the solver's term is not read: $reason"
                                            )
                                        case other => other
                                    }
                                    .flatMap(evaluation.encode(binding, _))
                                    .map { data =>
                                        if outsideType(Constant.Data(data), binder.tp).isEmpty then
                                            data
                                        else
                                            variableEncoding(binder.tp).repaired(data) match
                                                case Some(fixed)
                                                    if outsideType(
                                                      Constant.Data(fixed),
                                                      binder.tp
                                                    ).isEmpty =>
                                                    repairs += binder.name
                                                    fixed
                                                case _ => data
                                    }
                                    .map(Constant.Data(_))
                    def untyped: Either[SmtValues.Unreadable, Constant] =
                        variableOf(binder.tp) match
                            case Some(Variable.Integer) =>
                                text.fold(Right(BigInt(0)))(SmtValues.integer)
                                    .map(Constant.Integer(_))
                            case Some(Variable.Boolean) =>
                                text.fold(Right(false))(SmtValues.boolean).map(Constant.Bool(_))
                            case Some(Variable.ByteString) =>
                                text.fold(Right(ByteString.empty))(SmtValues.bytes(_, renamed))
                                    .map(Constant.ByteString(_))
                            case Some(Variable.String) =>
                                text.fold(Right(""))(SmtValues.string(_, renamed))
                                    .map(Constant.String(_))
                            case Some(Variable.WholeData) =>
                                text.fold(Right(Data.I(0)))(SmtValues.data(_, renamed))
                                    .map(Constant.Data(_))
                            // A value Lean leaves out is any value, and one of the type is taken.
                            case Some(Variable.EncodedData) =>
                                val example = variableEncoding(binder.tp).example
                                text.fold(Right(example.getOrElse(Data.I(0))))(
                                  SmtValues.data(_, renamed)
                                ).map(Constant.Data(_))
                            case Some(Variable.DataList) =>
                                text.fold(Right(Nil))(SmtValues.dataList(_, renamed)).map(dataList)
                            case Some(Variable.PairList) =>
                                text.fold(Right(Nil))(SmtValues.dataPairs(_, renamed)).map(pairList)
                            case Some(Variable.DataMap) =>
                                text.fold(Right(Nil))(SmtValues.dataPairs(_, renamed))
                                    .map(pairs => Constant.Data(Data.Map(PList.from(pairs))))
                            // Blaster has no statement that uses a function ([[FunctionVariables]]).
                            case Some(Variable.Function) =>
                                Left(
                                  SmtValues.Unreadable.NotEncoded(
                                    "a function has no value the solver gives"
                                  )
                                )
                            case None =>
                                Left(
                                  SmtValues.Unreadable.Malformed(
                                    s"a ${binder.tp.show} binder has no counterexample value"
                                  )
                                )
                    val value: Either[SmtValues.Unreadable, Constant] = goal.typedAt(index) match
                        case Some(binding) => ofLeanType(binding)
                        case None          => untyped
                    // A list's or a map's items are any `Data` to Lean, and need not be the type's:
                    // a value that is not is read all the same, with why, as Lean ran it.
                    val typed = value.map(v =>
                        v -> Option
                            .unless(goal.unrestricted(index))(outsideType(v, binder.tp))
                            .flatten
                            .map(reason => s"${binder.name}: $reason")
                    )
                    // The variable the value is of, in the reason.
                    val named = typed.left.map {
                        case SmtValues.Unreadable.Malformed(reason) =>
                            SmtValues.Unreadable.Malformed(s"${binder.name}: $reason")
                        case SmtValues.Unreadable.OutsideType(reason) =>
                            SmtValues.Unreadable.OutsideType(s"${binder.name}: $reason")
                        case SmtValues.Unreadable.NotEncoded(reason) =>
                            SmtValues.Unreadable.NotEncoded(s"${binder.name}: $reason")
                    }
                    for v <- named; r <- rest yield v :: r
            }
        read.map(read =>
            ReadValues(read.map(_._1), renamed, read.flatMap(_._2).headOption, repairs.toList)
        )
    }

    /** Reads each character of a counterexample that is none of its value's type as one that is
      * used nowhere: neither in the counterexample nor in a constant of the programs (`used`).
      * Characters that are equal stay equal, and characters that differ, among the values and from
      * the constants, stay different: that is what appending and comparing for equality see.
      *
      * A character above 255 in a byte string is read as one of the highest unused bytes, in the
      * order of the characters: as the solver's character is above every byte, the byte is above
      * those in use, where they are all below it, so ordering byte strings sees the same too. A
      * byte string has 256 characters: where fewer are unused than there are to rename, none is
      * renamed, and the value stays outside its type. A surrogate in a string is read as an unused
      * character from U+E000 on; no builtin orders strings.
      *
      * The replay decides what the values refute.
      */
    private def renaming(used: SmtValues.Characters): SmtValues.Renaming = {
        val bytes = used.bytes.filter(_ > 255).toList.sorted
        val unusedBytes = (0 until 256).filterNot(used.bytes)
        val surrogates = used.text.filter(SmtValues.isSurrogate).toList.sorted
        val unusedCharacters = Iterator.range(0xe000, 0x110000).filterNot(used.text)
        SmtValues.Renaming(
          if unusedBytes.sizeIs < bytes.size then Map.empty
          else bytes.zip(unusedBytes.takeRight(bytes.size)).toMap,
          surrogates.zip(unusedCharacters.take(surrogates.size).toList).toMap
        )
    }

    /** The characters of the byte strings and strings that `goal`'s programs hold as constants. */
    private def constantCharacters(goal: Lowered): SmtValues.Characters = {
        import SmtValues.Characters
        def all(parts: Iterable[Characters]): Characters = parts.foldLeft(Characters.none)(_ ++ _)
        def bytes(value: ByteString): Characters =
            Characters(value.bytes.map(_ & 0xff).toSet, Set.empty)
        def data(value: Data): Characters = value match
            case Data.B(string)         => bytes(string)
            case Data.I(_)              => Characters.none
            case Data.Constr(_, fields) => all(fields.toScalaList.map(data))
            case Data.List(items)       => all(items.toScalaList.map(data))
            case Data.Map(entries) =>
                all(entries.toScalaList.flatMap((key, item) => List(data(key), data(item))))
        def constant(value: Constant): Characters = value match
            case Constant.ByteString(string) => bytes(string)
            case Constant.String(string) =>
                Characters(Set.empty, string.codePoints().toArray.toSet)
            case Constant.Data(tree)          => data(tree)
            case Constant.List(_, items)      => all(items.map(constant))
            case Constant.Array(_, items)     => all(items.map(constant))
            case Constant.Pair(first, second) => constant(first) ++ constant(second)
            case _                            => Characters.none
        def term(value: Term): Characters = value match
            case Term.Const(held, _)      => constant(held)
            case Term.LamAbs(_, body, _)  => term(body)
            case Term.Force(body, _)      => term(body)
            case Term.Delay(body, _)      => term(body)
            case Term.Apply(f, arg, _)    => term(f) ++ term(arg)
            case Term.Constr(_, args, _)  => all(args.map(term))
            case Term.Case(arg, cases, _) => all((arg :: cases).map(term))
            case _                        => Characters.none
        all(goal.leaves.map(program => term(program.term)))
    }

    private def display(value: Constant): String = value match
        case Constant.Integer(integer) => integer.toString
        case Constant.Bool(boolean)    => boolean.toString
        case Constant.String(string)   => quoted(string)
        case Constant.Data(data)       => data.toString
        case other                     => other.toString

    /** A string as a Scala literal, with a quote, a backslash and a control character escaped. */
    private def quoted(value: String): String = {
        val escaped = value.flatMap {
            case '\\'                         => "\\\\"
            case '"'                          => "\\\""
            case control if control.isControl => f"\\u${control.toInt}%04x"
            case other                        => other.toString
        }
        s"\"$escaped\""
    }

    private def evaluate(program: Program, values: List[Constant]): Outcome = {
        val applied = values.foldLeft(program)((applied, value) => applied $ Term.Const(value))
        // A machine error is the predicate's result here: the test failed.
        try
            Outcome.Returned(
              replayVm.evaluateDeBruijnedTerm(
                DeBruijn.deBruijnTerm(applied.term),
                RestrictingBudgetSpender(replayBudget),
                NoLogger
              )
            )
        catch
            case _: OutOfExBudgetError => Outcome.Exhausted
            case _: MachineError       => Outcome.Failed
    }

    /** The truth of a formula under the semantics of §3.3, or `None` when a predicate it depends on
      * did not finish within the replay budget.
      */
    private def holds(
        formula: LeafFormula,
        outcomes: Vector[Outcome],
        verdicts: Verdicts = Map.empty
    ): Option[Boolean] = {
        def holds(formula: LeafFormula, outcomes: Vector[Outcome]): Option[Boolean] =
            UplcBlaster.holds(formula, outcomes, verdicts)
        formula match {
            case LeafFormula.Test(leaf) =>
                outcomes(leaf) match
                    case Outcome.Returned(Term.Const(Constant.Bool(value), _)) => Some(value)
                    case Outcome.Returned(_)                                   => Some(false)
                    case Outcome.Failed                                        => Some(false)
                    case Outcome.Exhausted                                     => None
            case LeafFormula.Denotes(leaf) =>
                outcomes(leaf) match
                    case Outcome.Returned(_) => Some(true)
                    case Outcome.Failed      => Some(false)
                    case Outcome.Exhausted   => None
            case LeafFormula.And(left, right) =>
                (holds(left, outcomes), holds(right, outcomes)) match
                    case (Some(false), _) | (_, Some(false)) => Some(false)
                    case (Some(true), Some(true))            => Some(true)
                    case _                                   => None
            case LeafFormula.Or(left, right) =>
                (holds(left, outcomes), holds(right, outcomes)) match
                    case (Some(true), _) | (_, Some(true)) => Some(true)
                    case (Some(false), Some(false))        => Some(false)
                    case _                                 => None
            case LeafFormula.Not(inner) => holds(inner, outcomes).map(!_)
            case LeafFormula.Implies(premise, conclusion) =>
                holds(LeafFormula.Or(LeafFormula.Not(premise), conclusion), outcomes)
            // Replay supplies one concrete value for every binder, and evaluates the quantified
            // body at that assignment. A statement that asks for a witness never reaches replay
            // (`Lowered.hasExistential`), so every quantifier here ranges over all values: a
            // `forAll` in a positive position, an `exists` in a negative one.
            case LeafFormula.Forall(_, body) => holds(body, outcomes)
            case LeafFormula.Exists(_, body) => holds(body, outcomes)
            // What Lean evaluated it to, on the values replayed: none where it was not.
            case leaf: LeafFormula.Satisfies => verdicts.get(leaf)
        }
    }

    /** Lean's output, without the lines that report each imported program, and shortened. */
    private def concise(output: String): String = {
        val normalized = output.linesIterator
            .map(_.trim)
            .filter(line => line.nonEmpty && !line.startsWith("Successfully decoded"))
            .mkString(" ")
        if normalized.length <= 500 then normalized else normalized.take(497) + "..."
    }

    /** `value` as the text of a Lean string literal, between its quotes: a value of a variable, or
      * the path of a program. Lean reads `\xHH` and `\uHHHH` for a character by its code, and has
      * no escape for one above `0xFFFF`: such a character is written as it is. A surrogate is no
      * character: Lean would read its escape as another one.
      */
    private def leanString(value: String): String = {
        value
            .codePoints()
            .toArray
            .map {
                case '\\'                                               => "\\\\"
                case '"'                                                => "\\\""
                case printable if printable >= 0x20 && printable < 0x7f => printable.toChar.toString
                case surrogate if SmtValues.isSurrogate(surrogate) =>
                    throw new IllegalArgumentException(
                      s"the string has the surrogate U+${surrogate.toHexString}, no character"
                    )
                case basic if basic <= 0xffff => SmtValues.leanEscape(basic)
                case other                    => Character.toString(other)
            }
            .mkString
    }

    private def leanType(tp: SIRType): String =
        variable(tp).leanType

    /** The kind of Lean variable of a binder that [[expand]] left, which has one. */
    private def variable(tp: SIRType): Variable =
        variableOf(tp).getOrElse(throw new IllegalStateException(s"unexpected ${tp.show} binder"))

    /** The Lean term of the `Data` a Lean predicate is of: the variable `x<index>` of a binder, as
      * every text of a check names it, or a constant.
      */
    private def leanArgument(argument: LeanArgument): String = argument match
        case LeanArgument.Binder(index, None)          => s"x$index"
        case LeanArgument.Binder(index, Some(binding)) => binding.toData(s"x$index")
        case LeanArgument.Constant(data)               => leanData(data)

    /** `predicate` of `argument`, as Lean reads it: of a binder of a Lean type, the predicate's own
      * function of that type where it has one, else the predicate of its `Data`.
      */
    private def leanSatisfies(predicate: LeanPredicate, argument: LeanArgument): String =
        argument match
            case LeanArgument.Binder(index, Some(binding))
                if predicate.typed.contains(binding.leanType) =>
                s"(${predicate.typed(binding.leanType)} x$index = true)"
            case other => s"(${predicate.name} ${leanArgument(other)} = true)"

    /** The library's module that every check imports: the run of a program, and what it imports. */
    private val libraryRun = "ScalusProofs.Run"

    /** The library's module of runs of any number of steps, which a module of a statement proved
      * with calls as unknowns states it of ([[anyRunBody]]).
      */
    private val libraryRuns = "ScalusProofs.Runs"

    /** The library's modules that [[libraryRun]] imports itself, so a check imports them through it
      * (`ScalusProofs/Run.lean`): a workspace that builds the run builds them.
      */
    private val importedByRun = Set("ScalusProofs.Ledger")

    /** The Lean modules a check of `goal` imports besides the library's run: those of its Lean
      * predicates ([[LeafFormula.Satisfies]]) and of the Lean types of its binders
      * ([[Lowered.typed]]).
      */
    private[uplcblaster] def leanImports(goal: Lowered): List[String] =
        (satisfied(goal.body).map(_.predicate.module) ++ goal.typed.flatten.map(
          _.module
        )).distinct.sorted

    /** The Lean predicates of a formula, each once, in the order they are in it. */
    private def satisfied(formula: LeafFormula): List[LeafFormula.Satisfies] = {
        def loop(formula: LeafFormula): List[LeafFormula.Satisfies] = formula match
            case leaf: LeafFormula.Satisfies                  => List(leaf)
            case LeafFormula.And(left, right)                 => loop(left) ++ loop(right)
            case LeafFormula.Or(left, right)                  => loop(left) ++ loop(right)
            case LeafFormula.Implies(premise, conclusion)     => loop(premise) ++ loop(conclusion)
            case LeafFormula.Not(inner)                       => loop(inner)
            case LeafFormula.Forall(_, body)                  => loop(body)
            case LeafFormula.Exists(_, body)                  => loop(body)
            case _: LeafFormula.Test | _: LeafFormula.Denotes => Nil
        loop(formula).distinct
    }

    /** Another reading of the leaves of a formula than that of a check ([[renderFormula]]): the
      * Lean text of a test and of a `denotes`, by the leaf and whether its position is positive.
      */
    private trait LeafReading {
        def test(leaf: Int, positive: Boolean): String
        def denotes(leaf: Int, positive: Boolean): String
    }

    /** Renders a formula with each leaf read by its polarity (design doc §6.2).
      *
      * Each predicate runs with `ScalusProofs.Run.runFor`, where `State.Error` means that the
      * program failed and a run that exhausts the budget ends in a state that has neither halted
      * nor failed. In a positive position a test must halt within the budget with `true`. In a
      * negative position it must neither halt with `false` nor fail within the budget, so a run
      * that exhausts the budget counts as possibly `true`. `denotes` is read likewise: it halts
      * within the budget, and in a negative position it does not fail within it. Strengthening
      * positive and weakening negative occurrences gives a proposition that implies the statement.
      *
      * `state` is the Lean expression for the final state of a leaf's run. Every reading is a
      * `Bool` comparison, so Blaster can translate it and `native_decide` can evaluate it.
      */
    private def renderFormula(
        formula: LeafFormula,
        state: Int => String,
        binder: Int => String,
        guardOf: Int => Option[String],
        positive: Boolean,
        within: Boolean,
        leaves: Option[LeafReading] = None
    ): String = {
        def render(inner: LeafFormula, positive: Boolean) =
            renderFormula(inner, state, binder, guardOf, positive, within, leaves)
        // A variable whose Lean type has more values than its own is restricted to its type's by a
        // premise: `∀ x, p x = true → body`, and so an `exists`, `¬∀¬`, to `∃ x, p x ∧ body`.
        def quantified(symbol: String, binders: List[Int], body: LeafFormula): String =
            if binders.isEmpty then render(body, positive)
            else
                val inner = render(body, positive)
                val guards = binders.flatMap(guardOf)
                val guarded =
                    if guards.isEmpty then inner else s"(${guards.mkString(" ∧ ")} → $inner)"
                s"($symbol ${binders.map(binder).mkString(" ")}, $guarded)"
        formula match
            // Another reading of the leaves, as the Universal Annotation Language's, is its own.
            case LeafFormula.Test(leaf) if leaves.isDefined => leaves.get.test(leaf, positive)
            case LeafFormula.Denotes(leaf) if leaves.isDefined =>
                leaves.get.denotes(leaf, positive)
            // Within the budget ([[Budget.Within]]) a run the budget cuts, which neither halted
            // nor failed, is read in the statement's favour: as true where the statement claims
            // the test, and as false where it assumes it.
            case LeafFormula.Test(leaf) =>
                val run = state(leaf)
                if within then
                    if positive then
                        s"(fromFrameToBool $run = some true ∨ (halted $run = false ∧ failed $run = false))"
                    else s"(halted $run = true ∧ fromFrameToBool $run ≠ some false)"
                else if positive then s"(fromFrameToBool $run = some true)"
                else s"(fromFrameToBool $run ≠ some false ∧ failed $run = false)"
            case LeafFormula.Denotes(leaf) =>
                val run = state(leaf)
                if positive != within then s"(halted $run = true)"
                else s"(failed $run = false)"
            case LeafFormula.And(left, right) =>
                s"(${render(left, positive)} ∧ ${render(right, positive)})"
            case LeafFormula.Or(left, right) =>
                s"(${render(left, positive)} ∨ ${render(right, positive)})"
            case LeafFormula.Not(inner) => s"(¬ ${render(inner, !positive)})"
            case LeafFormula.Implies(premise, conclusion) =>
                s"(${render(premise, !positive)} → ${render(conclusion, positive)})"
            case LeafFormula.Forall(binders, body)          => quantified("∀", binders, body)
            case LeafFormula.Satisfies(predicate, argument) => leanSatisfies(predicate, argument)
            // Blaster accepts Exists directly, but the equivalent ¬∀¬ form keeps generated
            // quantifiers uniform and lets the ordinary universal path handle their binders.
            case LeafFormula.Exists(binders, body) =>
                render(
                  LeafFormula.Not(LeafFormula.Forall(binders, LeafFormula.Not(body))),
                  positive
                )
    }

    /** The Lean check of a lowered statement. A statement with quantified variables is proved by
      * Blaster over `#prep_uplc_run`. A closed statement has nothing to search for: its predicates
      * run on the computable `runProgramFor`, and `native_decide` evaluates the proposition.
      */
    private def renderCheck(
        goal: Lowered,
        flats: Vector[Path],
        budget: Int,
        maxHeartbeats: Int
    ): String = document(flats, checkBody(goal, budget), maxHeartbeats, leanImports(goal))

    /** The commands of a check after its programs: the symbolic runs and the statement, or the
      * closed statement.
      */
    private def checkBody(goal: Lowered, budget: Int): String =
        body(
          goal,
          budget,
          closed = formula => s"example : $formula := by native_decide",
          quantified = formula => s"#blaster (gen-cex: 1) [$formula]"
        )

    /** The commands of a Lean text about a lowered statement, after its programs: the definitions
      * its variables' types need, the symbolic runs of its programs, and what `closed` makes of the
      * proposition of a statement without variables, or `quantified` of one with them.
      */
    private def body(
        goal: Lowered,
        budget: Int,
        closed: String => String,
        quantified: String => String,
        prefix: String = ""
    ): String = {
        val check =
            if goal.binders.isEmpty then
                val state = (leaf: Int) => s"(runProgramFor ${prefix}leaf$leaf.script [] $budget)"
                closed(
                  renderFormula(
                    goal.body,
                    state,
                    _ => "",
                    _ => None,
                    positive = true,
                    goal.within.isDefined
                  )
                )
            else
                val variables = leanVariables(goal)
                val prepared = goal.leaves.indices.map(index =>
                    s"#prep_uplc_run ${prefix}prepared$index ${prefix}leaf$index arguments$index $budget"
                )
                val state = (leaf: Int) =>
                    s"(${prefix}prepared$leaf${variables.applied(goal, leaf)})"
                val formula =
                    renderFormula(
                      goal.body,
                      state,
                      variables.declarations,
                      variables.premises,
                      positive = true,
                      goal.within.isDefined
                    )
                s"""${variables.arguments.mkString("\n")}
                   |
                   |${prepared.mkString("\n")}
                   |
                   |${quantified(formula)}""".stripMargin
        withTypeDefinitions(goal, check)
    }

    /** The variables of a lowered statement as Lean has them: the name of each, `x<n>`, its
      * declaration, the premise that restricts it to its type's values, where it has one, and the
      * definition of what each program is given, `arguments<n>`, over the variables in its scope. A
      * variable of a Lean type is one of it, whose `Data` the programs are given.
      */
    private final case class LeanVariables(
        names: List[String],
        declarations: List[String],
        premises: Vector[Option[String]],
        arguments: Vector[String]
    ) {

        /** The variables `leaf` is given, as the arguments of a Lean function: ` x0 x2`. */
        def applied(goal: Lowered, leaf: Int): String =
            goal.leafBinders(leaf).map(index => " " + names(index)).mkString
    }

    private def leanVariables(goal: Lowered): LeanVariables = {
        val names = goal.binders.indices.map(index => s"x$index").toList
        val declarations =
            goal.binders.zip(names).zipWithIndex.map { case ((binder, name), index) =>
                val tp = goal.typedAt(index).fold(leanType(binder.tp))(_.leanType)
                s"($name : $tp)"
            }
        val premises = names.indices.toVector.map(index =>
            goal.predicates.lift(index).flatten.map(p => s"($p ${names(index)} = true)")
        )
        val arguments = goal.leafBinders.zipWithIndex.map { (scope, leaf) =>
            val parameters = scope.map(declarations)
            val terms = scope.map { index =>
                val binder = goal.binders(index)
                goal.typedAt(index) match
                    case Some(binding) =>
                        s"Term.Const (Const.Data ${binding.toData(names(index))})"
                    case None => variable(binder.tp).argument(names(index))
            }
            ((s"def arguments$leaf" +: parameters) :+
                s": List Term := [${terms.mkString(", ")}]").mkString(" ")
        }
        LeanVariables(names, declarations, premises, arguments)
    }

    /** `commands` after the definitions they use where a variable is restricted to its type's
      * values, and the recursive ones: the walks of their lists and maps, and the blocks of the
      * types among them that contain themselves. A text without such a variable has none of them.
      */
    private def withTypeDefinitions(goal: Lowered, commands: String): String =
        if goal.predicates.exists(_.isDefined) then
            (List(DataEncoding.leanDefinitions) ++ goal.recursions :+ commands).mkString("\n\n")
        else commands

    /** What the result of a check of `goal` rests on (docs/design/verification-overview.md §5.6):
      * the text of the check, without its budget, its limit of Lean's work and the places of its
      * programs, each program, and Lean's side as `workspace` has it.
      *
      * The budget is not part of it: a proof at any budget holds without the budget, and a
      * refutation is replayed without one. A check within a budget ([[Budget.Within]]) is the
      * exception: its proof is of the inputs its budget reaches, and is none at another budget, so
      * its text has its budget.
      */
    private[uplcblaster] def fingerprint(goal: Lowered, workspace: Path): Fingerprint = {
        val (statement, programs) = identity(goal)
        Fingerprint(LeanWorkspace.environment(workspace), statement, programs)
    }

    /** What `goal` is, without Lean's side: the hash of the text of its check and those of its
      * programs, as its [[fingerprint]] has them. Two goals of one identity are one statement.
      */
    private[uplcblaster] def identity(goal: Lowered): (String, List[String]) = {
        // A result may be of the statement as written ([[Lowered.unrewritten]]): it rests on that
        // check too.
        val checked = goal :: goal.unrewritten.toList
        val statement = Fingerprint.hash(
          checked
              .map(lowered =>
                  document(
                    Vector.empty,
                    checkBody(lowered, lowered.within.getOrElse(0)),
                    0,
                    leanImports(lowered)
                  )
              )
              .mkString("\n")
        )
        statement -> checked
            .flatMap(_.leaves)
            .map(program => Fingerprint.hash(program.cborEncoded))
            .distinct
    }

    /** The text of `goal` as a statement of runs of any number of steps states it, without its
      * programs' names ([[anyRunBody]]): what a fingerprint of a proof of that statement has of it,
      * which the check of a budget ([[identity]]) does not read.
      */
    private[uplcblaster] def anyRunText(goal: Lowered): String =
        anyRunBody(goal, formula => s"def statement : Prop :=\n  $formula", "")

    /** The notes the tactic keeps with a result: the budget the check ran with, which a later
      * search starts at, and how the statement was decided.
      */
    private[uplcblaster] val budgetNote = "budget"
    private val kindNote = "kind"
    private val readNote = "read"

    /** The note of a refutation that has what Lean evaluated the statement's Lean predicates to on
      * its counterexample, `true` or `false` each, in order ([[Artifact.verdicts]]).
      */
    private val verdictsNote = "lean-predicates"

    /** The note of a result the statement as written decided, where the rejecting form decided
      * nothing: a later run checks it so at once.
      */
    private[uplcblaster] val formNote = "form"
    private[uplcblaster] val asWrittenForm = "as written"

    /** What is kept of a result: a proof, or a refutation with the values of its counterexample.
      */
    private[uplcblaster] def kept(goal: Lowered, result: ExecutionResult): Option[Kept] = {
        def notes(artifact: Artifact) =
            Map(budgetNote -> artifact.budget.toString, kindNote -> artifact.kind.toString) ++
                Option.when(artifact.read.nonEmpty)(readNote -> artifact.read) ++
                Option.when(artifact.asWritten)(formNote -> asWrittenForm) ++
                Option.when(artifact.verdicts.nonEmpty)(
                  verdictsNote -> artifact.verdicts.mkString(" ")
                )
        result match
            case VerificationResult.Proven(proof) =>
                proof.artifact match
                    case artifact: Artifact =>
                        Some(Kept(Kept.Result.Proved, notes(artifact), Map.empty))
                    case _ => None
            case VerificationResult.ProvenWithin(proof, _) =>
                proof.artifact match
                    case artifact: Artifact =>
                        Some(Kept(Kept.Result.ProvedWithin, notes(artifact), Map.empty))
                    case _ => None
            case VerificationResult.Refuted(proof) =>
                proof.artifact match
                    case artifact: Artifact =>
                        val values = artifact.counterexample.map((_, value) => json(value))
                        val named = keptNames(goal.binders).zip(values).toMap
                        Some(Kept(Kept.Result.Refuted, notes(artifact), named))
                    case _ => None
            case _ => None
    }

    /** The result that `kept` stands for, for the statement `goal`, or why it no longer stands. A
      * proof is taken as it was kept. A refutation is replayed on the Scalus CEK, as one that Lean
      * has just given, and is a result only where the statement is false on its values.
      */
    /** [[restored]] of what was kept with another side of the backend: a refutation that keeps what
      * Lean evaluated its Lean predicates to is not, as that was the old side's evaluation.
      */
    private[uplcblaster] def restoredOnAnotherSide(
        goal: Lowered,
        kept: Kept
    ): Either[String, ExecutionResult] =
        if kept.notes.contains(verdictsNote) then
            Left("its Lean predicates were evaluated with another side of the backend")
        else restored(goal, kept)

    private[uplcblaster] def restored(goal: Lowered, kept: Kept): Either[String, ExecutionResult] =
        for
            budget <- kept.notes
                .get(budgetNote)
                .flatMap(_.toIntOption)
                .toRight(s"its budget note, ${kept.notes.get(budgetNote)}, is no number of steps")
            kind <- kept.notes
                .get(kindNote)
                .flatMap(word => ProofKind.values.find(_.toString == word))
                .toRight(s"its kind note, ${kept.notes.get(kindNote)}, is no kind of proof")
            asWritten = kept.notes.get(formNote).contains(asWrittenForm)
            // The programs of the lowering that decided, as a result just found has them.
            decided = goal.unrewritten.filter(_ => asWritten).getOrElse(goal)
            artifact = Artifact(
              decided.programHashes,
              budget,
              "",
              Nil,
              kept.notes.getOrElse(readNote, ""),
              kind,
              kept = true,
              asWritten = asWritten
            )
            result <- restored(goal, kept, artifact)
        yield result

    private def restored(
        goal: Lowered,
        kept: Kept,
        artifact: Artifact
    ): Either[String, ExecutionResult] =
        kept.result match
            // A check within a budget proves less, and its text, which has its budget, is
            // another ([[fingerprint]]): a result kept for one is not looked up for the other.
            // A proof of one is none of the other, wherever a result comes from.
            case Kept.Result.Proved if goal.within.isDefined =>
                Left("it was proved without a budget, and is checked within one")
            case Kept.Result.Proved => Right(VerificationResult.Proven(Proof(artifact)))
            case Kept.Result.ProvedWithin if goal.within.isDefined =>
                Right(
                  VerificationResult.ProvenWithin(Proof(artifact), withinBound(artifact.budget))
                )
            case Kept.Result.ProvedWithin =>
                Left("it was proved within a budget, and is checked without one")
            // As where Lean falsifies such a statement ([[probed]]), one assignment refutes nothing.
            case Kept.Result.Refuted if goal.hasExistential =>
                Left("one counterexample refutes no statement that asks for a witness")
            case Kept.Result.Refuted =>
                val read = keptNames(goal.binders)
                    .zip(goal.binders)
                    .foldRight[Either[String, List[Constant]]](Right(Nil)) {
                        case ((name, binder), rest) =>
                            for
                                json <- kept.counterexample.get(name).toRight(s"it keeps no $name")
                                value <- constant(binder.tp, json).left
                                    .map(why => s"its value of $name, $json, is $why")
                                others <- rest
                            yield value :: others
                    }
                // What Lean evaluated the Lean predicates to, as the refutation keeps it: without
                // Lean they are not evaluated again, as a proof is not made again.
                val verdicts = kept.notes
                    .get(verdictsNote)
                    .fold(Nil)(_.split(' ').toList.filter(_.nonEmpty).map(_ == "true"))
                read.flatMap { values =>
                    replayValues(
                      goal,
                      artifact.copy(verdicts = verdicts),
                      values,
                      SmtValues.Renaming.none,
                      None,
                      Evaluation.kept(verdicts)
                    ) match
                        case Probe.Decided(refuted: VerificationResult.Refuted) => Right(refuted)
                        case Probe.Decided(VerificationResult.Inconclusive(reason)) => Left(reason)
                        case Probe.Spurious(_, _, _, _) =>
                            Left("the statement holds on its counterexample")
                        case other => Left(s"its counterexample gives $other")
                }

    /** The names a counterexample's values are kept under: those of the variables as their
      * statement has them, without the number the compiler made each unique with, which is another
      * after every compilation ([[PropIdentity.written]]). Two variables of one name are told apart
      * by their places.
      */
    private[uplcblaster] def keptNames(binders: List[PropExpr.Ident[?]]): List[String] = {
        val written = binders.map(binder => PropIdentity.written(binder.name))
        written.zipWithIndex.map { (name, index) =>
            if written.count(_ == name) > 1 then s"$name#${index + 1}" else name
        }
    }

    private given JsonValueCodec[String] = JsonCodecMaker.make

    /** A value of a variable as JSON, for a file a reader opens: a number, `true` or `false`, the
      * bytes in hexadecimal, a string as a JSON string, and `Data` as Plutus writes it in JSON.
      */
    private def json(value: Constant): String = value match
        case Constant.Integer(number)    => number.toString
        case Constant.Bool(truth)        => truth.toString
        case Constant.ByteString(string) => s"\"${string.toHex}\""
        case Constant.String(string)     => writeToString(string)
        case Constant.Data(tree)         => Data.toJson(tree)
        // A list is written as the `Data` list or map of its items, as Plutus writes those.
        case Constant.List(DefaultUni.Data, items) =>
            Data.toJson(Data.List(PList.from(items.map {
                case Constant.Data(tree) => tree
                case other =>
                    throw new IllegalArgumentException(s"a list of Data has the item $other")
            })))
        case Constant.List(element, items) if element == DataPair =>
            Data.toJson(Data.Map(PList.from(items.map {
                case Constant.Pair(Constant.Data(key), Constant.Data(value)) => key -> value
                case other =>
                    throw new IllegalArgumentException(s"a list of pairs has the item $other")
            })))
        case other =>
            throw new IllegalArgumentException(s"no variable of a statement has the value $other")

    /** The value of a variable of type `tp` that [[json]] wrote, or what is wrong with `json` where
      * it is no value [[json]] writes for the type, as in a file that was edited: what is kept then
      * no longer stands ([[scalus.verify.Tactic.restore]]). `json` is a JSON value, as the file was
      * read as JSON.
      */
    private def constant(tp: SIRType, json: String): Either[String, Constant] = {
        val value = json.trim
        // The first line of a codec's message: it goes on with a dump of what it read.
        def told(error: Exception): String = error.getMessage.linesIterator.nextOption().mkString
        tp match
            case SIRType.Integer =>
                Either.cond(
                  integerJson.matches(value),
                  Constant.Integer(BigInt(value)),
                  "no integer"
                )
            case SIRType.Boolean =>
                value match
                    case "true"  => Right(Constant.Bool(true))
                    case "false" => Right(Constant.Bool(false))
                    case _       => Left("no Boolean")
            case SIRType.ByteString =>
                Either.cond(
                  hexJson.matches(value),
                  Constant.ByteString(
                    ByteString.fromHex(value.stripPrefix("\"").stripSuffix("\""))
                  ),
                  "no byte string in hexadecimal"
                )
            // No reader of a JSON string or of `Data` says without throwing whether a value is
            // one: the codec's exception for one that is not is the answer here.
            case SIRType.String =>
                try Right(Constant.String(readFromString[String](value)))
                catch
                    case error: JsonReaderException => Left(s"no string: ${told(error)}")
            // `Data` is a JSON object; its codec reads `null` as a null value.
            case _ if !value.startsWith("{") => Left("no Data value, which is a JSON object")
            case _ =>
                val read =
                    try Right(Data.fromJson(value))
                    catch
                        case error: JsonReaderException => Left(s"no Data value: ${told(error)}")
                        case error: IllegalArgumentException =>
                            Left(s"no Data value: ${told(error)}")
                val restored = read.flatMap(tree =>
                    (variableOf(tp), tree) match
                        case (Some(Variable.DataList), Data.List(items)) =>
                            Right(dataList(items.toScalaList))
                        case (Some(Variable.DataList), _) => Left("no Data list")
                        case (Some(Variable.PairList), Data.Map(entries)) =>
                            Right(pairList(entries.toScalaList))
                        case (Some(Variable.PairList), _)          => Left("no Data map")
                        case (Some(Variable.DataMap), Data.Map(_)) => Right(Constant.Data(tree))
                        case (Some(Variable.DataMap), _)           => Left("no Data map")
                        case _                                     => Right(Constant.Data(tree))
                )
                // A list's or a map's value is checked against its type, as a counterexample is.
                restored.flatMap(value =>
                    outsideType(value, tp)
                        .map(reason => s"no value of its type: $reason")
                        .toLeft(value)
                )
    }

    private val integerJson = """-?\d+""".r
    private val hexJson = """"([0-9a-fA-F]{2})*"""".r

    /** The text of a check: the library, and the modules of `modules`, the limit of Lean's work,
      * the programs in `flats` as `leaf<n>`, and the commands of `body`. The lines up to the
      * programs are the same in every check of the same modules, so the server elaborates them
      * once.
      */
    private def document(
        flats: Vector[Path],
        body: String,
        maxHeartbeats: Int,
        modules: List[String] = Nil
    ): String =
        document(
          flats.map(flat => LeafProgram.Read(flat.toAbsolutePath.toString)),
          body,
          maxHeartbeats,
          "ScalusProofs.Runtime",
          "",
          "",
          modules
        )

    /** Where a module has the program of a test: in a file that `#import_uplc` reads, at an
      * absolute path or one from the directory Lean runs in, or in its own text, as the CBOR in
      * hexadecimal that such a file has.
      */
    private enum LeafProgram {
        case Read(path: String)
        case InText(program: Program)
    }

    /** [[document]] in the namespace `namespace`, with the programs `leaves`, and `header` after
      * the imports: a comment, or nothing. `modules` are imported besides the library's
      * `ScalusProofs.Run`: those of the Lean predicates of the statement ([[leanImports]]).
      *
      * A program in the text is read by PlutusCore's `singleCborEncodedScriptFromHexM`, the decoder
      * that `#import_uplc` reads a file with, so it is the same program. It is declared under the
      * name `#import_uplc` gives it, `<prefix>leaf<n>` at the top level, as a `PlutusScript`, so a
      * proof that reads it reads it either way; as a `def`, where `#import_uplc` gives the
      * declaration the hints of an `abbrev`.
      */
    private def document(
        leaves: Vector[LeafProgram],
        body: String,
        maxHeartbeats: Int,
        namespace: String,
        header: String,
        prefix: String,
        modules: List[String]
    ): String = {
        val imports = leaves.zipWithIndex.map {
            case (LeafProgram.Read(path), index) =>
                s"""#import_uplc ${prefix}leaf$index PlutusV3 single_cbor_hex "${leanString(
                      path
                    )}""""
            case (LeafProgram.InText(program), index) =>
                s"""def _root_.${prefix}leaf$index : PlutusCore.UPLC.PlutusScript.PlutusScript :=
                   |  ⟨.PlutusV3, singleCborEncodedScriptFromHexM "${programHex(
                    program
                  )}"⟩""".stripMargin
        }
        // `ScalusProofs.Run` imports the library's ledger module itself: every check has the one
        // header, which a server loads once, whether it reads the ledger's rules or not, and a
        // workspace that builds `Run` builds them.
        val imported =
            (libraryRun :: modules.filterNot(importedByRun.contains)).distinct
        s"""${imported.map(module => s"import $module").mkString("\n")}
           |$header
           |set_option maxHeartbeats $maxHeartbeats
           |
           |namespace $namespace
           |
           |open PlutusCore.Integer (Integer)
           |open PlutusCore.ByteString (ByteString)
           |open PlutusCore.UPLC
           |open PlutusCore.Data (Data)
           |open PlutusCore.UPLC.Term
           |open PlutusCore.UPLC.Utils
           |open ScalusProofs.Run
           |
           |${imports.mkString("\n")}
           |
           |$body
           |
           |end $namespace
           |""".stripMargin
    }

    /** A theorem that the module of a statement proved with calls as unknowns cites: `statement`,
      * the proposition it proves, `<module>.statement` of the module of its statement; `proof`, the
      * Lean constant that proves it, `<module>.proved` or a theorem written by hand; and the
      * `modules` that declare them, which the citing module imports.
      */
    final case class Citation(statement: String, proof: String, modules: List[String])

    /** How the module of a statement proved with calls as unknowns proves it: from `check`, the
      * module of its check ([[checkModule]]), whose axiom is Blaster's verdict, the theorems its
      * proof cites, `cited`, and the tie, the one step that is trusted.
      */
    final case class Assembly(check: String, cited: List[Citation])

    /** A statement as a Lean module of a workspace: its text; the programs of its tests that the
      * text reads from files, each with its path from the workspace's directory; and `leaves`, the
      * programs of all its tests, in order, which the export writes beside it as text to be read
      * (`Leaf<n>.uplc`). A module of Scalus's Lean library reads none from files: it has its
      * programs in its text ([[inText]]).
      */
    final case class StatementModule(
        text: String,
        programs: Vector[(String, Program)],
        leaves: Vector[Program]
    ) {

        /** How `file`, and the programs at their paths in `workspace`, are not this module: nothing
          * where they are. Lake does not see the programs, which `#import_uplc` reads, so a program
          * that is not the one the text was written of is not built again either.
          */
        def unlike(workspace: Path, file: Path): Option[String] = {
            def read(path: Path): Option[String] =
                Option.when(Files.isRegularFile(path))(
                  Files.readString(path, java.nio.charset.StandardCharsets.UTF_8)
                )
            read(file) match {
                case None                     => Some("is not in the workspace")
                case Some(now) if now != text => Some("is not the statement's as the code has it")
                case Some(_) =>
                    Option.when(
                      !programs.forall((path, program) =>
                          read(workspace.resolve(path)).contains(programHex(program))
                      )
                    )("has programs that are not the statement's as the code has it")
            }
        }
    }

    /** The Lean module `module` that states `goal`, a statement lowered for a check at `budget`
      * steps: `def statement : Prop`, the proposition a check gives Blaster, over the programs of
      * the statement's tests, which the module reads from `directory`, a path from the workspace's
      * directory, as `Leaf<n>.flat`, or has in its text where it is a module of Scalus's Lean
      * library ([[inText]]). A proof written by hand is `theorem … : <module>.statement`.
      *
      * The proposition is that of the check: a test claimed returns `true` within the budget, and
      * one assumed neither returns `false` nor fails within it, so it implies the statement without
      * the budget ([[renderFormula]]). The module's header has the hash of each program: Lake does
      * not see what `#import_uplc` reads, and builds the module again where its text has changed.
      *
      * Where `kind` is given, the module has the axiom `proved : statement`, the result of the
      * proof of that kind that the statement was written for. A proof by hand may use it as a
      * lemma, and rests on that result where it does: `#print axioms` names `<module>.proved` among
      * its axioms. Without it, the module is of a statement no proof found, to be proved by hand. A
      * proof with calls as unknowns ([[ProofKind.BlasterOfUnknowns]]) is not one of its kinds: its
      * module is assembled ([[assembledModule]]).
      */
    def statementModule(
        goal: Lowered,
        budget: Int,
        kind: Option[ProofKind],
        maxHeartbeats: Int,
        module: String,
        directory: String
    ): StatementModule = {
        require(
          !kind.contains(ProofKind.BlasterOfUnknowns),
          "the module of a proof with calls as unknowns is assembled (assembledModule)"
        )
        written(
          goal,
          Some(budget),
          kind,
          maxHeartbeats,
          module,
          directory,
          None,
          None
        )
    }

    /** The Lean module `module` of `goal`, proved with calls as unknowns
      * ([[ProofKind.BlasterOfUnknowns]]), over the programs of the statement's tests as
      * [[statementModule]] reads them. The proof is of other programs, the statement's with each
      * walk over a list an unknown, at a budget. Of the statement's own programs it does not hold
      * at that budget: they walk lists longer than its runs reach. So the module states `goal` of
      * runs of any number of steps ([[anyRunBody]]), with no `#prep_uplc_run`, and its header says
      * no budget. What Blaster checked is the module of the check ([[checkModule]]),
      * `<module>.Checked`.
      *
      * Its `proved : statement` is a theorem that Lean assembles from `assembly`: the axiom of the
      * check, the theorems the proof cites, and the axiom `tie`, which says that the statement
      * holds where the check's goal and the statements of the theorems cited hold. The tie is the
      * one step that is trusted: each program does what its form with unknowns does, with each
      * unknown the value its call returns, which is tested and not proved
      * (docs/design/verification-details/call-rule.md, step 1). `#print axioms` of the theorem
      * names it, Blaster's verdicts, and the axioms of the theorems cited.
      */
    def assembledModule(
        goal: Lowered,
        maxHeartbeats: Int,
        module: String,
        directory: String,
        assembly: Assembly
    ): StatementModule = {
        written(
          goal,
          None,
          Some(ProofKind.BlasterOfUnknowns),
          maxHeartbeats,
          module,
          directory,
          None,
          Some(assembly)
        )
    }

    /** The last part of the name of the module of a check, under the statement's module:
      * `<module>.Checked` ([[checkModule]]).
      */
    val checkModuleName: String = "Checked"

    /** The Lean module `module` of the check that a proof with calls as unknowns
      * ([[ProofKind.BlasterOfUnknowns]]) of the statement `statement`, whose module is
      * `statementModule`, closed: `goal`, the statement's programs with the calls as unknowns and a
      * program for each premise, as the check gave it Blaster at `budget` steps
      * ([[statementModule]] of a proof at a budget), over those programs, which the module reads
      * from `directory`. Its axiom `proved : statement` is Blaster's verdict on that goal. The
      * statement of the programs as written follows from it by the theorems the proof cites and the
      * tie of each program to its form with unknowns, which is tested, not proved: the statement's
      * module proves it from the three ([[assembledModule]]).
      */
    def checkModule(
        goal: Lowered,
        budget: Int,
        maxHeartbeats: Int,
        module: String,
        directory: String,
        statementModule: String
    ): StatementModule = {
        written(
          goal,
          Some(budget),
          Some(ProofKind.Blaster),
          maxHeartbeats,
          module,
          directory,
          Some(statementModule),
          None
        )
    }

    /** The Lean module `module` that states `goal` of runs of any number of steps, for a proof by
      * hand: `def statement : Prop`, over the programs of the statement's tests as
      * [[statementModule]] reads them, with a test claimed or assumed read as
      * `ScalusProofs.Runs.returns … true` and a `denotes` as `ScalusProofs.Runs.succeeds`
      * ([[anyRunBody]]). No budget bounds it: it is the statement of programs that walk lists of
      * any length, which no run of a budget follows, and which a proof by hand proves by induction.
      * No proof of Scalus found it, so the module has no axiom `proved`.
      */
    def anyRunStatementModule(
        goal: Lowered,
        maxHeartbeats: Int,
        module: String,
        directory: String
    ): StatementModule = written(goal, None, None, maxHeartbeats, module, directory, None, None)

    /** Whether `module` has its programs in its text: a module of Scalus's Lean library. A
      * project's workspace imports such a module, to cite its statement, and builds it there, where
      * Lake runs: a program `#import_uplc` read from a path in the library would not be found. A
      * module of a project's own reads its programs from files: a validator is large. The library's
      * name is no project's: Lake does not take two packages of one name, and a workspace requires
      * the library ([[LeanWorkspaceTool]] refuses to create one of that name).
      */
    private[uplcblaster] def inText(module: String): Boolean =
        module.startsWith(s"${LeanWorkspaceTool.libraryName}.")

    /** [[statementModule]] at `budget` steps, or of runs of any number of steps where there is
      * none; where `checkOf` names the module of the statement, [[checkModule]]; and, where the
      * `kind` is a proof with calls as unknowns, [[assembledModule]], which `assembly` is of.
      */
    private[uplcblaster] def written(
        goal: Lowered,
        budget: Option[Int],
        kind: Option[ProofKind],
        maxHeartbeats: Int,
        module: String,
        directory: String,
        checkOf: Option[String],
        assembly: Option[Assembly]
    ): StatementModule = {
        require(
          kind.contains(ProofKind.BlasterOfUnknowns) == assembly.isDefined,
          "a module is assembled where it is of a proof with calls as unknowns, and only there"
        )
        val paths =
            if inText(module) then Vector.empty
            else goal.leaves.indices.map(index => s"$directory/Leaf$index.flat").toVector
        val leaves =
            if inText(module) then goal.leaves.map(LeafProgram.InText(_))
            else paths.map(LeafProgram.Read(_))
        val hashes = goal.programHashes.zipWithIndex.map((hash, index) => s"  leaf$index $hash")
        // The module of a check does not say "The statement `…`, at": that is how a statement's own
        // module is known ([[statementModuleName]]).
        val named = (goal.name.isEmpty, checkOf.isDefined) match
            case (true, false)  => "A statement"
            case (false, false) => s"The statement `${goal.name}`"
            case (true, true)   => "The check of a statement"
            case (false, true)  => s"The check of the statement `${goal.name}`"
        val ofUnknowns = kind.contains(ProofKind.BlasterOfUnknowns)
        val steps = budget.fold("any number of")(_.toString)
        val writer =
            if checkOf.isDefined then "checkModule"
            else if assembly.isDefined then "assembledModule"
            else "statementModule"
        val header =
            s"""
               |/-!
               |$named, at $steps steps of the machine.${checkOf match
                  case Some(statementModule) =>
                      "\nThe goal Blaster closed, of the statement's programs with calls as " +
                          s"unknowns.\nThe statement of its programs as written is `$statementModule`."
                  case None =>
                      if kind.isEmpty then
                          "\nNo proof of Scalus found it: it is written to be proved by hand."
                      else if ofUnknowns then
                          "\nScalus proved it with the walks of its programs as unknowns."
                      else ""
              }
               |Generated by Scalus (`scalus.verify.uplcblaster.UplcBlaster.$writer`): do not
               |edit, generate it again.
               |
               |The programs of its tests, by the SHA-256 of their CBOR:
               |${hashes.mkString("\n")}
               |-/
               |""".stripMargin
        val proved = kind.fold("") {
            case _ if checkOf.isDefined =>
                s"""
                   |
                   |/-- That `statement` holds, as Blaster found it: the check, at $steps steps, of the
                   |    statement's programs with calls as unknowns, which Blaster closed through Z3. An
                   |    axiom, and no proof that Lean checks: a theorem that uses it rests on that result,
                   |    and `#print axioms` names it. `${checkOf.mkString}.proved`, the statement of the
                   |    programs as written, is proved from it, from the theorems its proof cites, and
                   |    from the tie of each program to its form with unknowns, which is tested, not
                   |    proved. -/
                   |axiom proved : statement""".stripMargin
            case ProofKind.BlasterOfUnknowns =>
                val Assembly(check, cited) = assembly.get
                // Each name as it is at the top level, where `lean-manual` checked a proof by hand:
                // in the module's namespace, a short one could be the module's own, as `proved`.
                def root(name: String) = s"_root_.${name.stripPrefix("_root_.")}"
                val hypotheses =
                    (s"$check.statement" :: cited.map(_.statement)).map(h => s"    ${root(h)} →")
                val proofs = (s"$check.proved" :: cited.map(_.proof)).map(root).mkString("\n    ")
                s"""
                   |
                   |/-- The tie: each program of `statement` does what its form with unknowns does, with
                   |    each unknown the value its call returns, so that `statement` holds where the goal
                   |    of its check and the statements its proof cites hold. Tested, not proved
                   |    (docs/design/verification-details/call-rule.md, step 1): an axiom, which
                   |    `#print axioms` names. -/
                   |axiom tie :
                   |${hypotheses.mkString("\n")}
                   |    statement
                   |
                   |/-- That `statement` holds, as Scalus proved it: by the tactic `blaster-uplc` with calls
                   |    as unknowns, a proof of the kind `BlasterOfUnknowns`, from Blaster's verdict on its
                   |    check, the theorems its proof cites, and the tie. `#print axioms` names what it
                   |    rests on: the tie, Blaster's verdicts, and the axioms of the theorems cited. -/
                   |theorem proved : statement :=
                   |  tie
                   |    $proofs""".stripMargin
            case kind =>
                s"""
                   |
                   |/-- That `statement` holds, as Scalus proved it: by the tactic `blaster-uplc`, at $steps
                   |    steps, a proof of the kind `$kind`. An axiom, and no proof that Lean checks: a
                   |    theorem that uses it rests on that result, and `#print axioms` names it. -/
                   |axiom proved : statement""".stripMargin
        }
        val stated = (formula: String) => s"def statement : Prop :=\n  $formula$proved"
        // `#import_uplc` and `#prep_uplc_run` declare their names outside the namespace they are
        // written in: the names of a module's programs have the module's name, so that a proof
        // can import two modules.
        val prefix = module.map(c => if c.isLetterOrDigit then c else '_') + "_"
        StatementModule(
          document(
            leaves,
            budget.fold(anyRunBody(goal, stated, prefix))(body(goal, _, stated, stated, prefix)),
            maxHeartbeats,
            module,
            header,
            prefix,
            // An assembled proof imports its check and the modules of the theorems it cites.
            (if budget.isEmpty then (leanImports(goal) :+ libraryRuns).distinct
             else leanImports(goal)) ++ assembly.toList
                .flatMap(assembled => assembled.check :: assembled.cited.flatMap(_.modules))
                .distinct
          ),
          paths.zip(goal.leaves),
          goal.leaves
        )
    }

    /** The commands of a module of `goal` of runs of any number of steps, after its programs: the
      * definitions its variables' types need, what each program is given, and what `stated` makes
      * of the proposition. A test is read as `ScalusProofs.Runs.returns … true`, and a `denotes` as
      * `ScalusProofs.Runs.succeeds`, in any position. The proposition a check reads at a budget
      * implies this one ([[renderFormula]]): a test claimed that returns `true` within the budget
      * returns it, and one assumed that returns `true` at some step neither returns `false` nor
      * fails within the budget; so does a `denotes`.
      */
    private def anyRunBody(goal: Lowered, stated: String => String, prefix: String): String = {
        val variables = leanVariables(goal)
        def run(leaf: Int): String = {
            val arguments =
                if goal.binders.isEmpty then "[]"
                else s"(arguments$leaf${variables.applied(goal, leaf)})"
            s"${prefix}leaf$leaf.script $arguments"
        }
        val reading = new LeafReading {
            def test(leaf: Int, positive: Boolean): String =
                s"(ScalusProofs.Runs.returns ${run(leaf)} true)"
            def denotes(leaf: Int, positive: Boolean): String =
                s"(ScalusProofs.Runs.succeeds ${run(leaf)})"
        }
        val formula = renderFormula(
          goal.body,
          _ => "",
          variables.declarations,
          variables.premises,
          positive = true,
          within = false,
          Some(reading)
        )
        val definitions =
            if goal.binders.isEmpty then "" else variables.arguments.mkString("", "\n", "\n\n")
        withTypeDefinitions(goal, definitions + stated(formula))
    }

    /** A program of a statement as a compiled function of the Universal Annotation Language: its
      * id, the program, and the schema and the surface type of each argument, in order. Its result
      * is a native Boolean.
      */
    final case class UalFunction(
        id: String,
        program: Program,
        arguments: List[UalArgument]
    ) {

        /** The SHA-256 of the program's CBOR, which the language identifies the function by. */
        def hash: String = programHash(program)
    }

    /** An argument of a [[UalFunction]]: its value schema, as JSON, and its type as an `ONCHAIN`
      * annotation writes it.
      */
    final case class UalArgument(schema: String, annotation: String)

    /** A statement in the terms of the Universal Annotation Language (UAL 1.0): the programs of its
      * tests as compiled functions, the Lean definitions its proposition uses, and the proposition,
      * over the wrappers a consumer makes of the functions: `f x` is the state of the machine after
      * at most `steps` steps, and `f_returns x v` says that it halted with `v`.
      */
    final case class UalStatement(
        functions: Vector[UalFunction],
        predicates: String,
        formal: String,
        steps: Int
    )

    /** `goal`, lowered for a check at `budget` steps, as a statement of the Universal Annotation
      * Language, whose functions are named `<id>_leaf<n>`.
      *
      * The proposition is read as a check reads it ([[renderFormula]]), in the language's words: a
      * test claimed is `f_returns … true`, and one assumed is that the function neither returns
      * `false` nor fails, `¬ f_returns … false ∧ ¬ isUnsuccessful (f …)`, so a run that the steps
      * cut counts as possibly true. The language keeps an unfinished run apart from a failed one as
      * `runFor` here does.
      *
      * The reason where the statement has no such form: one checked within a budget
      * ([[Budget.Within]]) is no theorem.
      */
    def ualStatement(goal: Lowered, budget: Int, id: String): Either[String, UalStatement] = {
        if goal.within.isDefined then
            Left("a statement checked within a budget is no theorem, and is not exported")
        // Its predicates are of Scalus's Lean library, which a consumer does not have: they are to
        // be the library's of the language, CardanoLedgerApi's own, of its types.
        else if satisfied(goal.body).nonEmpty then
            Left(
              "a statement with Lean predicates, as isValid, is not exported yet: they are " +
                  "defined in Scalus's Lean library, of Data"
            )
        else if goal.typed.exists(_.isDefined) then
            Left(
              "a statement with a variable of a Lean type, as CardanoLedgerApi's script context, " +
                  "is not exported yet"
            )
        else {
            val names = goal.binders.indices.map(index => s"x$index").toList
            val kinds = goal.binders.map(binder => variable(binder.tp))
            def function(leaf: Int) = s"${id}_leaf$leaf"
            def call(leaf: Int): String =
                (function(leaf) :: goal
                    .leafBinders(leaf)
                    .map(index => kinds(index).ualValue(names(index)))).mkString(" ")
            def returns(leaf: Int, value: String): String =
                ((function(leaf) + "_returns") :: goal
                    .leafBinders(leaf)
                    .map(index => kinds(index).ualValue(names(index))) ::: List(value))
                    .mkString(" ")
            val reading = new LeafReading {
                def test(leaf: Int, positive: Boolean): String =
                    if positive then s"(${returns(leaf, "true")})"
                    else s"(¬ ${returns(leaf, "false")} ∧ ¬ isUnsuccessful (${call(leaf)}))"
                def denotes(leaf: Int, positive: Boolean): String =
                    if positive then s"(isSuccessful (${call(leaf)}))"
                    else s"(¬ isUnsuccessful (${call(leaf)}))"
            }
            val declaration = (index: Int) => s"(${names(index)} : ${kinds(index).leanType})"
            val premise = (index: Int) =>
                goal.predicates.lift(index).flatten.map(p => s"($p ${names(index)} = true)")
            val formal = renderFormula(
              goal.body,
              _ => "",
              declaration,
              premise,
              positive = true,
              within = false,
              Some(reading)
            )
            val predicates =
                if goal.predicates.exists(_.isDefined) then
                    (DataEncoding.leanDefinitions :: goal.recursions).mkString("\n\n")
                else ""
            val functions = goal.leaves.zipWithIndex.map { (program, leaf) =>
                goal.leafBinders(leaf)
                    .foldRight(Right(Nil): Either[String, List[UalArgument]]) { (index, rest) =>
                        kinds(index).ualArgument.flatMap(argument => rest.map(argument :: _))
                    }
                    .map(UalFunction(function(leaf), program, _))
            }
            functions
                .collectFirst { case Left(reason) => reason }
                .toLeft(
                  UalStatement(functions.collect { case Right(f) => f }, predicates, formal, budget)
                )
        }
    }

    /** The name of the statement whose module, written by [[statementModule]] or
      * [[assembledModule]], `text` is: none for a statement without a name, or another text.
      */
    def statementModuleName(text: String): Option[String] =
        """The statement `([^`]+)`, at""".r.findFirstMatchIn(text).map(_.group(1))

    /** What the text of a module written by [[statementModule]] is of: the budget, and the SHA-256
      * of each program, in order, as its header says them. None for another text.
      */
    def statementModuleOf(text: String): Option[(Int, List[String])] = {
        val budget =
            """at (\d+) steps of the machine""".r.findFirstMatchIn(text).map(_.group(1).toInt)
        val hashes =
            """(?m)^  leaf\d+ ([0-9a-f]{64})$""".r.findAllMatchIn(text).map(_.group(1)).toList
        budget.filter(_ => hashes.nonEmpty).map(_ -> hashes)
    }

    /** The SHA-256 of the CBOR of `program`, in hexadecimal. */
    def programHash(program: Program): String =
        Hex.bytesToHex(Utils.sha2_256(program.cborEncoded)).toLowerCase

    /** The CBOR of `program` in hexadecimal, as `#import_uplc` reads it from a file. */
    def programHex(program: Program): String = Hex.bytesToHex(program.cborEncoded).toLowerCase
}
