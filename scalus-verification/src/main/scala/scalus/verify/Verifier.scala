package scalus.verify

import scalus.compiler.sir.SIR
import scalus.compiler.sir.linking.Wrappers
import scalus.compiler.sir.transform.EraseSpecifications

/** A named proposition declared in a [[Verifier]], where it comes from, and what checking it is
  * expected to give: a proof, or for a negative control ([[Verifier.refute]]) a refutation.
  *
  * A statement declared without a name is named by its content, `#` and a hash of it
  * (docs/design/verification-overview.md §4.4). A name that begins with `#` is no other's.
  */
final class Statement private[verify] (
    val name: String,
    val prop: Prop,
    val origin: Origin,
    val expected: ExpectedOutcome
) {

    /** Whether the statement is named by its content. */
    def byContent: Boolean = Statement.contentName.matches(name)

    override def toString: String = s"Statement($name)"
}

object Statement {

    /** The name of a statement named by its content: `#` and 16 hexadecimal digits. */
    private[verify] val contentName = "#[0-9a-f]{16}".r
}

/** Where a statement comes from. */
enum Origin {

    /** Declared with [[Verifier.statement]]. */
    case Explicit

    /** A function's contract, declared with [[Verifier.contract]]. */
    case Contract(contract: FunctionContract[?, ?])

    /** What a call of `callee` in the code of `caller`, at `line` of its source file, owes to the
      * callee's contract named `contract`: its arguments satisfy the precondition. Declared with
      * [[Verifier.obligations]].
      */
    case Obligation(
        caller: FunctionRef[?, ?],
        callee: FunctionRef[?, ?],
        contract: String,
        line: Int
    )

    /** What an `ensures` or `ensuring` clause in the code of `function`, at `line` of its source
      * file, states: where the function returns through the clause, its condition holds. Declared
      * with [[Verifier.guarantees]].
      */
    case Guarantee(function: FunctionRef[?, ?], line: Int)

    /** What the clauses in the code of `function`, at `lines` of its source file, state together:
      * where the function returns, the condition of each holds. Declared with
      * [[Verifier.guarantees]], next to the statement of each clause.
      */
    case Guarantees(function: FunctionRef[?, ?], lines: List[Int])
}

/** The obligations of a function's calls ([[Verifier.obligations]]): one statement per call and
  * contract, and the calls no statement could be made for, each with the reason. The function owes
  * those too; they are listed, not dropped.
  */
final case class CallObligations(statements: List[Statement], unsupported: List[String])

/** The guarantees stated in a function's code ([[Verifier.guarantees]]): one statement per
  * `ensures` or `ensuring` clause, and the clauses no statement could be made for, each with the
  * reason.
  *
  * `together` is the statements as one: where the function returns, the condition of every clause
  * holds. Each statement says that the function returns, so proving them one by one runs its body
  * once per clause, and proving them together once. It is the statement itself where there is one,
  * and `None` where there is none.
  */
final case class StatedGuarantees(
    statements: List[Statement],
    unsupported: List[String],
    together: Option[Statement]
)

/** How a verifier's statement of a clause says the clause of where the function returns
  * ([[Verifier.guarantees]]).
  */
enum Connective {

    /** `denotes(body) ==>: clause` ([[Prop.Implies]]): wherever the function returns, the clause
      * returns `true`. A clause that fails where the function returns is false there.
      */
    case Implies

    /** `denotes(body) ==>?: clause` ([[Prop.Rejects]]): wherever the clause returns `false`, the
      * function does not return. Where the clause fails it says nothing, as where it reads a part
      * of the function's input that the function rejects, and a tactic checks it in the rejecting
      * form alone, whose runs end where the clause fails.
      */
    case Rejects
}

/** Which proof mechanism checked an artifact. */
enum ProofKind {

    /** Closed by Blaster through Z3, which Lean admits with the axiom `blasterProven`. */
    case Blaster

    /** Checked by the Lean kernel, with no axiom beyond Lean's own. */
    case LeanKernel

    /** Decided by evaluation with `native_decide`, which trusts the Lean compiler through the axiom
      * `Lean.ofReduceBool`.
      */
    case LeanNative

    /** Checked by the Lean kernel, of the programs' runs as Blaster's optimizer gives them
      * (`#prep_uplc_run`): a proof written by hand of a statement written into a workspace. It
      * trusts that optimization, which Lean does not check, and no solver.
      */
    case LeanKernelOfOptimizedRuns

    /** Closed by Blaster through Z3, as [[Blaster]], of the statement with its walks over lists as
      * unknowns ([[scalus.verify.uplcblaster.CallsAsUnknowns]]). It also trusts the tie of each
      * program to its form with unknowns, which no proof checks yet.
      */
    case BlasterOfUnknowns
}

/** Backend-specific proof material retained with a theorem.
  *
  * A concrete tactic supplies an implementation containing its actual proof term, certificate, or
  * check record. The kind describes how that material was checked; it is not the material itself.
  */
trait ProofArtifact {
    def kind: ProofKind

    /** The counterexample of a refutation, each variable with its value, as
      * [[VerificationResult.show]] shows it: none where the artifact has none.
      */
    def shownCounterexample: List[String] = Nil
}

/** Evidence supplied by a proof tactic, including its artifact and the lemmas it used.
  *
  * @param premises
  *   what the proof assumes and no lemma of it proves: the clauses of the contracts of the
  *   functions its programs call, as the call rule assumes them
  *   (docs/design/verification-details/call-rule.md), and the statements it was given as premises
  *   ([[Assumption.Stated]]). The statement holds where they hold
  */
final class Proof private[verify] (
    val artifact: ProofArtifact,
    val usedLemmas: List[Theorem],
    val premises: List[Assumption]
) {
    def kinds: Set[ProofKind] = Set(artifact.kind) ++ usedLemmas.flatMap(_.proof.kinds)

    /** What the proof rests on: its premises, and those of its lemmas. A proof that cites a lemma
      * resting on a contract rests on it too.
      */
    def assumed: List[Assumption] = (premises ++ usedLemmas.flatMap(_.proof.assumed)).distinct
}

object Proof {
    private[verify] def apply(artifact: ProofArtifact): Proof = new Proof(artifact, Nil, Nil)

    private[verify] def apply(
        artifact: ProofArtifact,
        usedLemmas: List[Theorem]
    ): Proof = new Proof(artifact, usedLemmas, Nil)

    private[verify] def apply(
        artifact: ProofArtifact,
        usedLemmas: List[Theorem],
        premises: List[Assumption]
    ): Proof = new Proof(artifact, usedLemmas, premises)
}

/** A statement paired with a proof. It can be supplied as a lemma for later goals. */
final class Theorem private[verify] (val statement: Statement, val proof: Proof)

/** The context passed to a tactic. Lemmas are the theorems currently available in the verifier. */
final case class Goal(
    statement: Statement,
    functions: FunctionTable,
    lemmas: List[Theorem]
)

trait Tactic {
    type Prepared

    def name: String
    def prepare(goal: Goal): Either[CompatibilityReport, Prepared]

    /** Runs the tactic on `prepared`, starting from `earlier`: what was kept of an earlier result,
      * where results are kept and there is one, as a budget that was found. It was kept for the
      * same fingerprint, for the same statement and programs with another side of the backend
      * ([[KeptResults.keptOnAnotherSide]]), or else under the statement's name for another
      * statement ([[KeptResults.keptUnderName]]), so it is a start, and stands for no result. A
      * tactic that has no use for it ignores it.
      */
    def run(prepared: Prepared, earlier: Option[Kept] = None): ExecutionResult

    /** The hashes of everything a result for `prepared` rests on, part by part. Nothing where the
      * results of the tactic are not kept ([[KeptResults]]). It is read without the backend.
      */
    def fingerprint(prepared: Prepared): Option[Fingerprint] = None

    /** What `prepared` is, to tell statements apart: the hash of its proposition and those of its
      * programs, as [[fingerprint]] has them, without the backend's side. Two statements of one
      * identity are one statement to the tactic, and a proof of either proves the other
      * ([[Verifier.specifications]]). Nothing where the tactic does not tell.
      */
    def identity(prepared: Prepared): Option[(String, List[String])] =
        fingerprint(prepared).map(fingerprint => fingerprint.statement -> fingerprint.programs)

    /** What is kept of `result`, where it is one that is kept: a proof or a refutation. */
    def keep(prepared: Prepared, result: ExecutionResult): Option[Kept] = None

    /** The result that `kept` stands for, made without the backend, or why it no longer stands. A
      * refutation is replayed here, so it is no more than the tactic can check again, and it is
      * also asked of a refutation kept with another side of the backend
      * ([[KeptResults.keptOnAnotherSide]]). A proof is the word of the run that kept it.
      */
    def restore(prepared: Prepared, kept: Kept): Either[String, ExecutionResult] =
        Left(s"$name takes no result that was kept")

    /** [[restore]] of a refutation kept with another side of the backend
      * ([[KeptResults.keptOnAnotherSide]]), which the tactic replays without the backend. Where the
      * refutation rests on what the old side computed, as Lean's evaluation of a predicate, it is
      * none with the new side: the tactic says why, and the backend is asked again.
      */
    def restoreOnAnotherSide(prepared: Prepared, kept: Kept): Either[String, ExecutionResult] =
        restore(prepared, kept)
}

/** One reason a tactic cannot prepare a goal in its input language. */
enum CompatibilityIssue {

    /** The unsupported feature at `path`, with a backend-specific explanation. */
    case UnsupportedFeature(path: List[String], reason: String)
}

/** The incompatibilities reported while preparing a goal. */
final case class CompatibilityReport(issues: List[CompatibilityIssue]) {
    require(issues.nonEmpty, "a compatibility report must contain an issue")
}

/** The result of a tactic or verifier run. The verifier registers a theorem for a proven statement.
  */
enum VerificationResult {
    case Proven(proof: Proof)

    /** The statement holds within `bound`, on the inputs it says: a proof of a weaker statement,
      * which is no theorem, and is no lemma of another. A tactic gives it where it was asked for a
      * bounded check, as UPLC Blaster within a budget (`Budget.Within`).
      */
    case ProvenWithin(proof: Proof, bound: String)

    /** The statement holds where `proof.premises` hold: the contracts of the functions its programs
      * call, as a proof with calls as unknowns assumes them
      * (docs/design/verification-details/call-rule.md), and the statements the request gave it
      * ([[VerificationRequest.premises]]). A proof of a weaker statement: it is no theorem, and no
      * lemma of another, until a theorem of the verifier proves each of them, when the proof cites
      * it and is a proof of the statement. The verifier gives it, of a proof whose premises it
      * proves none of.
      */
    case ProvenAssuming(proof: Proof)
    case Refuted(proof: Proof)
    case Unsupported(report: CompatibilityReport)
    case Inconclusive(reason: String)
    case Failed(reason: String)

    /** The result in a few words, for the message of a test that asserts another: what a proof
      * cites, what it assumes that is not proved, the counterexample of a refutation, or why there
      * is no result.
      */
    def show: String = this match
        case Proven(proof) =>
            proof.usedLemmas match
                case Nil    => "a proof"
                case lemmas => lemmas.map(_.statement.name).mkString("a proof citing ", ", ", "")
        case ProvenWithin(proof, bound) =>
            s"a proof within $bound${Clause.assuming(proof.premises)}"
        case ProvenAssuming(proof) =>
            s"a proof${Clause.assuming(proof.premises)}, which are not proved"
        case Refuted(proof) =>
            proof.artifact.shownCounterexample match
                case Nil    => "a refutation"
                case values => values.mkString("a refutation, replayed with ", ", ", "")
        case Inconclusive(reason) => s"no result: $reason"
        case Failed(reason)       => s"a failure: $reason"
        case Unsupported(report)  => s"an unsupported statement: $report"

    /** Whether the statement is proved: a theorem of the verifier. */
    def isProven: Boolean = this match
        case Proven(_) => true
        case _         => false

    /** Whether the statement is proved within a bound ([[ProvenWithin]]), which is no theorem. */
    def isProvenWithin: Boolean = this match
        case ProvenWithin(_, _) => true
        case _                  => false

    /** Whether the statement is proved where contracts or statements that are not proved hold
      * ([[ProvenAssuming]]), which is no theorem.
      */
    def isProvenAssuming: Boolean = this match
        case ProvenAssuming(_) => true
        case _                 => false

    /** Whether the statement is refuted, with a counterexample. */
    def isRefuted: Boolean = this match
        case Refuted(_) => true
        case _          => false

    /** Whether the tactic came to no result, as where Lean did not finish. */
    def isInconclusive: Boolean = this match
        case Inconclusive(_) => true
        case _               => false

    /** Whether the tactic failed, as where Lean reported an error. */
    def isFailed: Boolean = this match
        case Failed(_) => true
        case _         => false

    /** Whether the result is the one `expected` says: a proof, or a refutation. */
    def meets(expected: ExpectedOutcome): Boolean = expected match
        case ExpectedOutcome.Valid     => isProven
        case ExpectedOutcome.Falsified => isRefuted

    /** Whether the result is the one `statement` was declared to give: a proof of a statement, a
      * refutation of a negative control ([[Verifier.refute]]).
      */
    def meets(statement: Statement): Boolean = meets(statement.expected)

    /** Why the tactic came to no result or failed, or why the statement is unsupported. */
    def why: Option[String] = this match
        case Inconclusive(reason) => Some(reason)
        case Failed(reason)       => Some(reason)
        case Unsupported(report)  => Some(report.issues.mkString("; "))
        case Proven(_)            => None
        case ProvenWithin(_, _)   => None
        case ProvenAssuming(_)    => None
        case Refuted(_)           => None
}

/** A result produced after successful preparation. Its type excludes
  * [[VerificationResult.Unsupported]].
  */
type ExecutionResult = VerificationResult.Proven | VerificationResult.ProvenWithin |
    VerificationResult.ProvenAssuming | VerificationResult.Refuted |
    VerificationResult.Inconclusive | VerificationResult.Failed

/** Opaque evidence that a tactic successfully prepared a statement in a particular verifier. */
final class PreparedRun private[verify] (
    private[verify] val verifier: Verifier,
    val statement: Statement,
    val tacticName: String,
    private[verify] val execute: () => ExecutionResult,
    /** What the tactic says the statement is ([[StatementIdentity]]), where it says. */
    private[verify] val identity: () => Option[StatementIdentity],
    /** The tactic, which tells of another statement whether it is the same as this one. */
    private[verify] val tactic: Tactic,
    /** The statements the run assumes ([[VerificationRequest.premises]]). */
    private[verify] val premises: List[Statement] = Nil
)

/** A runtime context for functions, named statements, and proved lemmas.
  *
  * Proof and refutation artifacts carry backend-specific data, including the checked target
  * identity when needed. Tactics decide whether artifacts and imported lemmas are compatible. The
  * verifier checks registration and explicit function calls.
  */
final class Verifier private (results: Option[KeptResults]) {
    private var functionTable: FunctionTable = FunctionTable.empty
    private var declarations: Map[String, Statement] = Map.empty
    private var proven: Map[String, Theorem] = Map.empty

    /** The clauses of functions' code that each statement states, by the statement's name: those
      * [[guarantees]] states, and those of a contract read from the code.
      */
    private var stating: Map[String, Set[Clause]] = Map.empty

    /** The statements that state a contract read from the code as a whole, by their names
      * ([[statement]] and [[contract]] of a contract): the theorem cited of a clause where several
      * state it ([[cited]]).
      */
    private var ofContracts: Set[String] = Set.empty

    /** The statement [[guarantees]] declared of each clause it states on its own. */
    private var guaranteeByClause: Map[Clause, Statement] = Map.empty

    /** The statement [[guarantees]] declared of `clause`, as a test finds the clause by its
      * condition: `verifier.guaranteeOf(clause(f)(condition))` ([[Props.clause]]). It throws where
      * there is none: where `guarantees` was not asked of the function, or could not state the
      * clause.
      */
    def guaranteeOf(clause: Clause): Statement =
        guaranteeByClause.getOrElse(
          clause,
          throw new NoSuchElementException(
            s"no statement of the clause ${clause.where}: " +
                unstatable.getOrElse(
                  clause,
                  "guarantees was not asked of the function whose code states it"
                )
          )
        )

    /** The clauses of the specs `proof` assumes: those the lemmas it cites state, of the functions
      * whose calls it took as unknowns, and those it assumes that no theorem proves. A precondition
      * is none of them: the call rule does not assume it
      * (docs/design/verification-details/call-rule.md).
      */
    def clausesAssumed(proof: Proof): Set[Clause] =
        proof.usedLemmas
            .flatMap(lemma => stating.getOrElse(lemma.statement.name, Set.empty))
            .toSet ++
            proof.premises.collect { case clause: Clause => clause }

    /** The statements proved only where contracts that no theorem proves hold
      * ([[VerificationResult.ProvenAssuming]]), with the clauses of those contracts.
      */
    private var assuming: Map[String, List[Assumption]] = Map.empty

    /** The tactic that proved each theorem, by the statement's name: what says whether another
      * statement is the same as it.
      */
    private var provedBy: Map[String, Tactic] = Map.empty

    /** The theorems by what the tactics that proved them say they are. */
    private var provedAs: Map[StatementIdentity, Theorem] = Map.empty

    /** The statements declared not proved, with the reasons ([[open]]). */
    private var opened: Map[String, String] = Map.empty

    /** The clauses declared not proved by their places, the function and the line, with the reasons
      * ([[open]]).
      */
    private var openedClauses: Map[(String, Int), String] = Map.empty

    /** The clauses [[guarantees]] made no statement of, with the reason. */
    private var unstatable: Map[Clause, String] = Map.empty

    /** The calls [[obligations]] made no statement of, by the caller's and the callee's names, with
      * the reasons.
      */
    private var unstatedCalls: Map[(String, String), List[String]] = Map.empty

    def functions: FunctionTable = functionTable
    def statements: Iterable[Statement] = declarations.values
    def theorems: Iterable[Theorem] = proven.values

    def addFunction(definition: FunctionDef[?, ?]): Unit =
        functionTable = functionTable + definition

    /** Adds all entries together; a conflicting name leaves the old table intact. */
    def addFunctions(table: FunctionTable): Unit = {
        val updated = table.definitions.foldLeft(functionTable)(_ + _)
        functionTable = updated
    }

    def statement(name: String, prop: Prop): Statement = declare(name, prop, Origin.Explicit)

    /** Declares a negative control: a statement expected to be refuted, with a counterexample
      * replayed in the semantics of the code (docs/design/verification-overview.md §5.2). A control
      * shows that the statements beside it can fail, and so are not proved for a reason that has
      * nothing to do with the code. A refuted statement is no theorem.
      */
    def refute(name: String, prop: Prop): Statement =
        declare(name, prop, Origin.Explicit, ExpectedOutcome.Falsified)

    /** `statement`, of another verifier, declared in this one as it is there: its name, its
      * proposition, where it comes from and what it is expected to give, so that a tactic lowers it
      * here as it would there. The functions it is of are to be added to this verifier.
      */
    def declare(statement: Statement): Statement =
        declared(
          new Statement(statement.name, statement.prop, statement.origin, statement.expected)
        )

    /** `contract` as a statement of its own, which is not the function's contract: no caller owes
      * its precondition. A contract read from the function's code ([[FunctionContract.inSource]]),
      * with `returnsWhen` or `failsWhen` added, checks the `ensures` and `ensuring` clauses it was
      * read from where the statement is proved ([[specifications]]).
      */
    def statement(name: String, contract: FunctionContract[?, ?]): Statement = {
        val declared = declare(name, contract.prop, Origin.Explicit)
        stating =
            stating.updated(name, contract.clauses.filter(_.kind != Clause.Kind.Expects).toSet)
        ofContracts += name
        declared
    }

    /** Declares the contract of a function, built by [[Props.contract]] or [[Props.totalContract]].
      * It is proved like any statement, and [[contracts]] finds it by its function.
      */
    def contract(name: String, contract: FunctionContract[?, ?]): Statement = {
        val declared = declare(name, contract.prop, Origin.Contract(contract))
        stating =
            stating.updated(name, contract.clauses.filter(_.kind != Clause.Kind.Expects).toSet)
        ofContracts += name
        declared
    }

    /** The contracts declared for `function`, by name. */
    def contracts(function: FunctionRef[?, ?]): List[Statement] =
        declarations.values
            .filter(_.origin match
                case Origin.Contract(contract) => contract.function == function
                case _                         => false)
            .toList
            .sortBy(_.name)

    /** Declares what the calls in `caller`'s code owe to the contracts of the functions they call:
      * for every call of a function with a declared contract, the statement that the call's
      * arguments satisfy that contract's precondition, whenever the call is reached
      * (prop-semantics.md §6). `caller` must be in the function table, with its SIR.
      */
    def obligations(caller: FunctionRef[?, ?]): CallObligations =
        declareObligations(caller, None, None)

    /** [[obligations]] of `caller`, a function of one parameter, over the values of it that
      * `parameter` says ([[Props.limitedData]]).
      */
    def obligations(caller: FunctionRef[?, ?], parameter: LimitedData): CallObligations =
        declareObligations(caller, None, Some(parameter))

    /** [[obligations]] of the function `callerContract` is about, where that contract's own
      * precondition holds: the calling function may assume what its callers establish. They are
      * named after the contract, not the function, so both can be declared in one verifier.
      */
    def obligations(callerContract: Statement): CallObligations =
        obligationsOf(callerContract, None)

    /** [[obligations]] of the function `callerContract` is about, a function of one parameter, over
      * the values of it that `parameter` says ([[Props.limitedData]]).
      */
    def obligations(callerContract: Statement, parameter: LimitedData): CallObligations =
        obligationsOf(callerContract, Some(parameter))

    private def obligationsOf(
        callerContract: Statement,
        parameter: Option[LimitedData]
    ): CallObligations = callerContract.origin match
        case Origin.Contract(contract) =>
            declareObligations(
              contract.function,
              Some(callerContract.name -> contract),
              parameter
            )
        case _ =>
            throw new IllegalArgumentException(s"${callerContract.name} is not a contract")

    /** Declares what the `ensures` and `ensuring` clauses in `function`'s code state
      * ([[scalus.cardano.onchain.plutus.prelude.Spec]]): for each clause, the statement that its
      * condition holds wherever the function returns through it. `function` must be in the function
      * table, with its SIR.
      *
      * A clause need not be at the head of the function's body, where [[FunctionContract.inSource]]
      * reads it as part of the function's contract. It is found on any path: in a branch, or in the
      * code of an `inline` method the function calls. That is where the clauses of a validator's
      * handlers are, once `validate` is compiled: a clause on `spend` says what holds of every
      * spend the script accepts.
      *
      * The statement is, over the function's parameters, `denotes(body) ==>: Prop(check)`: `check`
      * is the body cut along the path to the clause (as for [[obligations]]), with the clause's
      * condition in its place, about the value the clause is applied to.
      *
      * It is about the function alone, on every argument. The function's `Spec.expects` is no
      * check, so a clause that relies on it does not hold this way: declare it with
      * `guarantees(contract)`.
      *
      * Several clauses are also declared as one statement, [[StatedGuarantees.together]], named
      * `function/ensures`: a tactic then runs the function's body once for all of them.
      *
      * The statements are named after the function, `function/ensures#n`, and over a set of values
      * that has a name ([[LimitedData.named]]), after the function and the set,
      * `function[set]/ensures#n`: so the clauses of one function can be stated over several sets of
      * values in one verifier, as a validator's of every script context and of a few inputs.
      */
    def guarantees(function: FunctionRef[?, ?]): StatedGuarantees =
        declareGuarantees(function, None, None)

    /** [[guarantees]] of `function`, a function of one parameter, over the values of it that
      * `parameter` says ([[Props.limitedData]]): as for a validator's entry point, over the script
      * contexts whose collections are within limits.
      */
    def guarantees(function: FunctionRef[?, ?], parameter: LimitedData): StatedGuarantees =
        declareGuarantees(function, None, Some(parameter))

    /** [[guarantees]] of `function` over the values of its parameter that `parameter` says, each
      * stated with `connective`: with [[Connective.Rejects]], a clause that fails, as one that
      * reads a datum the function does not read, says nothing where it fails.
      */
    def guarantees(
        function: FunctionRef[?, ?],
        parameter: LimitedData,
        connective: Connective
    ): StatedGuarantees =
        declareGuarantees(function, None, Some(parameter), connective)

    /** [[guarantees]] of the function `contract` is about, where that contract's own precondition
      * holds: a clause may rely on what the function's callers establish. They are named after the
      * contract, not the function, so both can be declared in one verifier.
      */
    def guarantees(contract: Statement): StatedGuarantees = guaranteesOf(contract, None)

    /** [[guarantees]] of the function `contract` is about, a function of one parameter, over the
      * values of it that `parameter` says ([[Props.limitedData]]).
      */
    def guarantees(contract: Statement, parameter: LimitedData): StatedGuarantees =
        guaranteesOf(contract, Some(parameter))

    private def guaranteesOf(
        contract: Statement,
        parameter: Option[LimitedData]
    ): StatedGuarantees = contract.origin match
        case Origin.Contract(stated) =>
            declareGuarantees(stated.function, Some(contract.name -> stated), parameter)
        case _ =>
            throw new IllegalArgumentException(s"${contract.name} is not a contract")

    /** The variables of a statement about the function of `body`: its parameters, each a variable
      * of its type, but for a function of one parameter that `parameter` says, which is a
      * [[Props.forAllDataLimited]] variable ([[Props.limitedData]]) where it has limits, and one of
      * its type, as a [[Props.forAllData]] variable is, where it has none
      * ([[Props.unlimitedData]]).
      */
    private def variablesOf(
        function: FunctionRef[?, ?],
        body: Obligations.Body,
        parameter: Option[LimitedData]
    ): List[PropExpr.Ident[Any]] = parameter match
        case None => body.variables
        case Some(limited) =>
            body.variables match
                // By what they show: the parameter's type is the function's SIR's, and `limited`'s
                // is compiled apart, so their annotations differ.
                case List(variable) if variable.tp.show == limited.tp.show =>
                    limited.decoder match
                        case Some(decoder) =>
                            List(DataEncoding.encodedVariable(variable, decoder, limited.limits))
                        case None => List(variable)
                case List(variable) =>
                    throw new IllegalArgumentException(
                      s"${function.displayName} takes a ${variable.tp.show}, and the values that " +
                          s"meet the limits are of ${limited.tp.show}"
                    )
                case variables =>
                    throw new IllegalArgumentException(
                      s"${function.displayName} takes ${variables.size} parameters: limits are of " +
                          "the one parameter of a function"
                    )

    /** The precondition of `contract` over the parameters of the function it is about. */
    private def assumption(contract: FunctionContract[?, ?], parameters: List[SIR.Var]): Prop =
        Props.renameVariables(
          contract.expects,
          contract.variables.map(_.name).zip(parameters.map(_.name)).toMap
        )

    private def declareGuarantees(
        function: FunctionRef[?, ?],
        premise: Option[(String, FunctionContract[?, ?])],
        parameter: Option[LimitedData],
        connective: Connective = Connective.Implies
    ): StatedGuarantees = {
        val definition = functionTable(function)
        val body = Obligations.body(definition, definition(Representation.Sir))
        val owner = ownerName(premise.fold(function.displayName)(_._1), parameter)
        require(
          !declarations.keys.exists(name =>
              name == s"$owner/ensures" || name.startsWith(s"$owner/ensures#")
          ),
          s"the guarantees of $owner are declared already: to state them over another set of " +
              "values, name the set (LimitedData.named)"
        )
        val assumed = premise.map((_, contract) => assumption(contract, body.parameters))
        // The variables, whether or not there is a clause: a parameter that does not fit is
        // refused at once.
        val variables = variablesOf(function, body, parameter)
        // Where the function returns, `conclusion` holds, over its parameters.
        def statedAs(conclusion: Prop): Prop = {
            val returns = Prop.Denotes(PropExpr.SIRExpr[Any](body.wrapped(body.term)))
            val returned = connective match
                case Connective.Implies => Prop.Implies(returns, conclusion)
                case Connective.Rejects => Prop.Rejects(returns, conclusion)
            val guarded = assumed.fold(returned)(Prop.Implies(_, returned))
            variables.foldRight[Prop](guarded)(Prop.Forall(_, _))
        }
        val statements = List.newBuilder[Statement]
        val unsupported = List.newBuilder[String]
        // The condition of each clause that has a statement, where the clause is, and its line.
        val conditions = List.newBuilder[(Prop, Int)]
        // The clauses that have a statement.
        val stated = List.newBuilder[Clause]
        // The `ensures` and `ensuring` clauses, numbered as [[specifications]] numbers them. A
        // `returnsWhen` says where the function returns, and not what holds there: its contract
        // states it ([[FunctionContract.inSource]]).
        val clauses = clausesIn(
          function.name,
          body.term,
          loopingAround(definition(Representation.Sir))
        ).filter((_, clause) =>
            clause.kind != Clause.Kind.Expects && clause.kind != Clause.Kind.ReturnsWhen
        )
        clauses.zipWithIndex.foreach { case (((site, inLambda), clause), index) =>
            // Where the code states the clause: `Spec.ensures` is inline, and its call is at its
            // own definition ([[Clause.at]]).
            val line = clause.line
            val where = s"the clause of $owner at line $line"
            def cannot(reason: String): Unit = {
                unsupported += s"$where $reason"
                unstatable = unstatable.updated(clause, s"it is $reason")
            }
            // The condition in the clause's place: about the value `ensuring` is applied to, or
            // about nothing but the variables in scope, for `ensures`.
            val atClause = site.arguments match
                case List(value, SIR.LamAbs(result, condition, Nil, _)) =>
                    Some(Obligations.bind(result, value, condition))
                case List(SIR.LamAbs(unit, condition, Nil, _)) =>
                    Some(Obligations.bind(unit, Obligations.unit, condition))
                case _ => None
            (atClause, inLambda) match
                case (_, true) => cannot("inside a function value, which is not supported")
                case (Some(condition), false) =>
                    Obligations.slice(body.term, site.node, condition) match
                        case Some(check) =>
                            val holds = Prop.Bool(PropExpr.SIRExpr[Boolean](body.wrapped(check)))
                            conditions += holds -> line
                            stated += clause
                            val name = s"$owner/ensures#${index + 1}"
                            val declared = declare(
                              name,
                              statedAs(holds),
                              Origin.Guarantee(function, line)
                            )
                            statements += declared
                            guaranteeByClause = guaranteeByClause.updated(clause, declared)
                            stating = stating.updated(name, Set(clause))
                        case None => cannot("not found on a path")
                case (None, false) =>
                    cannot(
                      "of a condition that is no function literal, as in body.ensuring(r => ...)"
                    )
        }
        // A precondition is part of the contract where the body starts with it. One that is
        // written after another statement is erased from the script like the rest, and is in no
        // contract: no caller owes it, and nothing checks it where the script runs.
        Obligations
            .sites(body.term, Map(Obligations.Expects -> 1))
            .drop(Specifications.expected(body.term, function.displayName))
            .foreach { (site, _) =>
                unsupported += s"the precondition of ${function.displayName} at line " +
                    s"${Obligations.line(site)} is not at the start of the body: it is no part " +
                    "of the contract, and nothing checks it in the script"
            }
        val each = statements.result()
        val together = each match
            case Nil        => None
            case List(only) => Some(only)
            case _ =>
                val (all, lines) = conditions.result().unzip
                val name = s"$owner/ensures"
                val declared = declare(
                  name,
                  statedAs(all.reduce(Prop.And(_, _))),
                  Origin.Guarantees(function, lines)
                )
                stating = stating.updated(name, stated.result().toSet)
                Some(declared)
        StatedGuarantees(each, unsupported.result(), together)
    }

    /** The name the statements of a function or a contract are named after: with the name of the
      * set of values they are of, where it has one ([[LimitedData.named]]), as
      * `validate[few_inputs]`.
      */
    private def ownerName(owner: String, parameter: Option[LimitedData]): String =
        parameter.flatMap(_.name).fold(owner)(of => s"$owner[$of]")

    private def declareObligations(
        caller: FunctionRef[?, ?],
        premise: Option[(String, FunctionContract[?, ?])],
        parameter: Option[LimitedData]
    ): CallObligations = {
        val definition = functionTable(caller)
        val specified = Obligations.body(definition, definition(Representation.Sir))
        // The calls of the function's code: a call in a specification clause is never made.
        val body = specified.copy(term = EraseSpecifications(specified.term))
        val contracts = declarations.values.toList
            .sortBy(_.name)
            .flatMap(statement =>
                statement.origin match
                    case Origin.Contract(contract) => Some(statement -> contract)
                    case _                         => None
            )
            .groupBy(_._2.function.name)
        val arities = contracts.map((name, declared) => name -> declared.head._2.variables.size)
        val parameters = variablesOf(caller, body, parameter)
        val owner = ownerName(premise.fold(caller.displayName)(_._1), parameter)
        require(
          !declarations.keys.exists(name =>
              contracts.values.flatten.exists((declared, _) =>
                  name.startsWith(s"$owner/${declared.name}#")
              )
          ),
          s"the obligations of $owner are declared already: to state them over another set of " +
              "values, name the set (LimitedData.named)"
        )
        val assumed = premise.map((_, contract) => assumption(contract, body.parameters))
        val statements = List.newBuilder[Statement]
        val unsupported = List.newBuilder[String]
        for
            ((site, inLambda), index) <- Obligations.sites(body.term, arities).zipWithIndex
            (declared, contract) <- contracts(site.callee)
        do
            val callee = contract.function
            val variables = contract.variables
            val line = Obligations.line(site)
            val where =
                s"${ownerName(caller.displayName, parameter)} calls ${callee.displayName} at " +
                    s"line $line"
            def cut(atSite: SIR): Option[SIR] =
                Obligations
                    .slice(
                      body.term,
                      site.node,
                      Obligations.bind(variables, site.arguments, atSite)
                    )
                    .map(body.wrapped)
            def cannot(reason: String): Unit = {
                unsupported += s"$where$reason"
                val key = caller.name -> callee.name
                val written =
                    s"${caller.displayName} calls ${callee.displayName} at line $line$reason"
                val known = unstatedCalls.getOrElse(key, Nil)
                if !known.contains(written) then
                    unstatedCalls = unstatedCalls.updated(key, known :+ written)
            }
            (contract.expects, inLambda) match
                case (_, true) => cannot(" inside a function value, which is not supported")
                case (Prop.Bool(PropExpr.SIRExpr(expects)), false) =>
                    val obligation = for
                        reach <- cut(Obligations.truth)
                        check <- cut(expects)
                    yield Prop.Implies(
                      Prop.Denotes(PropExpr.SIRExpr[Any](reach)),
                      Prop.Bool(PropExpr.SIRExpr[Boolean](check))
                    )
                    obligation match
                        case Some(owed) =>
                            val guarded = assumed.fold(owed)(Prop.Implies(_, owed))
                            statements += declare(
                              s"$owner/${declared.name}#${index + 1}",
                              parameters.foldRight[Prop](guarded)(Prop.Forall(_, _)),
                              Origin.Obligation(caller, callee, declared.name, line)
                            )
                        case None => cannot(": the call was not found on a path")
                case _ =>
                    cannot(
                      s": the precondition of ${declared.name} is a statement, not a Boolean " +
                          "test, which is not supported"
                    )
        CallObligations(statements.result(), unsupported.result())
    }

    private def declare(
        name: String,
        prop: Prop,
        origin: Origin,
        expected: ExpectedOutcome = ExpectedOutcome.Valid
    ): Statement = {
        require(name.trim.nonEmpty, "a statement name must be non-empty")
        require(
          !name.startsWith("#"),
          s"a statement name that begins with # is a content's (statement(prop)), not $name"
        )
        declared(new Statement(name, prop, origin, expected))
    }

    private def declared(statement: Statement): Statement = {
        val name = statement.name
        require(!declarations.contains(name), s"a statement named $name is already declared")
        require(!proven.contains(name), s"a theorem named $name is already available")
        declarations = declarations.updated(name, statement)
        statement
    }

    /** Declares a statement named by its content ([[Statement]]): the same content is the same
      * statement, wherever it is stated, and declaring it again gives the statement declared, or
      * the one of a theorem of that content that was imported ([[addTheorem]]).
      */
    def statement(prop: Prop): Statement = byContent(prop, ExpectedOutcome.Valid)

    /** A negative control named by its content ([[refute]], [[statement]]). */
    def refute(prop: Prop): Statement = byContent(prop, ExpectedOutcome.Falsified)

    private def byContent(prop: Prop, expected: ExpectedOutcome): Statement = {
        val name = s"#${PropIdentity.of(prop)}"
        declarations.get(name).orElse(proven.get(name).map(_.statement)) match
            case Some(stated) =>
                require(
                  stated.expected == expected,
                  s"the statement $name is declared both as a statement and as a negative control"
                )
                declarations = declarations.updated(name, stated)
                stated
            case None => declared(new Statement(name, prop, Origin.Explicit, expected))
    }

    /** Imports a theorem proved in another context for use as a lemma. A statement named by its
      * content is the same wherever it is stated: its theorem is taken where a statement of that
      * content is declared here, or proved, already.
      */
    def addTheorem(theorem: Theorem): Unit = {
        val name = theorem.statement.name
        def same(statement: Statement): Boolean =
            (statement eq theorem.statement) ||
                (statement.byContent && statement.expected == theorem.statement.expected)
        require(
          declarations.get(name).forall(same),
          s"a different statement named $name is already declared"
        )
        proven.get(name) match
            case Some(existing) if !same(existing.statement) =>
                throw new IllegalArgumentException(
                  s"a different theorem named $name is already available"
                )
            case _ => proven = proven.updated(name, theorem)
    }

    /** The goal a tactic is given for `statement`: the statement, the functions, and the theorems
      * proved so far, which are its lemmas.
      */
    private[verify] def goalOf(statement: Statement): Goal = {
        // A statement is no lemma of its own, as where one that is proved is stated again.
        val lemmas = proven.values.filter(_.statement.name != statement.name)
        Goal(statement, functionTable, lemmas.toList.sortBy(_.statement.name))
    }

    /** The goal of `statement` with `premises` ([[VerificationRequest.premises]]): its statement is
      * `statement` with them as its premises ([[Verifier.premised]]). Left where one is no premise
      * of it.
      */
    private[verify] def goalOf(
        statement: Statement,
        premises: List[Statement]
    ): Either[String, Goal] =
        Verifier
            .premised(statement, premises)
            .map(premised => goalOf(statement).copy(statement = premised))

    /** Checks that `tactic` supports the complete goal and, if so, returns opaque evidence that can
      * be passed to [[prove]]. Function representations and available lemmas are captured now.
      */
    def prepare(statement: Statement, tactic: Tactic): Either[CompatibilityReport, PreparedRun] =
        prepare(statement, tactic, Nil)

    /** [[prepare]], with `premises` the run assumes ([[VerificationRequest.premises]]). */
    def prepare(
        statement: Statement,
        tactic: Tactic,
        premises: List[Statement]
    ): Either[CompatibilityReport, PreparedRun] = {
        require(
          declarations.get(statement.name).exists(_ eq statement),
          s"statement ${statement.name} is not registered in this verifier"
        )
        goalOf(statement, premises) match
            case Left(reason) =>
                Left(
                  CompatibilityReport(
                    List(CompatibilityIssue.UnsupportedFeature(List(statement.name), reason))
                  )
                )
            case Right(goal) =>
                tactic.prepare(goal).map { prepared =>
                    new PreparedRun(
                      this,
                      statement,
                      tactic.name,
                      () => run(tactic)(statement, prepared),
                      () => identityOf(tactic)(prepared),
                      tactic,
                      premises
                    )
                }
    }

    /** Runs `tactic` on a prepared statement, with the results that are kept
      * (docs/design/verification-overview.md §5.6): a result that was kept for the statement as it
      * is now need not be asked of the backend again.
      */
    private def run(tactic: Tactic)(
        statement: Statement,
        prepared: tactic.Prepared
    ): ExecutionResult = {
        val name = statement.name
        results.flatMap(kept => tactic.fingerprint(prepared).map(kept -> _)) match
            case None => tactic.run(prepared)
            case Some((kept, fingerprint)) =>
                val earlier = kept.lookup(name, tactic.name, fingerprint)
                // Where nothing is kept for the statement as it is now, what was kept for it with
                // the backend's old side, as before an update of its library, is no result, but a
                // start. A refutation there is one the tactic checks again without the backend.
                lazy val former =
                    if earlier.isDefined then None
                    else kept.keptOnAnotherSide(name, tactic.name, fingerprint)
                // What the tactic takes of what is kept, or why it does not take it.
                lazy val restored: Option[Either[String, ExecutionResult]] =
                    earlier.map(tactic.restore(prepared, _))
                lazy val formerRefutation: Option[Either[String, ExecutionResult]] =
                    former
                        .filter(_.result == Kept.Result.Refuted)
                        .map(tactic.restoreOnAnotherSide(prepared, _))
                def taken: Option[ExecutionResult] =
                    restored.flatMap(_.toOption).orElse(formerRefutation.flatMap(_.toOption))
                // Where neither is kept, what was kept under the statement's name for another
                // statement is a start too, as the budget a search found for it: it is tried
                // first, and stands for nothing where it decides nothing.
                def start: Option[Kept] =
                    earlier.orElse(former).orElse(kept.keptUnderName(name, tactic.name))
                def asked: ExecutionResult = tactic.run(prepared, start)
                def keeping(result: ExecutionResult): ExecutionResult = {
                    tactic
                        .keep(prepared, result)
                        .foreach(kept.keep(name, tactic.name, fingerprint, _))
                    result
                }
                kept.mode match
                    case KeptResults.Mode.Use =>
                        restored.flatMap(_.toOption).getOrElse {
                            formerRefutation
                                .flatMap(_.toOption)
                                .map(keeping)
                                .getOrElse(keeping(asked))
                        }
                    case KeptResults.Mode.Frozen =>
                        taken.getOrElse {
                            val why = kept.stale(name, tactic.name, fingerprint)
                            val untaken = restored.orElse(formerRefutation).flatMap(_.left.toOption)
                            VerificationResult.Inconclusive(
                              s"${KeptResults.stale}: $why" + untaken.fold("")(reason =>
                                  s": $reason"
                              )
                            )
                        }
                    case KeptResults.Mode.Recalculate =>
                        val result = asked
                        val now = tactic.keep(prepared, result)
                        earlier match
                            case Some(before) if !now.exists(_.result == before.result) =>
                                VerificationResult.Failed(
                                  s"the result kept for $name is ${before.result}, and this run " +
                                      s"gives ${Verifier.outcome(result)}"
                                )
                            // The result that is kept, with the same notes: the entry stays as
                            // it is, whichever counterexample this run came to. So a file that
                            // changes in such a run had an entry that was missing or stale.
                            case Some(before) if now.exists(_.notes == before.notes) => result
                            case _ => keeping(result)
    }

    /** Runs an already compatible tactic and registers a successful theorem for later goals. */
    def prove(prepared: PreparedRun): ExecutionResult = {
        require(prepared.verifier eq this, "the prepared run belongs to another verifier")
        // A proof uses only the theorems the verifier has, and says how it was found.
        def checked(proof: Proof): Unit = {
            proof.usedLemmas.foreach { lemma =>
                require(
                  proven.get(lemma.statement.name).exists(_ eq lemma),
                  s"tactic ${prepared.tacticName} used an unavailable lemma ${lemma.statement.name}"
                )
            }
            require(
              proof.artifact != null,
              s"tactic ${prepared.tacticName} supplied no proof artifact"
            )
        }
        val name = prepared.statement.name
        // The statements the run assumed are premises of its proof, as the contracts are.
        def premised(proof: Proof): Proof =
            if prepared.premises.isEmpty then proof
            else
                Proof(
                  proof.artifact,
                  proof.usedLemmas,
                  (proof.premises ++ prepared.premises.map(Assumption.Stated(_))).distinct
                )
        prepared.execute() match
            case VerificationResult.Proven(found) =>
                val proof = cited(premised(found), name)
                checked(proof)
                // A proof that rests on contracts no theorem here proves is of a weaker statement:
                // no theorem is registered, so that no later proof rests on them unawares.
                if proof.premises.nonEmpty then
                    assuming = assuming.updated(name, proof.premises)
                    VerificationResult.ProvenAssuming(proof)
                else
                    assuming = assuming - name
                    val theorem = new Theorem(prepared.statement, proof)
                    proven = proven.updated(name, theorem)
                    provedBy = provedBy.updated(name, prepared.tactic)
                    prepared
                        .identity()
                        .foreach(identity => provedAs = provedAs.updated(identity, theorem))
                    VerificationResult.Proven(proof)
            // A proof within a bound is of a weaker statement: no theorem is registered.
            case VerificationResult.ProvenWithin(found, bound) =>
                val proof = cited(premised(found), prepared.statement.name)
                checked(proof)
                VerificationResult.ProvenWithin(proof, bound)
            case assumed @ VerificationResult.ProvenAssuming(_) => assumed
            case VerificationResult.Refuted(proof)              => VerificationResult.Refuted(proof)
            case inconclusive @ VerificationResult.Inconclusive(_) => inconclusive
            case failed @ VerificationResult.Failed(_)             => failed
    }

    /** `proof`, with each of its premises that a theorem of this verifier proves cited as that
      * lemma. Of a clause: the theorem of a statement that states it ([[statement]] of a contract
      * read from the code), of every value, as the premise is assumed of every call; of several,
      * the one that rests on the fewest contracts, then the statement of the function's contract,
      * and then the first by name. Of a statement the request gave ([[Assumption.Stated]]): its own
      * theorem, of the same name and the same proposition, of every value. None of `proving`, the
      * statement the proof is of. The others stay its premises; what a lemma rests on, the proof
      * rests on ([[Proof.assumed]]).
      */
    private def cited(proof: Proof, proving: String): Proof = {
        if proof.premises.isEmpty then proof
        else
            // A statement is no lemma of its own, as an earlier proof of it would be.
            val byClause = proven.values.toList
                .filter(theorem =>
                    theorem.statement.name != proving &&
                        limitsOf(theorem.statement.prop).isEmpty
                )
                .flatMap(theorem =>
                    stating.getOrElse(theorem.statement.name, Set.empty).map(_ -> theorem)
                )
                .groupBy(_._1)
                .map((clause, stating) =>
                    // The statement of the contract before a guarantee of the clause: a suite proves
                    // a contract's first where a proof assumes it (LeanProofs.provedBy), in each
                    // test that runs that proof, and a guarantee in a test of its own, which may not
                    // have run. So which tests ran does not change the lemma, nor the module of the
                    // proof, which cites it.
                    clause -> stating
                        .map(_._2)
                        .minBy(theorem =>
                            (
                              theorem.proof.assumed.size,
                              !ofContracts.contains(theorem.statement.name),
                              theorem.statement.name
                            )
                        )
                )
            // A statement given as a premise is cited by a theorem of it: of the same name and the
            // same proposition, of every value.
            val byStatement: Map[Assumption, Theorem] = proof.premises.collect {
                case stated @ Assumption.Stated(premise)
                    if premise.name != proving && proven
                        .get(premise.name)
                        .exists(theorem =>
                            ((theorem.statement eq premise) || theorem.statement.prop == premise.prop) &&
                                limitsOf(theorem.statement.prop).isEmpty
                        ) =>
                    stated -> proven(premise.name)
            }.toMap
            val byPremise: Map[Assumption, Theorem] =
                byStatement ++ byClause.map((clause, theorem) => (clause: Assumption) -> theorem)
            val (proved, open) = proof.premises.partition(byPremise.contains)
            val lemmas =
                proved.map(byPremise).filterNot(lemma => proof.usedLemmas.exists(_ eq lemma))
            Proof(proof.artifact, proof.usedLemmas ++ lemmas.distinct, open)
    }

    /** What `tactic` says a statement it prepared is. */
    private def identityOf(tactic: Tactic)(prepared: tactic.Prepared): Option[StatementIdentity] = {
        tactic
            .identity(prepared)
            .map((statement, programs) => StatementIdentity(tactic.name, statement, programs))
    }

    /** What each tactic that proved something says of a statement, once for each: by the tactic
      * itself, as two tactics of one name may tell differently, as one with a fixed plan does.
      */
    private val identities =
        new java.util.IdentityHashMap[Tactic, scala.collection.mutable.Map[
          String,
          Option[StatementIdentity]
        ]]()

    private def identityOf(statement: Statement, tactic: Tactic): Option[StatementIdentity] = {
        val known = Option(identities.get(tactic)).getOrElse {
            val made = scala.collection.mutable.Map.empty[String, Option[StatementIdentity]]
            identities.put(tactic, made)
            made
        }
        known.getOrElseUpdate(
          statement.name,
          tactic.prepare(goalOf(statement)).toOption.flatMap(identityOf(tactic)(_))
        )
    }

    /** The tactics that proved something, each once. */
    private def provers: List[Tactic] = {
        provedBy.values.foldLeft(List.empty[Tactic])((found, tactic) =>
            if found.exists(_ eq tactic) then found else tactic :: found
        )
    }

    /** Declares that `statement` is not proved, for `reason`: a clause it states, or one whose
      * statement a tactic finds the same as it, is open ([[specifications]]), and not unchecked.
      */
    def open(statement: Statement, reason: String): Unit = {
        require(
          declarations.get(statement.name).exists(_ eq statement),
          s"statement ${statement.name} is not registered in this verifier"
        )
        opened = opened.updated(statement.name, reason)
    }

    /** Declares that the clauses at `line` of the code of `function` are not proved, for `reason`:
      * for a clause no statement can be made of, as one inside a function value ([[specifications]]
      * says the line of each).
      */
    def open(function: FunctionRef[?, ?], line: Int, reason: String): Unit = {
        require(
          functionTable.contains(function.name),
          s"function ${function.name} is not registered in this verifier"
        )
        openedClauses = openedClauses.updated(function.name -> line, reason)
    }

    /** The definitions linked around a function's code that loop ([[Specifications.looping]]),
      * found once for each code: a verifier asks them of every function, each time it lists its
      * specifications.
      */
    private val loopingOf = new java.util.IdentityHashMap[SIR, Map[String, Int]]()

    /** Of a function's code, as linked: a definition's code is computed once, so it is its own key.
      */
    private def loopingAround(sir: SIR): Map[String, Int] = {
        synchronized {
            Option(loopingOf.get(sir)).getOrElse {
                val loops = Specifications.loopingAround(Wrappers.of(sir)._1)
                loopingOf.put(sir, loops)
                loops
            }
        }
    }

    /** The clauses in `term`, the code of the function `function`, with their sites: each numbered
      * by its occurrence, of its place, in the order of the code ([[Clause]]). `loops` are the
      * definitions linked around the code that loop ([[Specifications.looping]]).
      */
    private def clausesIn(
        function: String,
        term: SIR,
        loops: Map[String, Int]
    ): List[((Obligations.Site, Boolean), Clause)] = {
        val seen = scala.collection.mutable.Map.empty[(String, Int, Int, Clause.Kind), Int]
        // A contract stated around a walk, a loop or a call of a definition that loops, is the
        // walk's, as an inline function's is where it is inlined: the function's clauses are no
        // guarantees of the code it is inlined into.
        val ofLoops = Specifications.loopClauses(term, loops, Specifications.inLibrary)
        Obligations
            .sites(term, clauseArities)
            .filterNot(found => ofLoops.contains(found._1.node))
            .flatMap { found =>
                Clause.kindOf(found._1.callee).map { kind =>
                    val first = Clause.at(found._1.node, kind, function, 1)
                    val place = (first.file, first.line, first.column, kind)
                    val occurrence = seen.getOrElse(place, 0) + 1
                    seen(place) = occurrence
                    found -> first.copy(occurrence = occurrence)
                }
            }
    }

    private val clauseArities =
        Map(
          Obligations.Ensures -> 1,
          Obligations.Ensuring -> 2,
          Obligations.Expects -> 1,
          Obligations.ReturnsWhen -> 1
        )

    /** Whether the code of a function here states a clause of a specification: whether
      * [[specifications]] has any, without saying how each stands.
      */
    def statesClauses: Boolean = {
        functionTable.definitions.exists(definition =>
            definition
                .get(Representation.Sir)
                .exists(sir => Obligations.sites(sir, clauseArities).nonEmpty)
        )
    }

    /** Every clause of the specifications of the functions here, where their code states them, and
      * how each stands: proved, open, owed by no caller here, or unchecked.
      *
      * An `ensures` or `ensuring` clause is proved by a theorem that states it: one [[guarantees]]
      * declared, or a contract read from the function's code ([[contract]], or [[statement]] of a
      * contract). A theorem also proves a clause where the tactic that proved it finds it the same
      * statement as one that states the clause: the same proposition, about the same programs. So a
      * statement written in other words checks the clause, and the clause is in the code of the
      * statement either way. A proof of a statement with limits is of the values within them, and
      * the status says so. A clause none proves is open where such a statement is declared open, or
      * where the clause is ([[open]]).
      *
      * An `expects` clause is a precondition its function's callers owe: it is proved where every
      * call of the function by a function here has its obligation stated ([[obligations]]) and
      * proved, and owed by no caller where no function here calls it.
      */
    def specifications: List[Specification] = {
        val found = List.newBuilder[(Clause, FunctionDef[?, ?])]
        val unread = Set.newBuilder[String]
        for
            definition <- functionTable.definitions
            sir <- definition.get(Representation.Sir)
        do
            // Code that is no function of its declared parameters is not read for statements, and
            // its clauses can be none's: they are still clauses of it.
            val term =
                if Obligations.hasBody(definition, sir) then Obligations.body(definition, sir).term
                else
                    unread += definition.name
                    sir
            val loops = loopingAround(sir)
            clausesIn(definition.name, term, loops).foreach((_, clause) =>
                found += clause -> definition
            )
        val notRead = unread.result()
        found
            .result()
            .groupBy(_._1)
            .toList
            .map((clause, stating) => (clause, stating.map(_._2).distinctBy(_.name)))
            .sortBy((clause, _) =>
                (clause.file, clause.line, clause.column, clause.kind.ordinal, clause.occurrence)
            )
            .map((clause, functions) =>
                Specification(
                  clause,
                  functions.map(_.ref.displayName).sorted,
                  if clause.kind == Clause.Kind.Expects then expectsStatus(clause, functions)
                  else ensuresStatus(clause, functions, notRead)
                )
            )
    }

    /** The theorems as a status: the statements, the tactics, the proofs, and the limits of their
      * variables.
      */
    private def checkedBy(theorems: List[Theorem]): ClauseStatus.Checked = {
        ClauseStatus.Checked(
          theorems.map(_.statement.name),
          theorems
              .flatMap(theorem => provedBy.get(theorem.statement.name).map(_.name))
              .distinct
              .mkString(", "),
          theorems.flatMap(_.proof.kinds).toSet,
          theorems.flatMap(theorem => limitsOf(theorem.statement.prop)).distinct
        )
    }

    /** The limits of the variables of `prop` ([[Props.forAllDataLimited]]), as they read. */
    private def limitsOf(prop: Prop): List[String] = prop match
        case Prop.Forall(ident, body) =>
            val limits = DataEncoding.limits(ident.tp)
            val here =
                if limits.all.isEmpty then Nil else List(s"${ident.name}: ${limits.describe}")
            here ++ limitsOf(body)
        case Prop.Implies(premise, conclusion) => limitsOf(premise) ++ limitsOf(conclusion)
        case Prop.Rejects(premise, claim)      => limitsOf(premise) ++ limitsOf(claim)
        case Prop.And(left, right)             => limitsOf(left) ++ limitsOf(right)
        case Prop.Or(left, right)              => limitsOf(left) ++ limitsOf(right)
        case Prop.Iff(left, right)             => limitsOf(left) ++ limitsOf(right)
        case Prop.Not(inner)                   => limitsOf(inner)
        case _                                 => Nil

    /** A theorem that proves `statement`: the statement itself, or one that the tactic that proved
      * it finds the same.
      */
    private def provedFor(statement: Statement): Option[Theorem] = {
        proven.get(statement.name).orElse {
            provers.iterator
                .flatMap(tactic => identityOf(statement, tactic).flatMap(provedAs.get))
                .nextOption()
        }
    }

    /** An open statement, with its reason, that is `statement`, or that a tactic that proved
      * something finds the same as it.
      */
    private def openFor(statement: Statement): Option[ClauseStatus] = {
        opened.get(statement.name).map(ClauseStatus.Open(statement.name, _)).orElse {
            opened.iterator.collectFirst {
                case (name, reason) if provers.exists { tactic =>
                        val identity = identityOf(statement, tactic)
                        identity.nonEmpty && identity == identityOf(declarations(name), tactic)
                    } =>
                    ClauseStatus.Open(name, reason)
            }
        }
    }

    /** The clause declared open by its place, in the code of one of `functions`. */
    private def openClause(
        clause: Clause,
        functions: List[FunctionDef[?, ?]]
    ): Option[ClauseStatus] = {
        functions.iterator
            .flatMap(function => openedClauses.get(function.name -> clause.line))
            .nextOption()
            .map(ClauseStatus.Open("", _))
    }

    private def ensuresStatus(
        clause: Clause,
        functions: List[FunctionDef[?, ?]],
        notRead: Set[String]
    ): ClauseStatus = {
        val candidates = stating
            .collect { case (name, clauses) if clauses(clause) => declarations(name) }
            .toList
            .sortBy(_.name)
        // A proof of every value first, then one of the fewest limits: the names, as of the sets of
        // values, say nothing of which is stronger.
        candidates
            .flatMap(provedFor)
            .sortBy(theorem => limitsOf(theorem.statement.prop).size)
            .headOption match
            case Some(theorem) => checkedBy(List(theorem))
            case None =>
                candidates.iterator
                    .flatMap(openFor)
                    .nextOption()
                    .orElse(openClause(clause, functions))
                    .getOrElse {
                        val unreadIn = functions.map(_.name).filter(notRead)
                        val missing = unstatable.get(clause) match
                            case Some(reason) =>
                                s"$reason, so no statement states it: declare it open with " +
                                    s"verifier.open(function, ${clause.line}, reason)"
                            // A statement proved where contracts no theorem proves hold.
                            case None if candidates.exists(c => assuming.contains(c.name)) =>
                                val (name, clauses) = candidates.collectFirst {
                                    case c if assuming.contains(c.name) =>
                                        c.name -> assuming(c.name)
                                }.get
                                s"$name is proved only${Clause.assuming(clauses)}, which no " +
                                    "theorem here proves: prove them, or declare it open"
                            case None if candidates.nonEmpty =>
                                "prove one of its statements, or one that is the same, or " +
                                    "declare it open"
                            case None if unreadIn.nonEmpty =>
                                s"the code of ${unreadIn.mkString(", ")} is no function of its " +
                                    "declared parameters, so no statement states it: declare it " +
                                    s"open with verifier.open(function, ${clause.line}, reason)"
                            case None =>
                                "no statement here states it: declare its statements with " +
                                    "verifier.guarantees, or its contract with " +
                                    "FunctionContract.inSource"
                        ClauseStatus.Unchecked(candidates.map(_.name), missing)
                    }
    }

    private def expectsStatus(clause: Clause, owners: List[FunctionDef[?, ?]]): ClauseStatus = {
        val names = owners.map(_.name).toSet
        // The contracts read from the code that have the clause, by their names.
        val contracts = declarations.values
            .filter(_.origin match
                case Origin.Contract(contract) => contract.clauses.contains(clause)
                case _                         => false)
            .map(_.name)
            .toSet
        val owed = declarations.values.toList
            .filter(_.origin match
                case Origin.Obligation(_, callee, contract, _) =>
                    names(callee.name) && contracts(contract)
                case _ => false)
            .sortBy(_.name)
        // The functions here, but those that state the clause, that call one that does.
        val callers = functionTable.definitions.toList.filter { definition =>
            !names(definition.name) && definition.get(Representation.Sir).exists { sir =>
                Obligations.hasBody(definition, sir) &&
                Obligations
                    .sites(
                      EraseSpecifications(Obligations.body(definition, sir).term),
                      owners.map(owner => owner.name -> owner.arity).toMap
                    )
                    .nonEmpty
            }
        }
        if callers.isEmpty then openClause(clause, owners).getOrElse(ClauseStatus.NotOwed)
        else
            // Callers whose obligations were not asked for: none stated, and none found unstatable.
            val unstated = callers.filterNot(caller =>
                owed.exists(_.origin match
                    case Origin.Obligation(of, _, _, _) => of.name == caller.name
                    case _                              => false) ||
                    owners.exists(owner => unstatedCalls.contains(caller.name -> owner.name))
            )
            // Calls an obligation could not be stated of, as one inside a function value.
            val unstatableCalls = for
                caller <- callers
                owner <- owners
                reason <- unstatedCalls.getOrElse(caller.name -> owner.name, Nil)
            yield reason
            // One call's obligation over several sets of values is one obligation, met by a proof of
            // any of them, a proof of every value first, and open where one of them is.
            val byCall = owed.groupBy(_.origin).values.toList.sortBy(_.map(_.name).min)
            val proofs = byCall.map(statements =>
                statements.flatMap(provedFor).sortBy(t => limitsOf(t.statement.prop).size)
            )
            val open = byCall.zip(proofs).collect {
                case (statements, Nil) if statements.exists(openFor(_).nonEmpty) =>
                    statements.iterator.flatMap(openFor).next()
            }
            val unproved = byCall
                .zip(proofs)
                .collect {
                    case (statements, Nil) if !statements.exists(openFor(_).nonEmpty) => statements
                }
                .flatten
            if unstated.isEmpty && unstatableCalls.isEmpty && unproved.isEmpty && open.isEmpty then
                checkedBy(proofs.map(_.head))
            else if unstated.isEmpty && unstatableCalls.isEmpty && unproved.isEmpty then open.head
            else
                openClause(clause, owners).getOrElse {
                    val toState =
                        if unstated.isEmpty then Nil
                        else
                            List(
                              s"state the obligations of ${unstated.map(_.ref.displayName).mkString(", ")}" +
                                  " with verifier.obligations, under the contract read from the code"
                            )
                    val unstatableNow =
                        if unstatableCalls.isEmpty then Nil
                        else List(s"no statement is made of: ${unstatableCalls.mkString("; ")}")
                    val toProve =
                        if unproved.isEmpty then Nil
                        else List(s"prove ${unproved.map(_.name).mkString(", ")}")
                    ClauseStatus.Unchecked(
                      owed.map(_.name),
                      (toState ++ unstatableNow ++ toProve).mkString("; ")
                    )
                }
    }

    /** Prepares and runs `tactic`. Use the two-phase API to make incompatibility impossible at the
      * execution call site.
      */
    def prove(statement: Statement, tactic: Tactic): VerificationResult =
        prove(statement, tactic, Nil)

    /** [[prove]], with `premises` the run assumes ([[VerificationRequest.premises]]). */
    def prove(statement: Statement, tactic: Tactic, premises: List[Statement]): VerificationResult =
        prepare(statement, tactic, premises) match
            case Left(report)    => VerificationResult.Unsupported(report)
            case Right(prepared) => prove(prepared)

    /** The earlier name for [[prove]]. */
    def verify(statement: Statement, tactic: Tactic): VerificationResult = prove(statement, tactic)

}

object Verifier {
    def empty: Verifier = new Verifier(None)

    /** `statement` with `premises` as its premises ([[VerificationRequest.premises]]): each is said
      * of the variables `statement` begins with, by their places, and is put before what it says.
      * Left where one is the statement itself, is of other variables (as many, whose values are of
      * the same types), or is of some values of them only ([[Props.forAllDataLimited]]), which is
      * no premise of every value. A statement of limited values may have a premise of every value.
      */
    private[verify] def premised(
        statement: Statement,
        premises: List[Statement]
    ): Either[String, Statement] =
        if premises.isEmpty then Right(statement)
        else
            val (variables, body) = leading(statement.prop)
            def types(of: List[PropExpr.Ident[?]]): List[String] =
                of.map(v => SirTypes.typeKey(DataEncoding.valueType(v.tp)))
            val said = premises.map { premise =>
                val (own, of) = leading(premise.prop)
                if (premise eq statement) || premise.name == statement.name then
                    Left(s"the statement ${statement.name} is no premise of its own")
                else if own.exists(v => DataEncoding.limits(v.tp).all.nonEmpty) then
                    Left(s"the premise ${premise.name} is of some values only: it has limits")
                else if types(own) != types(variables) then
                    Left(
                      s"the premise ${premise.name} is of variables of the types " +
                          s"${types(own).mkString(", ")}, and ${statement.name} of " +
                          s"${types(variables).mkString(", ")}"
                    )
                else
                    Right(
                      Props.renameVariables(of, own.map(_.name).zip(variables.map(_.name)).toMap)
                    )
            }
            said.collect { case Left(reason) => reason } match
                case Nil =>
                    val assuming =
                        said.collect { case Right(p) => p }.foldRight(body)(Prop.Implies(_, _))
                    val prop = variables.foldRight(assuming)((ident, inner) =>
                        Prop.Forall(ident.asInstanceOf[PropExpr.Ident[Any]], inner)
                    )
                    Right(new Statement(statement.name, prop, statement.origin, statement.expected))
                case reasons => Left(reasons.mkString("; "))

    /** The variables `prop` begins with, and what it says of them. */
    private def leading(prop: Prop): (List[PropExpr.Ident[?]], Prop) = {
        def go(p: Prop, variables: List[PropExpr.Ident[?]]): (List[PropExpr.Ident[?]], Prop) =
            p match
                case Prop.Forall(ident, body) => go(body, ident :: variables)
                case other                    => (variables.reverse, other)
        go(prop, Nil)
    }

    /** A verifier that keeps the results of its tactics in `results`, and uses those that are kept
      * in the way `results` says (docs/design/verification-overview.md §5.6).
      */
    def keeping(results: KeptResults): Verifier = new Verifier(Some(results))

    /** A result in a few words, for a reason. */
    private def outcome(result: ExecutionResult): String = result match
        case VerificationResult.Proven(_) => "a proof"
        case VerificationResult.ProvenWithin(proof, bound) =>
            s"a proof within $bound${Clause.assuming(proof.premises)}"
        case VerificationResult.ProvenAssuming(proof) =>
            s"a proof${Clause.assuming(proof.premises)}"
        case VerificationResult.Refuted(_)           => "a refutation"
        case VerificationResult.Inconclusive(reason) => s"no result: $reason"
        case VerificationResult.Failed(reason)       => s"a failure: $reason"
}
