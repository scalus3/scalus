package scalus.verify.uplcblaster

import scalus.compiler.sir.SIRType
import scalus.verify.*
import scalus.verify.lean.{LeanServer, LeanServerProvider, LeanWorkspace, Processes}
import scalus.verify.lean.LeanServer.{Message, Severity}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

/** The tactic `lean-manual`: a statement proved by a theorem written by hand in the workspace
  * (docs/design/verification-overview.md §6.4).
  *
  * The statement is written into the workspace as the module `<Package>.Generated.<name>`, as
  * `blaster-uplc` lowers it, as written, at `budget` steps, and without the axiom `proved`: no
  * proof of Scalus found it ([[UplcBlaster.statementModule]]). Without a budget
  * ([[LeanManual.ofAnyRun]]), it is written of runs of any number of steps
  * ([[UplcBlaster.anyRunStatementModule]]): the statement of programs that walk lists of any
  * length, as a proof by induction proves it. [[LeanProofs]] writes it where its proofs export. The
  * tactic holds the workspace's module, and its programs, to the statement as the code has it now.
  * `theorem`, a theorem of the module `module`, which is under `<Package>/Proofs`, is to prove the
  * module's `statement`. Lake builds both modules, as Lean's server does not build an import that
  * is out of date, and the tactic has Lean elaborate
  * {{{
  * import <module>
  * import <the statement's module>
  * example : <the statement's module>.statement := <theorem>
  * #print axioms <theorem>
  * }}}
  * and reads what the proof rests on from the axioms:
  *   - Lean's own (`propext`, `Classical.choice`, `Quot.sound`): Lean's kernel, of the programs'
  *     runs as Blaster's optimizer gives them, [[ProofKind.LeanKernelOfOptimizedRuns]]; or, of a
  *     statement of runs of any number of steps, which has no optimized run, of the runs as Lean
  *     defines them, [[ProofKind.LeanKernel]];
  *   - `Lean.ofReduceBool`: it evaluates with `native_decide`, [[ProofKind.LeanNative]];
  *   - `<Package>.Generated.<other>.proved`: it cites what Scalus proved of another statement,
  *     which is then one of the proof's lemmas, and is to be among the verifier's theorems. The
  *     module of that statement is to state the axiom, and a second check has Lean take each such
  *     axiom as that module's, so a proof cannot declare one of its own under the name;
  *   - `<Package>.Generated.<other>.Checked.proved` and `<Package>.Generated.<other>.tie`:
  *     Blaster's verdict on the check of a statement proved with calls as unknowns, and the tie of
  *     its programs to their forms with unknowns, which its module's theorem `proved` rests on, so
  *     they cite the statement `<other>`. The second check takes each as its module's.
  *
  * A proof that uses `sorry`, cites the result, the check or the tie of its own statement, or rests
  * on another axiom is none, and so is one that rests on Blaster's `blasterProven`: that axiom
  * proves any proposition where it is used without the tactic, and its uses do not tell one from
  * the other. What Blaster proves, a proof by hand cites by a statement Scalus checked. Nor is a
  * proof whose sources set `debug.skipKernelTC`, which adds declarations Lean's kernel does not
  * check, and which `#print axioms` does not see. Its sources are its module and the modules under
  * `<Package>/Proofs` it imports; that the kernel checked every declaration of them is not replayed
  * (as `lean4checker` would).
  *
  * A result is kept as `blaster-uplc`'s are: its fingerprint has the workspace's environment, the
  * hash of the proof's sources, which the environment leaves out, the theorem, the statement's text
  * at the budget, and its programs. It keeps the hash of the module of each statement it cites, and
  * stands no longer where one has changed.
  */
final class LeanManual private (
    val module: String,
    val theorem: String,
    /** The steps the statement is written at, or none where it is of runs of any number of steps.
      */
    val budget: Option[Int],
    val servers: LeanServerProvider,
    val timeout: FiniteDuration,
    /** How the statement's variables are mapped, or none where it was not said: as for
      * [[UplcBlaster.mapping]].
      */
    val mapping: Option[VariableMapping]
) extends Tactic {
    require(budget.forall(_ > 0), "the budget of a statement proved by hand must be positive")
    require(timeout.length > 0, "the lean-manual timeout must be positive")

    override type Prepared = LeanManual.Prepared

    override val name: String = "lean-manual"

    /** The tactic that lowers the statement, and writes its module. Its budget is the module's: the
      * lowering itself does not depend on it, but on whether the budget is `Within`, which no
      * statement by hand is. Of a statement of runs of any number of steps, `Auto` stands for none.
      */
    private def lowering: UplcBlaster = {
        val blaster = UplcBlaster(budget.fold(Budget.Auto)(Budget.LeanSteps(_)), servers)
        mapping.fold(blaster)(blaster.withMapping)
    }

    /** This tactic with the variables mapped as `preferred` says, where no mapping was said. */
    def withMappingUnlessSet(preferred: VariableMapping): LeanManual =
        if mapping.isDefined then this
        else new LeanManual(module, theorem, budget, servers, timeout, Some(preferred))

    /** The statement as written, its variables of a function type that it uses included: a proof by
      * hand is of every function, whose code it does not run ([[FunctionVariables]]). Of runs of
      * any number of steps only: at a budget the module runs the programs ahead (`#prep_uplc_run`),
      * and a run that applies a lambda whose body it does not know does not end.
      */
    override def prepare(goal: Goal): Either[CompatibilityReport, Prepared] =
        lowering.lowered(goal, FunctionVariables.withoutUnused(goal.statement.prop)).flatMap {
            lowered =>
                val functions = lowered.binders.filter(binder => SIRType.isPolyFunOrFun(binder.tp))
                if budget.isDefined && functions.nonEmpty then
                    Left(
                      UplcBlaster.unsupported(
                        goal,
                        s"${functions.map(binder => PropIdentity.written(binder.name)).mkString(", ")}: " +
                            "a function, whose statement is proved by hand of runs of any number of " +
                            "steps (`LeanManual.ofAnyRun`): at a budget the programs are run ahead, " +
                            "and a run that applies a lambda whose body it does not know does not end"
                      )
                    )
                else Right(LeanManual.Prepared(goal, lowered))
        }

    /** The module of the statement in `workspace`, as this tactic writes it: without the axiom
      * `proved`, of the statement as written at the budget, or of runs of any number of steps.
      */
    def statementModule(prepared: Prepared, workspace: Path): LeanManual.Written = {
        val id = LeanProofs.moduleName(prepared.goal.statement.name)
        val (moduleName, file) = LeanWorkspace.generated(workspace, id)
        val directory = workspace.relativize(file.getParent.resolve(id)).toString
        LeanManual.Written(
          moduleName,
          file,
          directory,
          UplcBlaster.written(
            prepared.asWritten,
            budget,
            None,
            lowering.maxHeartbeats,
            moduleName,
            directory,
            None,
            None
          )
        )
    }

    override def run(prepared: Prepared, earlier: Option[Kept]): ExecutionResult = {
        val result = for {
            workspace <- servers.workspace.toRight(
              LeanManual.failure(
                "lean-manual needs a workspace: the statement's module and the proof are in it"
              )
            )
            _ <- placed(workspace)
            _ <- kernelChecked(workspace)
            written = statementModule(prepared, workspace)
            _ <- written.written
                .unlike(workspace, written.file)
                .map(reason =>
                    LeanManual.failure(
                      s"the Lean module ${written.module} $reason: write it with `sbt leanExport`"
                    )
                )
                .toLeft(())
            server <- servers.server().left.map(LeanManual.failure)
            deadline = timeout.fromNow
            _ <- LeanManual.built(workspace, List(module, written.module), deadline).toLeft(())
            proof <- checked(prepared, workspace, server, written.module, deadline)
        } yield proof
        result.merge
    }

    /** Where the proof's module is not under `<Package>/Proofs`, why it is no proof here: the
      * result is kept by the sources there, and a module elsewhere would change no kept result.
      */
    private def placed(workspace: Path): Either[ExecutionResult, Unit] = {
        val proofs = s"${LeanWorkspace.packageName(workspace)}.${LeanWorkspace.ProofsDirectory}."
        Either.cond(
          module.startsWith(proofs),
          (),
          LeanManual.failure(
            s"the module of a proof by hand is to be under $proofs, and $module is not: the " +
                "result is kept by the sources there"
          )
        )
    }

    /** Where a source of the proof sets `debug.skipKernelTC`, why it is no proof: Lean's kernel
      * does not check what is declared under it, and `#print axioms` does not say so.
      */
    private def kernelChecked(workspace: Path): Either[ExecutionResult, Unit] =
        LeanManual
            .skippingTheKernel(workspace, module)
            .map(file =>
                LeanManual.failure(
                  s"${workspace.relativize(file)}, a source of $theorem, sets debug.skipKernelTC: " +
                      "Lean's kernel does not check what is declared under it"
                )
            )
            .toLeft(())

    /** Lean's check that `theorem` proves the statement of `prepared`, the module
      * `statementModule`, in `server`, with what is left of the time until `deadline`: the proof,
      * or the result of a check that found none.
      */
    private def checked(
        prepared: Prepared,
        workspace: Path,
        server: LeanServer,
        statementModule: String,
        deadline: Deadline
    ): Either[ExecutionResult, ExecutionResult] = {
        val text = LeanManual.checkText(module, statementModule, theorem)
        for {
            messages <- elaborated(server, text, deadline)
            read <- LeanManual.read(
              messages,
              LeanWorkspace.packageName(workspace),
              statementModule,
              theorem,
              budget.isEmpty
            )
            (kind, axioms, cited) = read
            lemmas <- LeanManual
                .theorems(prepared.goal, cited)
                .left
                .map(LeanManual.undecided)
            _ <- citations(workspace, server, axioms, cited, deadline).toLeft(())
        } yield LeanManual.proven(
          Proof(
            LeanManual.Artifact(
              theorem,
              module,
              axioms,
              kind,
              budget,
              prepared.asWritten.programHashes,
              LeanManual.citedModules(workspace, cited),
              kept = false
            ),
            lemmas
          )
        )
    }

    /** What Lean reported of `text`, checked in `server` with what is left of the time until
      * `deadline`. A check given up at the deadline says how far it had come.
      */
    private def elaborated(
        server: LeanServer,
        text: String,
        deadline: Deadline
    ): Either[ExecutionResult, List[Message]] = {
        // The time that went before this check: to Lake's builds, and to the checks before it.
        val before = (timeout - deadline.timeLeft).max(Duration.Zero).min(timeout)
        LeanManual.finished(server.check(text, LeanManual.left(deadline)), theorem, timeout, before)
    }

    /** Nothing where each of `axioms` the proof cites as a result of a statement whose module is
      * one of `cited` ([[LeanManual.citedName]]) is that module's: the modules of the statement
      * declare it, as Scalus writes them, and Lean takes it as theirs where the proof's module is
      * imported too. Else why the proof is none. A proof's own axiom of such a name is another
      * declaration of it, which Lean refuses; one of a name the modules do not declare is not, and
      * is refused here.
      */
    private def citations(
        workspace: Path,
        server: LeanServer,
        axioms: List[String],
        cited: List[String],
        deadline: Deadline
    ): Option[ExecutionResult] =
        if cited.isEmpty then None
        else {
            // The module of a check is imported too: a proof that declared its own axiom of the
            // check's name would declare it twice.
            val modules = cited.flatMap(id => LeanManual.statementModules(workspace, id))
            val packageName = LeanWorkspace.packageName(workspace)
            axioms
                .flatMap(axiom => LeanManual.citedName(axiom, packageName).map(axiom -> _))
                .find((_, cited) => !LeanManual.declares(workspace, cited._1, cited._2))
                .map((axiom, cited) =>
                    LeanManual.failure(
                      s"$theorem cites $axiom, and the modules of ${cited._1} declare no such " +
                          "result of Scalus"
                    )
                )
                .orElse(LeanManual.built(workspace, modules.map(_._1), deadline))
                .orElse {
                    val text = LeanManual.citationText(module, modules.map(_._1))
                    elaborated(server, text, deadline) match {
                        case Left(result) => Some(result)
                        case Right(messages) =>
                            val errors = messages.filter(_.severity == Severity.Error)
                            Option.when(errors.nonEmpty)(
                              LeanManual.failure(
                                s"$theorem cites a result that is not its statement's: " +
                                    LeanManual.described(errors)
                              )
                            )
                    }
                }
        }

    override def fingerprint(prepared: Prepared): Option[Fingerprint] =
        servers.workspace
            .filter(workspace => Files.isRegularFile(workspace.resolve("lean-toolchain")))
            .map { workspace =>
                val (checked, programs) = UplcBlaster.identity(prepared.lowered)
                // A statement of runs of any number of steps is read otherwise than the check of a
                // budget reads it: its text is the statement's too.
                val statement =
                    budget.fold(s"any $checked ${UplcBlaster.anyRunText(prepared.asWritten)}")(
                      steps => s"$steps $checked"
                    )
                // The proof's own sources are of this result, not of the environment: a file
                // keeps one environment for the tactic, and its proofs are of several modules.
                val proof = LeanManual.proofsHash(workspace, module)
                Fingerprint(
                  LeanWorkspace.environment(workspace),
                  Fingerprint.hash(s"$name $module $theorem $statement $proof"),
                  programs
                )
            }

    /** The statement as `blaster-uplc` tells it: a proof by hand of a statement proves another of
      * the same check and programs ([[Verifier.specifications]]).
      */
    override def identity(prepared: Prepared): Option[(String, List[String])] =
        Some(UplcBlaster.identity(prepared.lowered))

    override def keep(prepared: Prepared, result: ExecutionResult): Option[Kept] =
        result match {
            case VerificationResult.Proven(proof) =>
                proof.artifact match {
                    case artifact: LeanManual.Artifact =>
                        Some(
                          Kept(
                            Kept.Result.Proved,
                            Map(
                              LeanManual.kindNote -> artifact.kind.toString,
                              LeanManual.theoremNote -> artifact.theorem,
                              LeanManual.axiomsNote -> artifact.axioms.mkString(", "),
                              LeanManual.citedNote -> artifact.cited
                                  .map((id, hash) => s"$id=$hash")
                                  .mkString(", ")
                            ),
                            Map.empty
                          )
                        )
                    case _ => None
                }
            case _ => None
        }

    /** The proof that was kept, where it still stands: of this theorem, and citing statements whose
      * modules are still those it was checked with, and which are among the verifier's theorems.
      */
    override def restore(prepared: Prepared, kept: Kept): Either[String, ExecutionResult] = {
        for {
            _ <- Either.cond(kept.result == Kept.Result.Proved, (), "it is no proof")
            workspace <- servers.workspace.toRight("there is no workspace to read its proof in")
            kind <- kept.notes
                .get(LeanManual.kindNote)
                .flatMap(word => ProofKind.values.find(_.toString == word))
                .toRight(s"its kind note, ${kept.notes.get(LeanManual.kindNote)}, is no kind")
            _ <- Either.cond(
              kept.notes.get(LeanManual.theoremNote).contains(theorem),
              (),
              s"it is of ${kept.notes.get(LeanManual.theoremNote).mkString}, not of $theorem"
            )
            axioms = LeanManual.listed(kept.notes.get(LeanManual.axiomsNote))
            cited <- LeanManual.citedOf(kept.notes.get(LeanManual.citedNote))
            ids = cited.map(_._1)
            _ <- Either.cond(
              LeanManual.citedModules(workspace, ids) == cited,
              (),
              "the module of a statement it cites has changed"
            )
            lemmas <- LeanManual.theorems(prepared.goal, ids)
        } yield LeanManual.proven(
          Proof(
            LeanManual.Artifact(
              theorem,
              module,
              axioms,
              kind,
              budget,
              prepared.asWritten.programHashes,
              cited,
              kept = true
            ),
            lemmas
          )
        )
    }
}

object LeanManual {

    /** A result of the tactic, of the type a tactic's run gives: a case of an enum is widened to
      * the enum's type where no type is expected, as in a lambda.
      */
    private def failure(reason: String): ExecutionResult = VerificationResult.Failed(reason)
    private def undecided(reason: String): ExecutionResult = VerificationResult.Inconclusive(reason)
    private def proven(proof: Proof): ExecutionResult = VerificationResult.Proven(proof)

    /** The time a check of a proof is given, by default: it may build the statement's module. */
    val defaultTimeout: FiniteDuration = 30.minutes

    /** `theorem`, of the module `module` of the servers' workspace, proves the statement it is
      * asked of, written at `budget` steps.
      */
    def apply(
        module: String,
        theorem: String,
        budget: Int,
        servers: LeanServerProvider
    ): LeanManual =
        new LeanManual(module, theorem, Some(budget), servers, defaultTimeout, None)

    /** [[apply]], with the check given up after `timeout`. */
    def apply(
        module: String,
        theorem: String,
        budget: Int,
        servers: LeanServerProvider,
        timeout: FiniteDuration
    ): LeanManual =
        new LeanManual(module, theorem, Some(budget), servers, timeout, None)

    /** `theorem`, of the module `module` of the servers' workspace, proves the statement it is
      * asked of, written of runs of any number of steps ([[UplcBlaster.anyRunStatementModule]]).
      */
    def ofAnyRun(module: String, theorem: String, servers: LeanServerProvider): LeanManual =
        new LeanManual(module, theorem, None, servers, defaultTimeout, None)

    /** [[ofAnyRun]], with the check given up after `timeout`. */
    def ofAnyRun(
        module: String,
        theorem: String,
        servers: LeanServerProvider,
        timeout: FiniteDuration
    ): LeanManual =
        new LeanManual(module, theorem, None, servers, timeout, None)

    /** A statement as the tactic lowered it, with the goal whose lemmas a proof may cite. */
    final case class Prepared(goal: Goal, lowered: UplcBlaster.Lowered) {

        /** The lowering the statement's module states: the statement as written. */
        def asWritten: UplcBlaster.Lowered = lowered.asWritten
    }

    /** A statement's module: its name, its file, the directory of its programs from the
      * workspace's, and what is written.
      */
    final case class Written(
        module: String,
        file: Path,
        directory: String,
        written: UplcBlaster.StatementModule
    )

    /** A proof by hand that Lean took: the theorem, its module, the axioms it rests on, the kind
      * they make it, the budget of the statement (none of a statement of runs of any number of
      * steps), the hashes of its programs, and the hash of the module of each statement it cites,
      * by the module's name in `Generated`.
      */
    final case class Artifact(
        theorem: String,
        module: String,
        axioms: List[String],
        kind: ProofKind,
        budget: Option[Int],
        programHashes: List[String],
        cited: List[(String, String)],
        kept: Boolean
    ) extends ProofArtifact

    /** Lean's own axioms, which a proof Lean's kernel checks may rest on. */
    val leanAxioms: Set[String] = Set("propext", "Classical.choice", "Quot.sound")

    /** The axioms of evaluation by `native_decide`. */
    val nativeAxioms: Set[String] = Set("Lean.ofReduceBool", "Lean.trustCompiler")

    /** The axiom with which Blaster closes a goal its solver finds valid, and which proves any
      * proposition where it is used without the tactic.
      */
    val blasterAxiom: String = "Blaster.Tactic.blasterProven"

    /** The declaration of the result of a statement Scalus proved, in its module. */
    private[uplcblaster] val provedAxiom = "\naxiom proved : statement\n"

    /** The declaration of the result of a statement Scalus proved with calls as unknowns, which its
      * module proves from the axiom of its check, the theorems its proof cites, and its tie.
      */
    private[uplcblaster] val provedTheorem = "\ntheorem proved : statement :=\n"

    /** The declaration of the tie of a statement Scalus proved with calls as unknowns, in its
      * module ([[UplcBlaster.Assembly]]).
      */
    private[uplcblaster] val tieAxiom = "\naxiom tie :\n"

    private[uplcblaster] val kindNote = "kind"
    private[uplcblaster] val theoremNote = "theorem"
    private[uplcblaster] val axiomsNote = "axioms"
    private[uplcblaster] val citedNote = "cited"

    /** The part of a fingerprint that has the proofs written by hand. */
    /** What is left of the time until `deadline`, for a check: at least a second. */
    private def left(deadline: Deadline): Option[FiniteDuration] =
        Some(deadline.timeLeft.max(1.second))

    /** Builds `modules` in `workspace` with Lake, and the modules they import: Lean's server does
      * not build an import that is out of date, as one `leanExport` wrote again. Nothing where the
      * build succeeds; else why the proof is none, with Lake's errors, or that the time until
      * `deadline` passed. Lake is stopped where the time passes, or the wait is interrupted.
      */
    private[uplcblaster] def built(
        workspace: Path,
        modules: List[String],
        deadline: Deadline
    ): Option[ExecutionResult] = {
        val output = Files.createTempFile("scalus-lean-manual-build-", ".log")
        try {
            val process = new ProcessBuilder(("lake" :: "build" :: modules).asJava)
                .directory(workspace.toFile)
                .redirectErrorStream(true)
                .redirectOutput(output.toFile)
                .start()
            val ended =
                try
                    process.waitFor(
                      deadline.timeLeft.toMillis.max(1L),
                      java.util.concurrent.TimeUnit.MILLISECONDS
                    )
                catch
                    case interrupted: InterruptedException =>
                        Processes.stop(process, Nil)
                        throw interrupted
            if !ended then
                Processes.stop(process, Nil)
                Some(
                  LeanManual.undecided(
                    s"Lake did not build ${modules.mkString(", ")} in time"
                  )
                )
            else if process.exitValue() != 0 then
                val log = Files
                    .readString(output, StandardCharsets.UTF_8)
                    .linesIterator
                    .filter(line => line.contains("error") || line.startsWith("✖"))
                    .take(20)
                    .mkString("; ")
                Some(
                  LeanManual.failure(s"Lake does not build ${modules.mkString(", ")}: $log")
                )
            else None
        } finally Files.deleteIfExists(output)
    }

    /** The text Lean elaborates to check `theorem`, of `module`, as a proof of the statement of
      * `statementModule`.
      */
    def checkText(module: String, statementModule: String, theorem: String): String =
        s"""import $module
           |import $statementModule
           |
           |example : $statementModule.statement := $theorem
           |
           |#print axioms $theorem
           |""".stripMargin

    /** The text Lean elaborates to take the axiom `proved` of each of `statementModules` as that of
      * its module, where `module`, a proof's, is imported too.
      */
    def citationText(module: String, statementModules: List[String]): String =
        (s"import $module" :: statementModules.map(cited => s"import $cited")).mkString("\n") +
            "\n\n" +
            statementModules
                .map(cited => s"example : $cited.statement := $cited.proved")
                .mkString("\n") + "\n"

    /** Lean's messages, where it finished a check; else the result of a check it did not finish:
      * one of `theorem` with the time limit `limit`, of which `before` had gone before it.
      */
    private def finished(
        result: LeanServer.Result,
        theorem: String,
        limit: FiniteDuration,
        before: FiniteDuration
    ): Either[ExecutionResult, List[Message]] =
        result match {
            case LeanServer.Result.Finished(messages) => Right(messages)
            case LeanServer.Result.TimedOut(progress) =>
                Left(LeanManual.undecided(unfinished(theorem, limit, before, progress)))
            case LeanServer.Result.Failed(reason) => Left(LeanManual.failure(reason))
        }

    /** Why a check of `theorem` given up at its time limit, `limit`, is no result, and how far it
      * had come: `before` had gone to Lake's builds and to the checks before it, and `progress` is
      * where Lean was. A check of a proof takes seconds where its modules are built, so one that
      * reaches the limit is told by what its processes did: a worker that worked the whole time, or
      * one that waited.
      */
    private[uplcblaster] def unfinished(
        theorem: String,
        limit: FiniteDuration,
        before: FiniteDuration,
        progress: LeanServer.Progress
    ): String = {
        import LeanServer.Reached
        def seconds(time: FiniteDuration): String = s"${time.toSeconds} s"
        val where = progress.reached match
            case Reached.NotStarted => "the check had not started: its server was at another check"
            case Reached.Unreported => "Lean had not said how far the check had come"
            case Reached.End =>
                "Lean had run every command of the check, and had not finished checking what " +
                    "they define"
            case Reached.Command(line) =>
                s"Lean had been at `${line.trim}` for ${seconds(progress.spent)}"
        val processes = progress.started.map { started =>
            s"${started.name} had run for ${seconds(started.running)}" +
                started.working.fold("")(working => s" and worked for ${seconds(working)}")
        }
        val running =
            if processes.isEmpty then ""
            else processes.mkString("; of the processes the check started, ", ", ", "")
        s"Lean did not check $theorem within $limit: ${seconds(before)} of it went to Lake's " +
            s"builds and the checks before this one, and $where$running"
    }

    /** Lean's errors, by their lines. */
    private def described(errors: List[Message]): String =
        errors.map(message => s"${message.line}: ${message.text}").mkString("; ")

    /** The axioms `#print axioms` says `theorem` depends on, from Lean's messages: none where it
      * says nothing of it, or says it in a form that is not read here. An empty list is only that
      * of a theorem Lean says depends on no axiom.
      */
    def axiomsOf(messages: List[Message], theorem: String): Option[List[String]] =
        messages
            .map(_.text)
            .find(text => text.contains(s"'$theorem'") && text.contains("depend"))
            .flatMap { text =>
                if text.contains("does not depend on any axioms") then Some(Nil)
                else
                    val start = text.indexOf("depends on axioms: [")
                    val end = text.lastIndexOf(']')
                    if start < 0 || end < start then None
                    else
                        Some(
                          text.substring(start + "depends on axioms: [".length, end)
                              .split(',')
                              .map(_.trim)
                              .filter(_.nonEmpty)
                              .toList
                        )
            }

    /** What Lean's check of `theorem`, as a proof of the statement of `statementModule`, says: the
      * kind of the proof, its axioms, and the modules of the statements it cites; else the result
      * of a check that is no proof. An error is none, and the axioms say what the proof rests on.
      */
    private def read(
        messages: List[Message],
        packageName: String,
        statementModule: String,
        theorem: String,
        ofAnyRun: Boolean
    ): Either[ExecutionResult, (ProofKind, List[String], List[String])] = {
        val errors = messages.filter(_.severity == Severity.Error)
        if errors.nonEmpty then
            Left(
              LeanManual.failure(
                s"Lean does not take $theorem as a proof of $statementModule.statement: " +
                    described(errors)
              )
            )
        else
            for {
                axioms <- axiomsOf(messages, theorem).toRight(
                  LeanManual.failure(s"Lean did not say the axioms of $theorem")
                )
                judged <- judgedAxioms(axioms, packageName, statementModule, theorem, ofAnyRun).left
                    .map(LeanManual.failure(_))
            } yield (judged._1, axioms, judged._2)
    }

    /** The kind of a proof of the statement of `statementModule` that rests on `axioms`, and the
      * names of the modules of the statements whose results it cites (`<id>` of
      * `<packageName>.Generated.<id>.proved`), or why it is no proof. `ofAnyRun` is whether the
      * statement is of runs of any number of steps, which Lean defines: a proof on Lean's axioms
      * alone is then of the runs themselves, and not of Blaster's optimization of them.
      */
    def judgedAxioms(
        axioms: List[String],
        packageName: String,
        statementModule: String,
        theorem: String,
        ofAnyRun: Boolean
    ): Either[String, (ProofKind, List[String])] = {
        val ofCheck = s".${UplcBlaster.checkModuleName}.proved"
        def cited(axiom: String): Option[String] = citedName(axiom, packageName).map(_._1)
        val unknown = axioms.filterNot(axiom =>
            leanAxioms(axiom) || nativeAxioms(axiom) || axiom == blasterAxiom ||
                cited(axiom).isDefined
        )
        if axioms.contains("sorryAx") then Left(s"$theorem uses sorry: it is no proof")
        else if axioms.contains(blasterAxiom) then
            Left(
              s"$theorem rests on Blaster's $blasterAxiom, which proves any proposition where it " +
                  "is used without the tactic: cite what Blaster proved by the axiom `proved` of " +
                  "a statement Scalus checked"
            )
        else if unknown.nonEmpty then
            Left(
              s"$theorem rests on axioms that are not Lean's, or a result Scalus kept: " +
                  unknown.mkString(", ")
            )
        else if axioms.contains(s"$statementModule.proved") then
            Left(s"$theorem cites the result of its own statement, $statementModule.proved")
        else if axioms.contains(s"$statementModule$ofCheck") then
            Left(s"$theorem cites the check of its own statement, $statementModule$ofCheck")
        else if axioms.contains(s"$statementModule.tie") then
            Left(s"$theorem cites the tie of its own statement, $statementModule.tie")
        else
            val kind =
                if axioms.exists(nativeAxioms) then ProofKind.LeanNative
                else if ofAnyRun then ProofKind.LeanKernel
                else ProofKind.LeanKernelOfOptimizedRuns
            Right(kind -> axioms.flatMap(cited).distinct)
    }

    /** The statement whose module is `<id>` that `axiom` is a result of, and the name of the result
      * under that module: `<id>` and `proved` of `<packageName>.Generated.<id>.proved`. The verdict
      * on the check of a statement proved with calls as unknowns, and its tie, are part of that
      * statement's proof: `Checked.proved` and `tie` under its module. A statement's module name
      * has no `.`, so no other name is read as one. Where a proof cites `axiom`, it is to be the
      * module's ([[declares]]).
      */
    private[uplcblaster] def citedName(
        axiom: String,
        packageName: String
    ): Option[(String, String)] = {
        val generated = s"$packageName.${LeanWorkspace.GeneratedDirectory}."
        Option
            .when(axiom.startsWith(generated))(axiom.stripPrefix(generated))
            .flatMap(name =>
                // Longer first: a check's `proved` ends as a statement's does.
                citedNames
                    .find(cited => name.endsWith(s".$cited"))
                    .map(cited => name.stripSuffix(s".$cited") -> cited)
            )
            .filterNot(_._1.contains('.'))
    }

    /** The names under a statement's module of the results a proof may cite ([[citedName]]), longer
      * first.
      */
    private val citedNames = List(s"${UplcBlaster.checkModuleName}.proved", "tie", "proved")

    /** Whether the modules of the statement whose module is `id`, in `workspace`, declare `name`, a
      * result a proof cites ([[citedName]]), as Scalus writes them: its module `proved`, an axiom,
      * or a theorem where the statement was proved with calls as unknowns, and then the axiom `tie`
      * too, and the module of its check the check's `proved`. A module of a statement proved by
      * hand declares none of them.
      */
    private[uplcblaster] def declares(workspace: Path, id: String, name: String): Boolean = {
        val statement = LeanWorkspace.generated(workspace, id)._2
        val check = LeanWorkspace.generatedUnder(workspace, id, UplcBlaster.checkModuleName)._2
        val (file, declarations) = name match
            case "proved" => statement -> List(provedAxiom, provedTheorem)
            case "tie"    => statement -> List(tieAxiom)
            case _        => check -> List(provedAxiom)
        Files.isRegularFile(file) && {
            val text = Files.readString(file, StandardCharsets.UTF_8)
            declarations.exists(text.contains)
        }
    }

    /** The verifier's theorems of the statements whose modules are `ids`, or why one is not among
      * them: a proof that cites a result rests on it, and it is to be a theorem now.
      */
    private def theorems(goal: Goal, ids: List[String]): Either[String, List[Theorem]] =
        ids.foldRight[Either[String, List[Theorem]]](Right(Nil)) { (id, rest) =>
            for {
                found <- goal.lemmas
                    .find(lemma => LeanProofs.moduleName(lemma.statement.name) == id)
                    .toRight(
                      s"the proof cites the result of the statement of the module $id, which the " +
                          "verifier has not proved"
                    )
                others <- rest
            } yield found :: others
        }

    /** The hash of the module of each statement, of the modules `ids` in `workspace`'s `Generated`:
      * what a proof that cites them was checked with. Nothing of a module that is not there.
      */
    private def citedModules(workspace: Path, ids: List[String]): List[(String, String)] = {
        val proofs = s"${LeanWorkspace.packageName(workspace)}.${LeanWorkspace.ProofsDirectory}."
        ids.flatMap { id =>
            val file = LeanWorkspace.generated(workspace, id)._2
            Option.when(Files.isRegularFile(file)) {
                // Of a statement proved with calls as unknowns, its check is cited with it, and the
                // proofs by hand its module imports, of the theorems it cites: a proof that cites
                // the statement rests on what they rest on.
                val texts = statementModules(workspace, id).map((_, file) =>
                    Files.readString(file, StandardCharsets.UTF_8)
                )
                val byHand = texts
                    .flatMap(importsOf(_, proofs))
                    .flatMap(proofSources(workspace, _))
                    .distinct
                    .sortBy(_.toString)
                    .map(Files.readString(_, StandardCharsets.UTF_8))
                id -> Fingerprint.hash((texts ++ byHand).mkString("\n"))
            }
        }
    }

    /** The modules of the statement whose module is `id`, as a proof that cites it rests on them:
      * the statement's, and the module of its check where it was proved with calls as unknowns.
      */
    private def statementModules(workspace: Path, id: String): List[(String, Path)] = {
        val statement = LeanWorkspace.generated(workspace, id)
        val (check, file, _) =
            LeanWorkspace.generatedUnder(workspace, id, UplcBlaster.checkModuleName)
        statement :: Option.when(Files.isRegularFile(file))(check -> file).toList
    }

    /** The modules a kept proof cites, with their hashes, as its note has them, `a=1, b=2`. */
    private def citedOf(note: Option[String]): Either[String, List[(String, String)]] =
        listed(note).foldRight[Either[String, List[(String, String)]]](Right(Nil)) { (item, rest) =>
            item.split('=') match {
                case Array(id, hash) => rest.map((id, hash) :: _)
                case _ => Left(s"its note of the statements it cites, $item, is no pair")
            }
        }

    /** The items of a list kept as a note, `a, b`. */
    private def listed(note: Option[String]): List[String] =
        note.filter(_.nonEmpty).fold(Nil)(_.split(",").map(_.trim).filter(_.nonEmpty).toList)

    /** The sources of the proof in `module` of `workspace`: its file, and the files of the modules
      * under `<Package>/Proofs` it imports, and they import, as their `import` lines say. The
      * workspace's environment has the other modules of the package, and the kept result the
      * statements' modules, so these are what the proof itself adds.
      */
    def proofSources(workspace: Path, module: String): List[Path] = {
        val proofs = s"${LeanWorkspace.packageName(workspace)}.${LeanWorkspace.ProofsDirectory}."
        imported(workspace, module, proofs).toList.map(moduleFile(workspace, _))
    }

    /** `module` of `workspace`, and the modules whose names begin with `prefix` that it imports,
      * and they import, as their `import` lines say: those whose files the workspace has.
      */
    def imported(workspace: Path, module: String, prefix: String): Set[String] = {
        @annotation.tailrec
        def walk(pending: List[String], seen: Set[String]): Set[String] =
            pending match {
                case Nil                        => seen
                case next :: rest if seen(next) => walk(rest, seen)
                case next :: rest if !Files.isRegularFile(moduleFile(workspace, next)) =>
                    walk(rest, seen)
                case next :: rest =>
                    val text = Files.readString(moduleFile(workspace, next), StandardCharsets.UTF_8)
                    walk(importsOf(text, prefix) ::: rest, seen + next)
            }
        walk(List(module), Set.empty)
    }

    /** The file of the module `name` of `workspace`. */
    private def moduleFile(workspace: Path, name: String): Path =
        workspace.resolve(name.replace('.', '/') + ".lean")

    /** The modules whose names begin with `prefix` that `text`, a module's, imports. */
    private def importsOf(text: String, prefix: String): List[String] =
        importLine.findAllMatchIn(text).map(_.group(1)).filter(_.startsWith(prefix)).toList

    private val importLine = """(?m)^\s*import\s+([\w.«»']+)""".r

    /** The first source of the proof in `module` ([[proofSources]]) that sets `debug.skipKernelTC`,
      * under which Lean's kernel does not check a declaration: none where no source does.
      */
    def skippingTheKernel(workspace: Path, module: String): Option[Path] =
        proofSources(workspace, module).find(file =>
            Files.readString(file, StandardCharsets.UTF_8).contains("skipKernelTC")
        )

    /** A hash of the sources of the proof in `module` ([[proofSources]]), by their paths and texts,
      * as the environment's sources are hashed: the environment leaves them out.
      */
    def proofsHash(workspace: Path, module: String): String =
        LeanWorkspace.hashOf(workspace, proofSources(workspace, module))
}
