package scalus.verify.uplcblaster

import scalus.uplc.Constant
import scalus.verify.*
import scalus.verify.lean.{LeanServer, LeanServerProvider, LeanServers, LeanWorkspace, LeanWorkspaceTool}

import java.io.File
import java.lang.ref.Cleaner
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.concurrent.duration.FiniteDuration
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** Runs the statements of a [[Verifier]] with [[UplcBlaster]] through Lean, for whoever states
  * them: a test of any framework, or a program. It has one Lean server at a time, started for its
  * first check and ended by [[close]].
  *
  * Statements are declared by name in [[verifier]], as statements or as negative controls
  * ([[Verifier.refute]]), and run with [[verify]], which returns the result: the caller holds it to
  * what it expects (docs/design/verification-overview.md §5.1, §5.2):
  *
  * {{{
  * val proofs = LeanProofs(LeanProofs.projectWorkspace, Some(keptFile))
  * val zero = proofs.verifier.statement("plus_zero", forAll[BigInt](x => x + BigInt(0) == x))
  * val result = proofs.verify(zero, 40)
  * assert(result.meets(zero), result.show)
  * }}}
  *
  * The anonymous `proven`, `refuted` and `inconclusive` state a statement without a name, in a
  * verifier of their own, and return what the tactic reported: they are for the tactic's own tests,
  * which look into its results. Proofs about code declare named statements.
  *
  * It asks for no test framework, and says what happened in two ways.
  *   - The result: what the caller expects of it is the caller's to assert, as `result.meets
  *     (statement)`, what the statement was declared to give. A result that is not what it is by
  *     its own account, as a proof that Blaster did not say valid, throws an `AssertionError`,
  *     which every test framework takes for a failed test.
  *   - A statement that cannot be checked here is another thing: Lean does not run here, or the
  *     result kept for the statement is stale and there is no Lean to ask. What happens then is
  *     `notChecked`, the caller's. A test framework has its own way to say that a test did not run,
  *     as ScalaTest's `cancel`. Without one, a [[LeanProofs.NotChecked]] is thrown.
  *
  * Proofs about code can keep their results, in the file `kept`
  * (docs/design/verification-overview.md §5.6): a statement that has not changed is then not asked
  * of Lean again, and where no Lean runs, it stands on what is kept. A result is kept under the
  * name of its statement; a statement stated without one, as by `proven`, is named by its content
  * (docs/design/verification-overview.md §4.4), so that it keeps its result wherever it is stated.
  * An entry says the tests that state it, as `running` or [[during]] says what runs. Where a test
  * ran to its end ([[finished]]), [[close]] takes it out of the entries of statements it no longer
  * states, and an entry goes that no test states any longer ([[KeptResults.prune]]).
  *
  * @param workspace
  *   the Lean workspace the checks run in: the project's, [[LeanProofs.projectWorkspace]]. A
  *   workspace of a project's own requires Scalus's Lean library, as a check imports it.
  * @param kept
  *   the file of the kept results, or none where they are not kept. It is for proofs about code.
  *   Where the tactic itself is tested, Lean is asked every time: what is tested is not in a
  *   statement's fingerprint.
  * @param notChecked
  *   what happens where a statement cannot be checked here, with the reason. It does not return.
  * @param running
  *   the name of what runs now, asked when a statement is checked: a test framework says the test.
  *   Where tests of one instance run at the same time, it has to say which of them is asking.
  */
final class LeanProofs private (
    val workspace: Path,
    kept: Option[Path],
    notChecked: String => Nothing,
    running: () => String,
    checksKeptIn: Option[Path],
    /** How the [[UplcBlaster]] tactics these proofs run map the variables, where a tactic does not
      * say it itself ([[UplcBlaster.withMappingUnlessSet]]).
      */
    val mapping: VariableMapping
) extends AutoCloseable {

    /** The Lean servers of the workspace: none is started before a check asks for one. */
    private val servers = LeanServers.in(workspace)

    /** Ends the server where [[close]] was not called and this is no longer used. A server that
      * still runs when the JVM ends is ended by the server itself.
      */
    private val cleanable = LeanProofs.cleaner.register(this, LeanProofs.Closing(servers))

    /** Ends the Lean server that runs. None is started after. Closing again does nothing. */
    override def close(): Unit = {
        try
            results.foreach(_.prune(completed.asScala.toSet, existing))
            writeUalExport()
        finally cleanable.clean()
    }

    /** Where the statements proved here are exported as documents of the Universal Annotation
      * Language, if they are: a directory under the one the environment variable
      * `SCALUS_UAL_EXPORT` names, or the one a build says ([[LeanProofs.ualExportResource]]), as
      * the Scalus sbt plugin's `ualExport` does. The directory has the name of what keeps these
      * proofs' results, `<Suite>` of `<Suite>.proofs.json`, or of the workspace.
      */
    private lazy val ualExportDirectory: Option[Path] =
        LeanProofs.exportRoot(LeanProofs.ualExportVariable, LeanProofs.ualExportResource).map {
            root =>
                val named = kept
                    .map(_.getFileName.toString.stripSuffix(".proofs.json"))
                    .getOrElse(workspace.getFileName.toString)
                root.resolve(named)
        }

    /** Whether every named statement proved here is written into the workspace as a Lean module
      * ([[writeStatement]]): where the environment variable `SCALUS_LEAN_EXPORT` is set, or a build
      * says so ([[LeanProofs.leanExportResource]]), as the plugin's `leanExport` does.
      */
    private lazy val leanExport: Boolean =
        LeanProofs
            .exportRoot(LeanProofs.leanExportVariable, LeanProofs.leanExportResource)
            .isDefined

    /** The properties of the statements proved so far, to be exported ([[ualExportDirectory]]). */
    private val ualProperties =
        new java.util.concurrent.ConcurrentLinkedQueue[scalus.verify.ual.UalExport.Property]()

    /** The statements the properties exported are of, by the properties' ids: two statements of one
      * id are an error, and not one property in place of the other.
      */
    private val ualStatementsById =
        new java.util.concurrent.ConcurrentHashMap[String, String]()

    /** Exports `statement`, proved by `result` in `verifier` with `tactic`, where these proofs
      * export: as a Lean module, and as a property that says what runs, the test's name. Each is
      * made by `tactic`, as it lowered the statement for its proof; of a proof with calls as
      * unknowns, by the tactic inside, and the module states the statement of runs of any number of
      * steps, and proves it from its check ([[UplcBlaster.assembledModule]]); and `unknowns`, that
      * tactic, writes beside it the module of the check it closed, of the statement with `premises`
      * ([[checkedModule]]). A statement without a name is not exported: a module and a property are
      * referred to by it. One that has no form in the language, as a proof within a budget or one
      * with calls as unknowns, is passed over.
      *
      * Where the modules are not written, a module of the statement that the workspace has is held
      * to the code, as the module the export would write now ([[heldToTheCode]]): a proof by hand
      * of it would be checked against programs that are not the code's, or cite an axiom it does
      * not have. So is the module of its check, which is written with it. `leanExport` writes them
      * again.
      */
    private def exportProved(
        verifier: Verifier,
        statement: Statement,
        premises: List[Statement],
        result: VerificationResult,
        tactic: UplcBlaster,
        unknowns: Option[CallsAsUnknowns]
    ): Unit = {
        if !statement.name.startsWith("#") then {
            val checked =
                unknowns.filter(_ => artifactOf(result).kind == ProofKind.BlasterOfUnknowns)
            if leanExport then
                // Both modules are made before either is written: where the check cannot be made,
                // the workspace keeps no module of the statement that imports a check it lacks.
                val proved = provedModule(verifier, statement, result, tactic)
                val check = checked.map(checkedModule(verifier, statement, premises, result, _))
                val _ = writtenStatement(statement, proved)
                check match
                    case Some((_, file, directory, written)) =>
                        // The module of the check is in the statement's directory of programs, and
                        // its own programs under it: the `.gitignore` of the generated modules
                        // leaves out their texts as well.
                        writeModule(file.getParent.getParent, file, directory, written)
                    case None => withoutCheck(statement)
            else
                val file =
                    LeanWorkspace.generated(workspace, LeanProofs.moduleName(statement.name))._2
                if Files.isRegularFile(file) then
                    val (module, _, _, written) = provedModule(verifier, statement, result, tactic)
                    heldToTheCode(statement, module, file, written)
                    checked match
                        case Some(unknowns) =>
                            val (module, file, _, written) =
                                checkedModule(verifier, statement, premises, result, unknowns)
                            heldToTheCode(statement, module, file, written)
                        case None => withoutCheck(statement)
            if ualExportDirectory.isDefined then
                val text = Option(currentLabel).filter(_.nonEmpty).getOrElse(statement.name)
                propertyOf(verifier, statement, result, text, tactic).foreach { property =>
                    val before = ualStatementsById.putIfAbsent(property.id, statement.name)
                    if before != null && before != statement.name then
                        failed(
                          s"${statement.name} and $before are both the property ${property.id} " +
                              "of the Universal Annotation Language: rename one"
                        )
                    ualProperties.removeIf(_.id == property.id)
                    ualProperties.add(property)
                }
        }
    }

    /** Holds the workspace's module of `statement`, in `file`, and its programs, to `written`, the
      * module as it is written of the code now: the text, which has the statement's formula, its
      * budget and the hashes of its programs, and, of a proved statement, the axiom of its result;
      * and the programs themselves. Where they differ and Lean can run, or is required, the test
      * fails, and says to write the module again; where Lean cannot run, as on a build of another
      * Scala version, whose programs differ, the statement is not checked, as a stale result is
      * not. The module is first to be the statement's ([[claimed]]).
      */
    private def heldToTheCode(
        statement: Statement,
        module: String,
        file: Path,
        written: UplcBlaster.StatementModule
    ): Unit = {
        claimed(statement, module, file)
        written.unlike(workspace, file).foreach { reason =>
            notOfTheCode(
              s"${statement.name}: the Lean module $module $reason. Write it with `sbt leanExport`."
            )
        }
    }

    /** A module of the workspace that is not the code's, as `message` says: the test fails where
      * Lean can run, or is required, and is not checked where it cannot, as a stale result is not.
      */
    private def notOfTheCode(message: String): Unit = {
        if leanAvailable || sys.env.contains("SCALUS_REQUIRE_LEAN") || requiredByBuild then
            failed(message)
        else notChecked(message)
    }

    /** `statement`, whose module is written as one not proved with calls as unknowns, keeps no
      * module of the check of an earlier proof, which would still say that the statement rests on
      * it, and which a proof that cites the statement imports: where these proofs export, it is
      * deleted, and where they do not, it is not of the code ([[notOfTheCode]]).
      */
    private def withoutCheck(statement: Statement): Unit = {
        val (module, file, _) = checkedPaths(statement)
        if leanExport then deletedCheck(statement)
        else if Files.isRegularFile(file) then
            notOfTheCode(
              s"${statement.name}: the Lean module $module is the check of an earlier proof, and " +
                  "the statement is not proved with calls as unknowns now. Write it with " +
                  "`sbt leanExport`."
            )
    }

    /** Deletes the module of the check of `statement`, and its programs, where the workspace has
      * them ([[withoutCheck]]).
      */
    private def deletedCheck(statement: Statement): Unit = {
        val (_, file, directory) = checkedPaths(statement)
        Files.deleteIfExists(file)
        scalus.verify.lean.Directories.remove(workspace.resolve(directory))
    }

    /** Writes the documents of the properties exported ([[ualExportDirectory]]). The blueprint is
      * referred to as `plutus.json` beside them. A checking context is written for each property
      * where the environment variable `SCALUS_UAL_ENVIRONMENT` names the manifest of the consumer's
      * environment.
      */
    private def writeUalExport(): Unit = {
        ualExportDirectory.filter(_ => !ualProperties.isEmpty).foreach { directory =>
            import scalus.verify.ual.UalExport
            val environment =
                sys.env.get(LeanProofs.ualEnvironmentVariable).filter(_.nonEmpty).map { file =>
                    val path = Path.of(file)
                    UalExport.Artifact(path.getFileName.toString, Some(Files.readAllBytes(path)))
                }
            val bundle = UalExport.bundle(
              UalExport.Preamble(
                title = directory.getFileName.toString,
                description = "Statements about compiled programs, proved with Scalus.",
                version = "1.0.0",
                authors = List("Scalus"),
                created = java.time.LocalDate.now().toString,
                license = None
              ),
              UalExport.Artifact("plutus.json", None),
              environment,
              ualProperties.asScala.toList.sortBy(_.id)
            )
            bundle.writeTo(directory)
            environment.foreach(manifest =>
                manifest.bytes.foreach(Files.write(directory.resolve(manifest.uri), _))
            )
        }
    }

    /** The tests that ran to their end ([[finished]]): [[close]] prunes the kept results they no
      * longer state.
      */
    private val completed = java.util.concurrent.ConcurrentHashMap.newKeySet[String]()

    /** Says that the test `label` ran to its end, so that what it no longer states is not kept. A
      * test framework says it of every test that passed; [[during]] says it where its body returns.
      */
    def finished(label: String): Unit = { completed.add(label) }

    /** All the tests there are, said by [[tests]]. */
    @volatile private var existing: Option[Set[String]] = None

    /** Says which tests there are, all of them, whichever of them run: what is kept only for tests
      * that are not among them, as a test that was renamed or removed, is not kept. A test
      * framework knows them, once all of them are registered: it says them before [[close]].
      */
    def tests(names: Set[String]): Unit = { existing = Some(names) }

    /** Gives a tactic the Lean server: the one that runs, or another where that one has ended. A
      * tactic asks when it runs a check, and the statement is then not checked, or the check fails,
      * where Lean cannot run here ([[requireLean]]). A tactic that runs no check needs no Lean.
      */
    val lean: LeanServerProvider = new LeanServerProvider {
        override def server(): Either[String, LeanServer] = {
            requireLean()
            servers.server()
        }
        override def workspace: Option[Path] = Some(LeanProofs.this.workspace)
    }

    /** Why Lean cannot run here, or nothing where it can: it needs `lake` on the `PATH`, Scalus's
      * Lean library built where the workspace has it, and the packages that the workspace's
      * manifest pins cloned at their revisions. Build the workspace with `lake build` to run the
      * checks.
      *
      * A library built before the manifest pinned another package, or another revision of one, is
      * built still. Lake clones the package when a check starts, so the check would fail where the
      * network cannot be reached, or take the clone's time.
      */
    lazy val leanMissing: Option[String] = {
        val lake = sys.env
            .getOrElse("PATH", "")
            .split(File.pathSeparator)
            .exists(directory =>
                // `lake.exe` is its name on Windows.
                List("lake", "lake.exe")
                    .exists(lake => Files.isExecutable(Path.of(directory, lake)))
            )
        val build = "run `lake build` there, the sbt task leanBuild"
        if !lake || !LeanProofs.isBuilt(workspace) then
            Some(s"requires lake and a built Lean workspace in $workspace: $build")
        else
            val notAtPins = LeanWorkspace.notAtPins(workspace)
            Option.when(notAtPins.nonEmpty)(
              s"requires the packages of the Lean workspace $workspace at the revisions of its " +
                  s"manifest, but ${notAtPins.mkString(", ")}: $build"
            )
    }

    /** Whether Lean can run here ([[leanMissing]]). */
    lazy val leanAvailable: Boolean = leanMissing.isEmpty

    /** Whether the build requires Lean of this run ([[LeanProofs.requireLeanResource]]), as the
      * plugin's `verify` does.
      */
    private lazy val requiredByBuild: Boolean = LeanProofs.requiredByBuild(LeanProofs.resources)

    /** Says that nothing is checked where Lean cannot run here ([[notChecked]]). With the
      * `SCALUS_REQUIRE_LEAN` environment variable set, as in the Lean-Proofs workflow, or where the
      * build requires Lean, as the plugin's `verify` does, a missing Lean is a failure, so the
      * proofs cannot pass by not running.
      */
    def requireLean(): Unit =
        leanMissing.foreach { missing =>
            if sys.env.contains("SCALUS_REQUIRE_LEAN") || requiredByBuild then failed(missing)
            else notChecked(missing)
        }

    /** How the kept results are used: as the environment variable `SCALUS_KEPT_RESULTS` says,
      * `use`, `recalculate`, `frozen`, or `off` for not at all. Without it, a run that requires
      * Lean by `SCALUS_REQUIRE_LEAN` recalculates, as the Lean-Proofs workflow does; one that has
      * Lean, or whose build requires it, as `verify`, uses what is kept, and asks Lean what
      * changed; and one without Lean, as ci-jvm, takes what is kept and asks nothing.
      */
    lazy val keptMode: Option[KeptResults.Mode] =
        if kept.isEmpty then None
        else
            sys.env.get("SCALUS_KEPT_RESULTS") match
                case Some("off")         => None
                case Some("use")         => Some(KeptResults.Mode.Use)
                case Some("recalculate") => Some(KeptResults.Mode.Recalculate)
                case Some("frozen")      => Some(KeptResults.Mode.Frozen)
                case Some(other) =>
                    throw new IllegalArgumentException(
                      s"SCALUS_KEPT_RESULTS is use, recalculate, frozen or off, not $other"
                    )
                case None =>
                    if sys.env.contains("SCALUS_REQUIRE_LEAN") then
                        Some(KeptResults.Mode.Recalculate)
                    else if leanAvailable || requiredByBuild then Some(KeptResults.Mode.Use)
                    else Some(KeptResults.Mode.Frozen)

    /** The kept results, used in the way of [[keptMode]], by the test that runs. */
    private lazy val results: Option[KeptResults] =
        for
            file <- kept
            mode <- keptMode
        yield KeptResults.in(file, mode, () => currentLabel)

    /** What `during` says runs, in place of what `running` says. */
    private var named: Option[String] = None

    /** Runs `body` as `context`, for a caller that has no `running` to give: the kept results and
      * the kept checks of what it checks are said to be of `context`. Where `body` returns,
      * `context` has [[finished]]. After it, what ran before runs again. Where `running` says what
      * runs, as a test framework does, that is what runs, and `during` names nothing.
      *
      * It names what runs for every thread that states meanwhile. Tests that run at the same time
      * are told apart by `running`.
      */
    def during[A](context: String)(body: => A): A = {
        val before = synchronized {
            val before = named
            named = Some(context)
            before
        }
        try
            val result = body
            if running().isEmpty then finished(context)
            result
        finally synchronized { named = before }
    }

    /** What runs now: the test that states what is checked, as `running` says, or else what
      * [[during]] says, or the empty name for none.
      */
    private def currentLabel: String = {
        val test = running()
        if test.nonEmpty then test else synchronized { named.getOrElse("") }
    }

    /** The Lean server itself, for whoever speaks to it. It is these proofs': it is ended with
      * them, also where they are no longer used and were not closed. Whoever speaks to it keeps the
      * proofs.
      */
    def leanServer: LeanServer = lean.server() match
        case Right(server) => server
        case Left(reason)  => failed(reason)

    /** Starts a Lean server in `directory`, for whoever closes it. Nothing is checked, or the check
      * fails, where Lean cannot run for these proofs ([[requireLean]]): that is asked of their own
      * workspace, and not of `directory`, which may have no library of its own. It fails where the
      * server does not start.
      */
    def startLean(directory: Path): LeanServer = {
        requireLean()
        LeanServer.start(directory) match
            case Right(started) => started
            case Left(reason)   => failed(reason)
    }

    /** The verifier of these proofs, in which statements are declared by name, and run with
      * [[verify]]. Their results are kept in the file of these proofs, where they keep them, under
      * the statements' names, and used in the way of [[keptMode]]: a statement keeps its result
      * while statements around it change, are added or are removed.
      */
    lazy val verifier: Verifier = results.fold(Verifier.empty)(Verifier.keeping)

    /** Runs `request` in [[verifier]]: its tactic checks the statement, or the result kept of it is
      * taken. It says nothing of what the result is to be: a test holds it to what it expects
      * (`isProven`, `isRefuted`, `isInconclusive`). A statement that cannot be checked here, as
      * Lean does not run here or its kept result is stale, is not checked ([[notChecked]]).
      *
      * A proof makes the statement a theorem of [[verifier]], and a proof by [[UplcBlaster]] is
      * exported where these proofs export them. What a result is by its own account is held, as a
      * proof that Blaster did not say valid: a result that is not fails the test.
      *
      * Checks run one at a time: the verifier is not made for concurrent use, and its Lean server
      * runs one check after another anyway. An [[UplcBlaster]] of the request writes its checks
      * where these proofs keep them ([[keepingChecks]]).
      *
      * @return
      *   the result; a refutation's counterexample was replayed on the Scalus CEK
      */
    def verify(request: VerificationRequest): VerificationResult = verified(verifier, request)

    /** How each statement of a spec is proved, by the statement's name ([[provedBy]]). */
    private val specProofs =
        new java.util.concurrent.ConcurrentHashMap[
          String,
          (Statement, Statement => VerificationResult)
        ]()

    /** The statements of specs being proved now, so that one is not proved inside its own proof. */
    private val provingSpecs = java.util.concurrent.ConcurrentHashMap.newKeySet[String]()

    /** Declares how `statement`, the statement of a spec a function states in its code, is proved:
      * a proof that assumes specs ([[CallsAsUnknowns]]) proves it first where it is not yet a
      * theorem, so that it can cite it, as where its own test has not run.
      */
    def provedBy(statement: Statement)(prove: Statement => VerificationResult): Statement = {
        specProofs.put(statement.name, statement -> prove)
        statement
    }

    /** Proves each spec declared with [[provedBy]] that is not yet a theorem, but `goal`. */
    private def proveSpecs(goal: Statement): Unit =
        specProofs.values.asScala.toList.sortBy(_._1.name).foreach { (spec, prove) =>
            if spec.name != goal.name &&
                !verifier.theorems.exists(_.statement.name == spec.name) &&
                provingSpecs.add(spec.name)
            then
                try
                    val result = prove(spec)
                    if !result.meets(spec) then
                        failed(
                          s"${spec.name}, a spec ${goal.name} assumes: ${result.show}"
                        )
                finally provingSpecs.remove(spec.name)
        }

    /** The budget a check within one is asked for at ([[Budget.Within]]). */
    private def withinOf(blaster: UplcBlaster): Option[Int] = blaster.budget match
        case Budget.Within(steps) => Some(steps)
        case _                    => None

    /** Runs `request` in `verifier`, and holds the result to what it is by its own account: a proof
      * is among the verifier's theorems, a refuted statement is not, and a proof within a budget is
      * one where the request asks for a check within that budget, and makes no theorem.
      */
    private def verified(verifier: Verifier, request: VerificationRequest): VerificationResult = {
        val statement = request.statement
        val name = statement.name
        def isTheorem = verifier.theorems.exists(_.statement eq statement)
        val wasTheorem = isTheorem
        request.tactic match
            case unknowns: CallsAsUnknowns if unknowns.substituteAssumptions =>
                proveSpecs(statement)
            case _ =>
        val result = run(verifier, statement, request.tactic, request.premises)
        // The budget a check within one is asked for at.
        val within = request.tactic match
            case blaster: UplcBlaster      => withinOf(blaster)
            case unknowns: CallsAsUnknowns => withinOf(unknowns.inner)
            case _                         => None
        result match
            case VerificationResult.Proven(proof) =>
                proof.artifact match
                    case artifact: UplcBlaster.Artifact =>
                        checkedProof(artifact)
                        // A negative control that is proved fails its test: it is not exported
                        // as a statement proved. A proof with calls as unknowns is exported by the
                        // tactic inside, which lowers the statement as written, and its check by
                        // the tactic itself, which lowers the statement with unknowns.
                        val lowering = request.tactic match
                            case blaster: UplcBlaster      => Some(blaster -> None)
                            case unknowns: CallsAsUnknowns => Some(unknowns.inner -> Some(unknowns))
                            case _                         => None
                        lowering match
                            case Some((blaster, unknowns))
                                if statement.expected == ExpectedOutcome.Valid =>
                                exportProved(
                                  verifier,
                                  statement,
                                  request.premises,
                                  result,
                                  blaster.withMappingUnlessSet(mapping),
                                  unknowns.map(_.withInner(_.withMappingUnlessSet(mapping)))
                                )
                            case _ =>
                    case _ =>
                if !isTheorem then failed(s"$name: proved, and not among the verifier's theorems")
            // A check within a budget is asked for, and proves the statement within it, which is
            // no theorem.
            case VerificationResult.ProvenWithin(proof, _) =>
                if within.isEmpty then
                    failed(
                      s"$name: proved within a budget, where no check within one was asked for"
                    )
                proof.artifact match
                    case artifact: UplcBlaster.Artifact =>
                        checkedProof(artifact)
                        if !within.contains(artifact.budget) then
                            failed(
                              s"$name: proved within ${artifact.budget} steps, where a check " +
                                  s"within ${within.mkString} steps was asked for"
                            )
                    case _ =>
                if isTheorem && !wasTheorem then
                    failed(s"$name: proved within a budget, and made a theorem of")
            // A proof that rests on contracts no theorem proves is no theorem, and is not exported.
            case VerificationResult.ProvenAssuming(proof) =>
                proof.artifact match
                    case artifact: UplcBlaster.Artifact => checkedProof(artifact)
                    case _                              =>
                if isTheorem && !wasTheorem then
                    failed(s"$name: proved assuming contracts, and made a theorem of")
            case VerificationResult.Refuted(_) =>
                if isTheorem then failed(s"$name: refuted, and the verifier has a theorem of it")
            case _ =>
        result
    }

    /** [[verify]] with [[UplcBlaster]] at `budget`. By default the tactic finds the budget
      * ([[Budget.Auto]]). The budget is then a result, not a part of the statement: where results
      * are kept, it is kept with the proof, and a later search starts at it, so a statement that
      * has not changed is decided in one check, or taken as it was kept.
      */
    def verify(statement: Statement, budget: Budget = Budget.Auto): VerificationResult =
        verify(VerificationRequest(statement, UplcBlaster(budget, lean)))

    /** [[verify]] with [[UplcBlaster]] at a budget of `budget` steps of Lean's machine. */
    def verify(statement: Statement, budget: Int): VerificationResult =
        verify(statement, Budget.LeanSteps(budget))

    /** Runs `tactic` on `statement` in `verifier`: every check of these proofs runs so. An
      * [[UplcBlaster]] writes its checks where these proofs keep them ([[keepingChecks]]). A
      * statement that is stale, with nothing kept for it as it is now and no Lean to ask, is not
      * checked ([[notChecked]]).
      */
    private def run(
        verifier: Verifier,
        statement: Statement,
        tactic: Tactic,
        premises: List[Statement] = Nil
    ): VerificationResult = {
        val writing = tactic match
            case blaster: UplcBlaster =>
                keepingChecks(blaster.withMappingUnlessSet(mapping), statement)
            case unknowns: CallsAsUnknowns =>
                unknowns.withInner(inner =>
                    keepingChecks(inner.withMappingUnlessSet(mapping), statement)
                )
            case manual: LeanManual =>
                val mapped = manual.withMappingUnlessSet(mapping)
                writtenForHand(verifier, statement, mapped, premises)
                mapped
            case other => other
        verifier.synchronized { verifier.prove(statement, writing, premises) } match
            case VerificationResult.Inconclusive(reason) if reason.startsWith(KeptResults.stale) =>
                notChecked(s"${statement.name}: $reason")
            case result => result
    }

    /** [[verify]] in a verifier of its own, with the functions of [[verifier]], which keeps nothing
      * and makes no theorem: of a statement a tactic is not to decide, as one Lean does not finish
      * or one it fails on. A statement that unexpectedly gets a result here is to fail its test,
      * which says what it expects, and not to stand on that result from then on.
      */
    def verifyWithoutKeeping(statement: Statement, tactic: Tactic): VerificationResult = {
        val (own, declared) = ownStatement(statement)
        run(own, declared, tactic)
    }

    /** A verifier of its own, with the functions of [[verifier]] and nothing kept, and `statement`
      * declared in it as it is in [[verifier]], with its origin and what it is expected to give, so
      * that the tactic lowers it as it would there: a check there makes no theorem and keeps no
      * result.
      */
    private def ownStatement(statement: Statement): (Verifier, Statement) = {
        val own = Verifier.empty
        own.addFunctions(verifier.functions)
        own -> own.declare(statement)
    }

    /** That `statement`, declared in [[verifier]], holds on `values` read with `==>:` for each
      * `==>?:` ([[UplcBlaster.holdsAsImplicationOn]]): run on the Scalus CEK, without Lean. Of a
      * sample the function accepts, that its claims return `true` there, and so are not vacuous.
      */
    def holdsAsImplicationOn(statement: Statement, values: Constant*): Boolean =
        UplcBlaster.holdsAsImplicationOn(statement.prop, verifier.functions, values.toList) match
            case Right(Some(holds)) => holds
            case Right(None)  => failed(s"${statement.name} did not end within the replay budget")
            case Left(reason) => failed(s"${statement.name} cannot be run: $reason")

    /** [[verify]] with [[LeanManual]]: `statement` is proved by `theorem`, a theorem written by
      * hand in the module `module` of the workspace, of the statement as written at `budget` steps.
      * The statement's module is written where these proofs export ([[writtenForHand]]).
      */
    def verifyByHand(
        statement: Statement,
        module: String,
        theorem: String,
        budget: Int
    ): VerificationResult =
        verify(VerificationRequest(statement, LeanManual(module, theorem, budget, lean)))

    /** [[verifyByHand]] of the statement as written of runs of any number of steps
      * ([[LeanManual.ofAnyRun]]): of programs that walk lists of any length, which a proof by hand
      * proves by induction.
      */
    def verifyByHand(statement: Statement, module: String, theorem: String): VerificationResult =
        verify(VerificationRequest(statement, LeanManual.ofAnyRun(module, theorem, lean)))

    /** The module of `statement` that `tactic` checks a proof by hand of: written where these
      * proofs export, as the modules of the statements proved are, and held to the code where they
      * do not ([[heldToTheCode]]), before a result kept of it is taken: the proof imports it. The
      * tactic holds it to the code as well, where it runs. A statement the tactic cannot lower is
      * left to the tactic to report.
      */
    private def writtenForHand(
        verifier: Verifier,
        statement: Statement,
        tactic: LeanManual,
        premises: List[Statement]
    ): Unit =
        verifier.goalOf(statement, premises).toOption.flatMap(tactic.prepare(_).toOption).foreach {
            prepared =>
                val written = tactic.statementModule(prepared, workspace)
                if leanExport then
                    claimed(statement, written.module, written.file)
                    writeModule(
                      written.file.getParent,
                      written.file,
                      written.directory,
                      written.written
                    )
                else heldToTheCode(statement, written.module, written.file, written.written)
                withoutCheck(statement)
        }

    /** Fails where the module `module`, in `file`, may not be `statement`'s: it is the module of
      * the Lean types, its programs would have the names of those of a check (`<id>_Checked`), or
      * the workspace has it as the module of another statement whose name is the same Lean name.
      * Neither takes the other's module.
      */
    private def claimed(statement: Statement, module: String, file: Path): Unit = {
        if module.split('.').lastOption.exists(_.equalsIgnoreCase(LeanProofs.typesModule)) then
            failed(
              s"${statement.name}: its module would be $module, the module of the Lean types: " +
                  "rename it"
            )
        // The programs of a module are named after it with `_` for `.`: those of `<id>_Checked`
        // would be those of `<id>.Checked`, the module of the check of `<id>`.
        if module.endsWith(s"_${UplcBlaster.checkModuleName}") then
            failed(
              s"${statement.name}: its module would be $module, whose programs have the names of " +
                  s"those of the check of another statement, ${module
                          .stripSuffix(s"_${UplcBlaster.checkModuleName}")}: rename it"
            )
        if Files.isRegularFile(file) then
            UplcBlaster
                .statementModuleName(Files.readString(file, StandardCharsets.UTF_8))
                .filter(_ != statement.name)
                .foreach(other =>
                    failed(
                      s"${statement.name}: its module $module is the module of $other, whose " +
                          "name is the same as a Lean name: rename one"
                    )
                )
    }

    /** Writes `written`, a statement's module, into `file`, and its programs into `directory`, a
      * path from the workspace's: each file where its text differs. The `.gitignore` of
      * `generated`, the directory of the generated modules, leaves out the programs as text.
      */
    private def writeModule(
        generated: Path,
        file: Path,
        directory: String,
        written: UplcBlaster.StatementModule
    ): Unit = {
        // The programs as text are to be read, and Lean does not read them: they are large, change
        // with every change of the code, and are not committed. `leanExport` writes them again.
        LeanWorkspace.write(
          generated.resolve(".gitignore"),
          "# Written by Scalus. The programs as text, to be read: `leanExport` writes them.\n" +
              "*.uplc\n"
        )
        LeanWorkspace.write(file, written.text)
        written.programs.foreach((path, program) =>
            LeanWorkspace.write(workspace.resolve(path), UplcBlaster.programHex(program))
        )
        written.leaves.zipWithIndex.foreach((program, index) =>
            LeanWorkspace.write(
              workspace.resolve(directory).resolve(s"Leaf$index.uplc"),
              program.show
            )
        )
        // The programs of an earlier module that had more of them, or that read them from files
        // where this one has them in its text: nothing reads them, and they would stay committed
        // beside the module.
        val programs = workspace.resolve(directory)
        val leaf = """Leaf(\d+)\.(flat|uplc)""".r
        if Files.isDirectory(programs) then
            Using
                .resource(Files.list(programs))(_.iterator().asScala.toList)
                .filter(path =>
                    path.getFileName.toString match
                        case leaf(index, "flat") => index.toInt >= written.programs.size
                        case leaf(index, _)      => index.toInt >= written.leaves.size
                        case _                   => false
                )
                .foreach(Files.delete)
    }

    /** Writes `statement`, which `result` proved, into the workspace as a Lean module, and returns
      * the module's name: `<Package>.Generated.<name>`, where the name is the statement's, as a
      * Lean name may have it. The module defines `statement : Prop`, the proposition that was
      * proved, over the programs of the statement's tests, which are written beside it
      * ([[UplcBlaster.statementModule]]). A proof written by hand in the workspace is a theorem of
      * that proposition, and `lake build` there checks it against the programs of this code.
      *
      * Lean is not asked: a run without it writes the modules of the results that are kept. A file
      * is written where it is not the text already, so a module of code that has not changed is not
      * built again. A statement proved with calls as unknowns is not written here: its module names
      * the module of its check, which only the export writes, as it has the tactic that proved it.
      * The module of the check of an earlier such proof of the statement is deleted.
      */
    def writeStatement(statement: Statement, result: VerificationResult): String = {
        val artifact = artifactOf(result)
        // Its module names the module of its check, which only the tactic that proved it writes.
        if artifact.kind == ProofKind.BlasterOfUnknowns then
            failed(
              s"${statement.name} is proved with calls as unknowns: its module and the module of " +
                  "its check are written by the export, which has the tactic (`sbt leanExport`)"
            )
        val module = writtenStatement(
          statement,
          provedModule(
            verifier,
            statement,
            result,
            UplcBlaster(Budget.LeanSteps(artifact.budget), lean).withMapping(mapping)
          )
        )
        // It keeps no check of an earlier proof with calls as unknowns.
        deletedCheck(statement)
        module
    }

    /** [[writeStatement]] of `proved`, the module of `statement` ([[provedModule]]). A module of
      * another statement under the same name, as one whose name differs only where a Lean name
      * cannot have its characters, or the module of the Lean types, is an error, and not
      * overwritten.
      */
    private def writtenStatement(
        statement: Statement,
        proved: (String, Path, String, UplcBlaster.StatementModule)
    ): String = {
        val (module, file, directory, written) = proved
        claimed(statement, module, file)
        writeModule(file.getParent, file, directory, written)
        module
    }

    /** The module of `statement`, which `result` proved, as `tactic` writes it: its name, its file,
      * the directory of its programs from the workspace's, and the module, of a statement that is
      * proved, and of no other. The module of a proof with calls as unknowns, whose check is beside
      * it, is assembled: it proves the statement from the check and the theorems the proof cites
      * ([[assemblyOf]]).
      */
    private def provedModule(
        verifier: Verifier,
        statement: Statement,
        result: VerificationResult,
        tactic: UplcBlaster
    ): (String, Path, String, UplcBlaster.StatementModule) = {
        result match
            case VerificationResult.Proven(_) =>
            case other =>
                failed(
                  s"${statement.name}: a statement is written where it is proved, " +
                      s"got ${other.show}"
                )
        val id = LeanProofs.moduleName(statement.name)
        val (module, file) = LeanWorkspace.generated(workspace, id)
        val directory = workspace.relativize(file.getParent.resolve(id)).toString
        val goal = verifier.goalOf(statement)
        val artifact = artifactOf(result)
        val written =
            if artifact.kind == ProofKind.BlasterOfUnknowns then
                tactic.assembledModule(
                  goal,
                  artifact,
                  module,
                  directory,
                  assemblyOf(statement, result)
                )
            else tactic.statementModule(goal, artifact, module, directory)
        written match
            case Left(reason)   => failed(reason)
            case Right(written) => (module, file, directory, written)
    }

    /** How the module of `statement`, which `result` proved with calls as unknowns, proves it: from
      * the axiom of its check, `<module>.Checked.proved`, and each theorem the proof cites, by the
      * module of its statement and the Lean constant that proves it ([[citation]]), in the order of
      * their names.
      */
    private def assemblyOf(
        statement: Statement,
        result: VerificationResult
    ): UplcBlaster.Assembly = {
        val proof = result match
            case VerificationResult.Proven(proof) => proof
            case other =>
                failed(
                  s"${statement.name}: a statement is written where it is proved, got ${other.show}"
                )
        UplcBlaster.Assembly(
          checkedPaths(statement)._1,
          proof.usedLemmas.sortBy(_.statement.name).map(citation(statement, _))
        )
    }

    /** `lemma`, which the proof of `statement` cites, as its module cites it: the statement of the
      * lemma's module, and what proves it, the module's `proved` where Scalus proved it, or the
      * theorem written by hand that `lean-manual` checked, with the module that has it. A lemma
      * whose proof no Lean constant states is an error, as is one named by its content, which has
      * no module, and one whose modules import the module of `statement`, which would import them:
      * Lean refuses a cycle of imports.
      */
    private def citation(statement: Statement, lemma: Theorem): UplcBlaster.Citation = {
        val name = lemma.statement.name
        if name.startsWith("#") then
            failed(
              s"${statement.name} cites $name, a statement named by its content, which has no " +
                  "module: declare it with a name, as verifier.statement(\"<name>\", prop)"
            )
        val (module, _) = LeanWorkspace.generated(workspace, LeanProofs.moduleName(name))
        val cited = lemma.proof.artifact match
            case manual: LeanManual.Artifact =>
                UplcBlaster.Citation(
                  s"$module.statement",
                  manual.theorem,
                  List(module, manual.module)
                )
            case _: UplcBlaster.Artifact =>
                UplcBlaster.Citation(s"$module.statement", s"$module.proved", List(module))
            case other =>
                failed(
                  s"${statement.name} cites $name, whose proof, $other, no Lean constant states"
                )
        // The module of `statement` imports each module of the citation, and what that imports in
        // turn: a proof by hand, and the module of a lemma proved with calls as unknowns, which
        // imports the proofs it cites.
        val (own, _) = LeanWorkspace.generated(workspace, LeanProofs.moduleName(statement.name))
        LeanProofs.importing(workspace, own, cited.modules).foreach { importing =>
            failed(
              s"${statement.name} cites $name, whose module $importing imports $own, the module " +
                  s"of ${statement.name}, there or through the modules it imports. That module " +
                  "imports the proofs it cites, and Lean refuses a cycle of imports: prove " +
                  s"$name in a module that does not import $own"
            )
        }
        cited
    }

    /** The module of the check that `result`, a proof of `statement` with calls as unknowns,
      * closed, as `unknowns` writes it ([[CallsAsUnknowns.checkModule]]): its name, its file, the
      * directory of its programs from the workspace's, and the module. The check is of the goal the
      * proof was of, the statement with `premises`, the statements the request assumed
      * ([[VerificationRequest.premises]]): Blaster closed that. It is under the statement's module,
      * `<module>.Checked`, in the statement's directory of programs, with its own programs under
      * it: no statement's module is in that directory, as a statement's module name has no `.`.
      */
    private def checkedModule(
        verifier: Verifier,
        statement: Statement,
        premises: List[Statement],
        result: VerificationResult,
        unknowns: CallsAsUnknowns
    ): (String, Path, String, UplcBlaster.StatementModule) = {
        val (module, file, directory) = checkedPaths(statement)
        verifier
            .goalOf(statement, premises)
            .flatMap(goal =>
                unknowns.checkModule(
                  goal,
                  artifactOf(result),
                  module,
                  directory,
                  module.stripSuffix(s".${UplcBlaster.checkModuleName}")
                )
            ) match
            case Left(reason)   => failed(reason)
            case Right(written) => (module, file, directory, written)
    }

    /** The name of the module of the check of `statement`, its file, and the directory of its
      * programs from the workspace's ([[checkedModule]]).
      */
    private def checkedPaths(statement: Statement): (String, Path, String) = {
        val (module, file, directory) = LeanWorkspace.generatedUnder(
          workspace,
          LeanProofs.moduleName(statement.name),
          UplcBlaster.checkModuleName
        )
        (module, file, workspace.relativize(directory).toString)
    }

    /** `statement`, which `result` proved, as a property of the Universal Annotation Language that
      * says `text`: its id is the statement's name, as an id may have it, and its functions are the
      * programs of the statement's tests ([[UplcBlaster.ualStatement]]).
      * [[scalus.verify.ual.UalExport.bundle]] makes the documents of the language of such
      * properties. It fails where the statement has no form in the language.
      */
    def ualProperty(
        statement: Statement,
        result: VerificationResult,
        text: String
    ): scalus.verify.ual.UalExport.Property =
        // The language has no form of a proof of the statement with its walks as unknowns: the
        // statement as written was not proved at that budget.
        if artifactOf(result).kind == ProofKind.BlasterOfUnknowns then
            failed(
              s"${statement.name} is proved with its walks as unknowns, which the Universal " +
                  "Annotation Language has no form of"
            )
        else
            propertyOf(
              verifier,
              statement,
              result,
              text,
              UplcBlaster(Budget.LeanSteps(artifactOf(result).budget), lean).withMapping(mapping)
            ).getOrElse(
              failed(s"${statement.name} has no form in the Universal Annotation Language")
            )

    /** [[ualProperty]] of a statement declared in `verifier`: none where it has no form in the
      * language.
      */
    private def propertyOf(
        verifier: Verifier,
        statement: Statement,
        result: VerificationResult,
        text: String,
        tactic: UplcBlaster
    ): Option[scalus.verify.ual.UalExport.Property] = {
        val artifact = result match
            case VerificationResult.Proven(_) => artifactOf(result)
            case other =>
                failed(
                  s"${statement.name}: a statement is exported where it is proved, " +
                      s"got ${other.show}"
                )
        val id = scalus.verify.ual.UalExport.propertyId(statement.name)
        tactic
            .ualStatement(verifier.goalOf(statement), artifact, id)
            .toOption
            .map(stated => scalus.verify.ual.UalExport.Property(id, text, stated))
    }

    /** Every clause of the specifications of the functions of [[verifier]], where their code states
      * them, and how each stands ([[Verifier.specifications]]).
      */
    def specifications: List[Specification] = verifier.specifications

    /** Fails where a clause of the specification of a function of [[verifier]] is not checked:
      * neither proved nor declared open ([[Verifier.open]]). It returns the clauses that are open,
      * to be said.
      */
    def checkSpecifications(): List[Specification] = {
        val all = verifier.specifications
        val unchecked = all.filter(_.status.isInstanceOf[ClauseStatus.Unchecked])
        if unchecked.nonEmpty then
            failed(
              ("clauses of the specifications of functions here are not checked:" ::
                  unchecked.map(specification => s"  ${specification.describe}")).mkString("\n")
            )
        all.filter(_.status.isInstanceOf[ClauseStatus.Open])
    }

    /** What [[UplcBlaster]] reported with the proof or the refutation that a check returned. */
    def artifactOf(result: VerificationResult): UplcBlaster.Artifact = {
        val proof = result match
            case VerificationResult.Proven(proof)          => proof
            case VerificationResult.ProvenWithin(proof, _) => proof
            case VerificationResult.ProvenAssuming(proof)  => proof
            case VerificationResult.Refuted(proof)         => proof
            case other =>
                failed(s"expected a proof or a refutation, got ${other.show}")
        proof.artifact match
            case artifact: UplcBlaster.Artifact => artifact
            case other => failed(s"expected UPLC Blaster's artifact, got $other")
    }

    /** The counterexample of the refutation that a check returned, replayed on the Scalus CEK: the
      * value of each variable, by its name.
      */
    def counterexampleOf(result: VerificationResult): Map[String, Constant] = result match
        case VerificationResult.Refuted(_) => artifactOf(result).counterexample.toMap
        case other                         => failed(s"expected a refutation, got ${other.show}")

    /** `tactic`, writing the checks of `statement` into a directory of its own
      * ([[LeanProofs.checksDirectoryName]], with the test that runs), under the directory of these
      * proofs, or else the one of `SCALUS_LEAN_KEEP_CHECKS`. The directory holds the checks of the
      * statement's last run ([[UplcBlaster.withLastChecksKeptIn]]). A tactic that was told where to
      * write its checks writes them there, as it was told.
      */
    private def keepingChecks(tactic: UplcBlaster, statement: Statement): UplcBlaster = {
        if tactic.checksKeptIn.isDefined then tactic
        else
            checksKeptIn.orElse(tactic.keptChecks) match
                case None => tactic
                case Some(base) =>
                    val directory = LeanProofs.checksDirectoryName(statement, currentLabel)
                    tactic.withLastChecksKeptIn(base.resolve(directory))
    }

    /** Fails where a proof by [[UplcBlaster]] is not one by its own account: Blaster did not say
      * valid, or Lean reported an error in deciding a closed statement. A proof that was kept has
      * nothing of Lean's from this run.
      */
    private def checkedProof(artifact: UplcBlaster.Artifact): Unit = {
        artifact.kind match
            case ProofKind.Blaster | ProofKind.BlasterOfUnknowns =>
                if !artifact.kept && !artifact.output.contains("✅ Valid") then
                    failed(s"expected a valid proof, got ${artifact.output}")
            case ProofKind.LeanNative =>
                if artifact.output.contains("error") then
                    failed(s"expected a proof without an error, got ${artifact.output}")
            case other => failed(s"unexpected proof kind $other")
    }

    /** Declares `prop` in a fresh verifier and runs [[UplcBlaster]] on it, through Lean or, where
      * the results are kept, from what is kept. A statement that is stale, with nothing kept for it
      * as it is now and no Lean to ask, is not checked ([[notChecked]]).
      */
    def verify(
        prop: Prop,
        budget: Budget,
        functions: Seq[FunctionDef[?, ?]]
    ): (Verifier, Statement, VerificationResult) = {
        val verifier = verifierOf(functions)
        val statement = verifier.statement(prop)
        (verifier, statement, run(verifier, statement, UplcBlaster(budget, lean)))
    }

    /** [[verify]], at a budget of `budget` steps of Lean's machine. */
    def verify(
        prop: Prop,
        budget: Int,
        functions: Seq[FunctionDef[?, ?]]
    ): (Verifier, Statement, VerificationResult) =
        verify(prop, Budget.LeanSteps(budget), functions)

    /** Proves `prop` at a budget of `budget` steps, and returns how the proof was checked. */
    def proven(prop: Prop, budget: Int, functions: FunctionDef[?, ?]*): ProofKind =
        proof(prop, Budget.LeanSteps(budget), functions*).kind

    /** Proves `prop` within a budget of `budget` steps ([[Budget.Within]]): of the inputs on which
      * each test's program ends within it. Returns what the tactic keeps of the proof.
      */
    def provenWithin(prop: Prop, budget: Int, functions: FunctionDef[?, ?]*): UplcBlaster.Artifact =
        proof(prop, Budget.Within(budget), functions*)

    /** Proves `prop` at a budget the tactic finds, and returns that budget. */
    def provenAt(prop: Prop, functions: FunctionDef[?, ?]*): Int =
        proof(prop, Budget.Auto, functions*).budget

    /** Proves `prop`, and returns what the tactic keeps of the proof. */
    def proof(
        prop: Prop,
        budget: Budget,
        functions: FunctionDef[?, ?]*
    ): UplcBlaster.Artifact = {
        val verifier = verifierOf(functions)
        val statement = verifier.statement(prop)
        val result = verified(verifier, VerificationRequest(statement, UplcBlaster(budget, lean)))
        result match
            case VerificationResult.Proven(_) | VerificationResult.ProvenWithin(_, _) =>
                artifactOf(result)
            case other =>
                failed(s"${statement.name}: expected a proof, got ${other.show}")
    }

    /** The replayed counterexample of a statement that is refuted at a budget of `budget` steps.
      */
    def refuted(
        prop: Prop,
        budget: Int,
        functions: FunctionDef[?, ?]*
    ): Map[String, Constant] =
        refuted(prop, Budget.LeanSteps(budget), functions*)

    /** The replayed counterexample of a refuted statement. */
    def refuted(
        prop: Prop,
        budget: Budget,
        functions: FunctionDef[?, ?]*
    ): Map[String, Constant] = {
        val verifier = verifierOf(functions)
        val statement = verifier.refute(prop)
        verified(verifier, VerificationRequest(statement, UplcBlaster(budget, lean))) match
            case refutation @ VerificationResult.Refuted(_) => counterexampleOf(refutation)
            case other =>
                failed(
                  s"${statement.name}: expected a refutation, got ${other.show}"
                )
    }

    /** A verifier of its own for a statement without a name, with `functions`, keeping its results
      * where these proofs keep them.
      */
    private def verifierOf(functions: Seq[FunctionDef[?, ?]]): Verifier = {
        val verifier = results.fold(Verifier.empty)(Verifier.keeping)
        functions.foreach(verifier.addFunction)
        verifier
    }

    /** Why [[UplcBlaster]] is inconclusive about `prop`, with its check given up after `timeout`.
      */
    def inconclusive(
        prop: Prop,
        budget: Int,
        timeout: FiniteDuration,
        functions: FunctionDef[?, ?]*
    ): String =
        inconclusive(prop, UplcBlaster(Budget.LeanSteps(budget), lean, timeout), functions*)

    /** Why `tactic` is inconclusive about `prop`, declared in a verifier of its own. */
    def inconclusive(
        prop: Prop,
        tactic: UplcBlaster,
        functions: FunctionDef[?, ?]*
    ): String = {
        val verifier = Verifier.empty
        functions.foreach(verifier.addFunction)
        inconclusive(verifier, verifier.statement(prop), tactic)
    }

    private def inconclusive(
        verifier: Verifier,
        statement: Statement,
        tactic: Tactic
    ): String =
        run(verifier, statement, tactic) match
            case VerificationResult.Inconclusive(reason) =>
                if verifier.theorems.exists(_.statement eq statement) then
                    failed(s"${statement.name}: inconclusive, and the verifier has a theorem of it")
                reason
            case other =>
                failed(
                  s"${statement.name}: expected an inconclusive result, got " +
                      other.show
                )

    extension (result: VerificationResult) {

        /** Whether `result` is a proof that uses `specs`, and no other, each proved: of each
          * function whose calls it took as unknowns, the spec the function states in its code
          * (`function.spec`), which a theorem it cites proves
          * (docs/design/verification-details/call-rule.md). It checks the proof and directs
          * nothing: the tactic uses the spec of every call it takes as an unknown. A spec's
          * precondition is not used: it is what the calls owe.
          */
        def usesSpecs(specs: FunctionContract[?, ?]*): Boolean = result match
            case VerificationResult.Proven(proof) =>
                verifier.clausesAssumed(proof) ==
                    specs.flatMap(_.clauses).filter(_.kind != Clause.Kind.Expects).toSet
            case _ => false

        /** [[usesSpecs]], by the other name: the tactic assumes the specs, and the proof uses them.
          */
        def assumesSpecs(specs: FunctionContract[?, ?]*): Boolean = usesSpecs(specs*)
    }

    /** The integer `value` is, as a variable of a counterexample. */
    def integer(value: Constant): BigInt = value match
        case Constant.Integer(integer) => integer
        case other                     => failed(s"expected an integer, got $other")

    private def failed(message: String): Nothing = throw new AssertionError(message)
}

object LeanProofs {

    /** The first of `modules`, of `workspace`, that imports `own`, itself or through the modules of
      * the package it imports ([[LeanManual.imported]]): a module that imports each of `modules`,
      * as the module of a statement imports those of the theorems it cites, would close a cycle,
      * which Lean refuses.
      */
    private[uplcblaster] def importing(
        workspace: Path,
        own: String,
        modules: List[String]
    ): Option[String] = {
        val inPackage = s"${LeanWorkspace.packageName(workspace)}."
        modules.find(LeanManual.imported(workspace, _, inPackage).contains(own))
    }

    /** A statement was not checked here, with the reason: thrown where the caller of [[LeanProofs]]
      * says nothing else.
      */
    final class NotChecked(reason: String) extends RuntimeException(reason)

    /** Proofs in `workspace` that keep no results, and throw [[NotChecked]]. */
    def apply(workspace: Path): LeanProofs = apply(workspace, None)

    /** Proofs in `workspace` that keep their results in `kept`, and throw [[NotChecked]]. */
    def apply(workspace: Path, kept: Option[Path]): LeanProofs =
        apply(workspace, kept, reason => throw new NotChecked(reason))

    /** Proofs in `workspace`, with what happens where a statement cannot be checked here. */
    def apply(workspace: Path, kept: Option[Path], notChecked: String => Nothing): LeanProofs =
        apply(workspace, kept, notChecked, () => "")

    /** Proofs in `workspace`, with what happens where a statement cannot be checked here, and the
      * name of what runs when a statement is stated.
      */
    def apply(
        workspace: Path,
        kept: Option[Path],
        notChecked: String => Nothing,
        running: () => String
    ): LeanProofs =
        apply(workspace, kept, notChecked, running, None)

    /** Proofs as above, whose tactics also write every check they run into `checksKeptIn`, each in
      * a directory of its own ([[UplcBlaster.withChecksKeptIn]]). With `None` they follow the
      * environment variable `SCALUS_LEAN_KEEP_CHECKS`. A statement whose kept result is taken runs
      * no check, and writes none.
      */
    def apply(
        workspace: Path,
        kept: Option[Path],
        notChecked: String => Nothing,
        running: () => String,
        checksKeptIn: Option[Path]
    ): LeanProofs =
        apply(workspace, kept, notChecked, running, checksKeptIn, VariableMapping.default)

    /** Proofs as above, whose [[UplcBlaster]] tactics map the variables as `mapping` prefers, where
      * a tactic does not say it itself ([[VariableMapping]]).
      */
    def apply(
        workspace: Path,
        kept: Option[Path],
        notChecked: String => Nothing,
        running: () => String,
        checksKeptIn: Option[Path],
        mapping: VariableMapping
    ): LeanProofs =
        new LeanProofs(workspace, kept, notChecked, running, checksKeptIn, mapping)

    private val cleaner = Cleaner.create()

    /** Whether `c` is kept in the name of a directory: a lower-case letter or a digit of ASCII, or
      * one of `._-`.
      */
    private def plain(c: Char): Boolean =
        (c < 128 && c.isLetterOrDigit && !c.isUpper) || c == '.' || c == '_' || c == '-'

    /** The name of the directory for the checks of the statement `name`: the name itself where it
      * is a plain one ([[plain]]) of 100 characters at most. Otherwise each other character is
      * replaced, the first 100 are taken, as a file system takes names of 255 bytes at most, and a
      * hash of the name is added, so that two names that differ only there, or only in case, as a
      * file system may not tell them apart, do not share a directory.
      */
    private[uplcblaster] def directoryName(name: String): String = {
        if name.forall(plain) && !name.forall(_ == '.') && name.length <= 100 then name
        else
            val safe = name.take(100).map(c => if plain(c) then c else '_')
            val digest = java.security.MessageDigest.getInstance("SHA-256")
            val hash = digest
                .digest(name.getBytes(StandardCharsets.UTF_8))
                .take(4)
                .map(b => f"${b & 0xff}%02x")
                .mkString
            s"$safe-$hash"
    }

    /** The name of the directory of the checks of `statement`, which the test `test` checks: its
      * name, where it was declared with one ([[directoryName]]), and otherwise the test and its
      * content hash, as `only_a_payee_submits.3fa2c0d4e5f6a7b8`, or the hash alone without a test.
      * The hash tells statements of one test apart. Of the test, the first 100 characters are
      * taken, made plain ([[plain]]): a file system takes names of 255 bytes at most.
      */
    private[uplcblaster] def checksDirectoryName(statement: Statement, test: String): String = {
        val hash = statement.name.drop(1)
        if !statement.byContent then directoryName(statement.name)
        else if test.isEmpty then hash
        else
            val plainTest =
                test.toLowerCase(java.util.Locale.ROOT)
                    .take(100)
                    .map(c => if plain(c) then c else '_')
            s"$plainTest.$hash"
    }

    /** What ends the servers of proofs that are no longer used. It does not hold the proofs. */
    private final class Closing(servers: LeanServers) extends Runnable {
        override def run(): Unit = servers.close()
    }

    /** The environment variable that names the directory the statements proved are exported under,
      * as documents of the Universal Annotation Language.
      */
    val ualExportVariable = "SCALUS_UAL_EXPORT"

    /** The resource by which a build says that directory, as text: the Scalus sbt plugin's
      * `ualExport` writes it for the run of the tests it starts.
      */
    val ualExportResource = "scalus/verify/ual/export"

    /** The environment variable that names the manifest of a consumer's environment, which the
      * checking contexts of an export refer to.
      */
    val ualEnvironmentVariable = "SCALUS_UAL_ENVIRONMENT"

    /** The environment variable that, set, has every named statement proved written into the
      * workspace as a Lean module.
      */
    val leanExportVariable = "SCALUS_LEAN_EXPORT"

    /** The resource by which a build says the same: the plugin's `leanExport` writes it. */
    val leanExportResource = "scalus/verify/lean/export"

    /** The resource by which a build says that the run requires Lean: a statement that cannot be
      * checked here fails, as under `SCALUS_REQUIRE_LEAN`, and is not left unchecked. The kept
      * results are used, and what changed is asked of Lean. The plugin's `verify` writes it for the
      * run of the tests it starts.
      */
    val requireLeanResource = "scalus/verify/lean/require"

    /** Whether the build requires Lean of the run whose class path `loader` reads
      * ([[requireLeanResource]]).
      */
    def requiredByBuild(loader: ClassLoader): Boolean =
        loader.getResource(requireLeanResource) != null

    /** The class loader the resources of a build are read with: that of the tests that run, as for
      * the workspace ([[projectWorkspace]]), where there is one.
      */
    private def resources: ClassLoader =
        Option(Thread.currentThread.getContextClassLoader).getOrElse(getClass.getClassLoader)

    /** The name of the module of the Lean types ([[scalus.verify.lean.LeanTypes]]), which no
      * statement's module may have.
      */
    private[uplcblaster] val typesModule = "Types"

    /** What the environment variable `variable` says, or else the resource `resource` on the class
      * path of these proofs, as a path: none where neither says anything.
      */
    private def exportRoot(variable: String, resource: String): Option[Path] =
        sys.env
            .get(variable)
            .filter(_.nonEmpty)
            .orElse(
              Option(resources.getResourceAsStream(resource)).map(stream =>
                  new String(Using.resource(stream)(_.readAllBytes()), StandardCharsets.UTF_8).trim
              )
            )
            .filter(_.nonEmpty)
            .map(Path.of(_))

    /** `name`, a statement's, as the name of a Lean module: its letters, digits and `_` of ASCII,
      * with `_` for every other character, and `S` before one that begins with a digit.
      */
    def moduleName(name: String): String = {
        val plain = name.map(c => if c < 128 && (c.isLetterOrDigit || c == '_') then c else '_')
        if plain.isEmpty || plain.head.isDigit then s"S$plain" else plain
    }

    /** The resource by which a build tells the tests of a project where the project's Lean
      * workspace is: the directory, as text. The Scalus sbt plugin writes it, from its setting
      * `leanWorkspace`.
      */
    val workspaceResource: String = "scalus/verify/lean/workspace"

    /** The Lean workspace of the project whose tests run. The build has it, and no test names it.
      *   - Where the build says it ([[workspaceResource]], on the class path `loader` reads), it is
      *     that directory, made ready ([[ready]]).
      *   - Otherwise it is the workspace of Scalus's Lean library ([[libraryWorkspace]]), where
      *     there is one: in Scalus's own sources.
      *
      * It fails where there is neither, so that proofs do not pass by having no workspace.
      */
    def projectWorkspace(loader: ClassLoader): Path =
        Option(loader.getResourceAsStream(workspaceResource)) match
            case Some(stream) =>
                val said = Using.resource(stream)(_.readAllBytes())
                ready(Path.of(new String(said, StandardCharsets.UTF_8).trim))
            case None =>
                if Files.isDirectory(libraryWorkspace) then libraryWorkspace
                else
                    throw new IllegalStateException(
                      "no Lean workspace is known for this project. With the Scalus sbt plugin, " +
                          "`sbt leanInit` creates the project's, and the build then says it to " +
                          "the tests. Without the plugin, name one: LeanProofs.ready(directory)"
                    )

    /** [[projectWorkspace]], with the class path of the thread that asks. */
    def projectWorkspace: Path = {
        val loader = Thread.currentThread.getContextClassLoader
        projectWorkspace(if loader != null then loader else getClass.getClassLoader)
    }

    /** The Lean workspace of a project's own in `directory`, made ready
      * ([[scalus.verify.lean.LeanWorkspaceTool.init]]): created where it is missing, with Scalus's
      * Lean library where its lakefile requires it from. That needs neither Lean nor the network.
      * So whoever states proofs has the workspace in a checkout that has run nothing else, and the
      * results kept for them stand there: they rest on the library's sources, which are not
      * committed.
      *
      * It fails where the workspace does not agree with the library. Its checks would run with
      * another Lean, or other packages, than the library is for.
      *
      * A `directory` that is not absolute is taken from the working directory, which for the tests
      * of a module is the build's root unless they are forked. [[inSources]] finds a workspace that
      * is there from either.
      */
    def ready(directory: Path): Path = {
        val outcome = LeanWorkspaceTool.init(directory)
        if outcome.notes.nonEmpty then
            throw new AssertionError(
              (s"the Lean workspace ${outcome.workspace} does not agree with Scalus's Lean " +
                  "library" :: outcome.notes).mkString("\n  ")
            )
        outcome.workspace
    }

    /** The workspace of Scalus's Lean library: the directory the environment variable
      * `SCALUS_LEAN_WORKSPACE` names, or the one in Scalus's sources. A project of its own has
      * neither, and a workspace of its own ([[ready]]).
      */
    lazy val libraryWorkspace: Path =
        sys.env
            .get("SCALUS_LEAN_WORKSPACE")
            .filter(_.nonEmpty)
            .map(Path.of(_))
            .getOrElse(librarySources)

    /** The workspace of Scalus's Lean library in Scalus's sources. */
    def librarySources: Path = inSources("scalus-verification", "src", "main", "lean")

    /** A directory of a build's sources, named from the build's root, and looked up from the
      * working directory upwards. A forked test of a module runs in that module's directory, not in
      * the build's root.
      */
    def inSources(first: String, more: String*): Path = {
        val directory = Path.of(first, more*)
        Iterator
            .iterate(Path.of("").toAbsolutePath)(_.getParent)
            .takeWhile(_ != null)
            .map(_.resolve(directory))
            .find(Files.isDirectory(_))
            .getOrElse(directory)
    }

    /** Whether a check can run in `workspace`: Scalus's Lean library, which every check imports, is
      * compiled. It lies in the workspace itself, or in one that the workspace requires by its
      * path.
      */
    def isBuilt(workspace: Path): Boolean =
        (workspace :: LeanWorkspace.required(workspace).values.toList).exists { directory =>
            Files.isRegularFile(directory.resolve(".lake/build/lib/lean/ScalusProofs/Run.olean"))
        }

    /** The revisions at which the manifest of `workspace` pins the packages it clones, by their
      * names.
      */
    def pinned(workspace: Path): Map[String, String] = LeanWorkspace.pinned(workspace)

    /** The Lean that `workspace` pins. */
    def toolchain(workspace: Path): String = LeanWorkspace.toolchain(workspace)
}
