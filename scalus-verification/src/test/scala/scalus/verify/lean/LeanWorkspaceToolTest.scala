package scalus.verify.lean

import org.scalatest.funsuite.AnyFunSuite
import scalus.*
import scalus.verify.*
import scalus.verify.Props.*
import scalus.verify.uplcblaster.{Budget, LeanProofs, LeanProofsSuite, UplcBlaster}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.concurrent.TimeUnit
import scala.jdk.CollectionConverters.*

/** The workspace a project's proofs get from [[LeanWorkspaceTool]]. All but the last test write
  * files and run no Lean.
  */
class LeanWorkspaceToolTest extends AnyFunSuite with LeanProofsSuite {
    import proofs.*

    /** Runs `body` with a directory of its own, which is removed after. It has `.git`, as the root
      * of a project has, so what is not the project's own goes into its `.scalus`, and into no
      * directory above it.
      */
    private def inDirectory[A](body: Path => A): A = {
        val root = Files.createTempDirectory("scalus-lean-workspace")
        try
            Files.createDirectory(root.resolve(".git"))
            body(root)
        finally Directories.remove(root)
    }

    private def library(root: Path): Path = root.resolve(".scalus").resolve("ScalusProofs")

    private def text(file: Path): String = Files.readString(file, StandardCharsets.UTF_8)

    /** The file `name` of Scalus's Lean library as the jar has it. */
    private def libraryBytes(name: String): Array[Byte] = {
        val stream = getClass.getResourceAsStream(s"/scalus/verify/lean/library/$name")
        assert(stream != null, s"the jar has no $name of the library")
        scala.util.Using.resource(stream)(_.readAllBytes())
    }

    private def libraryResource(name: String): String =
        new String(libraryBytes(name), StandardCharsets.UTF_8)

    /** The modules of the library's statements, as the jar has them: those under `Generated` that
      * define a statement.
      */
    private def libraryStatementModules: List[String] =
        libraryResource("index").linesIterator
            .filter(name => name.startsWith("ScalusProofs/Generated/") && name.endsWith(".lean"))
            .filter(name => libraryResource(name).contains("\ndef statement"))
            .toList

    private val sources = LeanProofs.librarySources

    /** Runs `command` in `directory`, and returns what it wrote. It fails where the command exits
      * with another code than 0, or has not finished in 20 minutes: then it is stopped, and the
      * failure says what it wrote until then.
      */
    private def runIn(directory: Path, command: String*): String = {
        val log = Files.createTempFile("scalus-lean-workspace-run", ".log")
        try
            val process = new ProcessBuilder(command*)
                .directory(directory.toFile)
                .redirectErrorStream(true)
                .redirectOutput(log.toFile)
                .start()
            val finished = process.waitFor(20, TimeUnit.MINUTES)
            if !finished then
                process.descendants().forEach(child => { child.destroyForcibly(); () })
                process.destroyForcibly().waitFor()
            val output = text(log)
            assert(finished, s"${command.mkString(" ")} did not finish in 20 minutes:\n$output")
            assert(process.exitValue == 0, s"${command.mkString(" ")}:\n$output")
            output
        finally Files.deleteIfExists(log)
    }

    test("a workspace is created, with Scalus's Lean library in `.scalus` of the project") {
        inDirectory { root =>
            val workspace = root.resolve("Htlc")
            val outcome = LeanWorkspaceTool.init(workspace)
            assert(outcome.created)
            assert(outcome.notes.isEmpty)

            val lakefile = text(workspace.resolve("lakefile.lean"))
            assert(lakefile.contains("package «Htlc» where"))
            assert(lakefile.contains("lean_lib «Htlc» where"))
            // The statements and the proofs are a library of their own, not of the default target.
            assert(lakefile.contains("lean_lib «HtlcProofs» where"))
            assert(
              lakefile.contains("globs := #[.submodules `Htlc.Generated, .submodules `Htlc.Proofs]")
            )
            // The directories those modules are in: Lake does not build without them.
            assert(Files.isDirectory(workspace.resolve("Htlc/Generated")))
            assert(Files.isDirectory(workspace.resolve("Htlc/Proofs")))
            assert(lakefile.contains("""require ScalusProofs from "../.scalus/ScalusProofs""""))
            assert(lakefile.contains("""packagesDir := "../.scalus/ScalusProofs/.lake/packages""""))
            assert(text(workspace.resolve("Htlc.lean")).startsWith("import ScalusProofs.Run\n"))
            assert(text(workspace.resolve(".gitignore")) == "/.lake\n")
            // The manifest Lake writes on the first build, with the revisions the library's
            // manifest pins: the workspace is the same before the build as after.
            assert(LeanWorkspace.pinned(workspace) == LeanWorkspace.pinned(sources))
            assert(
              LeanWorkspace.required(workspace) ==
                  Map("ScalusProofs" -> library(root).toAbsolutePath.normalize)
            )

            // The library is the one in Scalus's sources, file by file, so a check in the
            // workspace rests on the same Lean as one in the sources.
            val unpacked = library(root)
            val files = List(
              "lakefile.lean",
              "lean-toolchain",
              "lake-manifest.json",
              "ScalusProofs.lean",
              "ScalusProofs/Run.lean"
            )
            files.foreach(file =>
                assert(text(unpacked.resolve(file)) == text(sources.resolve(file)))
            )
            // The modules of the library's statements have their programs in their text: the
            // workspace builds them, to cite their statements, where `#import_uplc` would read a
            // program from the workspace's directory, and not from the library's. They are read
            // as the jar has them, and not as the sources do: a suite that exports its statements
            // rewrites those as it runs.
            val statements = libraryStatementModules
            assert(statements.nonEmpty)
            statements.foreach { module =>
                val unpackedText = text(unpacked.resolve(module))
                assert(unpackedText == libraryResource(module), module)
                assert(!unpackedText.contains("#import_uplc"), module)
            }
            assert(!libraryResource("index").linesIterator.exists(_.endsWith(".flat")))
            assert(LeanWorkspace.toolchain(workspace) == LeanWorkspace.toolchain(sources))
            assert(
              LeanWorkspace.environment(unpacked)("ScalusProofs") ==
                  LeanWorkspace.environment(sources)("ScalusProofs")
            )
            assert(text(root.resolve(".scalus").resolve(".gitignore")) == "*\n")
            assert(outcome.written.toSet.contains(workspace.resolve("lakefile.lean")))
            assert(outcome.written.toSet.contains(unpacked.resolve("ScalusProofs/Run.lean")))
        }
    }

    test("a created workspace has the manifest Lake writes on the first build") {
        // The vesting example's workspace requires the library in these sources, and its manifest
        // is the one Lake wrote. The same manifest, but for the spaces between its tokens.
        val vesting =
            LeanProofs.inSources("scalus-examples", "jvm", "src", "test", "lean", "LinearVesting")
        val written = LeanWorkspaceTool.manifestText(
          Files.readAllBytes(sources.resolve("lake-manifest.json")),
          "LinearVesting",
          "../../../../../../scalus-verification/src/main/lean"
        )
        def tokens(json: String): String = json.replaceAll("\\s+", "")
        assert(tokens(written) == tokens(text(vesting.resolve("lake-manifest.json"))))
    }

    test("a created workspace rests on the Lean side a built one rests on") {
        // What a kept result rests on, of Lean's side: a checkout that does not have the workspace
        // creates it, and takes the results kept where it was built.
        inDirectory { root =>
            val workspace = root.resolve("Htlc")
            LeanWorkspaceTool.init(workspace)
            val created = LeanWorkspace.environment(workspace)
            val built = LeanWorkspace.environment(sources)
            assert(created.keySet == built.keySet + "Htlc", created)
            built.foreach((part, hash) => assert(created(part) == hash, part))
        }
    }

    test("a workspace of the project's without a manifest gets the one Lake would write") {
        inDirectory { root =>
            val workspace = root.resolve("Htlc")
            LeanWorkspaceTool.init(workspace)
            val manifest = workspace.resolve("lake-manifest.json")
            val first = text(manifest)
            Files.delete(manifest)
            val again = LeanWorkspaceTool.init(workspace)
            assert(!again.created)
            assert(again.written == List(manifest))
            assert(again.notes.isEmpty)
            assert(text(manifest) == first)
        }
    }

    test("a second call writes nothing") {
        inDirectory { root =>
            LeanWorkspaceTool.init(root.resolve("Htlc"))
            val again = LeanWorkspaceTool.init(root.resolve("Htlc"))
            assert(!again.created)
            assert(again.written.isEmpty)
            assert(again.notes.isEmpty)
        }
    }

    test("the workspaces of a project have one library, in its `.scalus`") {
        inDirectory { root =>
            val htlc = root.resolve("contracts/src/test/lean/Htlc")
            val vesting = root.resolve("offchain/lean/Vesting")
            val first = LeanWorkspaceTool.init(htlc)
            val second = LeanWorkspaceTool.init(vesting)

            assert(Files.isRegularFile(library(root).resolve("ScalusProofs/Run.lean")))
            assert(!Files.exists(htlc.getParent.resolve(".scalus")))
            assert(!Files.exists(vesting.getParent.resolve(".scalus")))
            assert(
              text(htlc.resolve("lakefile.lean")).contains(
                """require ScalusProofs from "../../../../../.scalus/ScalusProofs""""
              )
            )
            assert(
              text(vesting.resolve("lakefile.lean")).contains(
                """packagesDir := "../../../.scalus/ScalusProofs/.lake/packages""""
              )
            )
            // The second finds the library there, and writes its own files only.
            assert(first.written.exists(_.startsWith(library(root))))
            assert(second.written.forall(_.startsWith(vesting)))
            assert(second.created && second.notes.isEmpty)
        }
    }

    test("a library that a workspace requires from outside a `.scalus` is not written") {
        inDirectory { root =>
            // As a workspace in Scalus's own sources, which requires the library from them.
            val elsewhere = root.resolve("lib/ScalusProofs")
            List("lean-toolchain", "lake-manifest.json", "ScalusProofs/Run.lean").foreach { file =>
                Files.createDirectories(elsewhere.resolve(file).getParent)
                Files.copy(sources.resolve(file), elsewhere.resolve(file))
            }
            val run = elsewhere.resolve("ScalusProofs/Run.lean")
            Files.writeString(run, "-- the sources as they are now\n")
            val workspace = root.resolve("Example")
            Files.createDirectories(workspace)
            Files.writeString(
              workspace.resolve("lakefile.lean"),
              "package «Example» where\nrequire ScalusProofs from \"../lib/ScalusProofs\"\n"
            )
            Files.copy(sources.resolve("lean-toolchain"), workspace.resolve("lean-toolchain"))

            val outcome = LeanWorkspaceTool.init(workspace)
            assert(!outcome.created)
            assert(outcome.written.isEmpty)
            assert(outcome.notes.isEmpty)
            assert(text(run) == "-- the sources as they are now\n")
            assert(!Files.exists(root.resolve(".scalus")))
            assert(!Files.exists(elsewhere.getParent.resolve(".gitignore")))
        }
    }

    test("a workspace whose lakefile requires the library by no path is said so") {
        inDirectory { root =>
            val workspace = root.resolve("Example")
            Files.createDirectories(workspace)
            Files.writeString(
              workspace.resolve("lakefile.lean"),
              "package «Example» where\nrequire ScalusProofs from git \"https://example.org/x\"\n"
            )
            val outcome = LeanWorkspaceTool.init(workspace)
            assert(!outcome.created)
            assert(outcome.written.isEmpty)
            assert(outcome.notes.exists(_.contains("does not require ScalusProofs from a path")))
            assert(!Files.exists(root.resolve(".scalus")))
        }
    }

    test("a workspace that is there is left as it is, and what disagrees is said") {
        inDirectory { root =>
            val workspace = root.resolve("Htlc")
            LeanWorkspaceTool.init(workspace)
            val lakefile = workspace.resolve("lakefile.lean")
            val changed = text(lakefile) + "\n-- the project's own\n"
            Files.writeString(lakefile, changed)
            Files.writeString(workspace.resolve("lean-toolchain"), "leanprover/lean4:v4.0.0\n")
            val manifest = text(sources.resolve("lake-manifest.json"))
            val revision = LeanWorkspace.pinned(sources)("Blaster")
            Files.writeString(
              workspace.resolve("lake-manifest.json"),
              manifest.replace(revision, "0" * revision.length)
            )

            val outcome = LeanWorkspaceTool.init(workspace)
            assert(!outcome.created)
            assert(outcome.written.isEmpty)
            assert(text(lakefile) == changed)
            assert(text(workspace.resolve("lean-toolchain")) == "leanprover/lean4:v4.0.0\n")
            assert(outcome.noteLines.asScala.toList == outcome.notes)
            assert(outcome.doneLines.asScala.toList == outcome.done)
            assert(outcome.done.forall(line => !outcome.notes.exists(line.contains)))
            outcome.notes match
                case List(lean, blaster) =>
                    assert(lean.contains("leanprover/lean4:v4.0.0"), lean)
                    assert(lean.contains(LeanWorkspace.toolchain(sources)), lean)
                    assert(blaster.contains("Blaster") && blaster.contains("lake update"), blaster)
                case other => fail(s"expected a note on Lean and one on Blaster, got $other")
        }
    }

    test("the library beside a workspace is brought up to date") {
        inDirectory { root =>
            val workspace = root.resolve("Htlc")
            LeanWorkspaceTool.init(workspace)
            val run = library(root).resolve("ScalusProofs/Run.lean")
            val gone = library(root).resolve("ScalusProofs/Gone.lean")
            val goneProgram = library(root).resolve("ScalusProofs/Generated/gone/Leaf0.flat")
            val goneDeeper = library(root).resolve("ScalusProofs/Old/gone/Leaf0.flat")
            val empty = library(root).resolve("ScalusProofs/Generated/empty")
            val built = library(root).resolve(".lake/build/kept")
            Files.writeString(run, "-- of another version\n")
            Files.writeString(gone, "-- a module the library no longer has\n")
            Files.createDirectories(goneProgram.getParent)
            Files.writeString(goneProgram, "a program the library no longer has\n")
            Files.createDirectories(goneDeeper.getParent)
            Files.writeString(goneDeeper, "a program the library no longer has\n")
            Files.createDirectories(empty)
            Files.createDirectories(built.getParent)
            Files.writeString(built, "what Lake built")

            val outcome = LeanWorkspaceTool.init(workspace)
            assert(outcome.written == List(run))
            assert(text(run) == text(sources.resolve("ScalusProofs/Run.lean")))
            assert(!Files.exists(gone))
            assert(!Files.exists(goneProgram))
            // The directory of the program goes with it, and its parent stays: it has modules.
            assert(!Files.exists(goneProgram.getParent))
            assert(Files.isDirectory(goneProgram.getParent.getParent))
            // Each directory it leaves empty goes, the parent after the child.
            assert(!Files.exists(goneDeeper.getParent.getParent))
            // An empty directory that no removed file was in stays.
            assert(Files.isDirectory(empty))
            assert(Files.exists(built))
        }
    }

    test("a directory whose name Lean cannot import, or has a library of, is no workspace") {
        inDirectory { root =>
            val dashed = intercept[IllegalArgumentException] {
                LeanWorkspaceTool.init(root.resolve("my-proofs"))
            }
            assert(dashed.getMessage.contains("my-proofs"))
            // A package of Scalus's Lean library, a library of Lean itself, and one that differs
            // from such a name in the case of its letters only.
            List("Blaster", "ScalusProofs", "Lean", "Std", "plutuscore").foreach { name =>
                val taken = intercept[IllegalArgumentException] {
                    LeanWorkspaceTool.init(root.resolve(name))
                }
                assert(taken.getMessage.contains(name))
            }
            // Nothing is written for a name that is refused, the library neither.
            val there = Files.list(root)
            try assert(there.iterator().asScala.toList == List(root.resolve(".git")))
            finally there.close()
        }
    }

    test("a workspace created over files that were there says what disagrees") {
        inDirectory { root =>
            val workspace = root.resolve("Htlc")
            Files.createDirectories(workspace)
            Files.writeString(workspace.resolve("lean-toolchain"), "leanprover/lean4:v4.0.0\n")

            val outcome = LeanWorkspaceTool.init(workspace)
            assert(outcome.created)
            assert(Files.exists(workspace.resolve("lakefile.lean")))
            assert(text(workspace.resolve("lean-toolchain")) == "leanprover/lean4:v4.0.0\n")
            assert(!outcome.written.contains(workspace.resolve("lean-toolchain")))
            outcome.notes match
                case List(lean) => assert(lean.contains("leanprover/lean4:v4.0.0"), lean)
                case other      => fail(s"expected a note on Lean, got $other")
        }
    }

    test("the packages that are not cloned at the revisions the manifest pins are said") {
        inDirectory { root =>
            val workspace = root.resolve("Htlc")
            LeanWorkspaceTool.init(workspace)
            // The created workspace shares the packages of the library beside it.
            val packages = library(root).resolve(".lake/packages").toAbsolutePath.normalize
            assert(LeanWorkspace.packagesDirectory(workspace).toAbsolutePath == packages)
            val pinned = LeanWorkspace.pinned(workspace)
            assert(pinned.keySet == LeanWorkspace.pinned(sources).keySet && pinned.nonEmpty)
            // Nothing is cloned yet, as in a checkout whose library was built before the manifest
            // pinned a package.
            assert(
              LeanWorkspace.notAtPins(workspace) ==
                  pinned.keys.toList.sorted.map(name => s"$name is not cloned in $packages")
            )

            // As Lake leaves a package: checked out at its revision, with a detached `HEAD`.
            def checkOut(name: String, revision: String): Unit = {
                val git = packages.resolve(name).resolve(".git")
                Files.createDirectories(git)
                Files.writeString(git.resolve("HEAD"), revision + "\n")
            }
            pinned.foreach(checkOut)
            assert(LeanWorkspace.notAtPins(workspace).isEmpty)

            val (name, revision) = pinned.head
            val other = "0" * revision.length
            checkOut(name, other)
            assert(
              LeanWorkspace.notAtPins(workspace) == List(s"$name is at $other, not at $revision")
            )
            checkOut(name, "ref: refs/heads/main")
            assert(
              LeanWorkspace.notAtPins(workspace) ==
                  List(s"$name is at ref: refs/heads/main, not at $revision")
            )
        }
    }

    test("a suite's workspace is made ready, and one that disagrees fails the test") {
        inDirectory { root =>
            val workspace = readyWorkspace(root.resolve("Htlc"))
            assert(workspace == root.resolve("Htlc").toAbsolutePath.normalize)
            assert(Files.isRegularFile(library(root).resolve("ScalusProofs/Run.lean")))

            Files.writeString(workspace.resolve("lean-toolchain"), "leanprover/lean4:v4.0.0\n")
            val failed = intercept[AssertionError] {
                readyWorkspace(workspace)
            }
            assert(failed.getMessage.contains("does not agree with Scalus's Lean library"))
            assert(failed.getMessage.contains("leanprover/lean4:v4.0.0"))
        }
    }

    test("a created workspace builds with Lake, and a statement is proved in it") {
        requireLean()
        inDirectory { root =>
            // Below the project's root, so its lakefile reaches the library through `..`.
            val workspace = readyWorkspace(root.resolve("contracts/src/test/lean/Created"))
            // What Lake cloned and built for the library, in the workspace `requireLean` found
            // built, serves the library unpacked here, whose sources are the same: only the
            // workspace's own modules are built.
            Files.createSymbolicLink(
              library(root).resolve(".lake"),
              leanWorkspace.resolve(".lake").toRealPath()
            )
            def lakeBuild(targets: String*): String =
                runIn(workspace, ("lake" :: "build" :: targets.toList)*)
            // As it was created, without a module of the project's own.
            lakeBuild()
            // With a proof written by hand, which nothing imports: the library of proofs builds it,
            // and the default target does not.
            val proof = workspace.resolve("Created").resolve("Proofs").resolve("Proof.lean")
            Files.writeString(proof, "theorem one_is_one : (1 : Nat) = 1 := rfl\n")
            val proofOlean = workspace.resolve(".lake/build/lib/lean/Created/Proofs/Proof.olean")
            lakeBuild()
            assert(LeanProofs.isBuilt(workspace))
            assert(!Files.exists(proofOlean))
            val output = lakeBuild("CreatedProofs")
            assert(Files.isRegularFile(proofOlean), output)
            assert(LeanWorkspace.pinned(workspace) == LeanWorkspace.pinned(sources))
            assert(LeanWorkspaceTool.init(workspace).notes.isEmpty)
            // The modules of the library's statements are elaborated here, where Lean runs in the
            // workspace's directory, as a proof of the project's that cites one builds them: they
            // have their programs in their text, and read none from a path.
            assert(libraryStatementModules.nonEmpty)
            libraryStatementModules.foreach(module =>
                runIn(workspace, "lake", "env", "lean", library(root).resolve(module).toString)
            )

            val servers = LeanServers.in(workspace)
            try
                val verifier = Verifier.empty
                val statement = verifier.statement(forAll[BigInt](x => x + BigInt(0) == x))
                verifier.verify(statement, UplcBlaster(Budget.LeanSteps(40), servers)) match
                    case VerificationResult.Proven(_) =>
                    case other                        => fail(s"expected a proof, got $other")
            finally servers.close()

            // A statement written into the workspace as a module, which Lake builds there, and
            // which the proofs hold to the code from then on.
            val proofs = LeanProofs(workspace, None, reason => cancel(reason))
            try
                val held = proofs.verifier.statement(
                  "held_to_the_code",
                  forAll[BigInt](x => x + BigInt(0) == x)
                )
                val result = proofs.verify(held, 40)
                assert(result.isProven, result.show)
                assert(proofs.writeStatement(held, result) == "Created.Generated.held_to_the_code")
                val (_, module) = LeanWorkspace.generated(workspace, "held_to_the_code")
                // The programs are beside it; their texts are not committed.
                assert(Files.isRegularFile(module.resolveSibling("held_to_the_code/Leaf0.flat")))
                assert(text(module.resolveSibling(".gitignore")).contains("*.uplc"))
                lakeBuild("CreatedProofs")
                assert(
                  Files.isRegularFile(
                    workspace.resolve(
                      ".lake/build/lib/lean/Created/Generated/held_to_the_code.olean"
                    )
                  )
                )
                // Checked again, the module is of the code.
                val again = proofs.verify(held, 40)
                assert(again.isProven, again.show)
                // A module of other programs than the code's fails the statement's check.
                Files.writeString(
                  module,
                  text(module).replaceAll("(?m)^  leaf0 [0-9a-f]{64}$", "  leaf0 " + "0" * 64)
                )
                val stale = intercept[AssertionError](proofs.verify(held, 40))
                assert(
                  stale.getMessage.contains("is not the statement's as the code has it"),
                  stale.getMessage
                )
                assert(stale.getMessage.contains("sbt leanExport"), stale.getMessage)
                // Another statement whose name is the same as a Lean name is an error, and does not
                // take the module of the first.
                val clash = proofs.verifier.statement(
                  "held.to.the.code",
                  forAll[BigInt](x => BigInt(0) + x == x)
                )
                val clashing = intercept[AssertionError](proofs.verify(clash, 40))
                assert(clashing.getMessage.contains("the module of held_to_the_code"), clashing)
                // So is one whose module would be that of the Lean types.
                val types =
                    proofs.verifier.statement("types", forAll[BigInt](x => x * BigInt(1) == x))
                val typed = intercept[AssertionError](
                  proofs.writeStatement(types, proofs.verify(types, 40))
                )
                assert(typed.getMessage.contains("the module of the Lean types"), typed)
            finally proofs.close()
        }
    }
}
