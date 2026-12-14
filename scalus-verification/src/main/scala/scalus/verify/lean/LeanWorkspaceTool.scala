package scalus.verify.lean

import com.github.plokhotnyuk.jsoniter_scala.core.*
import com.github.plokhotnyuk.jsoniter_scala.macros.JsonCodecMaker

import java.io.IOException
import java.nio.charset.StandardCharsets
import java.nio.file.attribute.BasicFileAttributes
import java.nio.file.{DirectoryNotEmptyException, FileVisitResult, Files, NoSuchFileException, Path, SimpleFileVisitor, StandardCopyOption}
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** Creates the Lean workspace of a project's proofs, and brings Scalus's Lean library to it. No
  * Lean runs for it, and no network is needed.
  *
  * A workspace is a Lake package in the project's sources, one for a contract or one for the
  * project. The checks of its statements run in it, and proofs written by hand belong there. What
  * is not the project's own is in `.scalus`, once for the project: Scalus's Lean library, as this
  * version of Scalus has it, and the packages the library requires, which Lake clones and builds
  * there for every workspace of the project.
  * {{{
  * .scalus/ScalusProofs/          Scalus's Lean library, unpacked from the jar; not committed
  * contracts/src/test/lean/Htlc/  a workspace: lakefile.lean, lean-toolchain, Htlc.lean, Htlc/
  * }}}
  * A workspace is created where its directory has no lakefile, and is the project's from then on:
  * nothing in it is written again, but the manifest where it has none. Its lakefile says where the
  * library is, and the library there is brought up to date on every call, as it is Scalus's.
  *
  * A workspace that is created has the manifest Lake writes on its first build, so it is the same
  * before the build as after, for the kept results of its proofs. Whether to commit it is the
  * project's: a checkout that does not have it gets it as its tests run.
  */
object LeanWorkspaceTool {

    /** The directory of a project that has what is not the project's own. */
    val sharedDirectory: String = ".scalus"

    /** The name of Scalus's Lean library, and of its directory in [[sharedDirectory]]. */
    val libraryName: String = "ScalusProofs"

    /** What [[init]] did for `workspace`: whether it created it, the files it wrote, there and of
      * the library, and where the workspace does not agree with the library. That is the project's
      * to settle.
      */
    final case class Outcome(
        workspace: Path,
        created: Boolean,
        written: List[Path],
        notes: List[String]
    ) {

        /** What was done, in lines, without the notes. */
        def done: List[String] = {
            val head =
                if created then s"Created the Lean workspace $workspace"
                else s"The Lean workspace $workspace is there, and is left as it is"
            val next =
                if created then
                    List(
                      "Build it with `lake build` there. The first build clones and builds what " +
                          "Scalus's Lean library requires, which takes minutes."
                    )
                else Nil
            head :: written.map(file => s"  wrote $file") ::: next
        }

        /** The outcome in lines, for a log. */
        def report: String = (done ::: notes.map(note => s"  note: $note")).mkString("\n")

        /** [[done]] and [[notes]] for a build tool, which reads them by reflection and says the
          * notes louder.
          */
        def doneLines: java.util.List[String] = done.asJava
        def noteLines: java.util.List[String] = notes.asJava
    }

    /** The libraries of Lean itself. Lean looks for a module in the workspace's own package first,
      * so a workspace of one of these names would stand in the way of that library.
      */
    private val leanLibraries = List("Init", "Std", "Lean", "Lake")

    /** Makes the workspace `workspace` ready: creates it where its directory has no lakefile, and
      * brings Scalus's Lean library up to date where the workspace's lakefile requires it from.
      *
      * A workspace that is created gets the name of its directory for its package, which has to be
      * a name Lean can import, and requires the library from `.scalus` of its project
      * ([[sharedDirectory]]): the nearest directory above it that has `.git`, or without one, the
      * directory the workspace is in. So the workspaces of a project have one library, and Lake
      * clones and builds its packages once.
      *
      * Only a library in a `.scalus` is written. A workspace that requires the library from another
      * path, as one in Scalus's own sources does, is only looked at.
      *
      * The suites of a build call this at the same time. A file is written at once, so a reader has
      * the old file or the new one, and two calls that write the same file leave it whole.
      */
    def init(workspace: Path): Outcome = synchronized {
        val directory = workspace.toAbsolutePath.normalize
        val name = Option(directory.getFileName).map(_.toString).getOrElse("")
        val parent = Option(directory.getParent).getOrElse(
          throw new IllegalArgumentException(
            s"a Lean workspace needs a directory above it: $directory"
          )
        )
        val lakefile = directory.resolve("lakefile.lean")
        val created = !Files.exists(lakefile) && !Files.exists(directory.resolve("lakefile.toml"))
        if created then
            checkName(name)
            val library = project(parent).resolve(sharedDirectory).resolve(libraryName)
            val unpacked = unpack(library)
            val path = directory.relativize(library).toString.replace('\\', '/')
            val written = List(
              lakefile -> lakefileText(name, path),
              directory.resolve("lean-toolchain") -> s"${LeanWorkspace.toolchain(library)}\n",
              directory.resolve(manifestFile) -> manifestText(name, path),
              directory.resolve(s"$name.lean") -> moduleText(name),
              directory.resolve(".gitignore") -> "/.lake\n"
            ).filter((file, text) => writeIfAbsent(file, text)).map(_._1)
            proofDirectories(directory, name)
            // A file that was there is left, as a `lean-toolchain`, and may not be the library's.
            Outcome(directory, true, written ::: unpacked, disagreements(directory, library))
        else
            required(lakefile) match
                case None =>
                    val note = s"its lakefile does not require $libraryName from a path, so " +
                        "Scalus's Lean library is not brought to it"
                    Outcome(directory, false, Nil, List(note))
                case Some(library) =>
                    val ours = library.getParent != null &&
                        library.getParent.getFileName.toString == sharedDirectory
                    val unpacked = if ours then unpack(library) else Nil
                    // A workspace of ours that Lake has not built yet has no manifest: it gets the
                    // one Lake would write, as a workspace that is created does.
                    val manifest = directory.resolve(manifestFile)
                    val path = directory.relativize(library).toString.replace('\\', '/')
                    val pinned =
                        if ours && writeIfAbsent(manifest, manifestText(name, path)) then
                            List(manifest)
                        else Nil
                    // The directories of the modules its libraries are made of: Lake does not build
                    // without them, and a checkout does not have them while they are empty.
                    val text = Files.readString(lakefile)
                    if text.contains(s".andSubmodules `$name]") then
                        Files.createDirectories(directory.resolve(name))
                    if text.contains(s".submodules `$name.${LeanWorkspace.GeneratedDirectory}") then
                        proofDirectories(directory, name)
                    Outcome(
                      directory,
                      false,
                      pinned ::: unpacked,
                      disagreements(directory, library)
                    )
    }

    /** Makes the directories of the statements Scalus writes and of the proofs written by hand,
      * which the library of proofs of a workspace globs, and Lake does not build without.
      */
    private def proofDirectories(directory: Path, name: String): Unit = {
        Files.createDirectories(directory.resolve(name).resolve(LeanWorkspace.GeneratedDirectory))
        Files.createDirectories(directory.resolve(name).resolve(LeanWorkspace.ProofsDirectory))
    }

    /** The name of the library of a workspace `name` that has the statements Scalus writes and the
      * proofs written by hand: `lake build <name>Proofs` builds them.
      */
    def proofsLibrary(name: String): String = s"${name}Proofs"

    /** `init <directory>` makes the workspace in the directory ready and prints what was done. */
    def main(args: Array[String]): Unit = args.toList match
        case "init" :: directory :: Nil => println(init(Path.of(directory)).report)
        case _ =>
            Console.err.println("usage: LeanWorkspaceTool init <directory of the workspace>")
            sys.exit(2)

    private def checkName(name: String): Unit = {
        if !name.matches("[A-Za-z][A-Za-z0-9_]*") then
            throw new IllegalArgumentException(
              s"the directory of a Lean workspace names its package, and `$name` is no name Lean " +
                  "can import: it has letters, digits and `_`, and starts with a letter"
            )
        val packages = LeanWorkspace.packagesIn(resource("lake-manifest.json")).map(_.name)
        val taken = leanLibraries ::: libraryName :: packages
        // Also where the letters differ in case only: a file system may not tell them apart.
        if taken.exists(_.equalsIgnoreCase(name)) then
            throw new IllegalArgumentException(
              s"`$name` cannot name a Lean workspace: Lean, or Scalus's Lean library, has a " +
                  "library of that name"
            )
    }

    /** The directory of the project that a workspace in `parent` is of: the nearest one, from
      * `parent` upwards, that has `.git`, as the root of a repository or of a worktree does.
      * Without one, `parent`.
      */
    private def project(parent: Path): Path =
        Iterator
            .iterate(parent)(_.getParent)
            .takeWhile(_ != null)
            .find(directory => Files.exists(directory.resolve(".git")))
            .getOrElse(parent)

    private val requirement = ("""require\s+«?""" + libraryName + """»?\s+from\s+"([^"]+)"""").r

    /** Where `lakefile` requires the library from, where it is a `lakefile.lean` that does so by a
      * path.
      */
    private def required(lakefile: Path): Option[Path] =
        if !Files.isRegularFile(lakefile) then None
        else
            requirement
                .findFirstMatchIn(Files.readString(lakefile, StandardCharsets.UTF_8))
                .map(found => lakefile.getParent.resolve(found.group(1)).normalize)

    private val resources = "/scalus/verify/lean/library/"

    /** The kinds of the library's files under its modules' directory that [[unpack]] removes where
      * the jar does not have them: its modules, and the programs that the modules of its statements
      * read from files until they had them in their text (`.flat`), which a library unpacked by an
      * earlier version of Scalus has.
      */
    private val unpacked = List(".lean", ".flat")

    private def resource(name: String): Array[Byte] = {
        val stream = getClass.getResourceAsStream(resources + name)
        if stream == null then
            throw new IllegalStateException(
              s"Scalus's Lean library is not on the classpath: no resource $resources$name"
            )
        Using.resource(stream)(_.readAllBytes())
    }

    /** Writes the library into `library` as the jar has it, and returns the files it wrote. A file
      * that is as the jar has it is not written, so Lake builds nothing again for it. A module, or
      * a program of an earlier version (`.flat`), that the jar does not have is removed, and so is
      * a directory that its removal leaves empty, where the jar has no file. What Lake built there,
      * in `.lake`, stays. The directory above is `.scalus`, which git is told to leave out.
      *
      * The suites of a build may unpack the library at the same time, each from a JVM or a class
      * loader of its own, so another may remove a file or a directory while this one reads them.
      */
    private def unpack(library: Path): List[Path] = {
        val ignored = library.getParent.resolve(".gitignore")
        val ignoring = if writeIfAbsent(ignored, "*\n") then List(ignored) else Nil
        val names = new String(resource("index"), StandardCharsets.UTF_8).linesIterator
            .filter(_.nonEmpty)
            .toList
        val written = names.flatMap { name =>
            val file = library.resolve(name)
            val bytes = resource(name)
            if Files.isRegularFile(file) && java.util.Arrays.equals(Files.readAllBytes(file), bytes)
            then None
            else
                write(file, bytes)
                Some(file)
        }
        val modules = library.resolve(libraryName)
        if Files.isDirectory(modules) then
            val kept = names.map(library.resolve(_)).toSet
            // The directories the jar has files in, which stay: another suite may be writing
            // into one.
            val keptDirectories = kept.flatMap(file =>
                Iterator.iterate(file.getParent)(_.getParent).takeWhile(_ != library)
            )
            // A directory that the files this call removed leave empty, as one of an earlier
            // statement's programs, goes too, and then its parent where that is empty after it.
            stale(modules, kept)
                .filter(Files.deleteIfExists)
                .map(_.getParent)
                .distinct
                .foreach(directory =>
                    Iterator
                        .iterate(directory)(_.getParent)
                        .takeWhile(above => above != modules && !keptDirectories.contains(above))
                        .takeWhile(removeIfEmpty)
                        .foreach(_ => ())
                )
        ignoring ::: written
    }

    /** The files under `modules` of the kinds [[unpacked]] that the jar does not have, `kept`. One
      * that another suite removes as they are read is not among them.
      */
    private def stale(modules: Path, kept: Set[Path]): List[Path] = {
        val found = List.newBuilder[Path]
        Files.walkFileTree(
          modules,
          new SimpleFileVisitor[Path] {
              override def visitFile(file: Path, attributes: BasicFileAttributes): FileVisitResult =
                  if attributes.isRegularFile && unpacked.exists(file.toString.endsWith(_)) &&
                      !kept.contains(file)
                  then found += file
                  FileVisitResult.CONTINUE

              override def visitFileFailed(file: Path, failure: IOException): FileVisitResult =
                  failure match
                      case _: NoSuchFileException => FileVisitResult.CONTINUE
                      case _                      => throw failure
          }
        )
        found.result()
    }

    /** Removes `directory` where it is empty, and says whether it is gone, as it is where another
      * suite removed it first. Java has no removal of a directory only where it is empty that does
      * not throw where it is not, so that exception is the answer that it stays.
      */
    private def removeIfEmpty(directory: Path): Boolean =
        try
            Files.deleteIfExists(directory)
            true
        catch case _: DirectoryNotEmptyException => false

    /** Writes `bytes` as `file` at once: into a file beside it, which then takes its place. */
    private def write(file: Path, bytes: Array[Byte]): Unit = {
        Files.createDirectories(file.getParent)
        val pid = ProcessHandle.current.pid
        val beside = file.resolveSibling(s".${file.getFileName}.$pid.${System.nanoTime}.tmp")
        try
            Files.write(beside, bytes)
            Files.move(
              beside,
              file,
              StandardCopyOption.ATOMIC_MOVE,
              StandardCopyOption.REPLACE_EXISTING
            )
        finally Files.deleteIfExists(beside)
    }

    /** Writes `text` into `file` where there is no such file, and says whether it did. */
    private def writeIfAbsent(file: Path, text: String): Boolean =
        if Files.exists(file) then false
        else
            write(file, text.getBytes(StandardCharsets.UTF_8))
            true

    /** Where a workspace does not agree with the library it requires from `library`: its Lean, and
      * the revisions of the packages its manifest pins. A check imports the library, so they have
      * to be the library's.
      */
    private def disagreements(directory: Path, library: Path): List[String] =
        if !Files.isRegularFile(library.resolve("lean-toolchain")) then
            List(s"its lakefile requires $libraryName from $library, where it is not")
        else
            val expected = LeanWorkspace.toolchain(library)
            val toolchain = directory.resolve("lean-toolchain")
            val lean =
                if !Files.isRegularFile(toolchain) then
                    List(s"it has no lean-toolchain: the library's is $expected")
                else
                    val found = LeanWorkspace.toolchain(directory)
                    if found == expected then Nil
                    else List(s"its lean-toolchain is $found, and the library's is $expected")
            val pinned = LeanWorkspace.pinned(directory)
            val revisions =
                if !Files.isRegularFile(directory.resolve("lake-manifest.json")) then Nil
                else
                    LeanWorkspace.pinned(library).toList.sortBy(_._1).flatMap { (name, revision) =>
                        pinned.get(name) match
                            case Some(`revision`) => None
                            case Some(other) =>
                                Some(
                                  s"its manifest pins $name at ${other.take(12)}, and the " +
                                      s"library's at ${revision.take(12)}: run `lake update` in it"
                                )
                            case None =>
                                Some(s"its manifest does not pin $name: run `lake update` in it")
                    }
            lean ::: revisions

    /** The manifest Lake reads and writes in a workspace. */
    private val manifestFile = "lake-manifest.json"

    /** A package of a Lake manifest, with every field Lake writes, to write a manifest from the
      * library's.
      */
    private final case class LakePackage(
        url: Option[String],
        `type`: String,
        subDir: Option[String],
        scope: Option[String],
        rev: Option[String],
        name: String,
        manifestFile: Option[String],
        inputRev: Option[String],
        inherited: Option[Boolean],
        dir: Option[String],
        configFile: Option[String]
    )

    private final case class LakeManifest(version: String, packages: List[LakePackage])
    private given JsonValueCodec[LakeManifest] = JsonCodecMaker.make

    /** The manifest of the workspace `name` that requires the library from `library`, its path from
      * the workspace, as Lake writes it on the first build: the library by its path, then the
      * packages the library's manifest pins, at its revisions, inherited from it.
      *
      * So a workspace that is created is the workspace Lake would build, and what a kept result
      * rests on is the same in it before the build as after ([[LeanWorkspace.environment]]): a
      * checkout that does not have the workspace takes the kept results of its proofs, where no
      * Lean runs.
      */
    private[lean] def manifestText(name: String, library: String): String =
        manifestText(resource(manifestFile), name, library)

    /** [[manifestText]], from the library's manifest `libraryManifest`. */
    private[lean] def manifestText(
        libraryManifest: Array[Byte],
        name: String,
        library: String
    ): String = {
        val read = readFromArray[LakeManifest](libraryManifest)
        def string(value: String): String =
            "\"" + value.replace("\\", "\\\\").replace("\"", "\\\"") + "\""
        def field(key: String, value: String): String = s"${string(key)}: $value"
        def optional(key: String, value: Option[String]): Option[String] =
            value.map(v => field(key, string(v)))
        val path = LakePackage(
          url = None,
          `type` = "path",
          subDir = None,
          scope = Some(""),
          rev = None,
          name = libraryName,
          manifestFile = Some(manifestFile),
          inputRev = None,
          inherited = Some(false),
          dir = Some(library),
          configFile = Some("lakefile.lean")
        )
        val inherited = read.packages.map(_.copy(inherited = Some(true)))
        def packageText(p: LakePackage): String = {
            val fields =
                optional("url", p.url).toList ++
                    List(field("type", string(p.`type`))) ++
                    (if p.`type` == "git" then List(field("subDir", p.subDir.fold("null")(string)))
                     else Nil) ++
                    optional("scope", p.scope) ++
                    optional("rev", p.rev) ++
                    List(field("name", string(p.name))) ++
                    optional("manifestFile", p.manifestFile) ++
                    optional("inputRev", p.inputRev) ++
                    p.inherited.map(i => field("inherited", i.toString)) ++
                    optional("dir", p.dir) ++
                    optional("configFile", p.configFile)
            fields.mkString("{", ",\n   ", "}")
        }
        val packages = (path :: inherited).map(packageText).mkString("[", ",\n  ", "]")
        List(
          field("version", string(read.version)),
          field("packagesDir", string(s"$library/.lake/packages")),
          field("packages", packages),
          field("name", string(name)),
          field("lakeDir", string(".lake"))
        ).mkString("{", ",\n ", "}\n")
    }

    private def lakefileText(name: String, library: String): String =
        s"""import Lake
           |open Lake DSL
           |
           |-- The Lean workspace of $name. Scalus runs the checks of its statements here, and proofs
           |-- written by hand belong here. Scalus created it, and it is yours from here on.
           |package «$name» where
           |  -- As in the workspace of Scalus's Lean library.
           |  moreGlobalServerArgs := #["--threads=4"]
           |  -- Blaster and PlutusCore are those of Scalus's Lean library: cloned and built beside it
           |  -- once, for every workspace of the project.
           |  packagesDir := "$library/.lake/packages"
           |
           |-- Scalus's Lean library, as the version of Scalus in the build has it. Scalus writes it
           |-- where this path says, as long as that is in a `.scalus`.
           |require $libraryName from "$library"
           |
           |-- What a check imports is imported by the root module, so building this library builds
           |-- what the checks need, and no more.
           |@[default_target]
           |lean_lib «$name» where
           |
           |-- The statements Scalus writes under `$name/Generated`, and the proofs written by hand under
           |-- `$name/Proofs`: `lake build ${proofsLibrary(
            name
          )}`, or `sbt leanProve`. A statement runs its
           |-- programs symbolically where it is built, which may take minutes, and a proof may not
           |-- hold yet, so they are not of the default target.
           |lean_lib «${proofsLibrary(name)}» where
           |  roots := #[]
           |  globs := #[.submodules `$name.Generated, .submodules `$name.Proofs]
           |""".stripMargin

    private def moduleText(name: String): String =
        s"""import $libraryName.Run
           |
           |/-!
           |$name. What a check of Scalus imports is imported here, so building this library builds
           |everything such a check needs. Proofs written by hand go into modules under
           |`$name/Proofs`, which `lake build ${proofsLibrary(name)}` builds.
           |-/
           |""".stripMargin
}
