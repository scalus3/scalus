import com.typesafe.tools.mima.core.*
import sbt.internal.util.ManagedLogger
import sbtwelcome.*
import java.net.URI
import sbt.util.Digest
import scala.scalanative.build.*

// =============================================================================
// GLOBAL SETTINGS
// =============================================================================

// sbt 2 defaults exportJars to true, so dependencies reach the classpath as jars. Tests that turn a
// resource URL into a directory Path (BlocksLedgerRulesValidator, CardanoLedgerVectorsTest) then fail
// with FileSystemNotFoundException. A bare setting applies to every subproject in sbt 2.
exportJars := false
// Scala Native publishes test-interface as "strict" (a patch release may break it). The Native
// projects get 0.5.13 from the plugin while scalatest and scalacheck ask for 0.5.8 and 0.5.10.
// sbt 1 resolved the same versions without an error; sbt 2.1 fails `update` on them. Only the
// test configuration uses this module. The full artifact name is needed: with `%%`, sbt 2.1 stores
// the scheme as plain `test-interface` and it does not match `test-interface_native0.5_3`.
libraryDependencySchemes += "org.scala-native" % "test-interface_native0.5_3" % VersionScheme.Always

val scalusStableVersion = "1.5.0"
// The MiMa-checked stable surface is scalus-core, scalus-cardano-ledger and
// scalus-bloxbean-cardano-client-lib (see docs/superpowers/specs/2026-07-28-1.0.0-m1-release-plan-design.md).
// Re-baseline at each milestone: bump scalusStableVersion after the release artifacts are on
// Maven Central and delete the then-obsolete mimaBinaryIssueFilters. Between releases,
// intentional breaks require a reviewed mimaBinaryIssueFilters entry with a comment.
val scalusCompatibleVersion = scalusStableVersion

// Bloxbean Cardano Client Library versions
val cardanoClientLibVersion = "0.7.3"
val yaciVersion = "0.4.7"
val yaciCardanoTestVersion = "0.1.0"
val scalatestVersion = "3.2.20"
val scalatestPlusScalacheckVersion = "3.2.20.0"
val borerVersion = "1.18.0"
val slf4jVersion = "2.0.20"
val magnoliaVersion = "1.3.24"
val pprintVersion = "0.9.6"
val monocleVersion = "3.3.0"
val jsoniterScalaVersion = "2.41.6"

//ThisBuild / scalaVersion := "3.8.0-RC1-bin-SNAPSHOT"
//ThisBuild / scalaVersion := "3.3.7-RC1-bin-SNAPSHOT"
//ThisBuild / scalaVersion := "3.7.3-RC1-bin-SNAPSHOT"
// LTS is the default build version.
val scala3LtsVersion = "3.3.9"
// Next LTS series.
val scala3NextLtsVersion = "3.9.0"
// Latest non-LTS series.
val scala3LatestVersion = "3.10.1"

// The versions the whole build cross-builds and tests. Each gets a published
// `scalus-plugin_<version>`: a Scala 3 compiler plugin must match the compiler exactly, so the
// plugin uses CrossVersion.full and each version is a distinct artifact. The `_3` library artifacts
// instead share one coordinate across all of Scala 3, so exactly one build may publish them:
// `publishOnlyLts` picks scala3LtsVersion, the oldest compiler, whose TASTy every supported
// compiler reads.
val supportedScalaVersions = Seq(scala3LtsVersion, scala3NextLtsVersion, scala3LatestVersion)
ThisBuild / scalaVersion := scala3LtsVersion
ThisBuild / organization := "org.scalus"
ThisBuild / organizationName := "Scalus"
ThisBuild / organizationHomepage := Some(uri("https://scalus.org/"))
ThisBuild / developers := List(
  Developer(
    id = "atlanter",
    name = "Alexander Nemish",
    email = "anemish@gmail.com",
    url = uri("https://github.com/nau")
  )
)

ThisBuild / description := "Scalus - DApps Development Platform for Cardano"
ThisBuild / licenses := List(License.Apache2)
ThisBuild / homepage := Some(uri("https://github.com/scalus3/scalus"))
ThisBuild / versionScheme := Some("early-semver")
// Push CI sets SCALUS_STABLE_VERSION, so the git version (`1.5.0+143-dff2d3b4-SNAPSHOT`) that
// sbt-buildinfo writes into scalus-core does not change a source on each commit and miss the task
// cache ([ci.alias.stable-version]). release.yml fails when it is set, so a published
// BuildInfo.version is always the git version ([ci.alias.release-guard]).
ThisBuild / version := {
    // `if (...)`, not `if ... then`: scalafmt reads .sbt files in its sbt dialect, which rejects it.
    if (sys.env.contains("SCALUS_STABLE_VERSION")) s"$scalusStableVersion-SNAPSHOT"
    else (ThisBuild / version).value
}

// BSP and semantic features
ThisBuild / semanticdbEnabled := true

// Pass JAVA_OPTS environment variable to forked test JVMs
// This allows configuring test JVM options via flake.nix or shell environment
//ThisBuild / Test / javaOptions ++= sys.env.get("JAVA_OPTS").toSeq.flatMap(_.split("\\s+"))

// Java version-specific JVM options
val javaVersion = sys.props("java.specification.version").toInt
// Enable native access for BLST JNI library (Java 22+)
ThisBuild / Test / javaOptions ++= (if (javaVersion >= 22) Seq("--enable-native-access=ALL-UNNAMED")
                                    else Nil)
// Suppress sun.misc.Unsafe deprecation warnings from Scala 3.3.x lazy vals (Java 23+)
ThisBuild / Test / javaOptions ++= (if (javaVersion >= 23)
                                        Seq("--sun-misc-unsafe-memory-access=allow")
                                    else Nil)
ThisBuild / run / javaOptions ++= (if (javaVersion >= 23)
                                       Seq("--sun-misc-unsafe-memory-access=allow")
                                   else Nil)

// Pin published Java bytecode to JDK 11 so artifacts stay loadable on JDK 11 regardless of the
// (newer) JDK used to build/publish – cardano-client-lib and the downstream consumers that bridge
// through scalus-bloxbean-cardano-client-lib target JDK 11. Only the Java sources need this; Scala
// already defaults to -Xtarget:8. Without it, building on JDK 21 emitted v65 Java classes.
ThisBuild / javacOptions ++= Seq("--release", "11")

// Incremental compilation: no log line per macro-triggered recompile, and invalidate only the
// affected children of a changed sealed type. Zinc notes the second can undercompile code whose
// macros list the children of a sealed type.
ThisBuild / incOptions ~= (_.withLogRecompileOnMacro(false).withUseOptimizedSealed(true))

// BSP development workflow optimizations
ThisBuild / watchBeforeCommand := Watch.clearScreen
ThisBuild / watchTriggeredMessage := Watch.clearScreenOnTrigger
ThisBuild / watchForceTriggerOnAnyChange := true

// Root only, as in sbt 1. sbt 2 applies a bare setting to every subproject, and Scala 2.12 scaladoc
// (the sbt 1 axis of scalusSbtPlugin) does not know these options.
LocalRootProject / Compile / doc / scalacOptions ++= Seq(
  "-groups",
  "-project-version",
  scalusStableVersion,
  "-project-footer",
  "Lantr.io"
)

// Every subproject (bare settings). Scaladoc reads the compiled TASTy and skips compiler-only
// options with a log line each, and a warning for -Xplugin. -semanticdb-target takes the next
// element as its value. -P: goes with -Xplugin: Scala 2.12 Scaladoc (the sbt 1 axis of
// scalusSbtPlugin) fails on "-P:semanticdb:..." once the SemanticDB plugin is gone.
Compile / doc / scalacOptions ~= { options =>
    val unused = Seq(
      "-Xplugin",
      "-P:",
      "-J",
      "-Xsemanticdb",
      "-semanticdb-target",
      "-Xcheck-macros",
      "-Xmax-inlines",
      "-Yexplicit-nulls"
    )
    options.zip("" +: options).collect {
        case (o, prev) if prev != "-semanticdb-target" && !unused.exists(o.startsWith) => o
    }
}
// Central validates the javadoc jar of a release only. A snapshot publishes on each master push,
// and its javadoc jar is the largest file (32 MB for scalus_3, 11 MB for its main jar).
Compile / packageDoc / publishArtifact := !isSnapshot.value

// =============================================================================
// COMMON SETTINGS
// =============================================================================

lazy val commonScalacOptions = Seq(
  "-deprecation",
  "-feature",
  "-explain",
  "-Wunused:imports",
//  "-Wunused:params",
  "-Xcheck-macros"
  //  "-rewrite",
  //  "-source:future-migration"
) // ++ profilingScalacOptions

// Published JVM artifacts pin the emitted bytecode so the (newer) build JDK doesn't raise the
// runtime floor, and so shared source can't reference an API newer than that floor. The 3.3 LTS
// line targets JDK 11 (cardano-client-lib's floor – the LTS artifacts are what JDK 11 consumers
// use); Scala 3.9.x and 3.10.x cannot emit below JDK 17 (their compilers require 17), so those
// variants target 17. Compile-scoped (test code may still use newer APIs); JVM only – -release is
// rejected on JS/Native.
val jvmReleaseTarget = Compile / scalacOptions ++= {
    if (scalaVersion.value.startsWith("3.3.")) Seq("-release", "11") else Seq("-release", "17")
}

// Library artifacts use the binary `_3` (and `_sjs1_3` / `_native0.5_3`) suffix, so every
// supported cross-build publishes to the SAME coordinates and they overwrite each other. Exactly
// one build may publish them, and it has to be the OLDEST supported compiler: a 3.3.x compiler
// refuses TASTy emitted by 3.9.x/3.10.x, while newer compilers read 3.3.x TASTy fine. Publishing
// from the LTS also keeps the JDK 11 bytecode floor (see jvmReleaseTarget). The newer lines stay
// cross-built for CI but unpublished. The compiler plugin is exempt: it uses CrossVersion.full, so
// each supported version is a distinct artifact and all of them are published.
val publishOnlyLts = publish / skip := (scalaVersion.value != scala3LtsVersion)

val fs2Version = "3.14.0"

// Compilation profiling options for analyzing compilation time
lazy val profilingScalacOptions = Seq(
  "-Vprofile", // Basic compilation profiling with file complexity
  "-Vprofile-sorted-by:complexity", // Sort by complexity to identify slow files
  "-Vprofile-details:10",
  //  "-Yprofile-enabled",             // Enable advanced profiling
  //  "-Yprofile-trace:trace.log"                // Generate trace files for perfetto.dev visualization

)

lazy val copySharedFiles = taskKey[Unit]("Copy shared files")
lazy val prepareNpmPackage = taskKey[Unit]("Make an copy scalus bundle.js to npm directory")
lazy val runNpmTests = taskKey[Unit]("Run npm TypeScript tests")
lazy val generateDts = taskKey[Unit]("Generate scalus.d.ts from the Scala.js facades' TASTy")
lazy val checkDtsUpToDate = taskKey[Unit]("Fail if the committed scalus.d.ts is stale")
lazy val installNpmTestDeps =
    taskKey[File](
      "Install npm deps required by Scala.js tests (Node resolves them via node_modules walk-up)"
    )

// Scoped to ThisBuild so it is evaluated exactly once per sbt run, even though every JS
// project's tests depend on it. Defining it per-project would let sbt run several `npm
// install` processes concurrently in the same directory, which corrupts the esbuild binary
// install (ETXTBSY) – the marker check below is not enough because all of them race past it
// before any writes the marker.
ThisBuild / installNpmTestDeps := Def.uncached {
    val base = (LocalRootProject / baseDirectory).value
    val log = streams.value.log
    val nodeModules = base / "node_modules"
    val marker = nodeModules / ".scalus-test-deps-installed"
    val pkgJson = base / "package.json"
    if (!marker.exists() || pkgJson.lastModified() > marker.lastModified()) {
        log.info(s"Installing npm test dependencies in $base ...")
        val code = scala.sys.process.Process("npm" :: "install" :: Nil, base).!
        if (code != 0) sys.error("npm install for Scala.js test dependencies failed")
        IO.touch(marker)
    }
    nodeModules
}

// Shared settings for every Scala.js (cross) project.
//
// We emit standard ECMAScript modules and no longer use scalajs-bundler/webpack. npm
// dependencies (@noble/curves, @noble/hashes) are left as bare `import` specifiers in the
// linker output and resolved from node_modules, not bundled in. For tests, Node resolves
// those specifiers from the repo-root node_modules (it walks parent directories up from the
// linked test module), so we install them there before running tests.
/** Leaves the tests with a ScalaTest tag out of `test` and `testQuick`. `testOnly` still runs them:
  * a whole suite, or only its tagged tests with `-- -n <tag>`. An exclusion in `Test / testOptions`
  * would apply to `testOnly` too, where `-n` cannot undo it: sbt passes both, and ScalaTest's
  * exclusion wins.
  */
def excludeFromTest(tag: String): Seq[Def.Setting[?]] = Seq(
  Test / test / testOptions += Tests.Argument("-l", tag),
  Test / testQuick / testOptions += Tests.Argument("-l", tag)
)

/** The JVM jsoniter-scala-core for a Scala Native project's compiler.
  *
  * A macro runs inside the compiler, on the JVM, against the jars of the platform being compiled.
  * jsoniter's Scala Native jar reads its buffer through Native pointer intrinsics, which throw
  * `UndefinedBehaviorError` on a JVM, so a macro that parses JSON (the CardanoInfo macro) cannot
  * run it. The JVM jar sits in a hidden configuration, which is not published, and comes first on
  * the compile and test classpaths: the compiler and the macros load its classes, and the Native
  * linker, which reads only `.nir` files, still links the Native jar. The Native code type-checks
  * against the JVM jar, so the two must have the same version; the build fails when they differ.
  *
  * Scala.js needs no such jar today: the Scala.js jsoniter jar's read path uses no Scala.js
  * runtime, so its classes run on the compiler's JVM. A jsoniter release that changes that would
  * need the same treatment for `scalusJS`.
  */
lazy val MacroJvm = config("macro-jvm").hide

def jvmJsoniterForMacros: Seq[Def.Setting[?]] = {
    val organization = "com.github.plokhotnyuk.jsoniter-scala"
    def jvmFirst(configuration: Configuration): Def.Setting[?] =
        configuration / dependencyClasspath := {
            val rest = (configuration / dependencyClasspath).value
            val report = update.value
            val jvmJars =
                Classpaths.managedJars(MacroJvm, classpathTypes.value, report, fileConverter.value)
            def revision(conf: Configuration, name: String => Boolean): Option[String] =
                report
                    .configuration(conf)
                    .toSeq
                    .flatMap(_.modules)
                    .map(_.module)
                    .find(m => m.organization == organization && name(m.name))
                    .map(_.revision)
            val jvm = revision(MacroJvm, _ == "jsoniter-scala-core_3")
            val native = revision(configuration, _.startsWith("jsoniter-scala-core_native"))
            if (jvmJars.isEmpty || jvm.isEmpty)
                sys.error("the JVM jsoniter-scala-core for the macros is not resolved")
            if (jvm != native)
                sys.error(
                  s"jsoniter-scala-core differs: JVM ${jvm.getOrElse("-")} for the macros, " +
                      s"Native ${native.getOrElse("-")} for the code"
                )
            jvmJars ++ rest
        }
    Seq(
      ivyConfigurations += MacroJvm,
      // `%%` follows the project's platform in sbt 2, so it would pick the Native jar here.
      libraryDependencies += (organization %% "jsoniter-scala-core" % jsoniterScalaVersion % MacroJvm)
          .platform(Platform.jvm)
          .intransitive(),
      jvmFirst(Compile),
      jvmFirst(Test)
    )
}

lazy val jsModuleSettings: Seq[Def.Setting[?]] = Seq(
  scalaJSUseMainModuleInitializer := false,
  // withMinify is the Scala.js-native replacement for the now-deprecated Closure
  // Compiler. It's a no-op on top of esbuild's --minify for our current bundle, but we
  // keep it on as the officially-supported minification path for ESModule output.
  scalaJSLinkerConfig ~= { _.withModuleKind(ModuleKind.ESModule).withMinify(true) },
  // The IANA timezone database is ~590 KB of the minified bundle and nothing here uses it.
  // `scribe` -> `perfolation` pulls `scala-java-time-tzdb` in at compile scope, and its
  // `TzdbZoneRulesProvider` is `@EnableReflectiveInstantiation`, which makes it an
  // unconditional linker root: dead-code elimination can never drop it. Excluding the
  // artifact is the only way out. No JS-compiled code calls `ZoneId`/`ZoneRules`; plain
  // `Instant` arithmetic (`ofEpochMilli`/`toEpochMilli`) still works without a zone db.
  excludeDependencies += ExclusionRule("io.github.cquiroz", "scala-java-time-tzdb_sjs1_3"),
  // Every test task (test, testQuick, testOnly, testFull) loads the test frameworks, so this one
  // hook installs the npm test dependencies before any of them. In sbt 2, `test` does not call
  // `executeTests`, so a hook there missed it.
  Test / loadedTestFrameworks :=
      (Test / loadedTestFrameworks).dependsOn(ThisBuild / installNpmTestDeps).value
)

// Scalus Compiler Plugin Dependency
lazy val PluginDependency: List[Def.Setting[?]] = List(scalacOptions ++= {
    val jar = fileConverter.value.toPath((scalusPlugin / Compile / packageBin).value).toFile
    // add plugin timestamp to compiler options to trigger recompile of
    // main after editing the plugin. (Otherwise a 'clean' is needed.)

    // NOTE: uncomment for faster Scalus Plugin development
    // this will recompile the plugin when the jar is modified
    Seq(s"-Xplugin:${jar.getAbsolutePath}", s"-Jdummy=${jar.lastModified}")
    // Seq(s"-Xplugin:${jar.getAbsolutePath}")
})

// =============================================================================
// AGGREGATE PROJECTS
// =============================================================================

lazy val root: Project = project
    .in(file("."))
    .aggregate(
      scalusPlugin,
      scalus.js,
      scalus.jvm,
      scalus.native,
      scalusUplcJitCompiler,
      scalusTsExporter,
      scalusTsExporterFixtures,
      scalusCardanoLedger.jvm,
      scalusCardanoLedger.js,
      scalusTestkit.js,
      scalusTestkit.jvm,
      scalusStreamingFs2.js,
      scalusStreamingFs2.jvm,
      scalusExamples.js,
      scalusExamples.jvm,
      scalusUtxoCell.js,
      scalusUtxoCell.jvm,
      scalusDesignPatterns,
      bench,
      scalusVerification,
      scalusVerificationScalatest,
      `scalus-bloxbean-cardano-client-lib`,
      scalusEthereumKzgCeremony,
      scalusSbtPlugin,
      scalusCompatClient,
      scalusCompatTest,
      docs
    )
    .settings(
      name := "scalus-root",
      publish / skip := true,
    )

// all JVM projects are aggregated in the jvm project just for convenience
lazy val jvm: Project = project
    .in(file("jvm"))
    .aggregate(
      scalusPlugin,
      scalus.jvm,
      scalusUplcJitCompiler,
      scalusTsExporter,
      scalusCardanoLedger.jvm,
      scalusTestkit.jvm,
      scalusStreamingFs2.jvm,
      scalusExamples.jvm,
      scalusUtxoCell.jvm,
      scalusDesignPatterns,
      bench,
      llmApiGen,
      scalusVerification,
      scalusVerificationScalatest,
      `scalus-bloxbean-cardano-client-lib`,
      scalusEthereumKzgCeremony,
      scalusCompatClient,
      scalusCompatTest,
    )
    .settings(
      publish / skip := true
    )

// all JS projects are aggregated in the js project just for convenience
lazy val js: Project = project
    .in(file("js"))
    .aggregate(
      scalus.js,
      scalusCardanoLedger.js,
      scalusTestkit.js,
      scalusStreamingFs2.js,
      scalusExamples.js,
      scalusUtxoCell.js,
    )
    .settings(
      publish / skip := true
    )

// all Native projects are aggregated in the native project just for convenience
lazy val native: Project = project
    .in(file("native"))
    .aggregate(
      scalus.native,
    )
    .settings(
      publish / skip := true
    )

// =============================================================================
// PROJECTS
// =============================================================================

// Scala 3 Compiler Plugin for Scalus
lazy val scalusPlugin = project
    .in(file("scalus-plugin"))
    .disablePlugins(MimaPlugin) // disable Migration Manager for Scala
    .settings(
      name := "scalus-plugin",
      crossVersion := CrossVersion.full,
      // A Scala 3 compiler plugin must match the compiler version exactly, so every supported
      // version gets its own published artifact.
      crossScalaVersions := supportedScalaVersions,
      scalacOptions ++= commonScalacOptions,
      // Explicit nulls are being adopted module by module. The copied scalus-core files below
      // must compile both with this flag (here) and without it (in scalus-core).
      scalacOptions += "-Yexplicit-nulls",
      // The plugin compiles copies of some scalus-core files (src/main/shared), without the rest of
      // scalus-core. Their Scaladoc links to the missing core types cannot resolve here, and the
      // real documentation of those files is published with scalus-core.
      Compile / doc / scalacOptions += "-no-link-warnings",
      // Plugin links scala3-compiler; the 3.9.x/3.10.x lines are JDK-17 bytecode, 3.3 LTS is JDK 11.
      jvmReleaseTarget,
//      scalacOptions += "-Wunused:all",
      // Manually set a fixed version to avoid recompilation on every commit
      // as sbt-ci-release plugin increments the version on every commit
      // thus recompiling the plugin and all dependent projects
      // COMMENT THIS LINE TO ENABLE VERSION INCREMENT during Scalus plugin development
      // COMMENT THIS LINE when doing plugin development
      // UPDATE VERSION after changes to the plugin
      // version := "0.13.0+597-4eafe96f+20251217-1256-SNAPSHOT",
      libraryDependencies += "org.scalatest" %% "scalatest" % scalatestVersion % "test",
      libraryDependencies += "org.scalatestplus" %% "scalacheck-1-19" % scalatestPlusScalacheckVersion % "test",
      libraryDependencies += "org.scala-lang" %% "scala3-compiler" % scalaVersion.value // % "provided"
    )
    .settings(
      /*
       Include common sources in the plugin
       we can't add the scalus project as a dependency because this is a Scala compiler plugin
       and apparently it's not supported
       Another option is to use sbt-assembly to create a fat jar with all the dependencies
       I copy the shared files to the plugin project because when I use managedSources in the plugin
       IntelliJ IDEA only sees these files being used in the plugin project and not in the main project
       This breaks navigation and refactoring in the main project.
       By copying the shared files to the plugin project, IntelliJ IDEA sees them as used in the plugin project
       */
      copySharedFiles := Def.uncached {
          val sharedFiles = Seq(
            "scalus/uplc/builtin/BuiltinList.scala",
            "scalus/uplc/builtin/BuiltinValue.scala",
            "scalus/uplc/builtin/ByteStringFlatInstance.scala",
            "scalus/uplc/builtin/Data.scala",
            "scalus/compiler/sir/SIR.scala",
            "scalus/compiler/sir/SIRDefaultOptions.scala",
            "scalus/compiler/sir/SIRMacro.scala",
            "scalus/compiler/sir/SIRType.scala",
            "scalus/compiler/sir/SIRToExpr.scala",
            "scalus/compiler/sir/SIRBuiltins.scala",
            "scalus/compiler/sir/SIRUnify.scala",
            "scalus/compiler/sir/RemoveRecursivity.scala",
            "scalus/compiler/sir/RenamingTypeVars.scala",
            "scalus/serialization/flat/Flat.scala",
            "scalus/serialization/flat/FlatCodec.scala",
            "scalus/serialization/flat/FlatInstances.scala",
            "scalus/serialization/flat/HashConsed.scala",
            "scalus/serialization/flat/HashConsedFlat.scala",
            "scalus/uplc/Constant.scala",
            "scalus/uplc/DefaultFun.scala",
            "scalus/uplc/DefaultUni.scala",
            "scalus/uplc/TypeScheme.scala",
            "scalus/utils/Hex.scala",
            "scalus/utils/ScalusSourcePos.scala",
            "scalus/utils/Utf8.scala",
          )

          val baseDir =
              baseDirectory.value / ".." / "scalus-core" / "shared" / "src" / "main" / "scala"
          val targetDir = (Compile / sourceDirectory).value / "shared" / "scala"
          val log = streams.value.log
          copyFiles(sharedFiles, baseDir, targetDir, log)
          // Delete copies of files that left the list, so a stale copy is not compiled.
          val expected = sharedFiles.map(targetDir / _).toSet
          val stale = (targetDir ** "*.scala").get().filterNot(expected)
          stale.foreach(f => log.info(s"Deleting stale shared file $f"))
          IO.delete(stale)
          log.info(s"Copied shared files to target $targetDir")
      },
//      Compile / managedSources ++= {
//          val baseDir = baseDirectory.value / ".." / "shared" / "src" / "main" / "scala"
//          sharedFiles.map(file => baseDir / file)
//      },
      Compile / unmanagedSourceDirectories += (Compile / sourceDirectory).value / "shared" / "scala",
      // Version-specific sources: the StandardPlugin phase-registration hook differs between the
      // 3.3.x LTS (`init`) and 3.5+/3.8.x (`initialize(using Context)`). See PluginCompat.
      Compile / unmanagedSourceDirectories += {
          val srcDir = (Compile / sourceDirectory).value
          CrossVersion.partialVersion(scalaVersion.value) match {
              case Some((3, minor)) if minor >= 5 => srcDir / "scala-3.8"
              case _                              => srcDir / "scala-3.3"
          }
      },
      cleanFiles += (Compile / sourceDirectory).value / "shared",
      // Ensure shared files are copied before any source inspection
      Compile / sourceGenerators += Def.task {
          copySharedFiles.value
          Seq.empty[File]
      }.taskValue,
      Compile / compile := (Compile / compile).dependsOn(copySharedFiles).value
    )

// Scalus Core and Standard Library for JVM and JS
lazy val scalus = crossProject(JSPlatform, JVMPlatform, NativePlatform)
    .in(file("scalus-core"))
    .settings(
      name := "scalus",
      publishOnlyLts,
      scalaVersion := scalaVersion.value,
      // Cross-built on every version the plugin is published for, so each plugin variant is
      // exercised against core.
      // publishOnlyLts still publishes the `_3` artifact from scala3LtsVersion only.
      crossScalaVersions := supportedScalaVersions,
      scalacOptions ++= commonScalacOptions,
      scalacOptions += "-Xmax-inlines:100", // needed for upickle derivation of CostModel
      // scalacOptions += "-P:scalus:debugLevel=1",

      // Do not recompile every caller when a macro definition changes.
      Compile / incOptions ~= (_.withRecompileOnMacroDef(false)),
      // scalacOptions += "-Yretain-trees",
      mimaPreviousArtifacts := Set(organization.value %% name.value % scalusCompatibleVersion),
      mimaBinaryIssueFilters ++= Seq(
        // Compiler-internal packages: no supported external implementors or instantiators;
        // excluded from the binary-compat promise (README: "compiler internals carry no
        // compatibility promise"; interop style guide: SIR compiler out of scope). Everything
        // user-facing stays checked - the `scalus.compiler` entry points, the `scalus.compiler.sir`
        // types appearing in `compile`'s signature and in plugin-generated bytecode, and all
        // MIXED packages (scalus.uplc, scalus.uplc.eval, scalus.serialization.flat, scalus.utils)
        // get per-symbol filters only, never wildcards. Known caveat: the wildcard also hides
        // deletion of the `lowering.simple` backend objects referenced by `sir.toUplc`.
        ProblemFilters.exclude[Problem]("scalus.compiler.sir.lowering.*"),
        // scalus.compiler.sir.typing: the SIR type checker. A test tool, free to change.
        ProblemFilters.exclude[Problem]("scalus.compiler.sir.typing.*"),
        ProblemFilters.exclude[Problem]("scalus.compiler.sir.transform.*"),
        ProblemFilters.exclude[Problem]("scalus.compiler.sir.linking.*"),
        ProblemFilters.exclude[Problem]("scalus.compiler.intrinsics.*"),
        ProblemFilters.exclude[Problem]("scalus.uplc.builtin.internal.*"),
        // scalus.uplc.internal: public utilitarian tooling (UPLC source-map renderer, profile
        // report writer) whose contract is the on-disk artifact formats, not the Scala API.
        ProblemFilters.exclude[Problem]("scalus.uplc.internal.*"),
        // Options gained `sirPasses`, the passes over SIR that the compiler is given, which
        // changes the arity of the generated constructor, apply and copy. It is declared last, so
        // no positional accessor (_N, copy$default$N) shifts, and it has a default: code that
        // names its arguments or calls copy() compiles as before, and must be compiled again.
        ProblemFilters.exclude[DirectMissingMethodProblem]("scalus.compiler.Options.this"),
        ProblemFilters.exclude[DirectMissingMethodProblem]("scalus.compiler.Options.copy"),
        ProblemFilters.exclude[DirectMissingMethodProblem]("scalus.compiler.Options.apply"),
        // scalus.utils.scalajs.internal: Scala.js-only conversion helpers, all private[scalus].
        ProblemFilters.exclude[Problem]("scalus.utils.scalajs.internal.*"),
        // scalus.json: the mutable JSON tree over jsoniter-scala. It is meant to move to
        // jsoniter-scala, so its API can change between releases.
        ProblemFilters.exclude[Problem]("scalus.json.*"),
        // Batch 7 builtins (CIP-168, step 0c of docs/design/plutus4/plan.md), a recorded break
        // listed under Upgrading in CHANGELOG.md. The case class BuiltinCostModel has five more
        // costing functions, so its constructor, `apply` and `copy` take five more arguments: code
        // that builds or copies a model by its parameters must be recompiled; reading it from JSON
        // or protocol parameters is unchanged.
        ProblemFilters.exclude[DirectMissingMethodProblem](
          "scalus.uplc.eval.BuiltinCostModel.this"
        ),
        ProblemFilters.exclude[DirectMissingMethodProblem](
          "scalus.uplc.eval.BuiltinCostModel.apply"
        ),
        ProblemFilters.exclude[DirectMissingMethodProblem](
          "scalus.uplc.eval.BuiltinCostModel.copy"
        ),
        // And the 19 cost model parameters of batch 7 in the trait PlutusParams, which only Scalus's
        // PlutusV1Params, PlutusV2Params and PlutusV3Params implement.
        ProblemFilters.exclude[ReversedMissingMethodProblem](
          "scalus.uplc.PlutusParams.multiIndexArray-cpu-arguments-c0"
        ),
        ProblemFilters.exclude[ReversedMissingMethodProblem](
          "scalus.uplc.PlutusParams.multiIndexArray-cpu-arguments-c1"
        ),
        ProblemFilters.exclude[ReversedMissingMethodProblem](
          "scalus.uplc.PlutusParams.multiIndexArray-cpu-arguments-c2"
        ),
        ProblemFilters.exclude[ReversedMissingMethodProblem](
          "scalus.uplc.PlutusParams.multiIndexArray-memory-arguments-intercept"
        ),
        ProblemFilters.exclude[ReversedMissingMethodProblem](
          "scalus.uplc.PlutusParams.multiIndexArray-memory-arguments-slope"
        ),
        ProblemFilters.exclude[ReversedMissingMethodProblem](
          "scalus.uplc.PlutusParams.assetCount-cpu-arguments"
        ),
        ProblemFilters.exclude[ReversedMissingMethodProblem](
          "scalus.uplc.PlutusParams.assetCount-memory-arguments"
        ),
        ProblemFilters.exclude[ReversedMissingMethodProblem](
          "scalus.uplc.PlutusParams.policies-cpu-arguments-intercept"
        ),
        ProblemFilters.exclude[ReversedMissingMethodProblem](
          "scalus.uplc.PlutusParams.policies-cpu-arguments-slope"
        ),
        ProblemFilters.exclude[ReversedMissingMethodProblem](
          "scalus.uplc.PlutusParams.policies-memory-arguments-intercept"
        ),
        ProblemFilters.exclude[ReversedMissingMethodProblem](
          "scalus.uplc.PlutusParams.policies-memory-arguments-slope"
        ),
        ProblemFilters.exclude[ReversedMissingMethodProblem](
          "scalus.uplc.PlutusParams.keepPolicies-cpu-arguments-intercept"
        ),
        ProblemFilters.exclude[ReversedMissingMethodProblem](
          "scalus.uplc.PlutusParams.keepPolicies-cpu-arguments-slope"
        ),
        ProblemFilters.exclude[ReversedMissingMethodProblem](
          "scalus.uplc.PlutusParams.keepPolicies-memory-arguments-intercept"
        ),
        ProblemFilters.exclude[ReversedMissingMethodProblem](
          "scalus.uplc.PlutusParams.keepPolicies-memory-arguments-slope"
        ),
        ProblemFilters.exclude[ReversedMissingMethodProblem](
          "scalus.uplc.PlutusParams.dropPolicies-cpu-arguments-intercept"
        ),
        ProblemFilters.exclude[ReversedMissingMethodProblem](
          "scalus.uplc.PlutusParams.dropPolicies-cpu-arguments-slope"
        ),
        ProblemFilters.exclude[ReversedMissingMethodProblem](
          "scalus.uplc.PlutusParams.dropPolicies-memory-arguments-intercept"
        ),
        ProblemFilters.exclude[ReversedMissingMethodProblem](
          "scalus.uplc.PlutusParams.dropPolicies-memory-arguments-slope"
        ),
        // The V4 scripts of auxiliary data (key 5, protocol version 12): `AlonzoFormat` gains
        // `plutusV4Scripts`. An enum case cannot keep its old constructor, `apply` and `copy`, so
        // code compiled against 1.5 that builds or copies one must be recompiled; reading its
        // fields and matching on it are unchanged (docs/design/plutus4/01-ledger-model.md, "MiMa
        // in the Dijkstra release").
        ProblemFilters.exclude[DirectMissingMethodProblem](
          "scalus.cardano.ledger.AuxiliaryData#AlonzoFormat.this"
        ),
        ProblemFilters.exclude[DirectMissingMethodProblem](
          "scalus.cardano.ledger.AuxiliaryData#AlonzoFormat.apply"
        ),
        ProblemFilters.exclude[DirectMissingMethodProblem](
          "scalus.cardano.ledger.AuxiliaryData#AlonzoFormat.copy"
        ),
        // The BLS key of a pool (protocol version 12): `PoolRegistration` gains `blsKey`. An enum
        // case cannot keep its old constructor, `apply` and `copy`, so code compiled against 1.5
        // that builds or copies one must be recompiled; reading its fields and matching on it are
        // unchanged (docs/design/plutus4/01-ledger-model.md, "MiMa in the Dijkstra release").
        ProblemFilters.exclude[DirectMissingMethodProblem](
          "scalus.cardano.ledger.Certificate#PoolRegistration.this"
        ),
        ProblemFilters.exclude[DirectMissingMethodProblem](
          "scalus.cardano.ledger.Certificate#PoolRegistration.apply"
        ),
        ProblemFilters.exclude[DirectMissingMethodProblem](
          "scalus.cardano.ledger.Certificate#PoolRegistration.copy"
        )
      ),

      // enable when debug compilation of tests
      Test / scalacOptions += "-color:never",
      PluginDependency,
      libraryDependencies += "org.typelevel" %% "cats-core" % "2.13.0",
      libraryDependencies += "org.typelevel" %% "cats-parse" % "1.1.0",
      libraryDependencies += "org.typelevel" %% "paiges-core" % "0.4.4",
      libraryDependencies += "com.lihaoyi" %% "upickle" % "4.4.3",
      libraryDependencies += "com.github.plokhotnyuk.jsoniter-scala" %% "jsoniter-scala-core" % jsoniterScalaVersion,
      libraryDependencies += "com.github.plokhotnyuk.jsoniter-scala" %% "jsoniter-scala-macros" % jsoniterScalaVersion % "compile",
      libraryDependencies ++= Seq(
        "io.bullet" %% "borer-core" % borerVersion,
        "io.bullet" %% "borer-derivation" % borerVersion
      ),
      libraryDependencies += "com.softwaremill.magnolia1_3" %% "magnolia" % magnoliaVersion % "test",
      libraryDependencies += "org.scalatest" %% "scalatest" % scalatestVersion % "test",
      libraryDependencies += "org.scalatestplus" %% "scalacheck-1-19" % scalatestPlusScalacheckVersion % "test",
      libraryDependencies ++= Seq(
        "dev.optics" %% "monocle-core" % monocleVersion,
        "dev.optics" %% "monocle-macro" % monocleVersion,
      ),
      buildInfoKeys ++= Seq[BuildInfoKey](
        "scalusVersion" -> scalusStableVersion
      ),
      buildInfoPackage := "scalus.utils"
    )
    .configure { project =>
        project.enablePlugins(BuildInfoPlugin)
    }
    .jvmSettings(
      jvmReleaseTarget,
      Test / fork := true,
      // Run forked tests from project root so paths are consistent across platforms
      Test / baseDirectory := (LocalRootProject / baseDirectory).value,
      // Test / testOptions += Tests.Argument(TestFrameworks.ScalaTest, "-S", "-8077211454138081902"),
      Test / testOptions += Tests.Argument("-oF"),
      excludeFromTest("scalus.testing.Benchmark"),
      libraryDependencies += "org.slf4j" % "slf4j-simple" % slf4jVersion % Test,
      // Negative-compilation tests (ByNameParamErrorTest) drive dotc in-process with the
      // packaged Scalus plugin and the full scalus-core classpath, handed to the forked
      // test JVM as system properties.
      libraryDependencies += "org.scala-lang" %% "scala3-compiler" % scalaVersion.value % Test,
      Test / javaOptions ++= Seq(
        s"-Dscalus.plugin.jar=${fileConverter.value.toPath((scalusPlugin / Compile / packageBin).value)}",
        s"-Dscalus.test.classpath=${classpathFiles((Test / fullClasspath).value, fileConverter.value).map(_.getAbsolutePath).mkString(java.io.File.pathSeparator)}"
      ),
      // `sbt test` keys a cached result by the classes a suite uses, and sees the two options
      // above only as paths. So after a plugin change the negative-compilation tests came from the
      // cache, though dotc would now compile their snippets with the new plugin. Their content
      // goes into the key here: each change of the plugin or of this classpath reruns every suite
      // of this project ([ci.alias.path-inputs] in
      // docs/superpowers/specs/2026-11-21-ci-speed-design.md). The digest keeps this project's own
      // test classes: SameCborTest and CseDeterminismCrossJvmTest run a test class by name in a
      // child JVM, so sbt does not see that they use it.
      Test / extraTestDigests ++= {
          val classpath = (Test / fullClasspath).value.map(entry => Digest(entry.data))
          Digest((scalusPlugin / Compile / packageBin).value) +: classpath
      },
      libraryDependencies += "org.bouncycastle" % "bcprov-jdk18on" % "1.86",
      libraryDependencies += "org.scalus" % "scalus-crypto-jni" % "0.1.0",
      // Ethereum KZG ceremony JSON is in scalus-ethereum-kzg-ceremony resources, needed for benchmark tests
      Test / unmanagedResourceDirectories += (LocalRootProject / baseDirectory).value / "scalus-ethereum-kzg-ceremony" / "src" / "main" / "resources"
    )
    .jsSettings(jsModuleSettings *)
    .jsSettings(
      // Add JS-specific settings here
      // Disable doc due to scaladoc NPE bug on JS platform
      Compile / doc / sources := Seq.empty,
      Test / doc / sources := Seq.empty,
    )
    .nativeSettings(jvmJsoniterForMacros *)
    .nativeSettings(
      // Native tracks the same versions as JVM/JS. A new Scala version needs Scala Native's
      // `nscplugin_<version>` and `scala3lib_native0.5_3:<version>+<native version>` on Maven
      // Central first. Run another version's native tests with `++<version> scalusNative/test`.
      crossScalaVersions := supportedScalaVersions,
      // Each native test group runs as its own statically-linked binary with its own
      // immix-GC heap. Running them in parallel exhausted RAM on 16GB CI runners and the
      // OOM-killer took down the job (SIGKILL/137). Serialize so only one native test
      // process is live at a time.
      Test / parallelExecution := false,
      // Disable doc due to scaladoc NPE bug on Native platform
      Compile / doc / sources := Seq.empty,
      Test / doc / sources := Seq.empty,
      nativeConfig ~= {
          _.withBuildTarget(BuildTarget.libraryStatic)
//              .withLTO(LTO.thin)
              .withMode(Mode.releaseFast)
              .withGC(GC.immix)
      },
      // Set library path for Scala Native test execution to find libblst at runtime.
      // BLST_NATIVE_LIB_PATH comes from flake.nix; blst is not on DYLD_LIBRARY_PATH/LD_LIBRARY_PATH,
      // because only Scala Native links it.
      Test / envVars ++= {
          val blstPath = sys.env.getOrElse("BLST_NATIVE_LIB_PATH", "")
          if (blstPath.nonEmpty) {
              val isMac = sys.props.get("os.name").exists(_.toLowerCase.contains("mac"))
              val pathVar = if (isMac) "DYLD_LIBRARY_PATH" else "LD_LIBRARY_PATH"
              val existingPath = sys.env.getOrElse(pathVar, "")
              val newPath = if (existingPath.nonEmpty) s"$blstPath:$existingPath" else blstPath
              Map(pathVar -> newPath)
          } else Map.empty
      }
    )

// Scalus UPLC JIT Compiler - experimental JIT compiler for UPLC
lazy val scalusUplcJitCompiler = project
    .in(file("scalus-uplc-jit-compiler"))
    .dependsOn(scalus.jvm % "compile->compile;test->test")
    .disablePlugins(MimaPlugin) // disable Migration Manager for Scala
    .settings(
      name := "scalus-uplc-jit-compiler",
      scalaVersion := scalaVersion.value,
      scalacOptions ++= commonScalacOptions,
      Test / fork := true,
      // Run forked tests from the project root: the conformance suites read the
      // plutus-conformance corpus and the cost models by paths relative to it
      Test / baseDirectory := (LocalRootProject / baseDirectory).value,
      Test / javaOptions ++= Seq(
        "-Xss64m", // Increase stack size to 64MB for JIT compilation of deeply nested UPLC terms
        "-Xmx4g" // Increase heap to 4GB for large compilations
      ),
      // Skip scalus.jvm compilation when -DskipScalusRecompile=true
      scalus.jvm / Compile / skip := sys.props.get("skipScalusRecompile").contains("true"),
      scalus.jvm / Test / skip := sys.props.get("skipScalusRecompile").contains("true"),
      scalusPlugin / Compile / skip := sys.props.get("skipScalusRecompile").contains("true"),
      libraryDependencies += "org.scala-lang" %% "scala3-staging" % scalaVersion.value,
      libraryDependencies += "org.scala-lang" %% "scala3-compiler" % scalaVersion.value,
      libraryDependencies += "org.scalatest" %% "scalatest" % scalatestVersion % "test",
      // Exclude benchmark-tagged tests from default test runs
      excludeFromTest("scalus.testing.Benchmark"),
      // Full stack traces for test failures (helps debug deep lowering errors)
      Test / testOptions += Tests.Argument("-oF"),
      inConfig(Test)(PluginDependency),
      // Published (experimental, no MiMa) so that external benchmarks can run the JIT. The
      // staging compiler is scala3-compiler at this build's version (scala3LtsVersion), so a
      // consumer must build on Scala 3.3.x: a 3.3 compiler rejects the TASTy of a newer
      // scala3-library.
      publishOnlyLts,
      jvmReleaseTarget
    )

// TypeScript definitions generator: reads TASTy of the Scala.js modules and
// emits scalus.d.ts. See docs/superpowers/specs/2026-08-03-scalajs-typescript-definitions-generator-design.md
lazy val scalusTsExporter = project
    .in(file("scalus-ts-exporter"))
    .disablePlugins(MimaPlugin)
    .settings(
      name := "scalus-ts-exporter",
      scalacOptions ++= commonScalacOptions,
      libraryDependencies += "org.scala-lang" %% "scala3-tasty-inspector" % scalaVersion.value,
      libraryDependencies += "org.scalatest" %% "scalatest" % scalatestVersion % "test",
      // Main calls sys.exit(1) when the generator finds export errors. sbt's TrapExit
      // SecurityManager is gone on modern JDKs, so an in-process run would take the whole
      // sbt JVM (and, under sbtn, the server) down with it. Forking turns that exit into a
      // plain non-zero exit code, which `runner.run` reports as a task failure.
      Compile / run / fork := true,
      Test / fork := true,
      Test / javaOptions ++= Seq(
        s"-Dtsexport.fixtures.classes=${(scalusTsExporterFixtures / Compile / classDirectory).value.getAbsolutePath}",
        s"-Dtsexport.fixtures.classpath=${classpathFiles((scalusTsExporterFixtures / Compile / fullClasspath).value, fileConverter.value).map(_.getAbsolutePath).mkString(java.io.File.pathSeparator)}",
        s"-Dtsexport.sourceroot=${(ThisBuild / baseDirectory).value.getAbsolutePath}"
      ),
      // The suites read the fixture classes by the paths above, so sbt does not see them as
      // inputs. Their content goes into the key of each cached result ([ci.alias.path-inputs]).
      Test / extraTestDigests ++=
          (scalusTsExporterFixtures / Compile / fullClasspath).value
              .map(entry => Digest(entry.data)),
      // GoldenTest type-checks the generated fixtures with `node_modules/.bin/tsc` and
      // `assume`s the check away when tsc is missing, which scalatest reports as a canceled
      // test inside a green suite. ci-jvm runs these tests through the `jvm` aggregate, which
      // otherwise never installs the root node_modules, so the tsc check silently never ran.
      // Depend on the install task explicitly (same hook as jsModuleSettings).
      Test / loadedTestFrameworks :=
          (Test / loadedTestFrameworks).dependsOn(ThisBuild / installNpmTestDeps).value,
      publish / skip := true
    )

// Scala.js fixture code exercising every export shape the generator supports.
// Compiled only so its TASTy can be inspected by scalusTsExporter tests.
lazy val scalusTsExporterFixtures = project
    .in(file("scalus-ts-exporter/fixtures"))
    .enablePlugins(ScalaJSPlugin)
    .disablePlugins(MimaPlugin)
    .settings(
      name := "scalus-ts-exporter-fixtures",
      scalacOptions ++= commonScalacOptions,
      publish / skip := true
    )

// Scalus Testkit library for testing Scalus applications
lazy val scalusTestkit = crossProject(JSPlatform, JVMPlatform)
    .in(file("scalus-testkit"))
    .dependsOn(scalus % "compile->compile", scalusCardanoLedger)
    .settings(
      name := "scalus-testkit",
      publishOnlyLts,
      scalaVersion := scalaVersion.value,
      crossScalaVersions := supportedScalaVersions,
      scalacOptions ++= commonScalacOptions,
      scalacOptions += "-Xmax-inlines:100", // needed for Arbitrary[Certificate] = autoDerived
      // Testkit classes extend ScalaTest traits, so their pages inherit ScalaTest doc comments
      // whose links (TestFailedException, NullArgumentException, ...) cannot resolve here.
      // -Wconf does not reach Scaladoc link warnings, so this also hides testkit's own.
      Compile / doc / scalacOptions += "-no-link-warnings",

      // Do not recompile every caller when a macro definition changes.
      Compile / incOptions ~= (_.withRecompileOnMacroDef(false)),
      Test / scalacOptions += "-color:never",
      // Copy shared test files from scalus-core to managed sources
      Compile / sourceGenerators += Def.task {
          val baseDir =
              (scalus.jvm / crossProjectBaseDirectory).value / "shared" / "src" / "test" / "scala"
          val targetDir = (Compile / sourceManaged).value
          val files = Seq(
            "scalus/testing/ArbitraryDerivation.scala",
            "scalus/uplc/test/ArbitraryInstances.scala",
            "scalus/ledger/api/v1/ArbitraryInstances.scala",
            "scalus/ledger/api/v2/ArbitraryInstances.scala",
            "scalus/ledger/api/v3/ArbitraryInstances.scala",
            "scalus/cardano/address/ArbitraryInstances.scala",
            "scalus/cardano/ledger/ArbitraryInstances.scala",
            "scalus/testing/kit/EvalTestKit.scala",
            // The Benchmark tag lives in core test sources: core tests cannot see the testkit.
            "scalus/testing/Benchmark.scala",
            // Budget pins: EvalTestKit mixes in BudgetPins.
            "scalus/testing/budget/Pin.scala",
            "scalus/testing/budget/Generation.scala",
            "scalus/testing/budget/BudgetTable.scala",
            "scalus/testing/budget/SourcePathMacro.scala",
            "scalus/testing/budget/BudgetText.scala",
            "scalus/testing/budget/BudgetPins.scala",
          )
          copyFiles(files, baseDir, targetDir, streams.value.log)
          files.map(targetDir / _)
      }.taskValue,
      PluginDependency,
      libraryDependencies += "com.softwaremill.magnolia1_3" %% "magnolia" % magnoliaVersion,
      libraryDependencies += "org.scalatestplus" %% "scalacheck-1-19" % scalatestPlusScalacheckVersion,
      libraryDependencies += "org.scalatest" %% "scalatest" % scalatestVersion,
      libraryDependencies += "io.github.dotty-cps-async" %% "dotty-cps-async" % "1.3.4",
      libraryDependencies += "io.github.dotty-cps-async" %% "dotty-cps-async-logic" % "1.3.4",
      // Copy Party.scala and TestUtil.scala from cardano-ledger test sources
      Compile / sourceGenerators += Def.task {
          val baseDir =
              (scalusCardanoLedger.jvm / crossProjectBaseDirectory).value / "shared" / "src" / "test" / "scala"
          val targetDir = (Compile / sourceManaged).value
          val files = Seq(
            "scalus/testing/kit/Party.scala",
            "scalus/testing/kit/TestUtil.scala"
          )
          copyFiles(files, baseDir, targetDir, streams.value.log)
          files.map(targetDir / _)
      }.taskValue,
    )
    .jvmSettings(
      jvmReleaseTarget,
      // ScalusTest.generateKeyPair references the platform-specific KeyPairGenerator,
      // which lives in scalus-core's JVM test sources. Copy it into the published jar
      // (it isn't part of the shared test sources copied above).
      Compile / sourceGenerators += Def.task {
          val baseDir =
              (scalus.jvm / crossProjectBaseDirectory).value / "jvm" / "src" / "test" / "scala"
          val targetDir = (Compile / sourceManaged).value
          val files = Seq(
            "scalus/testing/kit/KeyPairGenerator.scala",
            "scalus/testing/budget/BudgetFiles.scala"
          )
          copyFiles(files, baseDir, targetDir, streams.value.log)
          files.map(targetDir / _)
      }.taskValue,
      // Add Yaci DevKit dependencies for integration testing
      libraryDependencies += "com.bloxbean.cardano" % "cardano-client-lib" % cardanoClientLibVersion,
      libraryDependencies += "com.bloxbean.cardano" % "yaci-cardano-test" % yaciCardanoTestVersion,
      libraryDependencies += "com.softwaremill.sttp.client4" %% "core" % "4.0.27",
      libraryDependencies += "org.slf4j" % "slf4j-simple" % slf4jVersion % Test
    )
    .jsSettings(jsModuleSettings *)
    .jsSettings(
      // JS counterpart of the KeyPairGenerator copy above (uses @noble/curves).
      Compile / sourceGenerators += Def.task {
          val baseDir =
              (scalus.js / crossProjectBaseDirectory).value / "js" / "src" / "test" / "scala"
          val targetDir = (Compile / sourceManaged).value
          val files = Seq(
            "scalus/testing/kit/KeyPairGenerator.scala",
            "scalus/testing/budget/BudgetFiles.scala"
          )
          copyFiles(files, baseDir, targetDir, streams.value.log)
          files.map(targetDir / _)
      }.taskValue
    )

// fs2 adapter for the streaming facade: a ScalusAsyncStream instance and nothing else.
// Deliberately tiny – the buffering and fan-out semantics live in scalus-cardano-ledger so that
// every adapter shares one implementation of them rather than one interpretation each.
lazy val scalusStreamingFs2 = crossProject(JSPlatform, JVMPlatform)
    .in(file("scalus-streaming-fs2"))
    .dependsOn(scalusCardanoLedger)
    .settings(
      name := "scalus-streaming-fs2",
      publishOnlyLts,
      crossScalaVersions := supportedScalaVersions,
      scalacOptions ++= commonScalacOptions,
      libraryDependencies += "co.fs2" %% "fs2-core" % fs2Version,
      libraryDependencies += "org.scalatest" %% "scalatest" % scalatestVersion % "test",
    )
    .jvmSettings(jvmReleaseTarget)
    .jsSettings(jsModuleSettings *)

lazy val scalusExamples = crossProject(JSPlatform, JVMPlatform)
    .in(file("scalus-examples"))
    .dependsOn(scalus, scalusTestkit)
    .disablePlugins(MimaPlugin) // disable Migration Manager for Scala
    // The example blueprints come from the JVM project. The JS project has no Contract
    // implementations, so the plugin only logged "No Contract implementations found" there.
    .jvmConfigure(_.enablePlugins(ScalusSbtPlugin))
    .settings(
      crossScalaVersions := supportedScalaVersions,
      PluginDependency,
      scalacOptions ++= commonScalacOptions,
      publish / skip := true,
      libraryDependencies += "io.bullet" %% "borer-derivation" % borerVersion,
      libraryDependencies += "com.softwaremill.magnolia1_3" %% "magnolia" % magnoliaVersion % "test",
      libraryDependencies += "org.scalatest" %% "scalatest" % scalatestVersion % "test",
      libraryDependencies += "org.scalatestplus" %% "scalacheck-1-19" % scalatestPlusScalacheckVersion % "test",
      libraryDependencies += "com.lihaoyi" %% "pprint" % pprintVersion % "test",
      // Exclude integration tests and benchmarks from default test runs
      excludeFromTest("scalus.testing.IntegrationTest"),
      excludeFromTest("scalus.testing.Benchmark"),
      // As in scalusVerification: the statements Lean does not finish.
      excludeFromTest("scalus.verify.uplcblaster.Unfinished")
    )
    .configurePlatform(JVMPlatform)(
      _.dependsOn(
        // The SIR type checker's corpus and pass tests use its test harness
        // (scalus.compiler.sir.typing: Baseline, Measures, Passes, CompiledModules).
        scalus.jvm % "test->test",
        scalusDesignPatterns,
        scalusEthereumKzgCeremony,
        // The verifier and its ScalaTest layer (LeanProofsSuite), for the proofs about the examples.
        scalusVerificationScalatest % Test
      )
    )
    .jvmSettings(
      Test / fork := true,
      // Tests that start a child JVM need the test classpath: sbt 2 starts forked tests through a
      // worker, so the child cannot use the forked JVM's `java.class.path`.
      Test / javaOptions += s"-Dscalus.test.classpath=${classpathFiles((Test / fullClasspath).value, fileConverter.value).map(_.getAbsolutePath).mkString(java.io.File.pathSeparator)}",
      // `verify` runs `leanBuild` before the suites of proofs. The plugin's `leanBuild` builds
      // the project's own workspace, and these examples have none: their suites run in the
      // workspace of Scalus's Lean library (LeanProofs.libraryWorkspace), and
      // VestingVerificationTest runs in LinearVesting's, and AmmVerificationTest in Amm's, which
      // require that library by its path. So this builds those three, in that order, and the
      // proofs by hand with their statements: the library's own (`ScalusProofsProofs`, the
      // ledger's Lean types and their encodings), Amm's (`AmmProofs`), as a statement's module takes
      // minutes to build, which is then not in the time limit of the check of a proof by hand, and
      // LinearVesting's of `Value.minus` and `TxInfo.findInputOrFail`, so a proof that does not
      // build fails here. A new pin of Blaster
      // or PlutusCore is then built before a check asks for it. UsdcxMintingPolicyVerificationTest is not a suite of
      // proofs and needs the Z3 of its own nix shell, so its workspace is not built here.
      leanBuild := Def.uncached {
          val log = streams.value.log
          val sources = (scalusVerification / baseDirectory).value / "src" / "main" / "lean"
          // Where LeanProofs.libraryWorkspace looks: SCALUS_LEAN_WORKSPACE, else the sources.
          val library =
              sys.env.get("SCALUS_LEAN_WORKSPACE").filter(_.nonEmpty).map(file).getOrElse(sources)
          val vesting = baseDirectory.value / "src" / "test" / "lean" / "LinearVesting"
          val amm = baseDirectory.value / "src" / "test" / "lean" / "Amm"
          for (
            (workspace, targets) <- Seq(
              library -> Seq("ScalusProofs", "ScalusProofsProofs"),
              vesting -> Seq(
                "LinearVesting",
                "LinearVesting.Proofs.ValueMinus",
                "LinearVesting.Proofs.FindInput"
              ),
              amm -> Seq("Amm", "AmmProofs")
            )
          ) {
              log.info(s"Running `lake build ${targets.mkString(" ")}` in $workspace")
              val output =
                  scala.sys.process.ProcessLogger(line => log.info(line), line => log.info(line))
              val exit =
                  try
                      scala.sys.process
                          .Process(Seq("lake", "build") ++ targets, workspace)
                          .!(output)
                  catch {
                      case e: java.io.IOException =>
                          sys.error(
                            s"leanBuild could not run `lake`: ${e.getMessage}. " +
                                "Run sbt in the nix shell, which has Lean."
                          )
                  }
              if (exit != 0) sys.error(s"`lake build` failed in $workspace, with exit code $exit")
          }
      }
    )
    .jsSettings(jsModuleSettings *)
    .jsSettings(
      Test / envVars := sys.env.toMap // for HTLC integration tests
    )

lazy val scalusUtxoCell = crossProject(JSPlatform, JVMPlatform)
    .in(file("scalus-utxo-cell"))
    .dependsOn(
      scalus % "compile->compile;compile->test",
      scalusCardanoLedger % "compile->compile;test->test"
    )
    .disablePlugins(MimaPlugin)
    .settings(
      name := "scalus-utxo-cell",
      scalacOptions ++= commonScalacOptions,
      PluginDependency,
      libraryDependencies += "org.scalatest" %% "scalatest" % scalatestVersion % "test",
      libraryDependencies += "com.lihaoyi" %% "pprint" % pprintVersion % "test",
      libraryDependencies += "io.github.dotty-cps-async" %% "dotty-cps-async" % "1.3.4",
      publish / skip := true
    )
    .jvmSettings(Test / fork := true)
    .jsSettings(jsModuleSettings *)

lazy val scalusDesignPatterns = project
    .in(file("scalus-design-patterns"))
    .dependsOn(scalus.jvm, scalusTestkit.jvm)
    // MiMa disabled until the first release establishes a baseline artifact to compare against.
    .disablePlugins(MimaPlugin) // disable Migration Manager for Scala
    .settings(
      name := "scalus-design-patterns",
      crossScalaVersions := supportedScalaVersions,
      PluginDependency,
      scalacOptions ++= commonScalacOptions,
      jvmReleaseTarget,
      publishOnlyLts,
      libraryDependencies += "org.scalatest" %% "scalatest" % scalatestVersion % "test",
      libraryDependencies += "org.scalatestplus" %% "scalacheck-1-19" % scalatestPlusScalacheckVersion % "test",
      Test / fork := true
      //// enable if need speedup
      // trackInternalDependencies := TrackLevel.TrackIfMissing,
    )

// Bloxbean Cardano Client Lib integration and Tx Evaluator implementation
lazy val `scalus-bloxbean-cardano-client-lib` = project
    .in(file("bloxbean-cardano-client-lib"))
    .dependsOn(scalus.jvm, scalusCardanoLedger.jvm)
    .settings(
      crossScalaVersions := supportedScalaVersions,
      publishOnlyLts,
      scalacOptions ++= commonScalacOptions,
      jvmReleaseTarget,
      mimaPreviousArtifacts := Set(organization.value %% name.value % scalusCompatibleVersion),
      libraryDependencies += "com.bloxbean.cardano" % "cardano-client-lib" % cardanoClientLibVersion,
      libraryDependencies += "org.slf4j" % "slf4j-api" % slf4jVersion,
      libraryDependencies += "org.slf4j" % "slf4j-simple" % slf4jVersion % "test",
      libraryDependencies += "org.scalatest" %% "scalatest" % scalatestVersion % "test",
      libraryDependencies += "com.bloxbean.cardano" % "cardano-client-backend-blockfrost" % cardanoClientLibVersion % "test",
      libraryDependencies += "com.bloxbean.cardano" % "yaci" % yaciVersion % "test",
      libraryDependencies += "io.bullet" %% "borer-derivation" % borerVersion,
      libraryDependencies += "com.bloxbean.cardano" % "yaci-cardano-test" % yaciCardanoTestVersion % "test",
      libraryDependencies += "com.lihaoyi" %% "pprint" % pprintVersion % "test",
      Test / fork := true, // needed for BlocksValidation to run in sbt
      inConfig(Test)(PluginDependency)
    )

// A caller of TransactionBody compiled against scalus 1.5.0, the last release before the guards of
// protocol version 12, and its test, which runs it against the classes of this build. MiMa checks
// signatures; this checks behaviour (docs/design/plutus4/01-ledger-model.md, "Binary and source
// compatibility"). Remove both with `requiredSigners`. 1.5.0 is `Provided`, so it is not on the
// classpath of scalusCompatTest.
val scalusBeforeGuardsVersion = "1.5.0"

lazy val scalusCompatClient = project
    .in(file("scalus-compat-test/client"))
    .disablePlugins(MimaPlugin)
    .settings(
      crossScalaVersions := supportedScalaVersions,
      scalacOptions ++= commonScalacOptions,
      publish / skip := true,
      libraryDependencies += "org.scalus" %% "scalus" % scalusBeforeGuardsVersion % Provided
    )

lazy val scalusCompatTest = project
    .in(file("scalus-compat-test/test"))
    .dependsOn(scalus.jvm, scalusCompatClient)
    .disablePlugins(MimaPlugin)
    .settings(
      crossScalaVersions := supportedScalaVersions,
      scalacOptions ++= commonScalacOptions,
      publish / skip := true,
      libraryDependencies += "org.scalatest" %% "scalatest" % scalatestVersion % Test
    )

// Documentation
lazy val docs = project // documentation project
    .in(file("scalus-docs")) // important: it must not be docs/
    .dependsOn(scalus.jvm)
    .enablePlugins(ScalaUnidocPlugin)
    .disablePlugins(MimaPlugin) // disable Migration Manager for Scala
    .settings(
      publish / skip := true,
      moduleName := "scalus-docs",
      ScalaUnidoc / unidoc / unidocProjectFilter := inProjects(
        scalus.jvm,
        scalusCardanoLedger.jvm,
        scalusTestkit.jvm
      ),
      ScalaUnidoc / unidoc / target := (LocalRootProject / baseDirectory).value / "scalus-site" / "public" / "api",
      // unidoc includes scalus-testkit, whose pages inherit ScalaTest doc comments with links that
      // cannot resolve (see scalusTestkit). Per-module `doc` in CI still reports our own links.
      ScalaUnidoc / unidoc / scalacOptions += "-no-link-warnings",
      PluginDependency
    )

// Benchmarks for Cardano Plutus VM Evaluator
lazy val bench = project
    .in(file("bench"))
    .dependsOn(
      scalus.jvm,
      scalusUplcJitCompiler,
      scalusCardanoLedger.jvm,
      // Depend on test scope to use ResourcesUtxoResolver and test resources (block/UTxO CBOR files)
      `scalus-bloxbean-cardano-client-lib` % "compile->compile;compile->test"
    )
    .enablePlugins(JmhPlugin)
    .disablePlugins(MimaPlugin) // disable Migration Manager for Scala
    .settings(
      name := "scalus-bench",
      PluginDependency,
      publish / skip := true,
      packageBin / skip := true,
      // Increase stack size for JIT compilation and deeply nested UPLC terms
      Jmh / javaOptions ++= Seq(
        "-Xss64m", // Increase stack size to 64MB (default is usually 1MB)
        "-Xmx4g" // Increase heap to 4GB for large compilations
      ),
      // Fix JMH compilation issues - disable incremental compilation
      Jmh / incOptions ~= (_.withEnabled(false)),
      // sbt-jmh gives Jmh the class directory of Compile, where its generator reads the
      // benchmark classes. sbt 2 empties the output directory of a compile, so the compile of the
      // generated Java deleted those classes and javac did not find them. Jmh compiles to its own
      // directory; the generator still reads `Jmh / classDirectory`.
      Jmh / backendOutput := fileConverter.value.toVirtualFile(
        (crossTarget.value / "jmh-classes").toPath
      ),
      run / fork := true,
      // BenchData reads `src/main/resources/data` relative to `bench`. sbt 2 runs a fork in the
      // root of the build, where sbt 1 ran it in the directory of the project.
      Jmh / run / baseDirectory := baseDirectory.value,
      libraryDependencies += "org.slf4j" % "slf4j-simple" % slf4jVersion,
      libraryDependencies += "com.bloxbean.cardano" % "cardano-client-lib" % cardanoClientLibVersion,
      libraryDependencies += "com.fasterxml.jackson.core" % "jackson-databind" % "2.22.4",
      libraryDependencies += "io.bullet" %% "borer-core" % borerVersion,
      libraryDependencies += "io.bullet" %% "borer-derivation" % borerVersion
    )

// Generates scalus-site/public/llms-api.txt - the LLM-facing public API cheatsheet
lazy val llmApiGen = project
    .in(file("llm-api-gen"))
    .dependsOn(scalus.jvm, scalusCardanoLedger.jvm, scalusTestkit.jvm)
    .disablePlugins(MimaPlugin)
    .settings(
      name := "llm-api-gen",
      publish / skip := true,
      run / fork := true,
      libraryDependencies += "org.scala-lang" %% "scala3-tasty-inspector" % scalaVersion.value
    )

lazy val generateLlmsApi = taskKey[Unit]("Generate scalus-site/public/llms-api.txt")
// Root only: sbt 2 applies a bare setting to every subproject, so `sbt generateLlmsApi` would run the
// generator once per aggregated project.
LocalRootProject / generateLlmsApi := Def.uncached(Def.taskDyn {
    val dirs = Seq(
      (scalus.jvm / Compile / classDirectory).value,
      (scalusCardanoLedger.jvm / Compile / classDirectory).value,
      (scalusTestkit.jvm / Compile / classDirectory).value
    ).map(_.getAbsolutePath)
    val outFile =
        ((ThisBuild / baseDirectory).value / "scalus-site" / "public" / "llms-api.txt").getAbsolutePath
    val argLine = (Seq(outFile, version.value) ++ dirs).mkString(" ")
    (llmApiGen / Compile / runMain).toTask(s" scalus.llmapi.LlmApiGen $argLine")
}.value)

// Formal verification of Scalus code; see docs/design/verification-overview.md and
// scalus-verification/README.md. The UplcBlaster tactic runs Lean in the workspace at
// scalus-verification/src/main/lean.
lazy val prepareVerificationExamples = taskKey[Unit](
  "Compile Scalus and export the classpath for the standalone verification examples build"
)

lazy val scalusVerification = project
    .in(file("scalus-verification"))
    .dependsOn(scalus.jvm)
    .disablePlugins(MimaPlugin)
    .settings(
      name := "scalus-verification",
      publishOnlyLts,
      jvmReleaseTarget,
      crossScalaVersions := supportedScalaVersions,
      scalacOptions ++= commonScalacOptions,
      run / fork := true,
      libraryDependencies += "org.scalatest" %% "scalatest" % scalatestVersion % "test",
      // Statements Lean does not finish are left out of `test` and `testQuick`, and run by
      // `testOnly`.
      excludeFromTest("scalus.verify.uplcblaster.Unfinished"),
      Test / unmanagedSourceDirectories += (Test / sourceDirectory).value / "examples",
      // The suites here extend LeanProofsSuite, which is scalus-verification-scalatest's. That
      // project depends on this one and cannot be depended on from here, so its sources are
      // compiled with these tests.
      Test / unmanagedSourceDirectories +=
          (LocalRootProject / baseDirectory).value / "scalus-verification-scalatest" / "src" / "main" / "scala",
      prepareVerificationExamples := Def.uncached {
          val classpath =
              classpathFiles((Test / dependencyClasspath).value, fileConverter.value).distinct
          val options = (Test / scalacOptions).value
          val destination = baseDirectory.value / "target" / "verification-examples"
          IO.writeLines(destination / "classpath", classpath.map(_.getAbsolutePath))
          IO.writeLines(destination / "scalac-options", options)
          IO.write(destination / "scala-version", scalaVersion.value)
          streams.value.log.info(
            "Examples ready: cd scalus-verification/src/test/examples && sbt test"
          )
      },
      // Scalus's Lean library goes into the jar, for the workspaces a project's proofs get
      // (scalus.verify.lean.LeanWorkspaceTool): its sources, and not what Lake builds beside
      // them in `.lake`. The modules of its statements have their programs in their text. `index`
      // names them, as a jar's resources cannot be listed.
      Compile / resourceGenerators += Def.task {
          val source = baseDirectory.value / "src" / "main" / "lean"
          val target =
              (Compile / resourceManaged).value / "scalus" / "verify" / "lean" / "library"
          val top =
              Seq("lakefile.lean", "lean-toolchain", "lake-manifest.json", "ScalusProofs.lean")
                  .map(source / _)
          val modules = ((source / "ScalusProofs") ** "*.lean").get()
          val copied = (top ++ modules).sortBy(_.getPath).map { file =>
              val relative = IO.relativize(source, file).get.replace('\\', '/')
              IO.copyFile(file, target / relative)
              relative
          }
          val index = target / "index"
          IO.write(index, copied.mkString("", "\n", "\n"))
          index +: copied.map(target / _)
      }.taskValue,
      PluginDependency
    )

// LeanProofsSuite: scalus-verification's LeanProofs for a ScalaTest suite, and no more than
// ScalaTest is asked for. It is an artifact of its own, so that scalus-verification asks for no
// test framework.
lazy val scalusVerificationScalatest = project
    .in(file("scalus-verification-scalatest"))
    .dependsOn(scalusVerification)
    .disablePlugins(MimaPlugin)
    .settings(
      name := "scalus-verification-scalatest",
      publishOnlyLts,
      jvmReleaseTarget,
      crossScalaVersions := supportedScalaVersions,
      scalacOptions ++= commonScalacOptions,
      // Suites here extend ScalaTest traits; see the same setting on scalusTestkit.
      Compile / doc / scalacOptions += "-no-link-warnings",
      libraryDependencies += "org.scalatest" %% "scalatest" % scalatestVersion
    )

// Cardano Ledger domain model and CBOR serialization
lazy val scalusCardanoLedger = crossProject(JSPlatform, JVMPlatform)
    .in(file("scalus-cardano-ledger"))
    .dependsOn(scalus % "compile->compile;test->test")
    .settings(
      name := "scalus-cardano-ledger",
      mimaPreviousArtifacts := Set(organization.value %% name.value % scalusCompatibleVersion),
      mimaBinaryIssueFilters ++= Seq(
        // The streaming hub's internals churn while the provider implementations are built –
        // `AppliedBlock` has already gained a field. Scoped to `.internal` on purpose: AGENTS.md
        // reserves wildcards for wholly-internal packages, and a wildcard over the whole
        // `...node.stream` package would also silence a genuine break in the public facade
        // (`BlockchainStreamProvider`, `StreamCapabilities`, `SubscriptionOptions`, …).
        // The proposal does declare the public facade unfrozen for a release or two as well; when
        // a break there is actually needed, it gets its own filter naming the symbol, so the thing
        // being broken is visible in review rather than pre-authorised in bulk.
        ProblemFilters.exclude[Problem]("scalus.cardano.node.stream.internal.*"),
        // The epoch state and the epoch transition grow with each phase of the ledger-rules spec
        // (phases 3 to 5: snapshots, rewards, ratify). Wholly internal, as `stream.internal` is;
        // the value types a caller reads live in `scalus.cardano.ledger.epoch`, outside it (D47).
        ProblemFilters.exclude[Problem]("scalus.cardano.ledger.epoch.internal.*")
      ),
      crossScalaVersions := supportedScalaVersions,
      scalacOptions ++= commonScalacOptions,
      scalacOptions += "-Xmax-inlines:100", // needed for upickle derivation of CostModel
      libraryDependencies ++= Seq(
        "io.bullet" %% "borer-core" % borerVersion,
        "io.bullet" %% "borer-derivation" % borerVersion
      ),
      // For tx builder
      libraryDependencies += "com.bloxbean.cardano" % "cardano-client-lib" % cardanoClientLibVersion,
      libraryDependencies += "com.outr" %% "scribe" % "3.19.0", // logging
      libraryDependencies ++= Seq(
        "dev.optics" %% "monocle-core" % monocleVersion,
        "dev.optics" %% "monocle-macro" % monocleVersion,
      ),
      libraryDependencies += "com.softwaremill.magnolia1_3" %% "magnolia" % magnoliaVersion % "test",
      libraryDependencies += "org.scalatest" %% "scalatest" % scalatestVersion % "test",
      libraryDependencies += "org.scalatestplus" %% "scalacheck-1-19" % scalatestPlusScalacheckVersion % "test",
      libraryDependencies += "com.lihaoyi" %% "pprint" % pprintVersion % "test",
      libraryDependencies += "com.softwaremill.sttp.client4" %% "core" % "4.0.27",
      inConfig(Test)(PluginDependency),
      publishOnlyLts
    )
    .jvmSettings(
      jvmReleaseTarget,
      // For conformance test vector extraction
      libraryDependencies += "org.apache.commons" % "commons-compress" % "1.28.0" % "test"
    )
    .jsSettings(jsModuleSettings *)
    .jsSettings(
      // Scaladoc (seen on 3.3.8) resolves @throws targets such as TypeError without the Scala.js
      // classpath, so they warn here. The tags go into scalus.d.ts verbatim, so keep them.
      Compile / doc / scalacOptions += "-no-link-warnings",
      // Publish the Scala.js ESModule output as a single-file ESM bundle (scalus.js).
      // The Scala.js linker emits standard ES modules; we run esbuild over the linker
      // output to collapse any internal chunks into one file and minify. @noble/* are
      // inlined into the bundle so scalus.js is fully self-contained – it can be loaded
      // directly in a browser `<script type="module">` with no import map or npm install.
      prepareNpmPackage := Def.uncached {
          (Compile / fullLinkJS).value
          val linkerOutputDir = (Compile / fullLinkJS / scalaJSLinkerOutputDirectory).value
          val nodeModules = (ThisBuild / installNpmTestDeps).value
          val npmDir = (Compile / sourceDirectory).value / "npm"
          val log = streams.value.log
          val esbuild = nodeModules / ".bin" / "esbuild"
          val entry = linkerOutputDir / "main.js"
          val outFile = npmDir / "scalus.js"
          val cmd = Seq(
            esbuild.getAbsolutePath,
            entry.getAbsolutePath,
            "--bundle",
            "--format=esm",
            // Select noble's browser/Web Crypto implementation, keeping node:crypto out of
            // the published bundle. Hashing and signature verification also work in Node.
            "--platform=browser",
            "--minify",
            "--legal-comments=none",
            s"--outfile=${outFile.getAbsolutePath}"
          )
          log.info(cmd.mkString(" "))
          val code = scala.sys.process.Process(cmd).!
          if (code != 0) sys.error("esbuild bundling of scalus.js failed")
          log.info(s"Wrote ESM bundle to $outFile (${outFile.length} bytes)")
      },
      runNpmTests := Def.uncached {
          import scala.sys.process.*
          val npmDir = (Compile / sourceDirectory).value / "npm"
          val log = streams.value.log
          log.info("Installing npm dependencies...")
          // `ci`, not `install`: install the tree package-lock.json pins instead of re-resolving
          // against the registry on every run. See the note beside the lockfile's .gitignore
          // exception - re-resolving let an unrelated upstream publish break every branch at once.
          // This fails if package.json and the lockfile disagree; regenerate the lockfile then.
          val installExitCode = Process("npm" :: "ci" :: Nil, npmDir).!
          if (installExitCode != 0) {
              throw new RuntimeException(
                "npm ci failed - if package.json changed, regenerate package-lock.json with " +
                    s"`npm install` in $npmDir and commit it"
              )
          }
          log.info("Running TypeScript tests...")
          val testExitCode = Process("npm" :: "test" :: Nil, npmDir).!
          if (testExitCode != 0) {
              throw new RuntimeException("npm tests failed")
          }
      },
      runNpmTests := runNpmTests.dependsOn(prepareNpmPackage).value,
      // Generate scalus.d.ts from the facades' TASTy (scalus-core JS + this module).
      // The file is committed; checkDtsUpToDate gates drift in ci-js.
      // `Compile / fullClasspath` already forces `Compile / compile` (it contains the
      // project's own exportedProducts), so the classpaths below are all the dependency
      // this task needs. Arguments are passed to the runner as a real Seq[String]: the
      // `runMain` command line splits on whitespace, which breaks on any checkout path (or
      // classpath jar) containing a space.
      generateDts := Def.uncached {
          val _ = (scalus.js / Compile / compile).value
          val coreClasses = (scalus.js / Compile / classDirectory).value.getAbsolutePath
          val ledgerClasses = (Compile / classDirectory).value.getAbsolutePath
          val cp = classpathFiles((Compile / fullClasspath).value, fileConverter.value)
              .map(_.getAbsolutePath)
              .mkString(java.io.File.pathSeparator)
          val out = ((Compile / sourceDirectory).value / "npm" / "scalus.d.ts").getAbsolutePath
          val args = List(
            "--tasty-root",
            coreClasses,
            "--tasty-root",
            ledgerClasses,
            "--classpath",
            cp,
            "--output",
            out
          )
          // `run / runner` (not the config-scoped `runner`) is the forked one, see the
          // `Compile / run / fork` setting on scalusTsExporter.
          val exporterCp = classpathFiles(
            (scalusTsExporter / Runtime / fullClasspath).value,
            fileConverter.value
          ).map(_.toPath)
          (scalusTsExporter / Compile / run / runner).value
              .run("scalus.tsexport.Main", exporterCp, args, streams.value.log)
              .failed
              .foreach(cause => sys.error(s"scalus-ts-exporter failed: ${cause.getMessage}"))
      },
      // The generated file is committed, so this gate must compare it with HEAD, not with the
      // index: plain `git diff --exit-code` reports no difference for a staged change and for
      // an untracked file, so an unreviewed (or never committed) scalus.d.ts passed it. Being
      // unable to run the check at all (no git, no repository) is a different failure from a
      // stale file and says so, instead of blaming the file.
      checkDtsUpToDate := Def.uncached {
          generateDts.value
          val out = (Compile / sourceDirectory).value / "npm" / "scalus.d.ts"
          val root = (ThisBuild / baseDirectory).value
          val quiet = scala.sys.process.ProcessLogger(_ => (), _ => ())
          def cannotCheck(reason: String): Nothing =
              sys.error(
                s"cannot check whether ${out.getName} is up to date: $reason. " +
                    s"Compare $out with HEAD by hand."
              )
          def git(args: String*): Int =
              try scala.sys.process.Process("git" +: args, root).!(quiet)
              catch {
                  case scala.util.control.NonFatal(e) =>
                      cannotCheck(s"running git in $root failed (${e.getMessage})")
              }
          if (git("rev-parse", "--git-dir") != 0)
              cannotCheck(s"$root is not a git checkout")
          git("ls-files", "--error-unmatch", "--", out.getAbsolutePath) match {
              case 0 => ()
              case 1 =>
                  sys.error(
                    s"${out.getName} is not tracked by git. Run `git add $out` and commit the " +
                        "generated file."
                  )
              case code => cannotCheck(s"`git ls-files` exited with $code")
          }
          git("diff", "--exit-code", "HEAD", "--", out.getAbsolutePath) match {
              case 0 => ()
              case 1 =>
                  sys.error(
                    s"${out.getName} is out of date. Run scalusCardanoLedgerJS/generateDts and " +
                        "commit the result."
                  )
              case code => cannotCheck(s"`git diff HEAD` exited with $code")
          }
      },
      prepareNpmPackage := prepareNpmPackage.dependsOn(generateDts).value
    )

// sbt plugin for blueprint generation
lazy val scalusSbtPlugin = project
    .in(file("scalus-sbt-plugin"))
    .enablePlugins(SbtPlugin)
    .disablePlugins(MimaPlugin)
    .settings(
      name := "scalus-sbt-plugin",
      sbtPlugin := true,
      scalaVersion := "2.12.21",
      // Cross-build for sbt 1 (Scala 2.12) and sbt 2 (Scala 3). The sbt 2 host builds and publishes
      // both axes via pluginCrossBuild. The sbt 1.x baseline is the minimum version consumers may use;
      // sbt2-compat 0.2.0 requires sbt >= 1.9.
      // The sbt 2 axis is built against sbt 2.0.0 with its own Scala version, 3.8.4. That is not a
      // supported Scalus version: no Scalus module is on this classpath. All sbt 2.x share the
      // `_sbt2_3` artifact, so this one build serves sbt 2.0.x and 2.1.x: sbt 2.1 runs on Scala
      // 3.9, which reads 3.8 TASTy. Building against sbt 2.1 (Scala 3.9) would drop sbt 2.0 users.
      crossScalaVersions := Seq("2.12.21", "3.8.4"),
      pluginCrossBuild / sbtVersion := {
          scalaBinaryVersion.value match {
              case "2.12" => "1.9.0" // minimum sbt 1.x baseline
              case _      => "2.0.0" // sbt 2.x
          }
      },
      // shared-source shim so one source set compiles against both sbt 1 and sbt 2 APIs
      addSbtPlugin("com.github.sbt" % "sbt2-compat" % "0.2.0"),
      // The sbt 2 metabuild supplies the Scala 3 library, so the sbt 2 axis declares it `provided`,
      // as sbt 2 plugins do. An sbt 2.1 host would otherwise put it in the POM with compile scope.
      autoScalaLibrary := scalaBinaryVersion.value == "2.12",
      libraryDependencies ++= {
          if (scalaBinaryVersion.value == "3")
              Seq("org.scala-lang" % "scala3-library_3" % scalaVersion.value % Provided)
          else Nil
      },
      scalacOptions ++= Seq("-deprecation", "-feature"),
      libraryDependencies += "org.scalatest" %% "scalatest" % scalatestVersion % Test,
    )

// Ethereum KZG ceremony trusted setup for bilinear accumulators
lazy val scalusEthereumKzgCeremony = project
    .in(file("scalus-ethereum-kzg-ceremony"))
    .dependsOn(scalus.jvm)
    .disablePlugins(MimaPlugin)
    .settings(
      crossScalaVersions := supportedScalaVersions,
      name := "scalus-ethereum-kzg-ceremony",
      scalacOptions ++= commonScalacOptions,
      libraryDependencies += "com.github.plokhotnyuk.jsoniter-scala" %% "jsoniter-scala-core" % jsoniterScalaVersion,
      libraryDependencies += "com.github.plokhotnyuk.jsoniter-scala" %% "jsoniter-scala-macros" % jsoniterScalaVersion % "compile",
    )

lazy val scalusCardanoLedgerIt = project
    .in(file("scalus-cardano-ledger-it"))
    .dependsOn(
      scalusCardanoLedger.jvm % "compile->compile;test->test",
      `scalus-bloxbean-cardano-client-lib`,
      scalusExamples.jvm
    )
    .settings(
      name := "scalus-cardano-ledger-it",
      scalacOptions ++= commonScalacOptions,
      publish / skip := true,
      Test / fork := true,
      // These suites start Docker devnets and call external services; parallel runs were never
      // tested, so they keep running one after another.
      Test / testForkedParallel := false,
      Test / testOptions += Tests.Argument("-oF"),
      // Forward SCALUS_TEST_ENV to forked test JVM
      Test / envVars ++= sys.env.get("SCALUS_TEST_ENV").map("SCALUS_TEST_ENV" -> _).toMap,
      libraryDependencies += "com.bloxbean.cardano" % "cardano-client-lib" % cardanoClientLibVersion % "test",
      libraryDependencies += "com.bloxbean.cardano" % "cardano-client-backend-blockfrost" % cardanoClientLibVersion % "test",
      libraryDependencies += "com.bloxbean.cardano" % "yaci" % yaciVersion % "test",
      libraryDependencies += "com.bloxbean.cardano" % "yaci-cardano-test" % yaciCardanoTestVersion % "test",
      libraryDependencies += "org.scalatest" %% "scalatest" % scalatestVersion % "test",
      libraryDependencies += "org.slf4j" % "slf4j-simple" % slf4jVersion % "test",
      libraryDependencies += "com.lihaoyi" %% "upickle" % "4.4.3" % "test",
      libraryDependencies += "com.lihaoyi" %% "requests" % "0.9.3" % "test",
      libraryDependencies += "org.bouncycastle" % "bcprov-jdk18on" % "1.86" % "test",
      libraryDependencies += "org.scalus" % "scalus-crypto-jni" % "0.1.0",
      libraryDependencies += "com.lihaoyi" %% "pprint" % pprintVersion % "test",
      // Testcontainers for Yaci DevKit integration tests
      libraryDependencies += "com.dimafeng" %% "testcontainers-scala-core" % "0.44.1" % "test",
      libraryDependencies += "com.dimafeng" %% "testcontainers-scala-scalatest" % "0.44.1" % "test",
      inConfig(Test)(PluginDependency)
    )

// =============================================================================
// UTILS
// =============================================================================

/** sbt 2 classpath entries are `HashedVirtualFileRef`s; this resolves them to files. */
def classpathFiles(cp: Classpath, converter: xsbti.FileConverter): Seq[File] =
    cp.map(entry => converter.toPath(entry.data).toFile)

def copyFiles(files: Seq[String], baseDir: File, targetDir: File, log: ManagedLogger): Unit = {
    files.foreach { file =>
        val source = baseDir / file
        val target = targetDir / file
        if (source.exists) {
            if (!target.exists) {
                IO.copyFile(source, target)
            } else if (source.lastModified() > target.lastModified()) {
                IO.copyFile(source, target)
            }
        } else {
            log.error(s"Shared file $file does not exist in $baseDir")
        }
    }
}

// =============================================================================
// COMMAND ALIASES
// =============================================================================

/** A command that runs `steps` in order, like `addCommandAlias(name, steps.mkString(";"))`.
  *
  * Why not an alias: sbt parses a `;`-joined alias in full before it runs the first step, with the
  * key parser of all 30 projects. For an unscoped key such as `clean`, or a key of the `docs`
  * project, that parse takes tens of seconds: `sbt "++3.3.8;clean"` took 124 s locally versus 27 s
  * for `sbt "++3.3.8" "clean"`, and the ci-jvm-3_3_8 alias waited 4m38s before its first step
  * (2m20s on CI). This command queues the steps instead, and sbt parses each one only when it runs.
  * Finding F-2 in docs/internal/test-refactor/findings.md.
  */
def commandSequence(name: String, steps: String*): Def.Setting[?] =
    commands += Command.command(name)(state => steps.toList ::: state)

/** A CI job command in two forms, from the steps of the full form.
  *
  *   - `<name>-full`: the steps as given, with `clean` and `testFull`. The nightly full run uses it
  *     ([ci.nightly.full]).
  *   - `<name>`: the push form. It drops each `clean` step, so sbt can take results from its task
  *     cache, and runs `test` instead of `testFull`, so sbt reruns only the suites whose inputs
  *     changed ([ci.alias.no-clean], [ci.alias.test]).
  *
  * For example, `ci-native-full` runs `clean; native/Test/compile; native/testFull`, and
  * `ci-native` runs `native/Test/compile; native/test`. Spec:
  * docs/superpowers/specs/2026-11-21-ci-speed-design.md, section 7.2.
  */
def ciCommand(name: String, fullSteps: String*): Seq[Def.Setting[?]] = {
    val pushSteps = fullSteps.collect {
        case step if step.endsWith("testFull") => step.stripSuffix("testFull") + "test"
        case step if step != "clean" && !step.endsWith("/clean") => step
    }
    // A step such as `x/testFull -- -n Tag` would stay uncached in push CI without a word.
    require(!pushSteps.exists(_.contains("testFull")), s"$name: a push step still runs testFull")
    Seq(commandSequence(name, pushSteps *), commandSequence(s"$name-full", fullSteps *))
}

// ABI compatibility gate for the stable surface: scalus-core, scalus-cardano-ledger and
// scalus-bloxbean-cardano-client-lib, checked against scalusCompatibleVersion.
// Both cross-projects declare mimaPreviousArtifacts with the platform-aware %%, so their Scala.js artifacts are
// part of that stable surface as well, and JS-only code (scalus.cardano.node.JEmulator) can
// break on its own. The JS variants are therefore checked too: `mima` runs both halves.
// CI splits them: ci-jvm runs mima-jvm, and ci-js runs mima-js, because ci-js compiles the
// Scala.js classes anyway (in ci-jvm that compile cost ~1.5 min of the longest job).
commandSequence(
  "mima-jvm",
  "scalusJVM/mimaReportBinaryIssues",
  "scalusCardanoLedgerJVM/mimaReportBinaryIssues",
  "scalus-bloxbean-cardano-client-lib/mimaReportBinaryIssues"
)
commandSequence(
  "mima-js",
  "scalusJS/mimaReportBinaryIssues",
  "scalusCardanoLedgerJS/mimaReportBinaryIssues"
)
commandSequence("mima", "mima-jvm", "mima-js")
// Budget pins (spec "Budget pins"): rewrite every <Suite>Budgets.scala table from JVM test runs,
// then format. updateBudgets runs both compiler generations: a run on one generation splits a
// changed row per generation, and the run on the other generation joins equal rows again.
// One suite, one generation: sbtn "scalusJVM/testOnly *MathTest -- -Dscalus.budgets.update=true".
commandSequence("updateBudgetsCurrent", "jvm/testOnly -- -Dscalus.budgets.update=true")
commandSequence(
  "updateBudgets",
  s"++$scala3LtsVersion",
  "updateBudgetsCurrent",
  s"++$scala3NextLtsVersion",
  "updateBudgetsCurrent",
  s"++$scala3LtsVersion",
  "scalafmtAll"
)
commandSequence(
  "quick",
  "scalafmtAll",
  "scalafmtSbt",
  "jvm/Test/compile",
  "scalusCardanoLedgerIt/Test/compile",
  "jvm/testQuick"
)
commandSequence(
  "precommit",
  "clean",
  "docs/clean",
  "scalafmtAll",
  "scalafmtSbt",
  "jvm/Test/compile",
  "scalusCardanoLedgerIt/Test/compile",
  "jvm/testFull"
)
// Task list shared by every cross-version CI job. We must NOT use the `jvm` aggregate here:
// modules that don't list the cross version (scalusUplcJitCompiler, scalusUtxoCell, bench) fall
// back to the default LTS and then fail to read the cross-version TASTy of scalus-core they depend
// on. So target only the modules that list every supported version, and whose dependency closure
// is entirely cross-capable.
val crossVersionCiTasks = {
    // The ci-jvm-* alias names and their `++` arguments spell the versions out, so guard against
    // them drifting from the vals above. A stale `++` argument matches no project's
    // crossScalaVersions, so sbt silently keeps the default version and the job reports green for
    // a version it never built.
    val spelledOutInAliases = Seq("3.3.9", "3.9.0", "3.10.1")
    if (spelledOutInAliases != supportedScalaVersions)
        sys.error(
          s"The ci-jvm-* aliases build ${spelledOutInAliases.mkString(", ")}, but " +
              s"supportedScalaVersions is ${supportedScalaVersions.mkString(", ")}. Rename the " +
              "aliases in build.sbt and the matrix entries in .github/workflows/ci-jvm.yml to match."
        )
    Seq(
      "clean",
      "scalusPlugin/Test/compile",
      "scalusJVM/Test/compile",
      "scalusCardanoLedgerJVM/Test/compile",
      "scalusTestkitJVM/Test/compile",
      "scalusExamplesJVM/Test/compile",
      "scalusDesignPatterns/Test/compile",
      "scalus-bloxbean-cardano-client-lib/Test/compile",
      "scalusEthereumKzgCeremony/Test/compile",
      "scalusJVM/testFull",
      "scalusExamplesJVM/testFull"
    )
}

// One CI job per supported compiler version; the alias name carries the version, so a version bump
// renames the alias here and its matrix entry in .github/workflows/ci-jvm.yml. Keep the `++`
// arguments in sync with scala3LtsVersion / scala3NextLtsVersion / scala3LatestVersion above.
// The default LTS, and the only build that publishes the `_3` library artifacts.
ciCommand(
  "ci-jvm-3_3_9",
  "++3.3.9",
  "clean",
  "jvm/Test/compile",
  "scalusCardanoLedgerIt/Test/compile",
  "jvm/testFull"
)
// The version-independent checks, each in its own CI-JVM job beside the test jobs, so they do not
// add to the time of the 3.3.9 job ([ci.jobs.format], [ci.jobs.docs-mima]). The format check
// compiles nothing ([ci.jobs.format-no-compile]). MiMa runs on the default LTS (the Scala.js half
// runs in ci-js, see `mima-js`). The last two steps build Scaladoc as Release publishes it (per
// module) and as the site publishes it (unidoc). Doc warnings do not fail the build, but a crash
// or an error does.
commandSequence("ci-format", "scalafmtCheckAll", "scalafmtSbtCheck")
ciCommand("ci-docs-mima", "++3.3.9", "clean", "docs/clean", "mima-jvm", "jvm/doc", "docs/unidoc")
ciCommand("ci-jvm-3_9_0", ("++3.9.0" +: crossVersionCiTasks) *)
ciCommand("ci-jvm-3_10_1", ("++3.10.1" +: crossVersionCiTasks) *)
// Convenience name for the default-version job.
addCommandAlias("ci-jvm", "ci-jvm-3_3_9")
ciCommand(
  "ci-js",
  "clean",
  "js/Test/compile",
  "js/testFull",
  "js/doc",
  "mima-js",
  // No scalusTsExporter tests here: it is a JVM project in the `jvm` aggregate, so the
  // ci-jvm-3_3_9 job already runs them, with the tsc check of GoldenTest.
  "scalusCardanoLedgerJS/checkDtsUpToDate",
  "scalusCardanoLedgerJS/runNpmTests"
)
ciCommand("ci-native", "clean", "native/Test/compile", "native/testFull")
// The CI jobs for the default Scala version in one command. Do not build it on the root aggregate:
// that links the deliberately bad scalusTsExporterFixtures and always fails.
commandSequence("ci", "ci-format", "ci-jvm", "ci-docs-mima", "ci-js", "ci-native")
addCommandAlias("benchmark", "bench/Jmh/run -i 1 -wi 1 -f 1 -t 1 .*")
addCommandAlias(
  "benchmark-jit",
  "bench/Jmh/run -i 5 -wi 4 -f 1 -t 1 -rff last-bench-result.txt  .*(JIT|Cek).*"
)
addCommandAlias(
  "benchmark-cek",
  "bench/Jmh/run -i 3 -wi 3 -f 1 -t 1 .*CekJVMBenchmark"
)
commandSequence(
  "it",
  "clean",
  "scalusCardanoLedgerIt/clean",
  "scalusCardanoLedgerIt/Test/compile",
  "scalusCardanoLedgerIt/testFull"
)
// The two halves of `it`, which the two jobs of .github/workflows/it.yml run apart, so a flaky
// devnet does not hide a ledger divergence. it-conformance needs no network: the ledger vectors,
// the it-data mainnet blocks (SCALUS_IT_DATA_PATH) and the full Dugite corpus
// (SCALUS_DUGITE_LEDGER_RULES; without it that test is canceled). it-network needs Docker for Yaci
// DevKit, and BLOCKFROST_API_KEY for the Blockfrost suite (canceled without it).
commandSequence(
  "it-conformance",
  "scalusCardanoLedgerIt/Test/compile",
  "scalusCardanoLedgerIt/testOnly scalus.testing.conformance.* scalus.testing.mainnet.*",
  "scalusCardanoLedgerJVM/testOnly scalus.testing.conformance.DugiteLedgerConformanceTest"
)
commandSequence(
  "it-network",
  "scalusCardanoLedgerIt/Test/compile",
  "scalusCardanoLedgerIt/testOnly scalus.testing.integration.*"
)

// =============================================================================
// WELCOME LOGO AND USEFUL TASKS
// =============================================================================

logo :=
    s"""
     |  ${scala.Console.RED}███████╗ ██████╗ █████╗ ██╗     ██╗   ██╗███████╗
     |  ${scala.Console.RED}██╔════╝██╔════╝██╔══██╗██║     ██║   ██║██╔════╝
     |  ${scala.Console.RED}███████╗██║     ███████║██║     ██║   ██║███████╗
     |  ${scala.Console.RED}╚════██║██║     ██╔══██║██║     ██║   ██║╚════██║
     |  ${scala.Console.RED}███████║╚██████╗██║  ██║███████╗╚██████╔╝███████║
     |  ${scala.Console.RED}╚══════╝ ╚═════╝╚═╝  ╚═╝╚══════╝ ╚═════╝ ╚══════╝
     |
     |  Version: ${version.value} ${scala.Console.YELLOW}Scala ${scalaVersion.value}${scala.Console.RESET}
     |
     |""".stripMargin

// `.noAlias`: no single-letter aliases (a, b, c, ...). They made sbt parse whole alias bodies
// while it read any command with the same first letter (`clean` -> `c` = `precommit`), which cost
// minutes per CI job before `commandSequence` (sbt/sbt#9945, finding F-2), and `c` alone ran a full
// `precommit`.
usefulTasks := Seq(
  UsefulTask("~compile", "Compile with file-watch enabled").noAlias,
  UsefulTask("quick", "Format all, compile and quick test everything on JVM").noAlias,
  UsefulTask("precommit", "Format all, clean compile and test everything on JVM").noAlias,
  UsefulTask(
    "ci",
    "ci-format, ci-jvm, ci-docs-mima, ci-js, ci-native: format, MiMa, docs, tests on all platforms"
  ).noAlias,
  UsefulTask("benchmark", "Run benchmarks").noAlias,
  UsefulTask("mima", "Check binary compatibility with the previous version using MiMa").noAlias,
)
