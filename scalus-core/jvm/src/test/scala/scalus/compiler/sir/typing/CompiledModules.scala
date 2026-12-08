package scalus.compiler.sir.typing

import scalus.compiler.sir.Module

import java.nio.file.{Files, Path}
import scala.io.Source
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** The modules that the plugin made, found on the JVM by reflection. For the corpus tests of the
  * type checker.
  */
object CompiledModules {

    /** Each module of the class directory that holds `anchor`: each class whose name ends with `$`
      * and that has a `sirModule` method with no parameter.
      *
      * A class that does not load, or that does not give its module, makes the call throw. A module
      * that is left out is a module that no corpus test checks.
      *
      * spec [sir-types.test.corpus]
      */
    def near(anchor: Class[?]): List[Module] = byObject(anchor).map(_._2)

    /** The name of each object of the class directory that holds `anchor` whose module has no
      * definition. The plugin writes no module for an object with no definition that is not
      * `inline`, and leaves the empty module of the plugin's first phase. Each member of a
      * validator that extends a `Validator` trait is `inline`, so its code exists only where a
      * program compiles it.
      *
      * spec [sir-types.test.corpus-validators]
      */
    def withNoDefinition(anchor: Class[?]): List[String] =
        byObject(anchor).collect { case (name, module) if module.defs.isEmpty => name }

    /** The difference between the violations of `findings` and the baseline in the resource `file`,
      * as the message of a failure. `None` when they match. The class loader of `anchor` reads the
      * resource.
      *
      * spec [sir-types.baseline.new] [sir-types.baseline.stale]
      */
    def baselineDifference(anchor: Class[?], file: String, findings: Seq[Finding]): Option[String] =
        message(read(anchor, file).compare(findings))

    /** As the other `baselineDifference`, for the findings to which `key` gives the text of the
      * rule column, for example [[Baseline.flowKey]].
      *
      * spec [sir-types.test.flows-pinned]
      */
    def baselineDifference(
        anchor: Class[?],
        file: String,
        findings: Seq[Finding],
        key: Finding => Option[String]
    ): Option[String] =
        message(read(anchor, file).compare(findings, key))

    private def read(anchor: Class[?], file: String): Baseline =
        Using.resource(Source.fromResource(file, anchor.getClassLoader)) { source =>
            Baseline.parse(source.mkString)
        }

    private def message(difference: Baseline.Difference): Option[String] =
        Option.when(!difference.isEmpty)("\n" + difference.message)

    /** Each object of the class directory that holds `anchor` with a module, by class name. */
    private def byObject(anchor: Class[?]): List[(String, Module)] = {
        val root = Path.of(anchor.getProtectionDomain.getCodeSource.getLocation.toURI)
        require(Files.isDirectory(root), s"$root is not a class directory")
        val classNames = Using.resource(Files.walk(root)) { paths =>
            paths
                .iterator()
                .asScala
                .map(path => root.relativize(path).toString)
                .filter(_.endsWith("$.class"))
                .map(_.stripSuffix(".class").replace(java.io.File.separatorChar, '.'))
                .toList
                .sorted
        }
        for
            className <- classNames
            cls = Class.forName(className, false, anchor.getClassLoader)
            method <- cls.getDeclaredMethods.find { method =>
                method.getName == "sirModule" && method.getParameterCount == 0
            }
        yield className -> method.invoke(cls.getField("MODULE$").get(null)).asInstanceOf[Module]
    }
}
