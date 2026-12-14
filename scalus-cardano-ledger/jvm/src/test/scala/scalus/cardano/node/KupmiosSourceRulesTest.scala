package scalus.cardano.node

import org.scalatest.funsuite.AnyFunSuite
import scalus.json.Json

import java.nio.charset.StandardCharsets.ISO_8859_1
import scala.util.Try

/** Rules about how the Ogmios and Kupo code is written, for every class of the providers and the
  * codecs. They are checked on the compiled classes, which hold the name of every class and method
  * that the code uses.
  */
class KupmiosSourceRulesTest extends AnyFunSuite {

    private def classText(name: String): String = {
        val stream = getClass.getClassLoader.getResourceAsStream(s"scalus/cardano/node/$name.class")
        assert(stream != null, s"class $name not found")
        try new String(stream.readAllBytes(), ISO_8859_1)
        finally stream.close()
    }

    /** Every class of the providers and the codecs, with its companion. */
    private val codecClasses = Seq(
      "OgmiosProvider",
      "OgmiosJson",
      "KupoClient",
      "KupoJson",
      "KupmiosProvider"
    ).flatMap(n => Seq(n, s"$n$$")).filter(n => Try(classText(n)).isSuccess)

    private val mustExist =
        Set("OgmiosProvider", "KupoClient", "KupmiosProvider", "OgmiosJson$", "KupoJson$")

    private val readers = Seq("OgmiosJson$", "KupoJson$")

    /** A call of `Json.dyn` puts the name `dyn` and the type `DynJson` in the constant pool. */
    private def usesDyn(text: String): Boolean =
        text.contains("DynJson") || text.contains("\u0001\u0000\u0003dyn")

    /** The default-argument methods of the companion: those of a factory or of a constructor. */
    private def defaultMethods(companion: Class[?]): Seq[String] =
        companion.getDeclaredMethods.map(_.getName).filter(_.contains("$default$")).toSeq

    test("the codecs read JSON through scalus.json.Json") {
        // spec [kupmios.json.tree]
        readers.foreach(n => assert(classText(n).contains("scalus/json/Json"), n))
    }

    test("the Ogmios and Kupo code does not use upickle") {
        // spec [kupmios.json.no-upickle]
        assert(codecClasses.toSet.intersect(mustExist) == mustExist)
        codecClasses.foreach { n =>
            val text = classText(n)
            assert(!text.contains("upickle") && !text.contains("ujson"), n)
        }
    }

    test("the Ogmios and Kupo code does not use DynJson or .dyn") {
        // spec [kupmios.json.no-dyn]
        assert(codecClasses.toSet.intersect(mustExist) == mustExist)
        codecClasses.foreach(n => assert(!usesDyn(classText(n)), n))
    }

    test("the check for .dyn sees a call of Json.dyn") {
        // the check can fail: this class calls `dyn`, as the code under test must not
        val fixture = getClass.getClassLoader
            .getResourceAsStream(s"${classOf[UsesDyn].getName.replace('.', '/')}.class")
        val text = new String(fixture.readAllBytes(), ISO_8859_1)
        assert(usesDyn(text))
    }

    private val publicTypes = Seq(
      "OgmiosProvider",
      "KupoClient",
      "KupoMatch",
      "KupoMatches",
      "KupoHealth",
      "KupoPoint",
      "KupmiosProvider"
    )

    test("the constructors and factories have no default parameters") {
        // spec [kupmios.api.no-defaults]
        publicTypes.foreach { name =>
            // a type without a companion has no default parameter to declare
            val companion = Try(Class.forName(s"scalus.cardano.node.$name$$")).toOption
            companion.foreach(c => assert(defaultMethods(c).isEmpty, name))
        }
        assert(
          publicTypes
              .flatMap(n => Try(Class.forName(s"scalus.cardano.node.$n$$")).toOption)
              .nonEmpty
        )
    }

    test("the check for default parameters sees a factory with a default") {
        assert(defaultMethods(FixtureWithDefault.getClass).nonEmpty)
    }
}

/** Fixtures that the checks above must flag. */
private class UsesDyn {
    def read(json: Json): Any = json.dyn
}

private object FixtureWithDefault {
    def make(a: Int = 1): Int = a
}
