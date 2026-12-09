package scalus.uplc.internal

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.ledger.{Language, MajorProtocolVersion}
import scalus.json.Json
import scalus.uplc.BuiltinSemanticsVariant
import scalus.uplc.eval.BuiltinCostModel

import java.nio.file.{Files, Paths}

/** Compares the name lists and the shapes of the costing functions with the sources of Plutus in
  * `plutus-next`, the same checkout that `PlutusConformanceNextJvmTest` uses.
  */
class CostParamNamesTest extends AnyFunSuite {

    private val plutus = Paths.get("plutus-next")

    /** The constructors of `data ParamName`, as `showParamName` prints them. */
    private def plutusNames(version: Int): Vector[String] = {
        val file = plutus.resolve(s"plutus-ledger-api/src/PlutusLedgerApi/V$version/ParamName.hs")
        val source = Files.readString(file)
        val start = source.indexOf("data ParamName")
        val declaration = source.substring(start, source.indexOf("deriving", start))
        declaration.linesIterator
            .map(_.replaceFirst("--.*", "")) // a comment line can come before a constructor
            .mkString(" ")
            .split("[=|]")
            .toVector
            .drop(1) // "data ParamName"
            .map(_.trim)
            .filter(_.nonEmpty)
            .map(c => s"${c.head.toLower}${c.tail}".replace('\'', '-'))
    }

    test("the name lists are the constructors of ParamName.hs, in the same order") {
        assert(CostParamNames.v1 == plutusNames(1))
        assert(CostParamNames.v2 == plutusNames(2))
        assert(CostParamNames.v3 == plutusNames(3))
        assert(CostParamNames.of(Language.PlutusV4) == plutusNames(4))
    }

    test("the shapes of the costing functions are the ones of the Plutus cost model files") {
        // The file of a variant gives the shape. The names give the place of each number in it.
        for
            language <- List(Language.PlutusV1, Language.PlutusV2, Language.PlutusV3)
            pv <- List(7, 9, 10, 11, 12).map(MajorProtocolVersion(_))
            if language != Language.PlutusV3 || pv.version >= 9
        do
            val semvar = BuiltinSemanticsVariant.fromProtocolAndPlutusVersion(pv, language)
            val file = semvar match
                case BuiltinSemanticsVariant.F => "D"
                case BuiltinSemanticsVariant.G => "E"
                case other                     => other.toString
            val json = Json.read(
              Files.readString(
                plutus.resolve(s"plutus-core/cost-model/data/builtinCostModel$file.json")
              )
            )
            val names = CostParamNames.of(language).filterNot(_.startsWith("cek"))
            val costs = CostParamNames.of(language).indices.map(i => i * 7L + 13)
            val params = CostParams(language, costs)
            val notInFile = names.filterNot { name =>
                val path = name.split('-')
                val parent = path.init.foldLeft(Option(json))((node, key) =>
                    node.flatMap(_.objOpt).flatMap(_.get(key))
                )
                parent.flatMap(_.objOpt).filter(_.contains(path.last)) match
                    case Some(obj) => obj(path.last) = Json(params(name)); true
                    case None      => false
            }
            assert(notInFile.isEmpty, s"$language $semvar: names with no place in the file")
            val fromFile = BuiltinCostModel.fromJsonString(Json.write(json))
            val built = CostModelBuilder.builtinCostModel(params, language, semvar)
            val different = built.productElementNames
                .zip(built.productIterator.zip(fromFile.productIterator))
                .collect { case (builtin, (a, b)) if a != b => s"$builtin: $a, in the file $b" }
                .toList
            assert(different.isEmpty, s"$language $semvar")
    }
}
