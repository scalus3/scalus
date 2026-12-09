package scalus.uplc.eval

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.ledger.{CostModels, Language, MajorProtocolVersion}
import scalus.uplc.BuiltinSemanticsVariant

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Paths}

/** Pins the shape of every costing function, for each language and builtin semantics variant.
  *
  * The cost model array of this test has a different number at each position. So the golden file
  * shows which parameter each field of each costing function reads. A swap of two parameters, or a
  * changed shape, changes the file.
  *
  * To accept a change, copy `target/cost-model-golden.actual.txt` over
  * `scalus-core/jvm/src/test/resources/cost-model-golden.txt` and read the diff.
  */
class CostModelGoldenTest extends AnyFunSuite {

    private val cases =
        for
            language <- List(Language.PlutusV1, Language.PlutusV2, Language.PlutusV3)
            pv <- List(7, 9, 10, 11, 12).map(MajorProtocolVersion(_))
            if language != Language.PlutusV3 || pv.version >= 9
        yield (language, pv)

    /** Longer than every cost model, so that a new parameter gets a number too. */
    private val costs: IndexedSeq[Long] = (0 until 500).map(i => i * 7L + 13)

    private def fields(p: Product): Iterator[String] =
        p.productElementNames.zip(p.productIterator).map((name, value) => s"$name = $value")

    private def render: String = {
        val blocks = cases.map { (language, pv) =>
            val semvar = BuiltinSemanticsVariant.fromProtocolAndPlutusVersion(pv, language)
            val params =
                MachineParams.fromCostModels(
                  CostModels(Map(language.ordinal -> costs)),
                  language,
                  pv
                )
            val lines = fields(params.machineCosts) ++ fields(params.builtinCostModel)
            s"# $language $semvar" -> lines.mkString("\n")
        }.distinct
        blocks.map((header, body) => s"$header\n$body\n").mkString("\n")
    }

    test("the costing functions read the same parameters as the golden file") {
        val actual = render
        val golden = Option(getClass.getResourceAsStream("/cost-model-golden.txt"))
            .map(in => new String(in.readAllBytes(), UTF_8))
        if !golden.contains(actual) then
            val out = Paths.get("target/cost-model-golden.actual.txt")
            Files.createDirectories(out.getParent)
            Files.writeString(out, actual)
            val firstDiff = golden.toList
                .flatMap(_.linesIterator.zipAll(actual.linesIterator, "", ""))
                .collectFirst { case (want, got) if want != got => s"want: $want\n got: $got" }
            fail(s"cost models differ from the golden file, see $out\n${firstDiff.getOrElse("")}")
    }

    test("each protocol version selects the variant that the golden file has") {
        val variants = cases.map((language, pv) =>
            s"$language ${pv.version} ${BuiltinSemanticsVariant.fromProtocolAndPlutusVersion(pv, language)}"
        )
        assert(
          variants == List(
            "PlutusV1 7 A",
            "PlutusV1 9 B",
            "PlutusV1 10 B",
            "PlutusV1 11 D",
            "PlutusV1 12 F",
            "PlutusV2 7 A",
            "PlutusV2 9 B",
            "PlutusV2 10 B",
            "PlutusV2 11 D",
            "PlutusV2 12 F",
            "PlutusV3 9 C",
            "PlutusV3 10 C",
            "PlutusV3 11 E",
            "PlutusV3 12 G"
          )
        )
    }
}
