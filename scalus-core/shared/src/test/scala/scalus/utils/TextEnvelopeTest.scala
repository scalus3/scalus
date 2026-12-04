package scalus.utils

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.ledger.Language
import scalus.uplc.{Program, Term}
import scalus.uplc.Term.*

class TextEnvelopeTest extends AnyFunSuite {

    test("a PlutusV4 script round-trips through a PlutusScriptV4 envelope") {
        val program = Program((1, 1, 0), λ("i0")(Term.Error()))
        val content = Utils.programToPlutusFileContent(program.deBruijnedProgram, Language.PlutusV4)
        assert(
          content == s"""{"type":"PlutusScriptV4","description":"","cborHex":"${program.doubleCborHex}"}"""
        )
        assert(Utils.readPlutusFileContent(content) == program)
    }

    test("each language has the envelope type that cardano-api writes") {
        val program = Program((1, 0, 0), λ("i0")(Term.Error())).deBruijnedProgram
        val types = Language.values.toSeq.map { language =>
            upickle.default
                .read[PlutusTextEnvelope](Utils.programToPlutusFileContent(program, language))
                .`type`
        }
        assert(types == Seq("PlutusScriptV1", "PlutusScriptV2", "PlutusScriptV3", "PlutusScriptV4"))
    }
}
