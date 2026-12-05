package scalus.uplc

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.ledger.{Language, MajorProtocolVersion}
import scalus.uplc.PlutusCoreVersion.{v100, v110, v120}
import scalus.uplc.eval.{CaseDataNotSupportedError, MachineError, NoBudgetSpender, NoLogger, PlutusCoreVersionNotAvailable, PlutusVM, Result}
import scalus.utils.Hex.hexToBytes
import scalus.utils.Utils

/** Plutus Core 1.2.0 (plutus 1.71.0.0), and the checks of the program version: plan step 0b of
  * `docs/design/plutus4/plan.md`, issues #419 and #425.
  */
class PlutusCoreVersionTest extends AnyFunSuite {

    private val pv10 = MajorProtocolVersion.plominPV
    private val pv11 = MajorProtocolVersion.vanRossemPV
    private val pv12 = MajorProtocolVersion.dijkstraPV

    private def program(text: String): Program =
        Program.parseUplc(text).fold(e => fail(e), identity)

    /** `case` on a `Data.Constr` that returns unit, as a program of `version` */
    private def casesOnData(version: String): Program =
        program(s"(program $version (case (con data (Constr 0 [])) (lam fields (con unit ()))))")

    test("the versions each language may declare, as plcVersionsIntroducedIn in plutus 1.71") {
        import PlutusCoreVersion.availableIn
        assert(availableIn(Language.PlutusV1, pv10) == Set(v100))
        assert(availableIn(Language.PlutusV1, pv11) == Set(v100, v110))
        assert(availableIn(Language.PlutusV1, pv12) == Set(v100, v110, v120))
        assert(availableIn(Language.PlutusV2, MajorProtocolVersion.vasilPV) == Set(v100))
        assert(availableIn(Language.PlutusV2, pv12) == Set(v100, v110, v120))
        assert(availableIn(Language.PlutusV3, MajorProtocolVersion.changPV) == Set(v100, v110))
        assert(availableIn(Language.PlutusV3, pv11) == Set(v100, v110))
        assert(availableIn(Language.PlutusV3, pv12) == Set(v100, v110, v120))
        assert(availableIn(Language.PlutusV4, pv11).isEmpty)
        assert(availableIn(Language.PlutusV4, pv12) == Set(v100, v110, v120))
    }

    test("at protocol version 12 a program of 1.2.0 cases on Data, and one of 1.1.0 fails") {
        val vm = PlutusVM.makePlutusV3VM(pv12)
        assert(vm.evaluateScriptDebug(casesOnData("1.2.0").deBruijnedProgram).isSuccess)
        assert(vm.evaluateScriptDebug(casesOnData("1.1.0").deBruijnedProgram).isFailure)
        // a term without its program is evaluated as one of the latest version
        assert(casesOnData("1.1.0").term.evaluateDebug(using vm).isSuccess)
        val term = DeBruijn.deBruijnTerm(casesOnData("1.1.0").term)
        assertThrows[CaseDataNotSupportedError](
          vm.evaluateDeBruijnedTerm(term, v110, NoBudgetSpender, NoLogger)
        )
        assert(
          vm.evaluateDeBruijnedTerm(term, v120, NoBudgetSpender, NoLogger) == Term.Const(
            Constant.Unit
          )
        )
    }

    test("a program of 1.2.0 fails below protocol version 12, before it runs") {
        val vm = PlutusVM.makePlutusV3VM(pv11)
        val noData = program("(program 1.2.0 (con unit ()))").deBruijnedProgram
        assertThrows[PlutusCoreVersionNotAvailable](
          vm.evaluateScript(noData, NoBudgetSpender, NoLogger)
        )
        vm.evaluateScriptDebug(noData) match
            case Result.Failure(e: PlutusCoreVersionNotAvailable, budget, _, _) =>
                assert(budget.memory == 0 && budget.steps == 0)
            case other => fail(s"expected PlutusCoreVersionNotAvailable, got $other")
    }

    test("an unavailable version is a script failure, and says what the language may declare") {
        val e = new PlutusCoreVersionNotAvailable(v120, Language.PlutusV3, pv11)
        // a MachineError: the JS error code is SCRIPT_FAILURE, not INTERNAL_ERROR
        assert(e.isInstanceOf[MachineError])
        assert(e.getMessage.endsWith("it may declare 1.0.0, 1.1.0"), e.getMessage)
        val noVersion = new PlutusCoreVersionNotAvailable(v110, Language.PlutusV4, pv11)
        assert(
          noVersion.getMessage.endsWith("PlutusV4 is not available there"),
          noVersion.getMessage
        )
    }

    test("a version component too large for an Int parses, not throws, as in flat") {
        assert(program("(program 1.4294967296.0 (constr 0))").version == (1, Int.MaxValue, 0))
    }

    test("a V1 program of 1.1.0 fails below protocol version 11 (issue #425)") {
        val constr = program("(program 1.1.0 [(lam x (con unit ())) (constr 0)])").deBruijnedProgram
        assertThrows[PlutusCoreVersionNotAvailable](
          PlutusVM.makePlutusV1VM(pv10).evaluateScript(constr, NoBudgetSpender, NoLogger)
        )
        assert(
          PlutusVM.makePlutusV1VM(pv11).evaluateScript(constr, NoBudgetSpender, NoLogger) ==
              Term.Const(Constant.Unit)
        )
    }

    test("a version component too large for an Int decodes, not wraps (issue #419)") {
        // (program 1.4294967296.0 (constr 0)), as `uplc convert` of plutus 1.70.0.0 prints it
        val decoded = ProgramFlatCodec.decodeFlat(hexToBytes("018080808010008001"))
        assert(decoded.version == (1, Int.MaxValue, 0))
        assert(decoded.term == Term.Constr(scalus.cardano.ledger.Word64.Zero, Nil))
        // an unknown version: it deserialises, and fails when it runs
        assertThrows[PlutusCoreVersionNotAvailable](
          PlutusVM.makePlutusV3VM(pv12).evaluateScript(decoded, NoBudgetSpender, NoLogger)
        )
    }

    test("constr and case parse in a program of 2.0.0, as in the Plutus parser") {
        assert(program("(program 2.0.0 (constr 0))").version == (2, 0, 0))
        assert(Program.parseUplc("(program 1.0.0 (constr 0))").isLeft)
    }

    test("a program compiled for protocol version 12 declares 1.2.0, as Plinth does") {
        val withCase = casesOnData("1.1.0").term
        val withoutCase = program("(program 1.0.0 (con unit ()))").term
        // from 12: 1.2.0 whatever the term holds
        for term <- Seq(withCase, withoutCase); language <- Language.values do
            assert(Program.versionFor(language, term, pv12) == v120)
        for term <- Seq(withCase, withoutCase) do
            assert(Program.plutusV1(term, pv12).version == v120)
            assert(Program.plutusV2(term, pv12).version == v120)
            assert(Program.plutusV3(term, pv12).version == v120)
        // below 12: the lowest version that can carry the term, and 1.1.0 for V3
        assert(Program.versionFor(Language.PlutusV1, withCase, pv11) == v110)
        assert(Program.versionFor(Language.PlutusV1, withoutCase, pv11) == v100)
        assert(Program.versionFor(Language.PlutusV3, withoutCase, pv11) == v110)
        assert(Program.plutusV2(withoutCase, pv11).version == v100)
        assert(Program.plutusV3(withCase, pv11).version == v110)
        assert(Program.plutusV3(withoutCase, pv11).version == v110)
    }

    test("a program of 1.2.0 round-trips through flat and a text envelope") {
        val p = casesOnData("1.2.0")
        assert(ProgramFlatCodec.decodeFlat(p.deBruijnedProgram.flatEncoded).version == v120)
        val envelope = Utils.programToPlutusFileContent(p.deBruijnedProgram, Language.PlutusV3)
        val read = Utils.readPlutusFileContent(envelope)
        assert(read.version == v120)
        // the names of the variables do not round-trip, the bytes do
        assert(read.flatEncoded.sameElements(p.flatEncoded))
    }
}
