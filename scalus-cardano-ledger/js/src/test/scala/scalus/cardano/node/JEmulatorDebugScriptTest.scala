package scalus.cardano.node

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.ledger.{Language, Script}
import scalus.uplc.builtin.ByteString

class JEmulatorDebugScriptTest extends AnyFunSuite {
    private val bytes = ByteString.fromHex("4e4d01000033222220051200120011")

    test("a debug script keeps the language of its release script, V4 included") {
        assert(JEmulator.debugScript(Language.PlutusV1, bytes) == Script.PlutusV1(bytes))
        assert(JEmulator.debugScript(Language.PlutusV2, bytes) == Script.PlutusV2(bytes))
        assert(JEmulator.debugScript(Language.PlutusV3, bytes) == Script.PlutusV3(bytes))
        assert(JEmulator.debugScript(Language.PlutusV4, bytes) == Script.PlutusV4(bytes))
    }
}
