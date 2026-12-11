package scalus.cardano.blockfrost

import org.scalatest.funsuite.AnyFunSuite
import upickle.default.read

class ApiRootInfoTest extends AnyFunSuite {

    test("Blockfrost root response gives url and version") {
        val info = read[ApiRootInfo]("""{"url":"https://blockfrost.io/","version":"0.1.0"}""")
        assert(info == ApiRootInfo("https://blockfrost.io/", "0.1.0"))
    }

    // Demeter (Dolos minibf) answers `GET /` with the version only.
    test("root response without url gives an empty url") {
        val info = read[ApiRootInfo]("""{"version":"2.0.0-beta.4"}""")
        assert(info == ApiRootInfo("", "2.0.0-beta.4"))
    }
}
