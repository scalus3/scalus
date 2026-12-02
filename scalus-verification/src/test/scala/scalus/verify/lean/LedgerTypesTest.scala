package scalus.verify.lean

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.onchain.plutus.v3.ScriptContext
import scalus.verify.uplcblaster.LeanProofs

/** The Lean types of the ledger's Scala types, in Scalus's Lean library: what a proof written in
  * Lean names a script context and its parts by, and what `ScalusProofs.Proofs.Encoding` proves to
  * be encoded as CardanoLedgerApi encodes its own types.
  */
class LedgerTypesTest extends AnyFunSuite {

    test("the library's workspace has the Lean types of the ledger's Scala types") {
        // `ScalusProofs/Generated/Types.lean`, which `lake build ScalusProofsProofs` builds with
        // the proofs that import it. It is written from the Scala types, so it is written again
        // here where they have changed, and the test fails once: the file is to be committed with
        // the change.
        val types = LeanTypes.of(List(LeanTypes.typeOf[ScriptContext]))
        val (module, file) = LeanWorkspace.generated(LeanProofs.librarySources, "Types")
        assert(module == "ScalusProofs.Generated.Types")
        assert(types.untyped.isEmpty, types.untyped)
        val written = LeanWorkspace.write(file, types.module(module))
        assert(!written, s"$file was not the types of the Scala sources: it is written again")
    }
}
