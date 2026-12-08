package scalus.cardano.ledger

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.ledger.rules.ValidatorRulesTestKit
import scalus.uplc.Term.*
import scalus.uplc.builtin.ByteString
import scalus.uplc.{Constant, DeBruijnedProgram, NamedDeBruijn, Program, ProgramFlatCodec, Term}

/** Scripts must be closed before they run, exactly as the Cardano ledger checks it: Plutus
  * `mkTermToEvaluate` runs `UntypedPlutusCore.Check.Scope.checkScope`, which rejects an
  * out-of-scope index even where evaluation never reaches it. Before protocol version 12 it does
  * not look inside `Constr` or `Case`; from 12 it does (plutus 1.72, #7968).
  */
class PlutusScriptScopeTest extends AnyFunSuite, ValidatorRulesTestKit {

    private val unit = Const(Constant.Unit)

    /** An index pointing past every enclosing binder. */
    private val outOfScope = Var(NamedDeBruijn("free", 3))

    private val dijkstra = CardanoInfo.mainnet.copy(protocolParams =
        CardanoInfo.mainnet.protocolParams.copy(protocolVersion = ProtocolVersion(12, 0))
    )

    private def mint(script: Term): Seq[Redeemer] = mint(script, CardanoInfo.mainnet)

    private def mint(script: Term, cardanoInfo: CardanoInfo): Seq[Redeemer] = {
        // Encode the term as is: converting it to De Bruijn form would renumber the indices.
        val flat = ProgramFlatCodec.unsafeEncodeFlat(Program.plutusV3(script))
        val plutusScript = Script.PlutusV3(
          ByteString.unsafeFromArray(DeBruijnedProgram.fromFlatEncoded(flat).cborEncoded)
        )
        val (tx, utxos) = mintTx(plutusScript)
        PlutusScriptEvaluator(cardanoInfo, EvaluatorMode.EvaluateAndComputeCost)
            .evalPlutusScripts(tx, utxos)
    }

    test("a closed script evaluates") {
        assert(mint(LamAbs("ctx", unit)).size == 1)
    }

    test("an out-of-scope index fails the script even where evaluation never reaches it") {
        // \ctx -> (\_ -> ()) (delay #3): the delayed variable is never forced.
        intercept[PlutusScriptEvaluationException] {
            mint(LamAbs("ctx", Apply(LamAbs("_", unit), Delay(outOfScope))))
        }
    }

    /** \ctx -> case (constr 0) [(), #3]: the branch with the free index is never taken */
    private val inCaseBranch = LamAbs("ctx", Case(Constr(Word64.Zero, Nil), List(unit, outOfScope)))

    /** \ctx -> (\_ -> ()) (delay (constr 0 [#3])): the Constr is never evaluated */
    private val inConstrField =
        LamAbs("ctx", Apply(LamAbs("_", unit), Delay(Constr(Word64.Zero, List(outOfScope)))))

    test("before protocol version 12, an out-of-scope index inside Case or Constr passes") {
        // the ledger's scope check does not look inside them at protocol version 11
        assert(mint(inCaseBranch).size == 1)
        assert(mint(inConstrField).size == 1)
    }

    test("from protocol version 12, an out-of-scope index inside Case or Constr fails the script") {
        for script <- List(inCaseBranch, inConstrField) do
            val e = intercept[PlutusScriptEvaluationException](mint(script, dijkstra))
            assert(e.getMessage.contains("Script is not closed"), e.getMessage)
        // a closed script still evaluates there
        assert(mint(LamAbs("ctx", unit), dijkstra).size == 1)
    }
}
