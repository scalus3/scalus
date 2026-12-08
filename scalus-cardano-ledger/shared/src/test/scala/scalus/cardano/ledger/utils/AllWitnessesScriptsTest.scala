package scalus.cardano.ledger
package utils

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.ledger.TransactionWitnessSet.given
import scalus.uplc.builtin.ByteString

class AllWitnessesScriptsTest extends AnyFunSuite {
    private val bytes = ByteString.fromHex("4e4d01000033222220051200120011")
    private val v3 = Script.PlutusV3(bytes)
    private val v4 = Script.PlutusV4(bytes)

    private val transaction = Transaction(
      TransactionBody(inputs = TaggedSortedSet.empty, outputs = IndexedSeq.empty, fee = Coin.zero),
      TransactionWitnessSet(
        plutusV3Scripts = TaggedSortedStrictMap(v3),
        plutusV4Scripts = TaggedSortedStrictMap(v4)
      )
    )

    test("a V4 script of the witness set is found by its hash, beside the other versions") {
        val expected = Map(v3.scriptHash -> v3, v4.scriptHash -> v4)
        assert(AllWitnessesScripts.allWitnessesScriptsMap(transaction) == expected)
        assert(AllWitnessesScripts.allWitnessesPlutusScriptsMap(transaction) == expected)
        assert(AllWitnessesScripts.allWitnessesScriptHashes(transaction) == expected.keySet)
    }
}
