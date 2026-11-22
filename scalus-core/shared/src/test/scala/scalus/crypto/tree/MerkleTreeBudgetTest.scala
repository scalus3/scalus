package scalus.crypto.tree

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.ledger.ExUnits
import scalus.cardano.onchain.plutus.crypto.tree.IncrementalMerkleTree as OnChainImt
import scalus.cardano.onchain.plutus.crypto.tree.MerkleTree as OnChainMerkleTree
import scalus.compiler.Options
import scalus.uplc.{PlutusV3, Program}
import scalus.uplc.Term.asTerm
import scalus.uplc.builtin.Builtins.{appendByteString, blake2b_256}
import scalus.uplc.builtin.{ByteString, Data, FromData, ToData}
import scalus.uplc.builtin.Data.toData
import scalus.uplc.eval.{PlutusVM, Result}

object MerkleTreeBudgetTest {
    case class Claim(root: ByteString, element: ByteString, depth: BigInt, proof: ByteString)
        derives FromData,
          ToData

    private given Options = Options.release

    lazy val staticProgram: Program = PlutusV3.compile { (data: Data) =>
        val claim = data.to[Claim]
        OnChainMerkleTree.verifyMembershipAtDepth(
          claim.root,
          claim.element,
          claim.depth,
          claim.proof
        )
    }.program

    lazy val incrementalProgram: Program = PlutusV3.compile { (data: Data) =>
        val claim = data.to[Claim]
        OnChainImt.verifyMembership(claim.root, claim.element, claim.depth, claim.proof)
    }.program
}

/** The compiled verifiers: budget pins for an honest proof, and the forged proofs of
  * [[MerkleTreeForgedProofTest]] evaluated as UPLC.
  */
class MerkleTreeBudgetTest extends AnyFunSuite {
    import MerkleTreeBudgetTest.*

    private given PlutusVM = PlutusVM.makePlutusV3VM()

    private val depth = 15
    private val elements = Vector.tabulate(1 << depth)(i => ByteString.fromString(s"element-$i"))

    private def run(program: Program, claim: Claim): Result =
        (program.term $ claim.toData.asTerm).evaluateDebug

    test("budget: static verifyMembershipAtDepth, depth 15") {
        val tree = MerkleTree.fromElements(elements)
        val element = elements(12345)
        val claim = Claim(tree.rootHash, element, depth, tree.proveMembership(element))
        val result = run(staticProgram, claim)
        assert(result.isSuccess, result)
        assert(result.budget == ExUnits(memory = 86070, steps = 24_200921))
    }

    test("budget: incremental verifyMembership, depth 15") {
        val keys = elements.take(1000)
        val tree = IncrementalMerkleTree.fromKeys(keys, depth)
        val claim = Claim(tree.rootHash, keys(777), depth, tree.proveMembership(keys(777)))
        val result = run(incrementalProgram, claim)
        assert(result.isSuccess, result)
        assert(result.budget == ExUnits(memory = 95370, steps = 25_688921))
    }

    test("compiled verifiers refuse the forged proofs") {
        val keys = IndexedSeq("a", "b", "c").map(ByteString.fromString)
        def h(x: ByteString): ByteString = blake2b_256(x)
        def step(direction: Int, sibling: ByteString): ByteString =
            ByteString.fromArray(Array(direction.toByte) ++ sibling.bytes)
        val leftNode = appendByteString(h(keys(0)), h(keys(1)))
        val rightNodeHash = h(appendByteString(h(keys(2)), h(ByteString.empty)))
        val slot3 = appendByteString(step(1, h(keys(2))), step(1, h(leftNode)))
        val zeros32 = ByteString.fromArray(new Array[Byte](32))

        val static = MerkleTree.fromElements(keys)
        val incremental = IncrementalMerkleTree.fromKeys(keys, 2)

        // Positive controls: an inserted element verifies.
        val honestStatic = Claim(static.rootHash, keys(2), 2, static.proveMembership(keys(2)))
        assert(run(staticProgram, honestStatic).isSuccess)
        val honestImt =
            Claim(incremental.rootHash, keys(2), 2, incremental.proveMembership(keys(2)))
        assert(run(incrementalProgram, honestImt).isSuccess)

        // The value behind the unused slot 3.
        assert(run(staticProgram, Claim(static.rootHash, ByteString.empty, 2, slot3)).isFailure)
        assert(run(incrementalProgram, Claim(incremental.rootHash, zeros32, 2, slot3)).isFailure)
        // The preimage of an internal node, and of the root.
        val nodeClaim = Claim(static.rootHash, leftNode, 2, step(0, rightNodeHash))
        assert(run(staticProgram, nodeClaim).isFailure)
        val rootPreimage = appendByteString(h(leftNode), rightNodeHash)
        val rootClaim = Claim(static.rootHash, rootPreimage, 2, ByteString.empty)
        assert(run(staticProgram, rootClaim).isFailure)
    }
}
