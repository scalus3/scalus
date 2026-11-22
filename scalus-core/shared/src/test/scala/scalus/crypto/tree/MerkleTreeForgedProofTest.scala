package scalus.crypto.tree

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.onchain.RequirementError
import scalus.cardano.onchain.plutus.crypto.tree.IncrementalMerkleTree as OnChainImt
import scalus.cardano.onchain.plutus.crypto.tree.MerkleTree as OnChainMerkleTree
import scalus.uplc.builtin.Builtins.{appendByteString, blake2b_256}
import scalus.uplc.builtin.ByteString

import scala.annotation.nowarn

/** Proofs for values that nobody inserted: the value behind an unused leaf, and the preimage of an
  * internal node. Whoever submits the element builds these proofs from public sibling hashes, so
  * the off-chain proof generators do not stop them.
  */
class MerkleTreeForgedProofTest extends AnyFunSuite {

    private val keys = IndexedSeq("a", "b", "c").map(ByteString.fromString)
    private val zeros32 = ByteString.fromArray(new Array[Byte](32))

    private def h(x: ByteString): ByteString = blake2b_256(x)
    private def step(direction: Int, sibling: ByteString): ByteString =
        ByteString.fromArray(Array(direction.toByte) ++ sibling.bytes)

    // Slot 3 of 4 is unused. It is the right child at both levels.
    private val slot3Proof =
        appendByteString(step(1, h(keys(2))), step(1, h(appendByteString(h(keys(0)), h(keys(1))))))

    private def rejects(expected: String)(check: => Unit): Unit = {
        val error = intercept[RequirementError](check)
        assert(error.getMessage == expected)
    }

    // ------------------------------------------------------------------
    // Empty-leaf value
    // ------------------------------------------------------------------

    test("the on-chain empty-leaf constants are the hashes that the builders pad with") {
        assert(OnChainMerkleTree.EmptyLeafHash == h(ByteString.empty))
        assert(OnChainImt.EmptyLeafHash == h(zeros32))
    }

    test("static tree: the empty byte string is not a member through a padded leaf") {
        val tree = MerkleTree.fromElements(keys)
        assert(!tree.contains(ByteString.empty))
        rejects("MerkleTree: reserved empty leaf") {
            OnChainMerkleTree.verifyMembershipAtDepth(
              tree.rootHash,
              ByteString.empty,
              2,
              slot3Proof
            )
        }
    }

    test("static tree, deprecated verifier: the empty byte string is not a member") {
        val tree = MerkleTree.fromElements(keys)
        rejects("MerkleTree: reserved empty leaf") {
            // The deprecated verifier must refuse the reserved value too.
            OnChainMerkleTree.verifyMembership(
              tree.rootHash,
              ByteString.empty,
              slot3Proof
            ): @nowarn("msg=deprecated")
        }
    }

    test("static tree: one element pads to two leaves, and the padded leaf is not a member") {
        val only = ByteString.fromString("only")
        val tree = MerkleTree.fromElements(IndexedSeq(only))
        rejects("MerkleTree: reserved empty leaf") {
            OnChainMerkleTree.verifyMembershipAtDepth(
              tree.rootHash,
              ByteString.empty,
              1,
              step(1, h(only))
            )
        }
    }

    test("incremental tree: 32 zero bytes are not a member through an unused slot") {
        val tree = IncrementalMerkleTree.fromKeys(keys, 2)
        assert(!tree.contains(zeros32))
        rejects("IMT: reserved empty leaf") {
            OnChainImt.verifyMembership(tree.rootHash, zeros32, 2, slot3Proof)
        }
    }

    test("frontier tree: 32 zero bytes are not a member through an unused slot") {
        val tree = FrontierMerkleTree.fromKeys(keys, 2)
        rejects("IMT: reserved empty leaf") {
            OnChainImt.verifyMembership(tree.rootHash, zeros32, 2, slot3Proof)
        }
    }

    test("on-chain append refuses 32 zero bytes") {
        val tree = IncrementalMerkleTree.fromKeys(keys, 2)
        rejects("IMT: reserved empty leaf") {
            OnChainImt.append(tree.rootHash, 3, 2, zeros32, tree.proveAppend())
        }
    }

    test("builders refuse the reserved empty-leaf value") {
        assertThrows[IllegalArgumentException] {
            MerkleTree.fromElements(keys :+ ByteString.empty)
        }
        assertThrows[IllegalArgumentException] {
            IncrementalMerkleTree.fromKeys(keys :+ zeros32, 2)
        }
        assertThrows[IllegalArgumentException] {
            IncrementalMerkleTree.fromKeys(keys, 2).append(zeros32)
        }
        assertThrows[IllegalArgumentException] {
            FrontierMerkleTree.fromKeys(keys, 2).append(zeros32)
        }
    }

    test("the reserved values are members of nothing else: the other tree still takes them") {
        // 32 zero bytes are an ordinary element of a static tree, and the empty byte string is an
        // ordinary key of an incremental tree.
        val static = MerkleTree.fromElements(keys :+ zeros32)
        OnChainMerkleTree.verifyMembershipAtDepth(
          static.rootHash,
          zeros32,
          static.depth,
          static.proveMembership(zeros32)
        )
        val incremental = IncrementalMerkleTree.fromKeys(keys :+ ByteString.empty, 2)
        OnChainImt.verifyMembership(
          incremental.rootHash,
          ByteString.empty,
          2,
          incremental.proveMembership(ByteString.empty)
        )
    }

    // ------------------------------------------------------------------
    // Internal nodes (static tree)
    // ------------------------------------------------------------------

    test("static tree: the preimage of an internal node is not a member") {
        val tree = MerkleTree.fromElements(keys)
        val node = appendByteString(h(keys(0)), h(keys(1)))
        val rightNode = h(appendByteString(h(keys(2)), h(ByteString.empty)))
        rejects("MerkleTree: invalid proof length") {
            OnChainMerkleTree.verifyMembershipAtDepth(
              tree.rootHash,
              node,
              tree.depth,
              step(0, rightNode)
            )
        }
    }

    test("static tree: the preimage of the root is not a member") {
        val tree = MerkleTree.fromElements(keys)
        val rightNode = h(appendByteString(h(keys(2)), h(ByteString.empty)))
        val rootPreimage =
            appendByteString(h(appendByteString(h(keys(0)), h(keys(1)))), rightNode)
        rejects("MerkleTree: invalid proof length") {
            OnChainMerkleTree.verifyMembershipAtDepth(
              tree.rootHash,
              rootPreimage,
              tree.depth,
              ByteString.empty
            )
        }
    }

    test("static tree: an inserted H(x) ++ H(y) does not make x a member") {
        val x = ByteString.fromArray(Array.fill[Byte](28)(42))
        val y = ByteString.fromString("y")
        val crafted = appendByteString(h(x), h(y))
        val tree = MerkleTree.fromElements(IndexedSeq(crafted, ByteString.fromString("d")))
        val longer = appendByteString(step(0, h(y)), tree.proveMembership(crafted))
        rejects("MerkleTree: invalid proof length") {
            OnChainMerkleTree.verifyMembershipAtDepth(tree.rootHash, x, tree.depth, longer)
        }
        // The inserted element itself is still a member.
        OnChainMerkleTree.verifyMembershipAtDepth(
          tree.rootHash,
          crafted,
          tree.depth,
          tree.proveMembership(crafted)
        )
    }

    test("static tree: every inserted element verifies at the tree's depth") {
        for n <- Seq(1, 2, 3, 5, 8, 17) do
            val elements = (0 until n).map(i => ByteString.fromString(s"e-$i"))
            val tree = MerkleTree.fromElements(elements)
            for element <- elements do
                OnChainMerkleTree.verifyMembershipAtDepth(
                  tree.rootHash,
                  element,
                  tree.depth,
                  tree.proveMembership(element)
                )
    }
}
