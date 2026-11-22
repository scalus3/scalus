package scalus.cardano.onchain.plutus.crypto.tree

import scalus.compiler.Compile
import scalus.cardano.onchain.plutus.prelude.require
import scalus.uplc.builtin.Builtins.*
import scalus.uplc.builtin.ByteString
import scalus.uplc.builtin.ByteString.hex

/** Plain Merkle tree for static membership verification.
  *
  * Built once from a known set of elements. Supports only membership proofs — no
  * insert/delete/append. This is the cheapest on-chain option when the set is static.
  *
  * Membership proofs use the same interleaved format as IMT: D * (direction[1] + sibling[32]) = D *
  * 33 bytes.
  *
  * Leaves and parents use the same hash, without tags. Two rules keep a proof from showing a value
  * that nobody inserted:
  *   - The caller must authenticate the depth together with the root, in a script parameter or a
  *     datum, never in the redeemer. [[verifyMembershipAtDepth]] then refuses a shorter or longer
  *     path, so the 64-byte preimage of an internal node cannot pass as an element, and an inserted
  *     64-byte element cannot pass as an internal node.
  *   - The empty byte string is reserved. Unused leaves hold [[EmptyLeafHash]], its hash, so the
  *     verifiers refuse it and the off-chain builder refuses to insert it.
  *
  * Cost: D + 1 blake2b_256 calls for depth D.
  */
@Compile
object MerkleTree {

    /** Hash of the empty byte string: the hash that unused (padded) leaves hold. */
    val EmptyLeafHash: ByteString =
        hex"0e5751c026e543b2e8ab2eb06099daa1d1e5df47778f7787faab45cdf12fe3a8"

    /** Verify that `element` is a member of the tree with the given `root` and `depth`.
      *
      * Fails when the proof is not exactly `depth` steps long, when `element` is the reserved empty
      * byte string, or when the proof does not lead to `root`.
      *
      * @param root
      *   expected root hash (32 bytes)
      * @param element
      *   the element to verify membership for
      * @param depth
      *   depth of the tree. Take it from the same trusted place as `root`, not from the redeemer.
      * @param proof
      *   membership proof: `depth` * 33 bytes (repetitions of direction[1] + sibling[32])
      */
    def verifyMembershipAtDepth(
        root: ByteString,
        element: ByteString,
        depth: BigInt,
        proof: ByteString
    ): Unit = {
        val proofLen = depth * 33
        require(lengthOfByteString(proof) == proofLen, "MerkleTree: invalid proof length")
        val leafHash = blake2b_256(element)
        require(leafHash != EmptyLeafHash, "MerkleTree: reserved empty leaf")
        val computedRoot = merkleUp(proof, leafHash, BigInt(0), proofLen)
        require(computedRoot == root, "MerkleTree: not a member")
    }

    /** Verify that `element` is a member of the tree with the given `root`, at any depth.
      *
      * This verifier takes the depth from the proof length. It therefore accepts the 64-byte
      * concatenation of two sibling hashes as an element, with a shorter proof, and it accepts `x`
      * when the tree holds an element equal to `blake2b_256(x) ++ blake2b_256(y)`. It is safe only
      * when the caller checks that `element` cannot be 64 bytes long and the tree holds no 64-byte
      * element. Use [[verifyMembershipAtDepth]].
      *
      * @param root
      *   expected root hash (32 bytes)
      * @param element
      *   the element to verify membership for
      * @param proof
      *   membership proof: D * 33 bytes (D repetitions of direction[1] + sibling[32])
      */
    @deprecated("use verifyMembershipAtDepth, with a depth that the validator fixes", "1.5.0")
    def verifyMembership(root: ByteString, element: ByteString, proof: ByteString): Unit = {
        val leafHash = blake2b_256(element)
        require(leafHash != EmptyLeafHash, "MerkleTree: reserved empty leaf")
        val proofLen = lengthOfByteString(proof)
        require(modInteger(proofLen, 33) == BigInt(0), "MerkleTree: malformed proof length")
        val computedRoot = merkleUp(proof, leafHash, BigInt(0), proofLen)
        require(computedRoot == root, "MerkleTree: not a member")
    }

    /** Walk from a leaf up to the root using an interleaved proof.
      *
      * Same format as IMT's merkleUp: direction[1] + sibling[32] per level.
      */
    private def merkleUp(
        proof: ByteString,
        hash: ByteString,
        offset: BigInt,
        endOffset: BigInt
    ): ByteString =
        if offset == endOffset then hash
        else
            val direction = indexByteString(proof, offset)
            val sibling = sliceByteString(offset + 1, 32, proof)
            val parentHash =
                if direction == BigInt(0) then blake2b_256(appendByteString(hash, sibling))
                else blake2b_256(appendByteString(sibling, hash))
            merkleUp(proof, parentHash, offset + 33, endOffset)
}
