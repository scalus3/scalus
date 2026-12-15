package scalus.cardano.ledger

import io.bullet.borer.{Decoder, Encoder}
import scalus.uplc.builtin.ByteString

/** The BLS key of a stake pool, from protocol version 12 (Dijkstra):
  * `[bls_pubkey : bytes .size 192, bls_possession_proof : bytes .size 96]`, `BlsKey` in
  * cardano-ledger. The public key is an uncompressed point of G2, and the proof of possession of
  * its secret key an uncompressed point of G1.
  *
  * Decoding checks the sizes only. cardano-base also fails to decode a point that is not on its
  * curve or is the point at infinity; Scalus does not check that yet (step 15 of
  * `docs/design/plutus4/plan.md`).
  *
  * @param publicKey
  *   the public key, 192 bytes
  * @param possessionProof
  *   the proof of possession, 96 bytes
  */
final case class BlsKey(publicKey: ByteString, possessionProof: ByteString) {
    require(
      publicKey.size == BlsKey.PublicKeySize,
      s"A BLS public key has ${BlsKey.PublicKeySize} bytes, got ${publicKey.size}"
    )
    require(
      possessionProof.size == BlsKey.PossessionProofSize,
      s"A BLS proof of possession has ${BlsKey.PossessionProofSize} bytes, got " +
          s"${possessionProof.size}"
    )
}

object BlsKey {

    /** The size of an uncompressed point of G2 */
    val PublicKeySize: Int = 192

    /** The size of an uncompressed point of G1 */
    val PossessionProofSize: Int = 96

    given Encoder[BlsKey] = Encoder { (w, key) =>
        w.writeArrayHeader(2).write(key.publicKey).write(key.possessionProof)
    }

    /** Reads an array of 2, definite or indefinite, as `decodeRecordNamed` does. */
    given Decoder[BlsKey] = Decoder { r =>
        val unbounded = r.readArrayOpen(2)
        val publicKey = r.read[ByteString]()
        if publicKey.size != PublicKeySize then
            r.validationFailure(
              s"A BLS public key has $PublicKeySize bytes, got ${publicKey.size}"
            )
        val possessionProof = r.read[ByteString]()
        if possessionProof.size != PossessionProofSize then
            r.validationFailure(
              s"A BLS proof of possession has $PossessionProofSize bytes, got ${possessionProof.size}"
            )
        r.readArrayClose(unbounded, BlsKey(publicKey, possessionProof))
    }
}
