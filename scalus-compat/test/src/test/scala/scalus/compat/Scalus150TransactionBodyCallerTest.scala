package scalus.compat

import io.bullet.borer.Cbor
import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.ledger.*
import scalus.uplc.builtin.ByteString

/** Code compiled against scalus 1.5.0 keeps working on bodies with guards: the requirement of
  * docs/design/plutus4/01-ledger-model.md, "Binary and source compatibility". MiMa checks
  * signatures; this checks behaviour.
  */
class Scalus150TransactionBodyCallerTest extends AnyFunSuite {
    import Scalus150TransactionBodyCaller.*

    private val A = AddrKeyHash.fromHex("0a" * 28)
    private val B = AddrKeyHash.fromHex("0b" * 28)
    private val C = AddrKeyHash.fromHex("0c" * 28)
    private val S = ScriptHash.fromHex("05" * 28)

    private val input =
        TransactionInput(TransactionHash.fromByteString(ByteString.fromHex("01" * 32)), 0)

    private def decode(body: TransactionBody, pv: ProtocolVersion): TransactionBody = {
        val bytes = Cbor.encode(body).toByteArray
        given OriginalCborByteArray = OriginalCborByteArray(bytes)
        given ProtocolVersion = pv
        Cbor.decode(bytes).to[TransactionBody].value
    }

    private def bodyWith(guards: Credential*) = TransactionBody(
      inputs = TaggedSortedSet(input),
      outputs = IndexedSeq.empty,
      fee = Coin(0),
      guards = TaggedOrderedStrictSet.from(guards)
    )

    /** A decoded Conway body that requires A */
    private val conwayBody = decode(bodyWith(Credential.KeyHash(A)), ProtocolVersion.conwayPV)

    private def keyHashes(hashes: AddrKeyHash*) = hashes.map(Credential.KeyHash(_))

    test("requiredSigners reads the key hashes") {
        assert(requiredSigners(conwayBody) == Set(A))
    }

    test("copy(requiredSigners = …) replaces the key hashes, and an empty set removes them") {
        assert(copyRequiredSigners(conwayBody, Set(B)).guards.toSeq == keyHashes(B))
        assert(copyRequiredSigners(conwayBody, Set.empty).guards.toSeq.isEmpty)
        assert(addRequiredSigner(conwayBody, B).guards.toSeq == keyHashes(A, B))
    }

    test("copy keeps script guards, and the order of the other guards") {
        val dijkstraBody = decode(
          bodyWith(Credential.KeyHash(B), Credential.ScriptHash(S), Credential.KeyHash(A)),
          ProtocolVersion.dijkstraPV
        )
        assert(
          copyRequiredSigners(dijkstraBody, Set(A, C)).guards.toSeq ==
              Credential.ScriptHash(S) +: keyHashes(A, C)
        )
    }

    test("apply, the constructor and a 20-element fromProduct take the key hashes, sorted") {
        for create <- Seq(applyNamed, applyAll, construct, fromProduct) do
            val created = create(conwayBody, Set(B, A))
            assert(created.guards.toSeq == keyHashes(A, B))
            assert(created.keyHashGuards.toSeq == Seq(A, B))
            assert(requiredSigners(created) == Set(A, B))
    }

    test("a body built through requiredSigners encodes key 14 as Scalus 1.5 did") {
        val encoded =
            ByteString
                .unsafeFromArray(
                  Cbor.encode(copyRequiredSigners(conwayBody, Set(B, A))).toByteArray
                )
                .toHex
        assert(encoded.endsWith("0ed90102" + "82" + "581c" + "0a" * 28 + "581c" + "0b" * 28))
    }
}
