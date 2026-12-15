package scalus.cardano.ledger

import io.bullet.borer.{Cbor, Decoder}
import org.scalatest.funsuite.AnyFunSuite
import scalus.uplc.builtin.ByteString
import scalus.utils.Hex
import scalus.utils.Hex.hexToBytes

import scala.annotation.nowarn
import scala.util.Try

/** Certificates at protocol version 12 (Dijkstra, `DijkstraTxCert` in TxCert.hs): the stake
  * registration and deregistration without a deposit, tags 0 and 1, fail, and a pool registration
  * may hold a BLS key after its VRF key hash (`decodeStakePoolParamsFlat`). A certificate's array
  * has exactly its elements, or an indefinite length (`decodeRecordSum`).
  */
class DijkstraCertificatesTest extends AnyFunSuite {
    private val v11 = ProtocolVersion.vanRossemPV
    private val v12 = ProtocolVersion.dijkstraPV

    private def decode(hex: String, pv: ProtocolVersion): Try[Certificate] =
        Cbor.decode(hex.hexToBytes).to[Certificate](using Certificate.decoder(using pv)).valueTry

    private def encode(certificate: Certificate): String =
        Hex.bytesToHex(Cbor.encode(certificate).toByteArray)

    /** Asserts that decoding failed, and that `reason` is among the messages of the failure. */
    private def assertRejected(result: Try[?], reason: String): Unit = {
        assert(result.isFailure, s"decoded: $result")
        val messages = Iterator
            .iterate(result.failed.get)(_.getCause)
            .takeWhile(_ != null)
            .map(e => String.valueOf(e.getMessage))
            .toList
        assert(messages.exists(_.contains(reason)), messages)
    }

    private val hashHex = "11" * 28
    private val credentialHex = s"8200581c$hashHex" // [0, h]
    private val credential = Credential.KeyHash(AddrKeyHash.fromHex(hashHex))

    private val blsKey = BlsKey(ByteString.fill(192, 1), ByteString.fill(96, 2))
    private val blsKeyHex = Hex.bytesToHex(Cbor.encode(blsKey).toByteArray)

    // `new` keeps the case's type, whose `copy` the tests use
    private val pool = new Certificate.PoolRegistration(
      operator = AddrKeyHash.fromHex("22" * 28),
      vrfKeyHash = VrfKeyHash.fromHex("33" * 32),
      pledge = Coin(1_000_000),
      cost = Coin(340_000_000),
      margin = UnitInterval(1, 100),
      rewardAccount = RewardAccount(
        scalus.cardano.address.StakeAddress(
          scalus.cardano.address.Network.Testnet,
          scalus.cardano.address.StakePayload.Stake(StakeKeyHash.fromHex("44" * 28))
        )
      ),
      poolOwners = Set(AddrKeyHash.fromHex("22" * 28)),
      relays = IndexedSeq.empty,
      poolMetadata = None
    )

    // ==================== tags 0 and 1 ====================

    test("a registration and a deregistration without a deposit decode at 11 and fail at 12") {
        assert(decode(s"8200$credentialHex", v11).get == Certificate.RegCert(credential, None))
        assert(decode(s"8201$credentialHex", v11).get == Certificate.UnregCert(credential, None))
        for tag <- Seq("00", "01") do
            assertRejected(
              decode(s"82$tag$credentialHex", v12),
              "Certificates without deposits are no longer supported"
            )
    }

    test("a registration and a deregistration with a deposit decode at 12") {
        val deposit = Coin(2_000_000)
        for certificate <- Seq(
              Certificate.RegCert(credential, Some(deposit)),
              Certificate.UnregCert(credential, Some(deposit))
            )
        do assert(decode(encode(certificate), v12).get == certificate)
    }

    // ==================== BLS keys ====================

    test("a pool registration with a BLS key round-trips at 12 with the same bytes, not at 11") {
        val withKey = pool.copy(blsKey = Some(blsKey))
        val hex = encode(withKey)
        assert(hex.startsWith("8b03581c"), "11 elements")
        assert(hex.contains(s"5820${"33" * 32}$blsKeyHex"))
        assert(decode(hex, v12).get == withKey)
        assertRejected(decode(hex, v11), "BLS key only from protocol version 12")
    }

    test("a pool registration without a BLS key keeps its 10 elements at every version") {
        val hex = encode(pool)
        assert(hex.startsWith("8a03"))
        for pv <- Seq(v11, v12) do assert(decode(hex, pv).get == pool)
    }

    test("a pool registration with null for its BLS key decodes at 12 without a key") {
        val withKey = encode(pool.copy(blsKey = Some(blsKey)))
        val withNull = withKey.replace(blsKeyHex, "f6")
        val decoded = decode(withNull, v12).get
        assert(decoded == pool)
        assert(encode(decoded) == encode(pool), "an absent key is written as no element")
        assertRejected(decode(withNull, v11), "BLS key only from protocol version 12")
    }

    test("a BLS key of the wrong size fails") {
        val withKey = encode(pool.copy(blsKey = Some(blsKey)))
        val shortKey = s"8258bf${"01" * 191}5860${"02" * 96}"
        val shortProof = s"8258c0${"01" * 192}585f${"02" * 95}"
        assertRejected(
          decode(withKey.replace(blsKeyHex, shortKey), v12),
          "A BLS public key has 192 bytes, got 191"
        )
        assertRejected(
          decode(withKey.replace(blsKeyHex, shortProof), v12),
          "A BLS proof of possession has 96 bytes, got 95"
        )
        assertThrows[IllegalArgumentException](
          BlsKey(ByteString.fill(96, 1), ByteString.fill(48, 2))
        )
    }

    test("a pool registration's length counts its BLS key") {
        val withKey = encode(pool.copy(blsKey = Some(blsKey)))
        assertRejected(decode("8a" + withKey.drop(2), v12), "has 11 elements, got 10")
        val withNull = withKey.replace(blsKeyHex, "f6")
        assertRejected(decode("8a" + withNull.drop(2), v12), "has 11 elements, got 10")
    }

    // ==================== the array ====================

    test("a certificate's array holds exactly its elements, or has an indefinite length") {
        val delegation = s"02$credentialHex 581c${"55" * 28}".replace(" ", "")
        val expected = Certificate.StakeDelegation(credential, PoolKeyHash.fromHex("55" * 28))
        assert(decode(s"83$delegation", v11).get == expected)
        assert(decode(s"9f${delegation}ff", v11).get == expected)
        assertRejected(decode(s"84${delegation}00", v11), "has 3 elements, got 4")
        assertRejected(decode(s"9f${delegation}00ff", v11), "has more than 3 elements")
    }

    test("the deprecated decoder of a certificate reads at protocol version 9") {
        @nowarn("msg=deprecated") // the decoder kept for code compiled against 1.5
        val decoder: Decoder[Certificate] = Certificate.given_Decoder_Certificate
        def decodeDeprecated(hex: String) = Cbor.decode(hex.hexToBytes).to(using decoder).valueTry
        assert(decodeDeprecated(s"8200$credentialHex").get == Certificate.RegCert(credential, None))
        assertRejected(
          decodeDeprecated(encode(pool.copy(blsKey = Some(blsKey)))),
          "BLS key only from protocol version 12"
        )
    }
}
