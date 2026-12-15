package scalus.cardano.ledger

import io.bullet.borer.{Cbor, Decoder, Encoder}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import scalus.cardano.address.{Network, ShelleyAddress, ShelleyDelegationPart, ShelleyPaymentPart}
import scalus.cardano.onchain.plutus.prelude.List as PList
import scalus.uplc.builtin.{platform, ByteString, Data}
import scalus.utils.Hex
import scalus.utils.Hex.hexToBytes

import scala.annotation.nowarn
import scala.util.Try

/** Native scripts, scripts, reference scripts and redeemer tags at protocol version 12 (Dijkstra):
  * `script_require_guard = (6, credential)` (`DijkstraNativeScriptRaw` in Dijkstra/Scripts.hs), the
  * `guarding` redeemer tag 6 (`DijkstraPlutusPurpose`), and a Plutus script of each language only
  * from the protocol version that introduced it (`AlonzoScript`).
  */
class DijkstraScriptsTest
    extends AnyFunSuite
    with ScalaCheckPropertyChecks
    with ArbitraryInstances {
    private val v6 = ProtocolVersion(6, 0)
    private val v7 = ProtocolVersion.vasilPV
    private val v8 = ProtocolVersion.valentinePV
    private val v9 = ProtocolVersion.conwayPV
    private val v11 = ProtocolVersion.vanRossemPV
    private val v12 = ProtocolVersion.dijkstraPV

    private def encode[A: Encoder](a: A): Array[Byte] = Cbor.encode(a).toByteArray

    private def decode[A](bytes: Array[Byte])(using Decoder[A]): Try[A] =
        Cbor.decode(bytes).to[A].valueTry

    private def decodeOutput(bytes: Array[Byte], pv: ProtocolVersion): Try[TransactionOutput] =
        decode(bytes)(using TransactionOutput.decoder(using pv))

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
    private val keyHash = AddrKeyHash.fromHex(hashHex)
    private val keyCredential = Credential.KeyHash(keyHash)
    private val scriptCredential = Credential.ScriptHash(ScriptHash.fromHex(hashHex))

    // [6, [0, h]] and [6, [1, h]]
    private val guardByKeyHex = s"8206 8200581c$hashHex".replace(" ", "")
    private val guardByScriptHex = s"8206 8201581c$hashHex".replace(" ", "")

    // The bytes of a Plutus script: decoding does not look inside them
    private val plutus = ByteString.fromHex("4e4d01000033222220051200120011")

    private val address = ShelleyAddress(
      Network.Testnet,
      ShelleyPaymentPart.Key(AddrKeyHash.fromHex("22" * 28)),
      ShelleyDelegationPart.Null
    )

    private def outputWith(script: Script): TransactionOutput =
        TransactionOutput.Babbage(address, Value.lovelace(2_000_000), None, Some(ScriptRef(script)))

    // ==================== native scripts ====================

    test("RequireGuard of a key hash and of a script hash round-trips at 12 with the same bytes") {
        for (hex, credential) <- Seq(
              guardByKeyHex -> keyCredential,
              guardByScriptHex -> scriptCredential
            )
        do
            val decoded = Timelock.fromCbor(hex.hexToBytes, v12)
            assert(decoded == Timelock.RequireGuard(credential))
            assert(Hex.bytesToHex(decoded.toCbor) == hex)
    }

    test("RequireGuard fails below protocol version 12, nested or not") {
        val nested = s"8201 81$guardByKeyHex".replace(" ", "") // [1, [[6, [0, h]]]]
        for hex <- Seq(guardByKeyHex, nested) do
            assert(Try(Timelock.fromCbor(hex.hexToBytes, v12)).isSuccess)
            for pv <- Seq(v9, v11) do
                assertRejected(
                  Try(Timelock.fromCbor(hex.hexToBytes, pv)),
                  "Invalid Timelock tag: 6"
                )
    }

    test("RequireGuard reads from an indefinite array; a definite array of 3 fails") {
        val indefinite = s"9f06 8200581c$hashHex ff".replace(" ", "")
        assert(
          Timelock.fromCbor(indefinite.hexToBytes, v12) == Timelock.RequireGuard(keyCredential)
        )
        val three = s"8306 8200581c$hashHex 00".replace(" ", "")
        assertRejected(Try(Timelock.fromCbor(three.hexToBytes, v12)), "expected 2")
    }

    test("the hash of a RequireGuard native script is over its bytes, built or decoded") {
        val bytes = guardByKeyHex.hexToBytes
        val built = Script.Native(Timelock.RequireGuard(keyCredential))
        val decoded = Script.Native.fromCbor(bytes, v12)
        val expected = platform.blake2b_224(ByteString.unsafeFromArray(0.toByte +: bytes))
        assert(built.scriptHash.toHex == expected.toHex)
        assert(decoded.scriptHash == built.scriptHash)
    }

    test("RequireGuard does not hold in a transaction without guards") {
        val script = Timelock.AnyOf(IndexedSeq(Timelock.RequireGuard(keyCredential)))
        assert(!script.evaluate(Set(keyHash), ValidityInterval(None, None)))
    }

    test("native scripts that may hold RequireGuard round-trip at 12") {
        forAll(TimelockGen.genDijkstraTimelock) { (timelock: Timelock) =>
            assert(Timelock.fromCbor(timelock.toCbor, v12) == timelock)
        }
    }

    test("the deprecated decoders of a native script read at protocol version 9") {
        val bytes = guardByKeyHex.hexToBytes
        @nowarn("msg=deprecated") // the decoders kept for code compiled against 1.5
        val results = Seq(
          decode(bytes)(using Timelock.given_Decoder_Timelock),
          Try(Timelock.fromCbor(bytes)),
          Try(Script.Native.fromCbor(bytes))
        )
        results.foreach(assertRejected(_, "Invalid Timelock tag: 6"))
    }

    // ==================== scripts ====================

    test("a Plutus script decodes from the protocol version that introduced its language") {
        val cases = Seq(
          (Script.PlutusV1(plutus), v6, v6),
          (Script.PlutusV2(plutus), v6, v7),
          (Script.PlutusV3(plutus), v8, v9),
          (Script.PlutusV4(plutus), v11, v12)
        )
        for (script, before, from) <- cases do
            val bytes = encode[Script](script)
            assert(Script.fromCbor(bytes, from) == script)
            assert(Script.fromCbor(bytes, v12) == script)
            if before != from then
                assertRejected(
                  Try(Script.fromCbor(bytes, before)),
                  s"${script.asInstanceOf[PlutusScript].language} is not supported until " +
                      s"protocol version ${from.major}"
                )
    }

    test("scripts of protocol version 12 round-trip at 12, in an output too") {
        forAll(genDijkstraScript) { (script: Script) =>
            val bytes = encode(script)
            assert(Script.fromCbor(bytes, v12) == script)
            val output = encode(outputWith(script))
            assert(encode(decodeOutput(output, v12).get).sameElements(output))
        }
    }

    test("a native script with RequireGuard as a script decodes at 12 and fails at 11") {
        val bytes = s"8200 $guardByKeyHex".replace(" ", "").hexToBytes // [0, [6, [0, h]]]
        val script = Script.fromCbor(bytes, v12)
        assert(script == Script.Native.fromCbor(guardByKeyHex.hexToBytes, v12))
        assert(encode(script).sameElements(bytes))
        assertRejected(Try(Script.fromCbor(bytes, v11)), "Invalid Timelock tag: 6")
    }

    test("a script reads from an indefinite array; an array of 3 and an unknown tag fail") {
        val plutusHex = Hex.bytesToHex(encode(plutus))
        assert(Script.fromCbor(s"9f04${plutusHex}ff".hexToBytes, v12) == Script.PlutusV4(plutus))
        assertRejected(Try(Script.fromCbor(s"8304${plutusHex}00".hexToBytes, v12)), "Array")
        assertRejected(
          Try(Script.fromCbor(s"8205$plutusHex".hexToBytes, v12)),
          "Invalid script tag: 5"
        )
    }

    // ==================== outputs ====================

    test("an output with a V4 or a RequireGuard reference script decodes at 12, not at 11") {
        val guard = Script.Native(Timelock.RequireGuard(scriptCredential))
        for script <- Seq(Script.PlutusV4(plutus), guard) do
            val output = outputWith(script)
            val bytes = encode(output)
            assert(decodeOutput(bytes, v12).get == output)
            assert(encode(decodeOutput(bytes, v12).get).sameElements(bytes))
            assert(decodeOutput(bytes, v11).isFailure)
            @nowarn("msg=deprecated") // the decoders kept for code compiled against 1.5
            val deprecated = Seq(
              decode(bytes)(using TransactionOutput.given_Decoder_TransactionOutput),
              decode(bytes)(using Utxo.given_Decoder_Utxo).map(_.output)
            )
            deprecated.foreach(result => assert(result.isFailure, result))
    }

    test("an output with a V3 reference script still decodes at 9 and in the deprecated decoder") {
        val output = outputWith(Script.PlutusV3(plutus))
        val bytes = encode(output)
        assert(decodeOutput(bytes, v9).get == output)
        @nowarn("msg=deprecated") // the decoder kept for code compiled against 1.5
        val deprecated = decode(bytes)(using TransactionOutput.given_Decoder_TransactionOutput)
        assert(deprecated.get == output)
    }

    test("a UTxO set reads its outputs at the protocol version it is given") {
        val input = TransactionInput(TransactionHash.fromHex("33" * 32), 0)
        val utxos: Utxos = Map(input -> outputWith(Script.PlutusV4(plutus)))
        val map = encode(utxos)
        val pairs = encode(Vector(Utxo(input, utxos(input))))
        for bytes <- Seq(map, pairs) do
            assert(decode(bytes)(using Utxos.mapOrPairsDecoder(v12)).get == utxos)
            assert(decode(bytes)(using Utxos.mapOrPairsDecoder(v11)).isFailure)
        assert(decode(map)(using Utxos.mapDecoder(v12)).get == utxos)
        assert(decode(pairs)(using Utxos.pairsDecoder(v12)).get == utxos)
    }

    // ==================== redeemer tags ====================

    // [6, 3] => [data, [5000, 5000]], the redeemer of the Dijkstra example transaction of
    // cardano-ledger (Examples.hs): the guard at index 3
    private val guardingData = Data.Constr(
      1,
      PList(
        Data.List(PList(Data.I(1))),
        Data.Map(PList((Data.I(2), Data.B(ByteString.fromString("2")))))
      )
    )
    private val guarding = Redeemers.Map(
      Map((RedeemerTag.Guarding, 3) -> (guardingData, ExUnits(5000, 5000)))
    )

    test("Guarding is redeemer tag 6") {
        assert(RedeemerTag.Guarding.ordinal == 6)
        assert(Hex.bytesToHex(encode[RedeemerTag](RedeemerTag.Guarding)) == "06")
        assert(
          decode("06".hexToBytes)(using RedeemerTag.decoder(using v12)).get == RedeemerTag.Guarding
        )
        for pv <- Seq(v9, v11) do
            assertRejected(
              decode("06".hexToBytes)(using RedeemerTag.decoder(using pv)),
              "Invalid RedeemerTag value: 6"
            )
        assertRejected(
          decode("07".hexToBytes)(using RedeemerTag.decoder(using v12)),
          "Invalid RedeemerTag value: 7"
        )
    }

    test("a Guarding redeemer in the map form decodes at 12 with the same bytes, not at 11") {
        val bytes = encode[Redeemers](guarding)
        val decoded = decode(bytes)(using Redeemers.decoder(using v12)).get
        assert(decoded.toMap == guarding.toMap)
        assert(encode(decoded).sameElements(bytes))
        assertRejected(
          decode(bytes)(using Redeemers.decoder(using v11)),
          "Invalid RedeemerTag value: 6"
        )
    }

    test("a Guarding redeemer of its own, an element of the array form, fails") {
        val redeemer = Redeemer(RedeemerTag.Guarding, 3, guardingData, ExUnits(5000, 5000))
        val bytes = encode(redeemer)
        assertRejected(decode[Redeemer](bytes), "Invalid RedeemerTag value: 6")
        val array = encode[Redeemers](Redeemers.Array(IndexedSeq(redeemer)))
        assertRejected(
          decode(array)(using Redeemers.decoder(using v11)),
          "Invalid RedeemerTag value: 6"
        )
    }

    test("the deprecated decoder of a redeemer tag reads at protocol version 9") {
        @nowarn("msg=deprecated") // the decoder kept for code compiled against 1.5
        val decoder = RedeemerTag.given_Decoder_RedeemerTag
        assert(decode("05".hexToBytes)(using decoder).get == RedeemerTag.Proposing)
        assertRejected(decode("06".hexToBytes)(using decoder), "Invalid RedeemerTag value: 6")
    }

    // ==================== witness set ====================

    test("a witness set with a RequireGuard native script decodes at 12 with the same bytes") {
        val native = Script.Native.fromCbor(guardByKeyHex.hexToBytes, v12)
        val witnessSet = TransactionWitnessSet(Seq(native), None, Set.empty, Seq.empty)
        val bytes = encode(witnessSet)
        def decodeAt(pv: ProtocolVersion) = {
            given OriginalCborByteArray = OriginalCborByteArray(bytes)
            given ProtocolVersion = pv
            decode[TransactionWitnessSet](bytes)
        }
        val decoded = decodeAt(v12).get
        assert(decoded.scriptsByHash == Map(native.scriptHash -> native))
        assert(encode(decoded).sameElements(bytes))
        assertRejected(decodeAt(v11), "Invalid Timelock tag: 6")
    }

    test("auxiliary data with a RequireGuard native script decodes at 12, not at 11") {
        val auxiliaryData = AuxiliaryData.AlonzoFormat(
          nativeScripts = IndexedSeq(Timelock.RequireGuard(scriptCredential))
        )
        val bytes = encode[AuxiliaryData](auxiliaryData)
        val decoded = decode(bytes)(using AuxiliaryData.decoder(using v12)).get
        assert(decoded == auxiliaryData)
        assertRejected(
          decode(bytes)(using AuxiliaryData.decoder(using v11)),
          "Invalid Timelock tag: 6"
        )
    }

    // ==================== transaction ====================

    test("a transaction with the content of protocol version 12 decodes at 12 only") {
        val input = TransactionInput(TransactionHash.fromHex("33" * 32), 0)
        val body = TransactionBody(
          TaggedSortedSet(input),
          IndexedSeq(Sized(outputWith(Script.PlutusV4(plutus)))),
          Coin(200_000)
        )
        val native = Script.Native.fromCbor(guardByKeyHex.hexToBytes, v12)
        val witnessSet = TransactionWitnessSet(Seq(native), Some(guarding), Set.empty, Seq.empty)
        val bytes = Transaction(body, witnessSet).toCbor
        val decoded = Transaction.fromCbor(bytes)(using v12)
        assert(decoded.toCbor.sameElements(bytes))
        assert(decoded.body.value.outputs.head.value == outputWith(Script.PlutusV4(plutus)))
        assert(decoded.witnessSet.redeemers.map(_.value.toMap) == Some(guarding.toMap))
        assert(decoded.witnessSet.scriptsByHash == Map(native.scriptHash -> native))
        assert(Try(Transaction.fromCbor(bytes)(using v11)).isFailure)
    }
}
