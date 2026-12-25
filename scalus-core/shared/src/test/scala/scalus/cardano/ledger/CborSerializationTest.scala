package scalus.cardano.ledger

import io.bullet.borer.{Decoder, Encoder}
import org.scalacheck.Arbitrary
import org.scalacheck.Arbitrary.arbitrary
import org.scalatest.funsuite.AnyFunSuite
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

import scalus.serialization.cbor.Cbor
import scalus.uplc.builtin.Data

class CborSerializationTest extends AnyFunSuite, ScalaCheckPropertyChecks, ArbitraryInstances {
    test(s"Hash should serialize and deserialize correctly"):
        testSerializationRoundTrip[DataHash]

    test(s"Hash28 should serialize and deserialize correctly"):
        testSerializationRoundTrip[Hash28]

    test(s"Hash32 should serialize and deserialize correctly"):
        testSerializationRoundTrip[Hash32]

    test(s"Coin should serialize and deserialize correctly"):
        testSerializationRoundTrip[Coin]

    test(s"Coin decoding should reject negative values"):
        // CBOR -1000000 (major type 1); Conway CDDL requires coin = uint
        val negative = io.bullet.borer.Cbor.encode(-1000000L).toByteArray
        assertThrows[io.bullet.borer.Borer.Error[?]](Cbor.decode[Coin](negative))

    test(s"ScriptHash should serialize and deserialize correctly"):
        testSerializationRoundTrip[ScriptHash]

    test(s"PolicyHash should serialize and deserialize correctly"):
        testSerializationRoundTrip[PolicyHash]

    test(s"PolicyId should serialize and deserialize correctly"):
        testSerializationRoundTrip[PolicyId]

    test(s"AssetName should serialize and deserialize correctly"):
        testSerializationRoundTrip[AssetName]

    test(s"MultiAsset should serialize and deserialize correctly"):
        testSerializationRoundTrip[MultiAsset]

    test(s"Language should serialize and deserialize correctly"):
        testSerializationRoundTrip[Language]

    test(s"AddressBytes should serialize and deserialize correctly"):
        testSerializationRoundTrip[AddressBytes]

    test(s"Slot should serialize and deserialize correctly"):
        testSerializationRoundTrip[Slot]

    test(s"AuxiliaryDataHash should serialize and deserialize correctly"):
        testSerializationRoundTrip[AuxiliaryDataHash]

    test(s"ScriptDataHash should serialize and deserialize correctly"):
        testSerializationRoundTrip[ScriptDataHash]

    test(s"NonNegativeInterval should serialize and deserialize correctly"):
        testSerializationRoundTrip[NonNegativeInterval]

    test(s"ExUnits should serialize and deserialize correctly"):
        testSerializationRoundTrip[ExUnits]

    test(s"ExUnitPrices should serialize and deserialize correctly"):
        testSerializationRoundTrip[ExUnitPrices]

    test(s"CostModels should serialize and deserialize correctly"):
        testSerializationRoundTrip[CostModels]

    test(s"Anchor should serialize and deserialize correctly"):
        testSerializationRoundTrip[Anchor]

    test(s"Constitution should serialize and deserialize correctly"):
        testSerializationRoundTrip[Constitution]

    test(s"AddrKeyHash should serialize and deserialize correctly"):
        testSerializationRoundTrip[AddrKeyHash]

    test(s"Credential should serialize and deserialize correctly"):
        testSerializationRoundTrip[Credential]

    test(s"Value should serialize and deserialize correctly"):
        testSerializationRoundTrip[Value]

    test(s"DRep should serialize and deserialize correctly"):
        testSerializationRoundTrip[DRep]

    test(s"GovActionId should serialize and deserialize correctly"):
        testSerializationRoundTrip[GovActionId]

    test(s"OperationalCert should serialize and deserialize correctly"):
        testSerializationRoundTrip[OperationalCert]

    test(s"PoolMetadata should serialize and deserialize correctly"):
        testSerializationRoundTrip[PoolMetadata]

    test(s"DatumOption should serialize and deserialize correctly"):
        testSerializationRoundTrip[DatumOption]

    test(s"Timelock should serialize and deserialize correctly"):
        testSerializationRoundTrip[Timelock]

    test(s"Script should serialize and deserialize correctly"):
        testSerializationRoundTrip[Script]

    test(s"ScriptRef should serialize and deserialize correctly"):
        testSerializationRoundTrip[ScriptRef]

    test(s"TransactionInput should serialize and deserialize correctly"):
        testSerializationRoundTrip[TransactionInput]

    test(s"TransactionOutput should serialize and deserialize correctly"):
        testSerializationRoundTrip[TransactionOutput]

    test(s"ProtocolVersion should serialize and deserialize correctly"):
        testSerializationRoundTrip[ProtocolVersion]

    test(s"RewardAccount should serialize and deserialize correctly"):
        testSerializationRoundTrip[RewardAccount]

    test(s"VrfCert should serialize and deserialize correctly"):
        testSerializationRoundTrip[VrfCert]

    test(s"BlockHeaderBody should serialize and deserialize correctly"):
        testSerializationRoundTrip[BlockHeaderBody]

    test(s"BlockHeader should serialize and deserialize correctly"):
        testSerializationRoundTrip[BlockHeader]

    test(s"Word64 should serialize and deserialize correctly"):
        testSerializationRoundTrip[Word64]

    test(s"Metadatum should serialize and deserialize correctly"):
        testSerializationRoundTrip[Metadatum]

    test(s"AuxiliaryData should serialize and deserialize correctly"):
        testSerializationRoundTrip[AuxiliaryData]

    test("AuxiliaryData with V4 scripts should serialize and deserialize at protocol version 12"):
        given ProtocolVersion = ProtocolVersion.dijkstraPV
        given Arbitrary[AuxiliaryData] = Arbitrary(genDijkstraAuxiliaryData)
        testSerializationRoundTrip[AuxiliaryData]

    test(s"VKeyWitness should serialize and deserialize correctly"):
        testSerializationRoundTrip[VKeyWitness]

    test(s"BootstrapWitness should serialize and deserialize correctly"):
        testSerializationRoundTrip[BootstrapWitness]

    test(s"RedeemerTag should serialize and deserialize correctly"):
        testSerializationRoundTrip[RedeemerTag]

    test(s"Redeemer should serialize and deserialize correctly"):
        testSerializationRoundTrip[Redeemer]

    test(s"Redeemers should serialize and deserialize correctly"):
        testSerializationRoundTrip[Redeemers]

    test(s"TransactionWitnessSet should serialize and deserialize correctly"):
        testSerializationRoundTrip[TransactionWitnessSet]

    test(
      "TransactionWitnessSet with V4 scripts should serialize and deserialize at protocol version 12"
    ):
        given ProtocolVersion = ProtocolVersion.dijkstraPV
        given Arbitrary[TransactionWitnessSet] = Arbitrary(genDijkstraWitnessSet)
        testSerializationRoundTrip[TransactionWitnessSet]
//        val a = Arbitrary.arbitrary[TransactionWitnessSet].sample.get
//        val a = TransactionWitnessSet(
//          plutusData = KeepRaw(TaggedSet(Set(Data.I(42), Data.I(43)))),
//          plutusV2Scripts = Set(
//            PlutusV2Script(hex"1234567890abcdef1234567890abcdef1234567890abcdef1234567890abcdef")
//          ),
//        )

    //        val a = TransactionWitnessSet(plutusData = KeepRaw(Set(Data.I(42), Data.I(42))))
//        println(s"asdf: ${a.plutusData.raw.toHex}")
//        val encoded = Cbor.encode(a).toByteArray
//        given OriginalCborByteArray = OriginalCborByteArray(encoded)
//        val decoded = Cbor.decode(encoded).to[TransactionWitnessSet].value
//        println(s"Encoded: ${encoded.toHex}")
//        println(s"Decoded: ${decoded.plutusData.raw.toHex}")
//        assert(a == decoded)

    test(s"UnitInterval should serialize and deserialize correctly"):
        testSerializationRoundTrip[UnitInterval]

    test(s"PoolVotingThresholds should serialize and deserialize correctly"):
        testSerializationRoundTrip[PoolVotingThresholds]

    test(s"DRepVotingThresholds should serialize and deserialize correctly"):
        testSerializationRoundTrip[DRepVotingThresholds]

    test(s"ProtocolParamUpdate should serialize and deserialize correctly"):
        testSerializationRoundTrip[ProtocolParamUpdate]

    test(s"Vote should serialize and deserialize correctly"):
        testSerializationRoundTrip[Vote]

    test(s"Voter should serialize and deserialize correctly"):
        testSerializationRoundTrip[Voter]

    test(s"VotingProcedure should serialize and deserialize correctly"):
        testSerializationRoundTrip[VotingProcedure]

    test(s"VotingProcedures should serialize and deserialize correctly"):
        testSerializationRoundTrip[VotingProcedures]

    test(s"GovAction should serialize and deserialize correctly"):
        testSerializationRoundTrip[GovAction]

    test(s"ProposalProcedure should serialize and deserialize correctly"):
        testSerializationRoundTrip[ProposalProcedure]

    test(s"Relay should serialize and deserialize correctly"):
        testSerializationRoundTrip[Relay]

    test(s"Certificate should serialize and deserialize correctly"):
        testSerializationRoundTrip[Certificate]

    test(s"Withdrawals should serialize and deserialize correctly"):
        testSerializationRoundTrip[Withdrawals]

    test(s"TransactionBody should serialize and deserialize correctly"):
        testSerializationRoundTrip[TransactionBody]

    test("TransactionBody rejects a zero or negative donation, which the ledger cannot encode"):
        forAll: (body: TransactionBody) =>
            for donation <- Seq(Coin.zero, Coin(-1)) do
                assertThrows[IllegalArgumentException](body.copy(donation = Some(donation)))

    test(s"Block should serialize and deserialize correctly"):
        testSerializationRoundTrip[Block]

    test(s"BlockFile should serialize and deserialize correctly"):
        testSerializationRoundTrip[BlockFile]

    test("a block decodes at its era's protocol version, not at the one in its header"):
        val generated = arbitrary[Block].sample.get
        // A Conway block whose header runs one major version ahead, as Conway allows
        val ahead = generated.header.copy(headerBody =
            generated.header.headerBody.copy(protocolVersion = ProtocolVersion.dijkstraPV)
        )
        val redeemer = Redeemer(RedeemerTag.Spend, 0, Data.I(1), ExUnits(1, 1))
        val witnessSet =
            TransactionWitnessSet(redeemers =
                Some(KeepRaw[Redeemers](Redeemers.Array(IndexedSeq(redeemer))))
            )
        val block = generated.copy(
          header = ahead,
          // a body that decodes at 9 and at 12, so that only the redeemers differ
          transactionBodies = generated.transactionBodies
              .take(1)
              .map(body => KeepRaw(transactionBodyAt(ProtocolVersion.dijkstraPV)(body.value))),
          transactionWitnessSets = IndexedSeq(KeepRaw(witnessSet)),
          auxiliaryDataSet = Map.empty,
          invalidTransactions = IndexedSeq.empty
        )
        def bytes(era: Int) = Cbor.encode(BlockFile(era, block))
        val conway = BlockFile.fromCborArray(bytes(7))
        assert(conway.block.transactionWitnessSets.head.value.redeemers.get.value.toSeq.size == 1)
        // A Dijkstra block rejects the array form of redeemers
        val dijkstra = scala.util.Try(BlockFile.fromCborArray(bytes(8)))
        assert(dijkstra.failed.get.getMessage.contains("List encoding of redeemers"))
        for era <- Seq(1, 9) do
            assert(scala.util.Try(BlockFile.fromCborArray(bytes(era))).isFailure)

    test("a repeated transaction index in a block's auxiliary data fails from version 9"):
        val block = arbitrary[Block].sample.get.copy(
          transactionBodies = IndexedSeq(
            KeepRaw(TransactionBody(TaggedSortedSet.empty, IndexedSeq.empty, Coin.zero))
          ),
          transactionWitnessSets = IndexedSeq(KeepRaw(TransactionWitnessSet())),
          auxiliaryDataSet = Map.empty,
          invalidTransactions = IndexedSeq.empty
        )
        def decode(era: Int) =
            val bytes = Cbor.encode(BlockFile(era, block))
            // the block ends with the auxiliary data, {}, and the invalid transactions, []
            assert(bytes.takeRight(2).toSeq == Seq(0xa0.toByte, 0x80.toByte))
            // {0: {}, 0: {}}
            val repeated = Array(0xa2, 0x00, 0xa0, 0x00, 0xa0, 0x80).map(_.toByte)
            scala.util.Try(BlockFile.fromCborArray(bytes.dropRight(2) ++ repeated))
        assert(decode(6).get.block.auxiliaryDataSet.size == 1)
        assert(decode(7).failed.get.getMessage.contains("Repeated map key 0"))

    test(s"Transaction should serialize and deserialize correctly"):
        testSerializationRoundTrip[Transaction]

    test("Transaction.toCborForFeeCalculation should produce 3-element array without isValid"):
        forAll: (tx: Transaction) =>
            val feeBytes = tx.toCborForFeeCalculation
            val fullBytes = tx.toCbor
            // Fee calculation encoding should start with 0x83 (3-element array header)
            assert(feeBytes(0) == 0x83.toByte, "Should encode as 3-element array (0x83)")
            // Fee calculation encoding should be 1 byte smaller (omits isValid field)
            assert(
              feeBytes.length == fullBytes.length - 1,
              s"Expected ${fullBytes.length - 1} bytes but got ${feeBytes.length}"
            )

    given ProtocolVersion = ProtocolVersion.conwayPV
    // Helper method to test serialization/deserialization for a given type
    private def testSerializationRoundTrip[A: Arbitrary: Encoder](using
        OriginalCborByteArray ?=> Decoder[A]
    ): Unit = {
        forAll: (a: A) =>
            val encoded = Cbor.encode(a)
            given OriginalCborByteArray = OriginalCborByteArray(encoded)
            val decoded = Cbor.decode[A](encoded)
            assert(a == decoded)
    }
}
