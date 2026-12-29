package scalus.cardano.ledger

import io.bullet.borer.*
import io.bullet.borer.derivation.ArrayBasedCodecs.*
import scalus.serialization.cbor.Cbor as ScalusCbor
import scalus.uplc.builtin.{platform, ByteString}

import scala.annotation.targetName
import scala.collection.immutable.TreeMap

/** Represents a complete block in the Cardano blockchain
  *
  * Valid blocks must also satisfy the following constraints:
  *   1. The length of transaction_bodies and transaction_witness_sets must be the same 2. Every
  *      transaction_index must be strictly smaller than the length of transaction_bodies
  */
case class Block(
    /** Block header */
    header: BlockHeader,

    /** Transaction bodies in this block */
    transactionBodies: IndexedSeq[KeepRaw[TransactionBody]],

    /** Transaction witness sets for each transaction */
    transactionWitnessSets: IndexedSeq[KeepRaw[TransactionWitnessSet]],

    /** Auxiliary data associated with transactions by index */
    auxiliaryDataSet: Map[Int, KeepRaw[AuxiliaryData]],

    /** List of invalid transaction indices */
    invalidTransactions: IndexedSeq[Int]
):
    require(
      transactionBodies.size == transactionWitnessSets.size,
      s"Number of transaction bodies (${transactionBodies.size}) must match number of witness sets (${transactionWitnessSets.size})"
    )

    require(
      auxiliaryDataSet.keys.forall(idx => idx >= 0 && idx < transactionBodies.size),
      "Transaction index in auxiliary data set must be valid"
    )

    require(
      invalidTransactions.forall(idx => idx >= 0 && idx < transactionBodies.size),
      "Invalid transaction index must be valid"
    )

    /** Get the block number */
    def blockNumber: Long = header.blockNumber

    /** Get the slot number */
    def slot: Long = header.slot

    /** The block hash, see [[BlockHeader.hash]]. The body hash is a different value, in the header.
      */
    def hash: BlockHash = header.hash

    /** Get the number of transactions in the block */
    def txCount: Int = transactionBodies.size

    /** Get the number of invalid transactions */
    def invalidTxCount: Int = invalidTransactions.size

    /** Get the number of valid transactions */
    def validTxCount: Int = txCount - invalidTxCount

    /** Check if the block is empty (has no transactions) */
    def isEmpty: Boolean = transactionBodies.isEmpty

    /** Reconstruct complete transactions from bodies, witness sets, and auxiliary data */
    def transactions(using OriginalCborByteArray): Seq[Transaction] =
        transactionBodies.zipWithIndex.map { case (body, idx) =>
            val witnessSetRaw = transactionWitnessSets(idx)
            val auxData = auxiliaryDataSet.get(idx)
            val isValid = !invalidTransactions.contains(idx)

            Transaction(body, witnessSetRaw, isValid, auxData)
        }

object Block:

    /** The block body hash of the Alonzo and later eras: the hash of the four segment hashes.
      *
      * Each segment is hashed as the block encodes it: the tx bodies, the witness sets, the
      * auxiliary data map with tx indices in ascending order, and the invalid tx indices.
      */
    def bodyHash(
        transactionBodies: IndexedSeq[KeepRaw[TransactionBody]],
        transactionWitnessSets: IndexedSeq[KeepRaw[TransactionWitnessSet]],
        auxiliaryDataSet: Map[Int, KeepRaw[AuxiliaryData]],
        invalidTransactions: IndexedSeq[Int]
    ): BlockHash = {
        def segment[A: Encoder](a: A): Array[Byte] =
            platform.blake2b_256(ScalusCbor.encodeToByteString(a)).bytes
        val segments = segment(transactionBodies) ++ segment(transactionWitnessSets) ++
            segment(TreeMap.from(auxiliaryDataSet)) ++ segment(invalidTransactions)
        BlockHash.fromByteString(platform.blake2b_256(ByteString.unsafeFromArray(segments)))
    }

    /** CBOR encoder for Block */
    given Encoder[Block] = Encoder.derived

    /** CBOR decoder for Block. Its transactions decode at the given protocol version, which is the
      * lowest version of the block's era, as the node decodes a block (`eraDecoder` in
      * Core/Era.hs). The version in the header does not tell the era: it may run one major version
      * ahead of the ledger's (`HeaderProtVerTooHigh` in Conway/Rules/Bbody.hs). [[BlockFile]] takes
      * the version from its era tag.
      */
    given decoder(using OriginalCborByteArray, ProtocolVersion): Decoder[Block] =
        r =>
            val unbounded = r.readArrayOpen(5)
            val block = Block(
              LedgerStrings.definite(r)(r.read[BlockHeader]()),
              r.read[IndexedSeq[KeepRaw[TransactionBody]]](),
              r.read[IndexedSeq[KeepRaw[TransactionWitnessSet]]](),
              LedgerMap.read[Int, KeepRaw[AuxiliaryData]](r),
              r.read[IndexedSeq[Int]]()
            )
            r.readArrayClose(unbounded, block)

    /** The given decoder of Scalus 1.5, kept under its name for compiled code. It decodes the
      * transactions at the protocol version in the header, which may be one major version ahead of
      * the block's era.
      */
    @deprecated(
      "use Block.decoder with the protocol version of the block's era, or BlockFile",
      "1.5.0"
    )
    @targetName("decoder")
    def decoderAtHeaderVersion(using OriginalCborByteArray): Decoder[Block] =
        r =>
            val unbounded = r.readArrayOpen(5)
            val blockHeader = r.read[BlockHeader]()
            given ProtocolVersion = blockHeader.headerBody.protocolVersion
            val block = Block(
              blockHeader,
              r.read[IndexedSeq[KeepRaw[TransactionBody]]](),
              r.read[IndexedSeq[KeepRaw[TransactionWitnessSet]]](),
              LedgerMap.read[Int, KeepRaw[AuxiliaryData]](r),
              r.read[IndexedSeq[Int]]()
            )
            r.readArrayClose(unbounded, block)

/** A block as the node stores it, `[era, block]`, with the era tag of `encodeDiskHfcBlock` in
  * ouroboros-consensus (Cardano/Node.hs): 2 for Shelley to 8 for Dijkstra.
  */
case class BlockFile(era: Int, block: Block)
object BlockFile:
    /** CBOR encoder for BlockFile */
    given Encoder[BlockFile] = Encoder.derived

    /** CBOR decoder for BlockFile. The block decodes at the lowest protocol version of its era
      * (`ProtVerLow` in Definition/Era.hs), as the node decodes it. A Byron block or an unknown era
      * tag fails.
      */
    given decoder(using OriginalCborByteArray): Decoder[BlockFile] = Decoder { r =>
        val unbounded = r.readArrayOpen(2)
        val era = r.readInt()
        given ProtocolVersion = protocolVersionOf(era) match
            case Some(version) => version
            case None if era == 0 || era == 1 =>
                r.validationFailure(s"Era tag $era is a Byron block, which does not decode")
            case None => r.validationFailure(s"Unknown era tag $era")
        r.readArrayClose(unbounded, BlockFile(era, r.read[Block]()))
    }

    /** The lowest protocol version of the era of a block file's era tag, at which the node decodes
      * the block's transactions.
      */
    private[ledger] def protocolVersionOf(era: Int): Option[ProtocolVersion] = era match
        case 2 => Some(ProtocolVersion.shelleyPV)
        case 3 => Some(ProtocolVersion.allegraPV)
        case 4 => Some(ProtocolVersion.maryPV)
        case 5 => Some(ProtocolVersion.alonzoPV)
        case 6 => Some(ProtocolVersion.vasilPV)
        case 7 => Some(ProtocolVersion.conwayPV)
        case 8 => Some(ProtocolVersion.dijkstraPV)
        case _ => None

    def fromCborArray(bytes: Array[Byte]): BlockFile =
        given OriginalCborByteArray = OriginalCborByteArray(bytes)
        scalus.serialization.cbor.Cbor.decode[BlockFile](bytes)
