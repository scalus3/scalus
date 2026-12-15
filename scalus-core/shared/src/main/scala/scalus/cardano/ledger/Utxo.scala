package scalus.cardano.ledger

import io.bullet.borer.{Decoder, Encoder}

import scala.annotation.targetName

/** Type alias for a map of unspent transaction outputs */
type Utxos = Map[TransactionInput, TransactionOutput]

object Utxos:
    def empty: Utxos = Map.empty
    @scala.annotation.varargs
    def apply(utxos: Utxo*): Utxos = Map(utxos.map(_.toTuple)*)

    extension (utxos: Utxos) {
        def utxos: Seq[Utxo] = utxos.map(Utxo.apply).toSeq
    }

    /** Reads a UTxO set as the ledger encodes it: a CBOR map from input to output, each output read
      * as at `protocolVersion` (see [[TransactionOutput.decoder]]).
      */
    def mapDecoder(protocolVersion: ProtocolVersion): Decoder[Utxos] = {
        given ProtocolVersion = protocolVersion
        summon[Decoder[Map[TransactionInput, TransactionOutput]]]
    }

    /** Reads a UTxO set as a CBOR array of `[input, output]` pairs, each a CIP-30
      * `transaction_unspent_output` whose output reads as at `protocolVersion`. A later pair with
      * the same input replaces an earlier one.
      */
    def pairsDecoder(protocolVersion: ProtocolVersion): Decoder[Utxos] = {
        given ProtocolVersion = protocolVersion
        summon[Decoder[Vector[Utxo]]].map(_.iterator.map(_.toTuple).toMap)
    }

    /** Reads a UTxO set in either form: a CBOR map as [[mapDecoder]], an array as [[pairsDecoder]].
      */
    def mapOrPairsDecoder(protocolVersion: ProtocolVersion): Decoder[Utxos] = {
        val map = mapDecoder(protocolVersion)
        val pairs = pairsDecoder(protocolVersion)
        Decoder { r =>
            if r.hasMapHeader || r.hasMapStart then map.read(r) else pairs.read(r)
        }
    }

    /** [[mapDecoder]] of Scalus 1.5, kept for compiled code. It reads at protocol version 9. */
    @deprecated("use mapDecoder(protocolVersion)", "1.5.0")
    @targetName("mapDecoder")
    def mapDecoderAtConway: Decoder[Utxos] = mapDecoder(ProtocolVersion.conwayPV)

    /** [[pairsDecoder]] of Scalus 1.5, kept for compiled code. It reads at protocol version 9. */
    @deprecated("use pairsDecoder(protocolVersion)", "1.5.0")
    @targetName("pairsDecoder")
    def pairsDecoderAtConway: Decoder[Utxos] = pairsDecoder(ProtocolVersion.conwayPV)

    /** [[mapOrPairsDecoder]] of Scalus 1.5, kept for compiled code. It reads at protocol version 9.
      */
    @deprecated("use mapOrPairsDecoder(protocolVersion)", "1.5.0")
    @targetName("mapOrPairsDecoder")
    def mapOrPairsDecoderAtConway: Decoder[Utxos] = mapOrPairsDecoder(ProtocolVersion.conwayPV)

/** Unspent Transaction Output
  *
  * @note
  *   It's common to use UTXO as a resolved transaction input-output pair, regardless whether it's
  *   spent or unspent. We use [[Utxo]] in both cases for simplicity.
  */
case class Utxo(input: TransactionInput, output: TransactionOutput) {
    def toTuple: (TransactionInput, TransactionOutput) = (input, output)
}

object Utxo {
    def apply(utxo: (TransactionInput, TransactionOutput)): Utxo =
        Utxo(utxo._1, utxo._2)

    /** `[input, output]`, CIP-30's `transaction_unspent_output`. */
    given Encoder[Utxo] =
        summon[Encoder[(TransactionInput, TransactionOutput)]].contramap(_.toTuple)

    /** `[input, output]`, CIP-30's `transaction_unspent_output`, whose output reads as at the
      * protocol version (see [[TransactionOutput.decoder]]).
      */
    given decoder(using ProtocolVersion): Decoder[Utxo] =
        summon[Decoder[(TransactionInput, TransactionOutput)]].map(Utxo(_))

    /** The given decoder of Scalus 1.5, kept under its name for compiled code. It reads at protocol
      * version 9.
      */
    @deprecated("use Utxo.decoder, which takes the protocol version", "1.5.0")
    def given_Decoder_Utxo: Decoder[Utxo] = decoder(using ProtocolVersion.conwayPV)
}
