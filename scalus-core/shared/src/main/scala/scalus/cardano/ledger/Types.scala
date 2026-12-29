package scalus.cardano.ledger

import cats.kernel.CommutativeGroup
import io.bullet.borer.*
import io.bullet.borer.NullOptions.given
import io.bullet.borer.derivation.ArrayBasedCodecs.*
import monocle.*
import org.typelevel.paiges.Doc
import scalus.uplc.builtin.Builtins.*
import scalus.uplc.builtin.*
import scalus.cardano.address.Address
import scalus.cardano.ledger.internal.ProtocolParamsJson
import scalus.json.Json
import scalus.serialization.cbor.Cbor
import scalus.utils.Hex.toHex
import scalus.utils.{Pretty, Style}
import upickle.default.{readwriter, ReadWriter as UpickleReadWriter}

import java.util
import scala.annotation.targetName
import scala.collection.immutable.{SortedMap, TreeMap}
import scala.collection.mutable
import scala.compiletime.asMatchable

enum Era(val value: Int) extends Enumeration {
    case Babbage extends Era(6)
    case Conway extends Era(7)
}

/** Represents an amount of Cardano's native currency (ADA)
  *
  * On the wire a coin is unsigned (Conway CDDL `coin = uint`), and the CBOR decoder rejects
  * negative values. The constructor deliberately allows negative amounts: balancing and `Value`
  * arithmetic produce transient negative differences.
  *
  * Arithmetic throws `ArithmeticException` when the result does not fit in a `Long`, rather than
  * wrapping around: a wrapped sum would be a wrong amount.
  */
final case class Coin(value: Long) {

    /** Add another coin amount */
    @targetName("plus")
    infix def +(other: Coin): Coin = Coin(Math.addExact(value, other.value))

    /** Subtract another coin amount */
    @targetName("minus")
    infix def -(other: Coin): Coin = Coin(Math.subtractExact(value, other.value))

    @targetName("negate")
    def unary_- : Coin = Coin(Math.negateExact(value))

    def isZero: Boolean = value == 0L
    def nonZero: Boolean = value != 0L

    infix def >(other: Coin): Boolean = value > other.value
    infix def >=(other: Coin): Boolean = value >= other.value
    infix def <(other: Coin): Boolean = value < other.value
    infix def <=(other: Coin): Boolean = value <= other.value
}

object Coin {

    /** Zero coin value */
    val zero: Coin = Coin(0)

    /** Create lovelace amount from ADA amount, e.g.  ada(2) = 2_000_000 lovelace */
    def ada(amount: Long): Coin = Coin(Math.multiplyExact(amount, 1_000_000L))

    /** The coin for an exactly computed amount; throws `ArithmeticException` when it does not fit
      * in a `Long`.
      */
    private[ledger] def exact(amount: BigInt): Coin = {
        if amount.isValidLong then Coin(amount.toLong)
        else throw new ArithmeticException(s"Amount $amount does not fit in a Long")
    }

    given Codec[Coin] = Codec(
      Encoder((w, coin) => w.writeLong(coin.value)),
      Decoder { r =>
          val value = r.readLong()
          if value < 0 then r.validationFailure(s"Coin must be non-negative, got $value")
          Coin(value)
      }
    )

    given CommutativeGroup[Coin] with
        def combine(x: Coin, y: Coin): Coin = x + y
        def empty: Coin = Coin.zero
        def inverse(x: Coin): Coin = -x

    given ToData[Coin] = (coin: Coin) => iData(coin.value)
    given FromData[Coin] = (data: Data) => Coin(unIData(data).toLong)

    /** JSON ReadWriter for Coin that handles both string-encoded ("12345") and numeric (12345) JSON
      * values. Blockfrost encodes lovelace amounts as strings because they can exceed JS
      * Number.MAX_SAFE_INTEGER.
      */
    given UpickleReadWriter[Coin] = readwriter[ujson.Value].bimap[Coin](
      c => ujson.Str(c.value.toString),
      {
          case ujson.Str(s) => Coin(s.toLong)
          case ujson.Num(n) => Coin(n.toLong)
          case v => throw upickle.core.Abort(s"Expected string or number for Coin, got: $v")
      }
    )

    /** Pretty prints Coin as ADA with 6 decimal places */
    given Pretty[Coin] with
        def pretty(a: Coin, style: Style): Doc =
            Pretty.lit(Doc.text(Pretty.formatAda(a.value)), style)
}

/** Minting MultiAsset. Can't contain zeros, can't be empty */
opaque type Mint <: MultiAsset = MultiAsset
object Mint {
    def apply(ma: MultiAsset): Mint = {
        require(!ma.isEmpty, "Mint cannot be empty")
        require(
          ma.assets.forall { case (_, assets) => assets.forall { case (_, value) => value != 0 } },
          "Mint cannot contain zero values"
        )
        ma
    }

    given Encoder[Mint] = MultiAsset.given_Encoder_MultiAsset

    /** Decodes a mint as the ledger does at the protocol version (see [[MultiAsset.decoder]]), but
      * an empty one fails at every version: from Mary to Babbage a transaction body reads it as no
      * mint.
      */
    given decoder(using ProtocolVersion): Decoder[Mint] =
        Decoder(r => Mint(MultiAsset.read(r)))

    /** The given decoder of Scalus 1.5, kept under its name for compiled code. It reads at protocol
      * version 9.
      */
    @deprecated("use Mint.decoder, which takes the protocol version", "1.5.0")
    def given_Decoder_Mint: Decoder[Mint] = decoder(using ProtocolVersion.conwayPV)
}

case class MultiAsset private (assets: SortedMap[PolicyId, SortedMap[AssetName, Long]]) {
    def isEmpty: Boolean = assets.isEmpty
    def nonEmpty: Boolean = assets.nonEmpty

    def isPositive: Boolean = assets.values.forall(_.values.forall(_ > 0))
    def isNegative: Boolean = assets.values.forall(_.values.forall(_ < 0))

    /** Returns a MultiAsset containing only assets with negative quantities. Policies with no
      * negative tokens are dropped.
      */
    def negativeAssets: MultiAsset = {
        val filtered = SortedMap.from(
          assets.view.flatMap { case (policyId, tokens) =>
              val negTokens = tokens.view.filter(_._2 < 0).to(SortedMap)
              if negTokens.nonEmpty then Some(policyId -> negTokens) else None
          }
        )
        if filtered.isEmpty then MultiAsset.zero else new MultiAsset(filtered)
    }

    /** Returns a MultiAsset containing only assets with positive quantities. Policies with no
      * positive tokens are dropped.
      */
    def onlyPositive: MultiAsset = {
        val filtered = SortedMap.from(
          assets.view.flatMap { case (policyId, tokens) =>
              val posTokens = tokens.view.filter(_._2 > 0).to(SortedMap)
              if posTokens.nonEmpty then Some(policyId -> posTokens) else None
          }
        )
        if filtered.isEmpty then MultiAsset.zero else new MultiAsset(filtered)
    }

    /** Adds the amounts of each asset; throws `ArithmeticException` when a sum does not fit in a
      * `Long`.
      */
    @targetName("plus")
    infix def +(other: MultiAsset): MultiAsset = MultiAsset.binOp(Math.addExact)(this, other)

    /** Subtracts the amounts of each asset; throws `ArithmeticException` when a difference does not
      * fit in a `Long`.
      */
    @targetName("minus")
    infix def -(other: MultiAsset): MultiAsset =
        MultiAsset.binOp(Math.subtractExact)(this, other)

    @targetName("negate")
    def unary_- : MultiAsset = new MultiAsset(
      assets.view
          .mapValues(_.view.mapValues(v => Math.negateExact(v)).to(SortedMap))
          .to(SortedMap)
    )

    override def toString: String = {
        if isEmpty then "{}"
        else {
            val pairs = assets.map { case (policyId, tokens) =>
                val tokenPairs = tokens
                    .map { case (name, amount) =>
                        s"$name: $amount"
                    }
                    .mkString(", ")
                s"${policyId.toHex}: {$tokenPairs}"
            }
            s"{${pairs.mkString(", ")}}"
        }
    }
}

object MultiAsset {
    val zero: MultiAsset = new MultiAsset(SortedMap.empty)
    val empty: MultiAsset = zero

    /** Create a MultiAsset with a single asset */
    def asset(policyId: PolicyId, assetName: AssetName, amount: Long): MultiAsset = {
        if amount == 0 then MultiAsset.zero
        else
            new MultiAsset(
              SortedMap(policyId -> SortedMap(assetName -> amount))
            )
    }

    /** Create a MultiAsset from a single policy with multiple assets */
    def fromPolicy(policyId: PolicyId, assets: Iterable[(AssetName, Long)]): MultiAsset = {
        val filteredAssets = assets.filter(_._2 != 0).to(SortedMap)

        if filteredAssets.isEmpty then MultiAsset.zero
        else new MultiAsset(SortedMap(policyId -> filteredAssets))
    }

    /** Create a MultiAsset from a map of policies to asset maps */
    def fromAssets(
        assets: collection.Map[PolicyId, collection.Map[AssetName, Long]]
    ): MultiAsset = {
        val filteredAssets = SortedMap.from(
          assets.view
              .mapValues(_.filter(_._2 != 0).to(SortedMap))
              .filter(_._2.nonEmpty)
        )

        if filteredAssets.isEmpty then MultiAsset.zero
        else new MultiAsset(filteredAssets)
    }

    /** Create a MultiAsset from a sequence of (PolicyId, AssetName, Amount) tuples */
    def from(assets: Iterable[(PolicyId, AssetName, Long)]): MultiAsset = {
        val groupedAssets = SortedMap.from(
          assets.view
              .filter(_._3 != 0) // Filter out zero amounts
              .groupBy(_._1) // Group by PolicyId
              .view
              .mapValues(_.map(asset => asset._2 -> asset._3).to(SortedMap))
              .filter(_._2.nonEmpty) // Filter out empty policies
        )(using summon[Ordering[PolicyId]])

        if groupedAssets.isEmpty then MultiAsset.zero
        else new MultiAsset(groupedAssets)
    }

    /** Create a MultiAsset from varargs of (PolicyId, AssetName, Amount) tuples */
    def from(assets: (PolicyId, AssetName, Long)*): MultiAsset = {
        from(assets)
    }

    /** Safely create a MultiAsset that filters out zero amounts and empty policies */
    def apply(
        assets: SortedMap[PolicyId, SortedMap[AssetName, Long]] = SortedMap.empty
    ): MultiAsset = {
        if assets.isEmpty then return MultiAsset.zero

        val filteredAssets = SortedMap.from(
          assets.view
              .mapValues(_.filter(_._2 != 0)) // Remove zero amounts
              .filter(_._2.nonEmpty) // Remove empty policies
        )

        if filteredAssets.isEmpty then MultiAsset.zero
        else new MultiAsset(filteredAssets)
    }

    private[ledger] def binOp(
        op: (Long, Long) => Long
    )(self: MultiAsset, other: MultiAsset): MultiAsset = {
        val assets: SortedMap[PolicyId, SortedMap[AssetName, Long]] =
            (self.assets.keySet ++ other.assets.keySet).view
                .flatMap { policyId =>
                    val selfAssets =
                        self.assets.getOrElse(policyId, SortedMap.empty[AssetName, Long])
                    val otherAssets =
                        other.assets.getOrElse(policyId, SortedMap.empty[AssetName, Long])

                    val mergedAssets: SortedMap[AssetName, Long] =
                        (selfAssets.keySet ++ otherAssets.keySet).view
                            .flatMap { assetName =>
                                val combinedValue =
                                    op(
                                      selfAssets.getOrElse(assetName, 0L),
                                      otherAssets.getOrElse(assetName, 0L)
                                    )
                                if combinedValue != 0 then Some(assetName -> combinedValue)
                                else None
                            }
                            .to(SortedMap)
                    if mergedAssets.nonEmpty then Some(policyId -> mergedAssets) else None
                }
                .to(SortedMap)
        new MultiAsset(assets)
    }

    given Encoder[MultiAsset] =
        Encoder.forMap[PolicyId, SortedMap[AssetName, Long], SortedMap].contramap(_.assets)

    /** Decodes assets as the ledger does at the protocol version (`decodeMultiAsset` in
      * Mary/Value.hs):
      *
      *   - below 9 it drops zero amounts and policies without assets, and a repeated key keeps its
      *     last value;
      *   - from 9 each of these fails;
      *   - from 12 a map without policies fails as well.
      *
      * At every version it fails on assets too big for the ledger's compact form.
      */
    given decoder(using ProtocolVersion): Decoder[MultiAsset] = Decoder(r => read(r))

    /** The given decoder of Scalus 1.5, kept under its name for compiled code. It reads at protocol
      * version 9.
      */
    @deprecated("use MultiAsset.decoder, which takes the protocol version", "1.5.0")
    def given_Decoder_MultiAsset: Decoder[MultiAsset] = decoder(using ProtocolVersion.conwayPV)

    /** Reads assets as the ledger does at protocol version `pv`, see [[decoder]]. */
    private[ledger] def read(r: Reader)(using pv: ProtocolVersion): MultiAsset =
        read(r, amountsVersion = pv)

    /** Reads assets as at protocol version `pv`, but by the rules of `amountsVersion` for zero
      * amounts, empty maps and repeated keys, see `TransactionOutput.readFromAnyEra`.
      */
    private[ledger] def read(r: Reader, amountsVersion: ProtocolVersion)(using
        pv: ProtocolVersion
    ): MultiAsset = {
        val strict = amountsVersion >= ProtocolVersion.conwayPV

        def readMap[K: Decoder: Ordering, V](readValue: => V): TreeMap[K, V] = {
            var map = TreeMap.empty[K, V]
            LedgerMap.readEntries(r) {
                LedgerStrings.requireDefinite(r)
                val key = r.read[K]()
                if strict && map.contains(key) then r.validationFailure(s"Repeated map key $key")
                map = map.updated(key, readValue)
            }
            map
        }

        val policies = readMap[PolicyId, TreeMap[AssetName, Long]] {
            val assets = readMap[AssetName, Long] {
                val amount = r.readLong()
                if strict && amount == 0 then r.validationFailure("MultiAsset cannot contain zeros")
                amount
            }
            if strict && assets.isEmpty then r.validationFailure("Empty Assets are not allowed")
            assets
        }
        if amountsVersion >= ProtocolVersion.dijkstraPV && policies.isEmpty then
            r.validationFailure("Empty Assets are not allowed")

        val multiAsset = MultiAsset(policies)
        if !isSmallEnough(multiAsset) then r.validationFailure("MultiAsset is too big to compact")
        multiAsset
    }

    /** `isMultiAssetSmallEnough` in Mary/Value.hs: the offsets of the compact form are 16 bits. */
    private def isSmallEnough(ma: MultiAsset): Boolean =
        44L * ma.assets.valuesIterator.map(_.size.toLong).sum + 28L * ma.assets.size <= 65535L

    given CommutativeGroup[MultiAsset] with
        def combine(x: MultiAsset, y: MultiAsset): MultiAsset = x + y
        def empty: MultiAsset = MultiAsset.zero
        def inverse(x: MultiAsset): MultiAsset = -x

    import Doc.*

    /** Format asset entries as Lucid-style Doc list: `"policyId.assetName": amount`
      *
      * This helper is used by both MultiAsset and Value Pretty instances.
      */
    def formatAssetEntries(ma: MultiAsset, style: Style = Style.Normal): List[Doc] =
        ma.assets.toList.flatMap { case (policyId, tokens) =>
            tokens.toList.map { case (assetName, amount) =>
                val key = s""""${policyId.toHex}.$assetName":"""
                Pretty.lit(text(key), style) & Pretty.lit(text(amount.toString), style)
            }
        }

    /** Pretty prints MultiAsset in Lucid flat style: `"policyId.assetName": amount`
      *
      * Uses vertical indentation when there are multiple entries.
      */
    given Pretty[MultiAsset] with
        def pretty(a: MultiAsset, style: Style): Doc =
            Pretty.braceList(formatAssetEntries(a, style))

}

/** Represents an asset name in Cardano's multi-asset framework
  *
  * Asset names can be between 0 and 32 bytes long.
  */
final case class AssetName(bytes: ByteString) derives Codec {

    /** Ensures the asset name is at most 32 bytes */
    require(bytes.size <= 32, s"AssetName must be at most 32 bytes, got ${bytes.size}")

    /** Convert to Latin1 string if printable, otherwise returns hex representation */
    override def toString: String = {
        if bytes.bytes.forall(b => b >= 32 && b < 127) then {
            new String(bytes.bytes, "ISO-8859-1")
        } else {
            bytes.toHex
        }
    }
}

object AssetName {

    given Ordering[AssetName] = (x: AssetName, y: AssetName) => {
        Ordering[ByteString].compare(x.bytes, y.bytes)
    }

    /** Empty asset name */
    val empty: AssetName = AssetName(ByteString.empty)

    /** Create an AssetName from a hex string */
    def fromHex(hex: String): AssetName = {
        val bytes = ByteString.fromHex(hex)
        AssetName(bytes)
    }

    /** Create an AssetName from a UTF-8 string */
    def fromString(str: String): AssetName = {
        val bytes = ByteString.fromString(str)
        AssetName(bytes)
    }

    /** Pretty prints AssetName as ASCII if printable, otherwise hex */
    given Pretty[AssetName] with
        def pretty(a: AssetName, style: Style): Doc = Pretty.lit(Doc.text(a.toString), style)
}

/** Represents the supported scripting languages in Cardano */
enum Language extends java.lang.Enum[Language] {

    /** Plutus V1, first version of Plutus */
    case PlutusV1

    /** Plutus V2, introduced in Vasil hard fork */
    case PlutusV2

    /** Plutus V3, introduced in Conway hard fork */
    case PlutusV3

    /** Plutus V4, introduced in the Dijkstra hard fork (protocol version 12), which is not enacted
      * yet. A transaction carries V4 scripts in its witness set and auxiliary data, and the
      * transaction builder attaches them, but such a transaction decodes only from protocol version
      * 12, and no cost model exists for V4, so it cannot be evaluated on-chain. Prefer PlutusV3
      * with a `targetProtocolVersion`.
      */
    case PlutusV4

    def languageId: Int = this.ordinal
}

object Language {

    /** Gets the language from an ID */
    def fromId(id: Int): Language = fromOrdinal(id)

    extension (lang: Language) {
        def show: String = lang match {
            case Language.PlutusV1 => "v1"
            case Language.PlutusV2 => "v2"
            case Language.PlutusV3 => "v3"
            case Language.PlutusV4 => "v4"
        }
    }

    extension (lang: Language) {
        def introducedInVersion: MajorProtocolVersion = lang match {
            case Language.PlutusV1 => MajorProtocolVersion.alonzoPV
            case Language.PlutusV2 => MajorProtocolVersion.vasilPV
            case Language.PlutusV3 => MajorProtocolVersion.changPV
            case Language.PlutusV4 => MajorProtocolVersion.dijkstraPV
        }
    }

    /** CBOR encoder for Language */
    given Encoder[Language] = Encoder { (w, language) =>
        w.writeInt(language.languageId)
    }

    /** CBOR decoder for Language */
    given Decoder[Language] = Decoder { r =>
        fromId(r.readInt())
    }

    given Ordering[Language] = (x: Language, y: Language) => {
        x.languageId - y.languageId
    }

    /** Pretty prints Language as PlutusV1, PlutusV2, etc. */
    given Pretty[Language] with
        def pretty(a: Language, style: Style): Doc = Pretty.ctr(a.toString, style)
}

/** Represents a Cardano address bytes */
// TODO: consider using Array[Byte] instead of ByteString
opaque type AddressBytes <: ByteString = ByteString

object AddressBytes {
    inline def apply(bytes: ByteString): AddressBytes = bytes

    /** Create an Address from a hex string */
    def fromHex(hex: String): AddressBytes = ByteString.fromHex(hex)

    /** Create an Address from bech32 string */
    def fromBech32(bech32: String): AddressBytes = {
        ByteString.unsafeFromArray(Bech32.decode(bech32).data)
    }

    extension (self: AddressBytes) {
        def toAddress: Address = Address.fromByteString(self)
    }

    given Encoder[AddressBytes] = Encoder { (w, address) =>
        // here we explicitly pass the ByteString encoder to avoid StackOverflowError
        // because here Encoder[Address] is resolved as Encoder[ByteString]
        w.write[ByteString](address)(using ByteString.given_Encoder_ByteString)
    }

    given Decoder[AddressBytes] = Decoder { r =>
        // here we explicitly pass the ByteString decoder to avoid StackOverflowError
        // because here Decoder[Address] is resolved as Decoder[ByteString]
        val bytes = r.read[ByteString]()(using ByteString.given_Decoder_ByteString)
        AddressBytes(bytes)
    }
}

/** Represents a slot number in Cardano
  *
  * A slot is a fixed period of time in the Cardano blockchain. Slots are where blocks can be added
  * to the chain.
  */
final case class Slot(slot: Long) derives Codec {

    /** Ensures the slot number is non-negative */
    require(slot >= 0, s"Slot number must be non-negative, got $slot")

    /** Compare slots for ordering */
    def <=(other: Slot): Boolean = slot <= other.slot

    /** Compare slots for ordering */
    def >=(other: Slot): Boolean = slot >= other.slot

    /** Compare slots for ordering */
    def <(other: Slot): Boolean = slot < other.slot

    /** Compare slots for ordering */
    def >(other: Slot): Boolean = slot > other.slot
}

/** Represents execution units for Plutus scripts in Cardano */
case class ExUnits(memory: Long, steps: Long) derives UpickleReadWriter {

    /** Formats execution units as JSON string */
    def showJson: String =
        val memoryFormatted = String.format("%.6f", memory / 1000000d)
        val cpuFormatted = String.format("%.6f", steps / 1000000d)
        s"{ mem: $memoryFormatted, cpu: $cpuFormatted }"
    def +(other: ExUnits): ExUnits =
        ExUnits(
          scalus.uplc.eval.CostingInteger.satPlus(memory, other.memory),
          scalus.uplc.eval.CostingInteger.satPlus(steps, other.steps)
        )

    /** Checks that both components are within `budget`.
      *
      * Execution units are only partially ordered: a value can be under budget on memory and over
      * on steps at the same time. The ledger therefore compares each component independently
      * (`pointWiseExUnits (<=)` in Alonzo), and so does this method. Do not use a total `Ordering`
      * for budget checks.
      *
      * @param budget
      *   The maximum execution units allowed
      * @return
      *   true if memory and steps are both less than or equal to those of `budget`
      */
    def fitsWithin(budget: ExUnits): Boolean =
        memory <= budget.memory && steps <= budget.steps

    /** Checks that at least one component is over `budget`. Negation of [[fitsWithin]]. */
    def exceeds(budget: ExUnits): Boolean = !fitsWithin(budget)

    /** Calculate fee for the execution units given explicit prices.
      *
      * The fee is the ceiling of the exact rational sum, as cardano-ledger `txscriptfee` computes
      * it.
      *
      * @param prices
      *   The execution unit prices (price per memory unit and price per CPU step)
      * @return
      *   The calculated fee in Coin (lovelace)
      * @throws java.lang.ArithmeticException
      *   if the fee exceeds the range of Coin
      */
    def fee(prices: ExUnitPrices): Coin =
        Coin.exact(ExUnits.exactFee(prices, BigInt(memory), BigInt(steps)))

    /** Calculate fee for the execution units using protocol parameters from implicit CardanoInfo.
      *
      * @param info
      *   The CardanoInfo containing protocol parameters with execution unit prices
      * @return
      *   The calculated fee in Coin (lovelace)
      */
    def fee(using info: CardanoInfo): Coin = fee(info.protocolParams.executionUnitPrices)
}

object ExUnits {
    val zero: ExUnits = ExUnits(0, 0)
    val enormous: ExUnits = ExUnits(Long.MaxValue, Long.MaxValue)

    /** The fee for `memory` and `steps` units: the ceiling of the exact rational sum, as
      * cardano-ledger `txscriptfee` computes it. The units are BigInt, because the ledger sums the
      * units of all redeemers without a bound.
      */
    private[ledger] def exactFee(prices: ExUnitPrices, memory: BigInt, steps: BigInt): BigInt = {
        val priceMemory = prices.priceMemory
        val priceSteps = prices.priceSteps
        val numerator = memory * priceMemory.numerator * priceSteps.denominator +
            steps * priceSteps.numerator * priceMemory.denominator
        val denominator = BigInt(priceMemory.denominator) * priceSteps.denominator
        // `/%` truncates toward zero, so only a positive remainder rounds up: this is the ceiling
        // for negative units too (the `Group[ExUnits]` inverse gives them)
        val (quotient, remainder) = numerator /% denominator
        if remainder > 0 then quotient + 1 else quotient
    }

    /** CBOR encoder for ExUnits */
    given Encoder[ExUnits] = deriveEncoder

    /** CBOR decoder for ExUnits with validation for non-negative values */
    given Decoder[ExUnits] = deriveDecoder[ExUnits].mapWithReader { (r, exUnits) =>
        if exUnits.memory < 0 then
            throw Borer.Error.Unsupported(
              r.position,
              s"ExUnits memory must be non-negative, got ${exUnits.memory}"
            )
        if exUnits.steps < 0 then
            throw Borer.Error.Unsupported(
              r.position,
              s"ExUnits steps must be non-negative, got ${exUnits.steps}"
            )
        exUnits
    }

    /** Cats Group instance for ExUnits, allowing algebraic operations including negative values */
    given cats.kernel.Group[ExUnits] with
        def combine(x: ExUnits, y: ExUnits): ExUnits =
            ExUnits(
              scalus.uplc.eval.CostingInteger.satPlus(x.memory, y.memory),
              scalus.uplc.eval.CostingInteger.satPlus(x.steps, y.steps)
            )
        def empty: ExUnits = ExUnits.zero
        def inverse(x: ExUnits): ExUnits = ExUnits(-x.memory, -x.steps)

    /** ToData instance for ExUnits. Encodes as array [memory, steps] */
    given ToData[ExUnits] = (exUnits: ExUnits) =>
        listData(BuiltinList.from(List(iData(exUnits.memory), iData(exUnits.steps))))

    /** FromData instance for ExUnits. Decodes from array [memory, steps] */
    given FromData[ExUnits] = (data: scalus.uplc.builtin.Data) => {
        val list = unListData(data)
        ExUnits(unIData(list.head).toLong, unIData(list.tail.head).toLong)
    }

    /** Pretty prints ExUnits as [memory/steps] with millions highlighted */
    given Pretty[ExUnits] with
        def pretty(a: ExUnits, style: Style): Doc =
            def formatWithMillions(n: Long): Doc =
                val millions = n / 1000000
                val remainder = n % 1000000
                if millions > 0 then
                    Pretty.lit(Doc.text(millions.toString), style) + Doc.text(f"$remainder%06d")
                else Doc.text(n.toString)

            Doc.char('[') + formatWithMillions(a.memory) + Doc.char('/') +
                formatWithMillions(a.steps) + Doc.char(']')
}

/** Represents execution unit prices in the Cardano blockchain.
  *
  * ExUnitPrices define the cost of execution units in terms of the protocol's currency, with
  * separate prices for memory usage and CPU steps.
  *
  * @param priceMemory
  *   Price per memory unit
  * @param priceSteps
  *   Price per step unit
  */
case class ExUnitPrices(
    priceMemory: NonNegativeInterval,
    priceSteps: NonNegativeInterval
) derives Codec,
      UpickleReadWriter

object ExUnitPrices {

    /** ToData instance for ExUnitPrices. Encodes as array [priceMemory, priceSteps] */
    given ToData[ExUnitPrices] = (prices: ExUnitPrices) =>
        listData(
          BuiltinList.from(
            List(
              summon[ToData[NonNegativeInterval]].apply(prices.priceMemory),
              summon[ToData[NonNegativeInterval]].apply(prices.priceSteps)
            )
          )
        )

    /** FromData instance for ExUnitPrices. Decodes from array [priceMemory, priceSteps] */
    given FromData[ExUnitPrices] = (data: Data) => {
        val list = unListData(data)
        val fromDataInterval = summon[scalus.uplc.builtin.FromData[NonNegativeInterval]]
        ExUnitPrices(
          fromDataInterval(list.head),
          fromDataInterval(list.tail.head)
        )
    }
}

/** Represents cost models for script languages in the Cardano blockchain.
  *
  * Cost models define the execution costs of operations in different script languages. The keys are
  * language identifiers (0 for Plutus V1, 1 for Plutus V2, 2 for Plutus V3), and the values are
  * lists of integers representing operation costs.
  *
  * @param models
  *   Map from language identifiers to lists of operation costs
  */
case class CostModels(models: Map[Int, IndexedSeq[Long]]) derives Codec {

    /** This encoder is used to generate the language view encoding for script integrity hash
      * computation.
      *
      * The encoding follows the same logic as Cardano's getLanguageView function. For PlutusV1,
      * double-bagged encoding is used for backward compatibility. For PlutusV2/V3, standard
      * encoding is used.
      *
      * The most important part is that the languages must be sorted by their language ID in
      * ascending order.
      *
      * The most stupid part is that the languages map is sorted by its keys, and the Plutus V1 key
      * is double-encoded to a bytestring instead of an UInt. So it's always `bigger` than Plutus V2
      * and V3, and thus always comes last in the map, even though its language ID is 0.
      *
      * Plutus V1 encoded key is: 41 00 # bytes(1), 00
      *
      * Plutus V2 encoded key is: 01 # uint(1)
      */
    private given LanguageViewEncoder: Encoder[CostModels] with

        private val languageIdOrdering = new Ordering[Int] {
            def compare(a: Int, b: Int): Int = {
                if a == 0 then
                    if b == 0 then 0 else 1 // PlutusV1 is "greater" than any other language
                else if b == 0 then -1
                else a.compareTo(b) // both are non-zero, compare normally
            }
        }

        def write(w: Writer, costModels: CostModels): Writer = {
            val size = costModels.models.size
            w.writeMapHeader(size)
            val sortedModels = costModels.models.toArray.sortBy(_._1)(using languageIdOrdering)
            for (langId, costModel) <- sortedModels do
                langId match
                    case 0 =>
                        // For PlutusV1 (language id 0), the language view is the following:
                        //   * the value of costmdls map at key 0 is encoded as an indefinite length
                        //     list and the result is encoded as a bytestring. (our apologies)
                        //   * the language ID tag is also encoded twice. first as a uint then as
                        //     a bytestring.
                        // PlutusV1: Double-bagged encoding for cost model as well
                        // here we must use indefinite CBOR map encoding for backward compatibility
                        val encodedModel = Cbor.encode(costModel.toList)
                        w.writeBytes(Array(0.toByte))
                        w.writeBytes(encodedModel)
                    case 1 | 2 => // PlutusV2 - uses standard encoding
                        w.writeInt(langId)
                        w.write(costModel)
                    case _ =>
                        throw new IllegalArgumentException(s"Unknown language ID: $langId")
            end for
            w
        }

    /** Generate language view encoding for script integrity hash computation.
      *
      * This implements the same logic as Cardano's getLanguageView function. For PlutusV1, it uses
      * double-bagged encoding for backward compatibility. For PlutusV2/V3, it uses standard
      * encoding.
      */
    def getLanguageViewEncoding: Array[Byte] = {
        Cbor.encode(this)(using LanguageViewEncoder)
    }
}

object CostModels {
    import upickle.default.*

    /** Reads cost models from `cardano-cli` JSON: an object from language name ("PlutusV1", ...) to
      * the array of that language's cost parameters, as in the `costModels` field of
      * `cardano-cli query protocol-parameters`. Every parameter is read exactly.
      *
      * @throws IllegalArgumentException
      *   if the JSON is not of that shape. The message names the language or value that is wrong.
      */
    def fromCardanoCliJson(json: String): CostModels = {
        try ProtocolParamsJson.readCostModels("costModels", Json.read(json))
        catch
            case e: Exception =>
                throw new IllegalArgumentException(
                  s"Could not read cost models: ${e.getMessage}. Expected an object from " +
                      "language name to an array of cost parameters, as cardano-cli writes them.",
                  e
                )
    }

    /** Renders cost models as `cardano-cli` JSON, the inverse of [[fromCardanoCliJson]]: languages
      * in order, each an array of its parameters as JSON numbers at any size.
      */
    def toCardanoCliJson(costModels: CostModels): String = {
        Json.write(ProtocolParamsJson.writeCostModels(costModels))
    }

    /** ReadWriter for Cardano CLI JSON format that uses string keys like "PlutusV1", "PlutusV2",
      * "PlutusV3"
      *
      * `lazy` on purpose: as a plain `val` it runs in this object's constructor, so any use of
      * `CostModels` at all would build the codec and reach upickle's derivation machinery, which
      * keeps upickle in the Scala.js bundle. See `docs/internal/JS_BUNDLE_SIZE.md`.
      *
      * Kept as it was for compatibility: it reads every parameter through a `Double`.
      * [[fromCardanoCliJson]] and [[toCardanoCliJson]] keep every number exact.
      */
    @deprecated(
      "use CostModels.fromCardanoCliJson and toCardanoCliJson, which keep every number exact",
      "1.5.0"
    )
    lazy val cardanoCliReadWriter: ReadWriter[CostModels] =
        readwriter[ujson.Value].bimap[CostModels](
          costModels =>
              ujson.Obj.from(
                costModels.models.map { case (langId, costs) =>
                    Language.fromId(langId).toString -> ujson.Arr.from(
                      costs.map(v => ujson.Num(v.toDouble))
                    )
                }
              ),
          json =>
              CostModels(
                json.obj.map { case (k, v) =>
                    Language.valueOf(k).languageId -> v.arr.map(_.num.toLong).toIndexedSeq
                }.toMap
              )
        )

    /** ToData instance for CostModels. Encodes as a map with language IDs as keys and cost lists as
      * values.
      */
    given ToData[CostModels] = (costModels: CostModels) => {
        // Ascending by language id, because the ledger's is: it encodes a `Data.Map Word8` via
        // `Map.toAscList` (Plutus/ToPlutusData.hs:58, :95 over flattenCostModels), and Plutus
        // documents the contract for this field - "the keys are stored in ascending order"
        // (PlutusLedgerApi/V3/Contexts.hs:302). `models` is a plain Map, whose iteration order
        // follows insertion for small maps and hashing otherwise, so it tracked the CBOR source
        // order instead. Reachable because the ledger's map decoder stopped enforcing canonical
        // order at decoder version 9, so a proposal may legitimately arrive unsorted.
        // Sort before mapping, not after: `Map.map` is strict (it materialises a new
        // collection), and once mapped the language id is buried inside a BuiltinPair and can no
        // longer be used as a sort key. One array, sorted in place, then a lazy view straight
        // into BuiltinList.from, which takes an IterableOnce.
        val entries = costModels.models.to(mutable.ArraySeq).sortInPlaceBy(_._1)
        mapData(BuiltinList.from(entries.view.map { (langId, costs) =>
            BuiltinPair(iData(langId), listData(BuiltinList.from(costs.view.map(c => iData(c)))))
        }))
    }

    /** FromData instance for CostModels. Decodes from a map with language IDs as keys and cost
      * lists as values.
      */
    given FromData[CostModels] = (data: Data) => {
        val mapPairs = unMapData(data)
        val modelsList: List[(Int, IndexedSeq[Long])] = mapPairs.toList.map { pair =>
            val langId: Int = unIData(pair.fst).toInt
            val costsList = unListData(pair.snd)
            val costs: IndexedSeq[Long] =
                costsList.toList.map(d => unIData(d).toLong).toIndexedSeq
            (langId, costs)
        }

        CostModels(Map.from(modelsList))
    }
}

/** Represents a constitution in the Cardano blockchain governance system.
  *
  * A constitution consists of an anchor (pointing to the constitution text) and an optional script
  * hash for the constitution script.
  *
  * @param anchor
  *   The anchor pointing to the constitution text
  * @param scriptHash
  *   Optional script hash for the constitution script
  */
case class Constitution(
    anchor: Anchor,
    scriptHash: Option[ScriptHash]
) derives Codec

opaque type OriginalCborByteArray <: Array[Byte] = Array[Byte]
object OriginalCborByteArray {

    /** Create an OriginalCborByteArray from a byte array */
    def apply(bytes: Array[Byte]): OriginalCborByteArray = bytes
}

class KeepRaw[A] private (val value: A, rawBytes: () => Array[Byte]) {
    lazy val raw: Array[Byte] = rawBytes()
    override def hashCode: Int =
        util.Arrays.hashCode(Array(value.hashCode(), util.Arrays.hashCode(raw)))

    override def equals(obj: Any): Boolean = obj.asMatchable match {
        case that: KeepRaw[?] =>
            this.value == that.value && java.util.Arrays.equals(this.raw, that.raw)
        case _ => false
    }
    override def toString: String = s"KeepRaw(value=$value, raw=${raw.toHex})"
}

object KeepRawValue {
    def unapply[A](keepRaw: KeepRaw[A]): Some[A] = Some(keepRaw.value)
}

object KeepRawBytes {
    def unapply[A](keepRaw: KeepRaw[A]): Some[Array[Byte]] = Some(keepRaw.raw)
}

object KeepRaw {
    def unapply[A](keepRaw: KeepRaw[A]): Some[(A, Array[Byte])] =
        Some((keepRaw.value, keepRaw.raw))

    def lens[A: Encoder](): Lens[KeepRaw[A], A] = {
        val get: KeepRaw[A] => A = kr => kr.value
        val replace: A => KeepRaw[A] => KeepRaw[A] = a => kr => KeepRaw(a)
        Lens[KeepRaw[A], A](get)(replace)
    }

    /** Create a KeepRaw instance from a value and its raw CBOR bytes
      *
      * @note
      *   This method creates a `KeepRaw` instance that may be CBOR encoded differently from the
      *   original `raw` bytes. Use it only if you know what you are doing.
      */
    def unsafe[A](value: A, raw: => Array[Byte]): KeepRaw[A] =
        new KeepRaw(value, () => raw)

    /** Create a KeepRaw instance from a value, encoding it to CBOR to get the raw bytes */
    def apply[A: Encoder](value: A): KeepRaw[A] = new KeepRaw(value, () => Cbor.encode(value))

    given [A: Decoder](using OriginalCborByteArray): Decoder[KeepRaw[A]] =
        Decoder { r =>
            // Here we need to call `dataItem()` to ensure the cursor is updated
            // see https://github.com/sirthias/borer/issues/761#issuecomment-2919035884
            r.dataItem()
            val start = r.cursor
            val value = r.read[A]()
            val di = r.dataItem()
            val end = if di == DataItem.EndOfInput then r.input.cursor else r.cursor
            val raw = summon[OriginalCborByteArray].slice(start.toInt, end.toInt)
            new KeepRaw(value, () => raw)
        }

    given [A: Encoder]: Encoder[KeepRaw[A]] = (w: Writer, value: KeepRaw[A]) => {
        // FIXME: use w.writeValueAsRawBytes instead of re-encoding when it's supported:
        // https://github.com/sirthias/borer/issues/764
//        summon[Encoder[A]].write(w, value.value)
        w.output.writeBytes(value.raw)
        w
    }

    /** Pretty prints KeepRaw: concise shows value only, detailed shows raw hex */
    given [A](using p: Pretty[A]): Pretty[KeepRaw[A]] = Pretty.instanceWithDetailed(
      concise = (kr, style) => p.pretty(kr.value, style),
      detailed = (kr, style) =>
          import Doc.*
          p.prettyDetailed(kr.value, style) / text("raw:") & text(kr.raw.toHex)
    )
}

extension (self: KeepRaw[Data]) {
    def dataHash: DataHash = {
        // We need to calculate the hash of the raw bytes, not the decoded data
        Hash(platform.blake2b_256(ByteString.unsafeFromArray(self.raw)))
    }
}

case class Sized[A] private (value: A, size: Int) {
    override def toString: String = s"Sized(value=$value, size=$size)"
}

object SizedValue {
    def unapply[A](sized: Sized[A]): Some[A] = Some(sized.value)
}

object SizedSize {
    def unapply[A](sized: Sized[A]): Some[Int] = Some(sized.size)
}

object Sized {
    def lens[A: Encoder](): Lens[Sized[A], A] = {
        val get: Sized[A] => A = kr => kr.value
        val replace: A => Sized[A] => Sized[A] = a => sz => Sized(a)
        Lens[Sized[A], A](get)(replace)
    }

    def apply[A: Encoder](value: A): Sized[A] =
        new Sized(value, Cbor.encode(value).length)

    given [A: Decoder](using OriginalCborByteArray): Decoder[Sized[A]] =
        Decoder { r =>
            // Here we need to call `dataItem()` to ensure the cursor is updated
            // see https://github.com/sirthias/borer/issues/761#issuecomment-2919035884
            r.dataItem()
            val start = r.cursor
            val value = r.read[A]()
            val di = r.dataItem()
            val end = if di == DataItem.EndOfInput then r.input.cursor else r.cursor
            Sized(value, end.toInt - start.toInt)
        }

    given [A: Encoder]: Encoder[Sized[A]] = (w: Writer, value: Sized[A]) => {
        summon[Encoder[A]].write(w, value.value)
    }
}
