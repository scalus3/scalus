package scalus.cardano.ledger

import io.bullet.borer.*
import io.bullet.borer.derivation.ArrayBasedCodecs.*
import io.bullet.borer.derivation.key
import org.typelevel.paiges.Doc
import scalus.serialization.cbor.Cbor as ScalusCbor
import scalus.uplc.builtin.{platform, ByteString}
import scalus.uplc.{DeBruijnedProgram, DefaultUni, Program, ProgramFlatCodec, Term}
import scalus.uplc.internal.TermTraversal.exists
import scalus.utils.{Pretty, Style}

import scala.annotation.targetName
import scala.util.control.NonFatal

/** Represents a script in Cardano */
sealed trait Script {

    def scriptHash: ScriptHash
}

sealed trait PlutusScript extends Script {
    def script: ByteString

    /** Get script language */
    def language: Language

    /** Cached in-memory program, set via companion factory to avoid CBOR round-trip. */
    @transient @volatile private[ledger] var _cachedProgram: Program | Null = null

    /** Get the program, preferring the cached in-memory version over CBOR deserialization.
      *
      * Bytes after the script's CBOR byte string are ignored in a Plutus V1 or V2 script, as the
      * ledger does, and fail the decoding in later languages. Bytes after the program inside the
      * byte string fail the decoding in every language.
      */
    def program: Program = {
        val p = _cachedProgram
        if p != null then p
        else
            val deserialized = DeBruijnedProgram
                .fromFlatEncoded(PlutusScript.flatEncodedProgram(script.bytes, language))
                .toProgram
            _cachedProgram = deserialized
            deserialized
    }

    /** Program decoded straight from [[script]], for scripts built without an in-memory Program. */
    @transient @volatile private var _cachedDeBruijned: DeBruijnedProgram | Null = null

    /** Get the De Bruijn-indexed program, preserving source annotations when available.
      *
      * A script decoded from CBOR has no annotations to preserve, so it is decoded straight to the
      * De Bruijn form the evaluator runs, without a round trip through named variables. Bytes after
      * the script's CBOR byte string are treated as in [[program]].
      */
    def deBruijnedProgram: DeBruijnedProgram = {
        val p = _cachedProgram
        if p != null then p.deBruijnedProgram
        else
            val d = _cachedDeBruijned
            if d != null then d
            else
                val decoded = DeBruijnedProgram.fromFlatEncoded(
                  PlutusScript.flatEncodedProgram(script.bytes, language)
                )
                _cachedDeBruijned = decoded
                decoded
    }

    def toHex: String = script.toHex

    def isWellFormed(majorProtocolVersion: MajorProtocolVersion): Boolean = {
        PlutusScript.isWellFormed(script, language, majorProtocolVersion)
    }
}

object PlutusScript {

    /** Whether the ledger can deserialise `script` as a `language` script in
      * `majorProtocolVersion`, following `deserialiseScript` in plutus-ledger-api.
      *
      * The script must start with a definite-length CBOR byte string that holds exactly one
      * flat-encoded program and its padding, and the program may use only the builtins available to
      * the language in that protocol version. Bytes after the byte string are allowed in Plutus V1
      * and V2 scripts and rejected in later languages. The type of a constant has at most 32 nodes,
      * and a `constr` at most 1024 fields (see [[MaxConstantTypeSize]]).
      */
    def isWellFormed(
        script: ByteString,
        language: Language,
        majorProtocolVersion: MajorProtocolVersion
    ): Boolean = {
        if majorProtocolVersion < language.introducedInVersion then return false

        val flatEncoded =
            try flatEncodedProgram(script.bytes, language)
            catch case NonFatal(_) => return false

        val term =
            try ProgramFlatCodec.decodeFlat(flatEncoded).term
            catch case NonFatal(_) => return false

        val collectedBuiltins = term.collectBuiltins
        val foundBuiltinsIntroducedIn =
            Builtins.findBuiltinsIntroducedIn(language, majorProtocolVersion)

        collectedBuiltins.subsetOf(foundBuiltinsIntroducedIn) && withinDeserialisationBounds(term)
    }

    /** The most nodes the type of a constant may have, counted as Plutus `defaultUniSize` counts
      * them: one per type, so `integer` is 1, `list integer` 3 and `pair integer bool` 5.
      *
      * This bound and [[MaxConstrFields]] are those of the deserialiser of plutus-ledger-api
      * (`maxHeaderSize`, `maxConstrFields`). Plutus 1.70 applies them from protocol version 11 and
      * Plutus 1.72 at every protocol version (#7973), as no script on chain exceeds them; so does
      * this check.
      */
    val MaxConstantTypeSize: Int = 32

    /** The most fields a `constr` may have, see [[MaxConstantTypeSize]] */
    val MaxConstrFields: Int = 1024

    /** The size of a constant's type as Plutus `defaultUniSize` counts it */
    private def typeSize(uni: DefaultUni): Int = uni match
        case DefaultUni.Apply(f, a) => typeSize(f) + typeSize(a) + 1
        case _                      => 1

    /** Whether every constant and `constr` of `term` is within [[MaxConstantTypeSize]] and
      * [[MaxConstrFields]]
      */
    private def withinDeserialisationBounds(term: Term): Boolean =
        !term.exists {
            case Term.Const(constant, _) => typeSize(constant.tpe) > MaxConstantTypeSize
            case Term.Constr(_, args, _) => args.sizeIs > MaxConstrFields
            case _                       => false
        }

    /** The flat-encoded program of a `language` script: the content of the CBOR byte string that
      * `script` starts with.
      *
      * The ledger ignores bytes after that byte string in Plutus V1 and V2 scripts and rejects them
      * in later languages.
      *
      * @throws IllegalArgumentException
      *   if `script` does not start with a definite-length CBOR byte string, or has bytes after it
      *   that `language` does not allow
      */
    private def flatEncodedProgram(script: Array[Byte], language: Language): Array[Byte] = {
        val (flatEncoded, afterScript) = ScalusCbor.unwrapCborByteString(script)
        require(
          afterScript.isEmpty || language == Language.PlutusV1 || language == Language.PlutusV2,
          s"A $language script has ${afterScript.length} bytes after its CBOR byte string, " +
              "which only PlutusV1 and PlutusV2 scripts may have"
        )
        flatEncoded
    }
}

object Script {

    /** Native script (timelock), with the CBOR it arrived in.
      *
      * Haskell memoizes these bytes (`MemoBytes`), and so does this: the script hash, the
      * reference-script size and the encoder use them, and two native scripts are equal only if
      * their bytes are. Build one with `Native(timelock)` or `Native.fromCbor(cbor)`, and read its
      * timelock with `script` or `case Native(t)`.
      */
    @key(0) final case class Native private (binaryScript: KeepRaw[Timelock]) extends Script {

        /** The timelock. */
        def script: Timelock = binaryScript.value

        /** `blake2b_224(0x00 ++ bytes)` of the original bytes, `hashScript` in cardano-ledger. */
        @transient lazy val scriptHash: ScriptHash = Hash(
          platform.blake2b_224(ByteString.unsafeFromArray(0 +: binaryScript.raw))
        )

        override def toString: String = s"Native($script)"
    }

    object Native {

        /** A native script encoded canonically. */
        def apply(script: Timelock): Native = new Native(KeepRaw(script))

        /** A native script decoded from `cbor` as at `protocolVersion`, that keeps these bytes, a
          * non-minimal encoding included.
          */
        def fromCbor(cbor: Array[Byte], protocolVersion: ProtocolVersion): Native =
            new Native(KeepRaw.unsafe(Timelock.fromCbor(cbor, protocolVersion), cbor))

        /** A native script decoded from `cbor` as at protocol version 9, that keeps these bytes. */
        @deprecated("use fromCbor(cbor, protocolVersion)", "1.5.0")
        def fromCbor(cbor: Array[Byte]): Native = fromCbor(cbor, ProtocolVersion.conwayPV)

        /** Binds the timelock. */
        def unapply(native: Native): Some[Timelock] = Some(native.script)

        /** Writes the original bytes. Canonical bytes go through the timelock encoder, so borer's
          * validating writer still accepts them; other bytes need `scalus.serialization.cbor.Cbor`.
          */
        given Encoder[Native] = (w, native) =>
            if java.util.Arrays.equals(native.binaryScript.raw, native.script.toCbor) then
                w.write(native.script)
            else w.write(native.binaryScript)

        /** Keeps the bytes the timelock is decoded from, and reads it as at the protocol version
          * (see [[Timelock.decoder]]).
          */
        given decoder(using OriginalCborByteArray, ProtocolVersion): Decoder[Native] =
            Decoder(r => new Native(r.read[KeepRaw[Timelock]]()))

        /** The given decoder of Scalus 1.5, kept for compiled code. It reads at protocol version 9.
          */
        @deprecated("use Native.decoder, which takes the protocol version", "1.5.0")
        @targetName("decoder")
        def decoderAtConway(using OriginalCborByteArray): Decoder[Native] =
            decoder(using summon[OriginalCborByteArray], ProtocolVersion.conwayPV)
    }

    /** Plutus V1 script */
    @key(1) final case class PlutusV1(override val script: ByteString) extends PlutusScript
        derives Codec {

        /** Get the script hash for this Plutus V1 script */
        @transient lazy val scriptHash: ScriptHash = Hash(
          platform.blake2b_224(ByteString.unsafeFromArray(1 +: script.bytes))
        )

        def language: Language = Language.PlutusV1
    }

    object PlutusV1 {

        /** Create from an in-memory Program, caching it to preserve source annotations. */
        def apply(program: Program): PlutusV1 = {
            val s = new PlutusV1(program.cborByteString)
            s._cachedProgram = program
            s
        }
    }

    /** Plutus V2 script */
    @key(2) final case class PlutusV2(override val script: ByteString) extends PlutusScript
        derives Codec {

        /** Get the script hash for this Plutus V2 script */
        @transient lazy val scriptHash: ScriptHash = Hash(
          platform.blake2b_224(ByteString.unsafeFromArray(2 +: script.bytes))
        )

        def language: Language = Language.PlutusV2
    }

    object PlutusV2 {

        /** Create from an in-memory Program, caching it to preserve source annotations. */
        def apply(program: Program): PlutusV2 = {
            val s = new PlutusV2(program.cborByteString)
            s._cachedProgram = program
            s
        }
    }

    /** Plutus V3 script */
    @key(3) final case class PlutusV3(override val script: ByteString) extends PlutusScript
        derives Codec {

        /** Get the script hash for this Plutus V3 script */
        @transient lazy val scriptHash: ScriptHash = Hash(
          platform.blake2b_224(ByteString.unsafeFromArray(3 +: script.bytes))
        )

        def language: Language = Language.PlutusV3
    }

    object PlutusV3 {

        /** Create from an in-memory Program, caching it to preserve source annotations. */
        def apply(program: Program): PlutusV3 = {
            val s = new PlutusV3(program.cborByteString)
            s._cachedProgram = program
            s
        }
    }

    /** Plutus V4 script (introduced in the Dijkstra hard fork). */
    @key(4) final case class PlutusV4(override val script: ByteString) extends PlutusScript
        derives Codec {

        /** Get the script hash for this Plutus V4 script */
        @transient lazy val scriptHash: ScriptHash = Hash(
          platform.blake2b_224(ByteString.unsafeFromArray(4 +: script.bytes))
        )

        def language: Language = Language.PlutusV4
    }

    object PlutusV4 {

        /** Create from an in-memory Program, caching it to preserve source annotations. */
        def apply(program: Program): PlutusV4 = {
            val s = new PlutusV4(program.cborByteString)
            s._cachedProgram = program
            s
        }
    }

    given Encoder[Script] = deriveEncoder

    /** Decodes `[language, script]` as the ledger's `AlonzoScript` decoder does at the protocol
      * version, from an array of 2 or of an indefinite length:
      *
      *   - a native script reads as at the protocol version (see [[Timelock.decoder]]), and keeps
      *     its bytes, which `OriginalCborByteArray` holds;
      *   - a Plutus script fails below the protocol version that introduced its language: V2 below
      *     7, V3 below 9, V4 below 12.
      */
    given decoder(using OriginalCborByteArray, ProtocolVersion): Decoder[Script] = Decoder { r =>
        val pv = summon[ProtocolVersion]

        /** Reads the bytes of a script of `language`, which the protocol version must have */
        def plutus(language: Language): ByteString = {
            if pv.toMajor < language.introducedInVersion then
                r.validationFailure(
                  s"$language is not supported until protocol version " +
                      s"${language.introducedInVersion.version}"
                )
            LedgerStrings.readBytes(r)
        }

        val unbounded = r.readArrayOpen(2)
        val script = r.readInt() match
            case 0   => r.read[Native]()
            case 1   => PlutusV1(plutus(Language.PlutusV1))
            case 2   => PlutusV2(plutus(Language.PlutusV2))
            case 3   => PlutusV3(plutus(Language.PlutusV3))
            case 4   => PlutusV4(plutus(Language.PlutusV4))
            case tag => r.validationFailure(s"Invalid script tag: $tag")
        r.readArrayClose(unbounded, script)
    }

    /** The given decoder of Scalus 1.5, kept for compiled code. It reads at protocol version 9. */
    @deprecated("use Script.decoder, which takes the protocol version", "1.5.0")
    @targetName("decoder")
    def decoderAtConway(using OriginalCborByteArray): Decoder[Script] =
        decoder(using summon[OriginalCborByteArray], ProtocolVersion.conwayPV)

    /** A script decoded from `cbor`, `[language, script]`, as at `protocolVersion`, that keeps the
      * bytes of a native script.
      */
    def fromCbor(cbor: Array[Byte], protocolVersion: ProtocolVersion): Script = {
        given OriginalCborByteArray = OriginalCborByteArray(cbor)
        given ProtocolVersion = protocolVersion
        Cbor.decode(cbor).to[Script].value
    }

    /** A script decoded from `cbor` as at protocol version 9, that keeps the bytes of a native
      * script.
      */
    @deprecated("use fromCbor(cbor, protocolVersion)", "1.5.0")
    def fromCbor(cbor: Array[Byte]): Script = fromCbor(cbor, ProtocolVersion.conwayPV)

    import Doc.*
    import Pretty.inParens

    /** Pretty prints Script as `Native(hash)`, `PlutusV1(hash)`, etc. */
    given prettyScript: Pretty[Script] with
        def pretty(a: Script, style: Style): Doc =
            val hashDoc = inParens(text(a.scriptHash.toHex))
            a match
                case Script.Native(_)   => text("Native") + hashDoc
                case Script.PlutusV1(_) => text("PlutusV1") + hashDoc
                case Script.PlutusV2(_) => text("PlutusV2") + hashDoc
                case Script.PlutusV3(_) => text("PlutusV3") + hashDoc
                case Script.PlutusV4(_) => text("PlutusV4") + hashDoc

    // Variant instances delegate to the main Pretty[Script]
    given Pretty[Script.Native] = (a, style) => prettyScript.pretty(a, style)
    given Pretty[Script.PlutusV1] = (a, style) => prettyScript.pretty(a, style)
    given Pretty[Script.PlutusV2] = (a, style) => prettyScript.pretty(a, style)
    given Pretty[Script.PlutusV3] = (a, style) => prettyScript.pretty(a, style)
    given Pretty[Script.PlutusV4] = (a, style) => prettyScript.pretty(a, style)
}
