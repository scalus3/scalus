package scalus.uplc

import io.bullet.borer.Cbor
import org.typelevel.paiges.Doc
import org.typelevel.paiges.Doc.*
import scalus.*
import scalus.uplc.builtin.{ByteString, Data}
import scalus.cardano.ledger.{Language, MajorProtocolVersion}
import scalus.serialization.flat
import scalus.serialization.flat.{DecoderState, EncoderState, Flat, Natural, given}
import scalus.uplc.Term.Const
import scalus.uplc.eval.*
import scalus.utils.{Hex, Pretty, Style, Utils}
import scalus.utils.Hex.hexToBytes

import scala.annotation.targetName

/** A Cardano Plutus program.
  *
  * A program is a versioned [[Term]]. The version is a tuple of three integers: major, minor, and
  * patch.
  *
  * @param version
  *   the version of the program
  * @param term
  *   the term of the program
  */
case class Program(version: (Int, Int, Int), term: Term):
    /** Checks if two programs are equal.
      *
      * Two programs are equal if their versions are equal and their terms are alpha-equivalent.
      * This means that the names of the variables are not important, only their De Bruijn indices.
      * We use unique negative indices to represent free variables.
      *
      * @param that
      *   the other program
      * @return
      *   true if the programs are alpha-equal, false otherwise
      */
    infix def alphaEq(that: Program): Boolean = this α_== that

    /** Checks if two programs are equal.
      *
      * Two programs are equal if their versions are equal and their terms are alpha-equivalent.
      * This means that the names of the variables are not important, only their De Bruijn indices.
      * We use unique negative indices to represent free variables.
      *
      * @param that
      *   the other program
      * @return
      *   true if the programs are alpha-equal, false otherwise
      */
    infix def α_==(that: Program): Boolean =
        version == that.version && (this.term α_== that.term)

    /** Flat-encoded representation of the program.
      *
      * The flat-encoded representation is a byte array that contains the program in a flat format.
      * This format is used to serialize the program to CBOR.
      */
    lazy val flatEncoded: Array[Byte] = this.deBruijnedProgram.flatEncoded

    /** CBOR-encoded representation of the program.
      *
      * The CBOR-encoded representation is a byte array that contains the program in a CBOR format.
      */
    lazy val cborEncoded: Array[Byte] = Cbor.encode(flatEncoded).toByteArray

    /** CBOR-encoded [[scalus.uplc.builtin.ByteString]] of the program.
      *
      * The CBOR-encoded representation is a byte array that contains the program in a CBOR format.
      */
    lazy val cborByteString: ByteString = ByteString.unsafeFromArray(cborEncoded)

    /** Double CBOR-encoded representation of the program.
      *
      * Cardano uses a double-CBOR encoding for Plutus scripts in many places.
      */
    lazy val doubleCborEncoded: Array[Byte] = Cbor.encode(cborEncoded).toByteArray

    /** Double CBOR-encoded hex string of the program.
      *
      * Cardano uses a double-CBOR encoding for Plutus scripts in many places.
      */
    lazy val doubleCborHex: String = Hex.bytesToHex(doubleCborEncoded)

    /** Applies an argument to the program.
      *
      * @param arg
      *   the argument
      * @return
      *   the program with the argument applied
      */
    @targetName("applyArg")
    infix def $(arg: Term): Program = copy(term = Term.Apply(term, arg))

    @targetName("applyArg")
    infix def $(arg: Data): Program = copy(term = Term.Apply(term, Term.Const(Constant.Data(arg))))

    /** De Bruijn-indexed representation of the program.
      *
      * The De Bruijn-indexed representation is a versioned [[Term]] where the variables are indexed
      * using De Bruijn indices. A program must be named.
      */
    lazy val deBruijnedProgram: DeBruijnedProgram = DeBruijn.deBruijnProgram(this)

    /** Pretty-print the program. */
    def pretty: Doc = Pretty[Program].pretty(this, Style.Normal)

    /** Pretty-print the program with XTerm syntax highlighting. */
    def prettyXTerm: Doc = Pretty[Program].pretty(this, Style.XTerm)

    /** Show the program as a string. */
    def show: String = pretty.render(TermPrinter.DefaultRenderWidth)

    /** Show the program as a string with XTerm syntax highlighting. */
    def showHighlighted: String = prettyXTerm.render(TermPrinter.DefaultRenderWidth)

    /** Write the program to a Plutus file.
      *
      * @param path
      *   the path to the file
      * @param plutusVersion
      *   the Plutus version (V1 to V4)
      */
    def writePlutusFile(path: String, plutusVersion: Language): Unit =
        Utils.writePlutusFile(path, deBruijnedProgram, plutusVersion)

    /** Evaluates the program using the given VM according to the Plutus specification.
      *
      * @throws RuntimeException
      *   on evaluation error
      */
    def evaluate(using vm: PlutusVM): Term =
        vm.evaluateScript(deBruijnedProgram, NoBudgetSpender, NoLogger)

    /** Evaluates the program using the given VM according to the Plutus specification.
      * @return
      *   [[scalus.uplc.eval.Result]] with the evaluation result and the spent budget
      */
    def evaluateDebug(using vm: PlutusVM): Result = vm.evaluateScriptDebug(deBruijnedProgram)

object Program:
    /** Deserializes a program from a double-CBOR-encoded hex string.
      *
      * @param doubleCborHex
      *   the double-CBOR-encoded hex string
      * @return
      *   the program
      */
    def fromDoubleCborHex(doubleCborHex: String): Program =
        DeBruijnedProgram.fromDoubleCborHex(doubleCborHex).toProgram

    /** Deserializes a program from a CBOR-encoded hex string.
      *
      * @param cborHex
      *   the CBOR-encoded hex string
      * @return
      *   the program
      */
    def fromCborHex(cborHex: String): Program =
        DeBruijnedProgram.fromCborHex(cborHex).toProgram

    /** Deserializes a program from a CBOR-encoded byte array.
      * @param cbor
      *   the CBOR-encoded byte array
      * @return
      *   the program
      */
    def fromCbor(cbor: Array[Byte]): Program =
        DeBruijnedProgram.fromCbor(cbor).toProgram

    /** Deserializes a program from a CBOR-encoded [[scalus.uplc.builtin.ByteString]].
      *
      * `cbor` must be exactly one CBOR byte string. A script taken from a transaction can have
      * bytes after its byte string; read it with [[scalus.cardano.ledger.PlutusScript.program]] or
      * [[DeBruijnedProgram.fromCborPrefix]].
      *
      * @param cbor
      *   the CBOR-encoded ByteString
      * @return
      *   the program
      */
    def fromCborByteString(cbor: ByteString): Program =
        DeBruijnedProgram.fromCbor(cbor.bytes).toProgram

    /** Deserializes a program from a flat-encoded byte array.
      *
      * The bytes must hold the program and its filler and nothing else, see
      * [[ProgramFlatCodec.decodeFlat]].
      *
      * @param flatEncoded
      * @return
      */
    def fromFlatEncoded(flatEncoded: Array[Byte]): Program =
        DeBruijnedProgram.fromFlatEncoded(flatEncoded).toProgram

    /** The lowest UPLC version that can carry `term`: 1.1.0 if it uses `constr`/`case`, else 1.0.0.
      * The version a program of a term compiled for a protocol version declares is `versionFor`.
      *
      * The program version gates two things: whether `constr`/`case` are legal syntax (1.1.0), and
      * whether a `case` on `Data` evaluates (1.2.0, from protocol version 12). Builtins are gated
      * by the ledger language and protocol version, never by the program version. So below protocol
      * version 12 the version a PlutusV1/V2 program should declare is a property of its term: a
      * `constr`-free term is valid as 1.0.0 at every protocol version, and a term with
      * `constr`/`case` needs 1.1.0 - which PlutusV1/V2 only carry from the van Rossem hard fork on
      * (`plcVersionsIntroducedIn` in plutus-ledger-api, [[PlutusCoreVersion.availableIn]]).
      * Declaring 1.1.0 on a `constr`-free term would only make it unusable below protocol version
      * 11 and change its hash for nothing; declaring 1.0.0 on a term with `constr`/`case` is
      * rejected by the Plutus decoder, and by [[ProgramFlatCodec.encodeFlat]]. From protocol
      * version 12 the target decides instead, see `versionFor`.
      *
      * PlutusV3 always declares 1.1.0 or later: it had 1.1.0 from the day it was introduced.
      */
    def minVersionFor(term: Term): (Int, Int, Int) =
        if term.usesConstrOrCase then PlutusCoreVersion.v110 else PlutusCoreVersion.v100

    /** The UPLC version a `language` program of `term`, compiled for `targetProtocolVersion`,
      * declares.
      *
      * From protocol version 12 it is 1.2.0 for every language, whatever the term holds, as the
      * Plutus compiler (Plinth) declares 1.2.0 by default. The lowering emits `case` on `Data`
      * there, which evaluates only in a program of 1.2.0, and a `case` does not show whether it is
      * on `Data`. Such a program runs from protocol version 12, the target it was compiled for, and
      * its hash differs from the program of the same term compiled for an earlier target.
      *
      * Below 12 it is the lowest version that can carry the term (`minVersionFor`), and at least
      * 1.1.0 for PlutusV3 and V4. Below protocol version 11 a PlutusV1/V2 term with `constr`/`case`
      * has no version the ledger accepts; the lowering does not emit them there.
      */
    def versionFor(
        language: Language,
        term: Term,
        targetProtocolVersion: MajorProtocolVersion
    ): (Int, Int, Int) = {
        if targetProtocolVersion >= MajorProtocolVersion.dijkstraPV then PlutusCoreVersion.v120
        else
            language match
                case Language.PlutusV1 | Language.PlutusV2 => minVersionFor(term)
                case Language.PlutusV3 | Language.PlutusV4 => PlutusCoreVersion.v110
    }

    /** Wraps `term` in a PlutusV1 program at the lowest version that can carry it, see
      * `minVersionFor`. For a term compiled for protocol version 12, use the overload that takes
      * it.
      */
    def plutusV1(term: Term): Program = Program(minVersionFor(term), term)

    /** Wraps `term`, compiled for `targetProtocolVersion`, in a PlutusV1 program, see `versionFor`
      */
    def plutusV1(term: Term, targetProtocolVersion: MajorProtocolVersion): Program =
        Program(versionFor(Language.PlutusV1, term, targetProtocolVersion), term)

    /** Wraps `term` in a PlutusV2 program at the lowest version that can carry it, see
      * `minVersionFor`. For a term compiled for protocol version 12, use the overload that takes
      * it.
      */
    def plutusV2(term: Term): Program = Program(minVersionFor(term), term)

    /** Wraps `term`, compiled for `targetProtocolVersion`, in a PlutusV2 program, see `versionFor`
      */
    def plutusV2(term: Term, targetProtocolVersion: MajorProtocolVersion): Program =
        Program(versionFor(Language.PlutusV2, term, targetProtocolVersion), term)

    /** Wraps `term` in a PlutusV3 program of 1.1.0. For a term compiled for protocol version 12,
      * use the overload that takes it.
      */
    def plutusV3(term: Term): Program = Program(PlutusCoreVersion.v110, term)

    /** Wraps `term`, compiled for `targetProtocolVersion`, in a PlutusV3 program, see `versionFor`
      */
    def plutusV3(term: Term, targetProtocolVersion: MajorProtocolVersion): Program =
        Program(versionFor(Language.PlutusV3, term, targetProtocolVersion), term)

    /** Parse UPLC program from string using the default version (1, 1, 0) */
    def parseUplc(s: String): Either[String, Program] = UplcParser().parseProgram(s)

    /** Parse UPLC program from string using a specific version */
    def parseUplc(s: String, version: (Int, Int, Int)): Either[String, Program] =
        UplcParser(version).parseProgram(s)

    /** Pretty[Program] instance */
    given Pretty[Program] with
        def pretty(program: Program, style: Style): Doc =
            import Pretty.rainbowChar
            val (major, minor, patch) = program.version
            val openP = rainbowChar('(', 0, style)
            val closeP = rainbowChar(')', 0, style)
            val prefix = openP + Pretty.kw("program", style)
            val versionDoc = text(s"$major.$minor.$patch")
            val termDoc = Pretty[Term].pretty(program.term, style)
            ((prefix & versionDoc & termDoc).nested(2).grouped + closeP).grouped

/** A De Bruijn-indexed program.
  *
  * A De Bruijn-indexed program is a versioned [[Term]] where the variables are indexed using De
  * Bruijn indices. A program must be De Bruijn-indexed before it can be evaluated.
  *
  * @param version
  *   the version of the program
  * @param term
  *   the term of the program
  */
case class DeBruijnedProgram private[uplc] (version: (Int, Int, Int), term: Term):
    def pretty: Doc =
        val (major, minor, patch) = version
        Doc.text("(") + Doc.text("program") + Doc.space + Doc.text(
          s"$major.$minor.$patch"
        ) + Doc.space + term.pretty + Doc.text(")")

    def toProgram: Program = DeBruijn.fromDeBruijnProgram(this)

    /** Checks if two programs are equal.
      *
      * Two programs are equal if their versions are equal and their terms are alpha-equivalent.
      * This means that the names of the variables are not important, only their De Bruijn indices.
      * We use unique negative indices to represent free variables.
      *
      * @param that
      *   the other program
      * @return
      *   true if the programs are alpha-equal, false otherwise
      */
    infix def alphaEq(that: DeBruijnedProgram): Boolean =
        version == that.version && (this.term α_== that.term)

    /** Flat-encoded representation of the program.
      *
      * The flat-encoded representation is a byte array that contains the program in a flat format.
      * This format is used to serialize the program to CBOR. BLS12-381 constants are automatically
      * replaced with uncompress(compressed_bytes) since they have no flat encoding.
      */
    lazy val flatEncoded: Array[Byte] = {
        val prepared = transform.PrepareForSerialization(term)
        ProgramFlatCodec.encodeFlat(DeBruijnedProgram(version, prepared))
    }

    /** CBOR-encoded representation of the program.
      *
      * The CBOR-encoded representation is a byte array that contains the program in a CBOR format.
      */
    lazy val cborEncoded: Array[Byte] = Cbor.encode(flatEncoded).toByteArray

    /** Double CBOR-encoded representation of the program.
      *
      * Cardano uses a double-CBOR encoding for Plutus scripts in many places.
      */
    lazy val doubleCborEncoded: Array[Byte] = Cbor.encode(cborEncoded).toByteArray

    /** Double CBOR-encoded hex string of the program.
      *
      * Cardano uses a double-CBOR encoding for Plutus scripts in many places.
      */
    lazy val doubleCborHex: String = Hex.bytesToHex(doubleCborEncoded)

    /** Applies an argument to the program.
      *
      * @param arg
      *   the argument
      * @return
      *   the program with the argument applied
      */

    infix def $(arg: Term): DeBruijnedProgram = DeBruijnedProgram(version, Term.Apply(term, arg))

    /** Applies a [[scalus.uplc.builtin.Data]] argument to the program.
      *
      * @param arg
      *   the argument
      * @return
      *   the program with the argument applied
      */
    infix def $(arg: Data): DeBruijnedProgram =
        DeBruijnedProgram(version, Term.Apply(term, Const(Constant.Data(arg))))

    /** Applies an argument to the program.
      *
      * @param arg
      *   the argument
      * @return
      *   the program with the argument applied
      */
    def applyArg(arg: Term): DeBruijnedProgram = this $ arg

    /** Applies a [[scalus.uplc.builtin.Data]] argument to the program.
      *
      * @param arg
      *   the argument
      * @return
      *   the program with the argument applied
      */
    def applyArg(arg: Data): DeBruijnedProgram = this $ arg

    /** Pretty-print the program with XTerm syntax highlighting. */
    def prettyXTerm: Doc = Pretty[Program].pretty(toProgram, Style.XTerm)

    /** Show the program as a string. */
    def show: String = pretty.render(TermPrinter.DefaultRenderWidth)

    /** Show the program as a string with XTerm syntax highlighting. */
    def showHighlighted: String = prettyXTerm.render(TermPrinter.DefaultRenderWidth)

    /** Write the program to a Plutus file.
      *
      * @param path
      *   the path to the file
      * @param plutusVersion
      *   the Plutus version (V1 to V4)
      */
    def writePlutusFile(path: String, plutusVersion: Language): Unit =
        Utils.writePlutusFile(path, this, plutusVersion)

    /** Evaluates the program using the given VM according to the Plutus specification.
      *
      * @throws RuntimeException
      *   on evaluation error
      */
    def evaluate(using vm: PlutusVM): Term = vm.evaluateScript(this, NoBudgetSpender, NoLogger)

    /** Evaluates the program using the given VM according to the Plutus specification.
      * @return
      *   [[scalus.uplc.eval.Result]] with the evaluation result and the spent budget
      */
    def evaluateDebug(using vm: PlutusVM): Result = vm.evaluateScriptDebug(this)

object DeBruijnedProgram {

    /** Deserializes a program from a flat-encoded byte array.
      *
      * The bytes must hold the program and its filler and nothing else, see
      * [[ProgramFlatCodec.decodeFlat]]. Use [[fromFlatEncodedWithRemainingBytes]] when other bytes
      * follow the program.
      *
      * @param flatEncoded
      *   the flat-encoded byte array
      * @return
      *   the program
      */
    def fromFlatEncoded(flatEncoded: Array[Byte]): DeBruijnedProgram =
        ProgramFlatCodec.decodeFlat(flatEncoded)

    /** Deserializes a program from a flat-encoded byte array, returning any remaining bytes.
      *
      * @param flatEncoded
      *   the flat-encoded byte array
      * @return
      *   ProgramFlatCodec.DecodeResult
      */
    def fromFlatEncodedWithRemainingBytes(
        flatEncoded: Array[Byte]
    ): ProgramFlatCodec.DecodeResult =
        ProgramFlatCodec.decodeFlatWithRemainingBytes(flatEncoded)

    /** Deserializes a program from a CBOR-encoded byte array.
      *
      * `cbor` must be exactly one CBOR byte string, and the byte string must hold exactly one
      * flat-encoded program, see [[fromFlatEncoded]]. A script taken from a transaction can have
      * bytes after its byte string; read it with [[fromCborPrefix]].
      *
      * @param cbor
      *   the CBOR-encoded byte array
      * @return
      */
    def fromCbor(cbor: Array[Byte]): DeBruijnedProgram =
        fromFlatEncoded(Cbor.decode(cbor).to[Array[Byte]].value)

    /** A program read from the CBOR byte string at the start of some bytes.
      *
      * @param program
      *   the program
      * @param afterCborByteString
      *   the bytes after the CBOR byte string. These are not the bytes after the program inside the
      *   byte string, which [[ProgramFlatCodec.DecodeResult]] holds.
      */
    case class PrefixDecodeResult(program: DeBruijnedProgram, afterCborByteString: Array[Byte])

    /** Deserializes a program from the CBOR byte string at the start of `cbor`, returning the bytes
      * after that byte string.
      *
      * This is how the ledger reads a Plutus script. It ignores the bytes after the byte string in
      * Plutus V1 and V2 scripts and rejects them in later languages;
      * [[scalus.cardano.ledger.PlutusScript.isWellFormed]] applies that rule. As in [[fromCbor]],
      * the byte string must hold exactly one flat-encoded program.
      *
      * @param cbor
      *   bytes that start with a definite-length CBOR byte string holding a flat-encoded program
      * @return
      *   the program and the bytes after the CBOR byte string
      */
    def fromCborPrefix(cbor: Array[Byte]): PrefixDecodeResult = {
        val (flatEncoded, afterCborByteString) =
            scalus.serialization.cbor.Cbor.unwrapCborByteString(cbor)
        PrefixDecodeResult(fromFlatEncoded(flatEncoded), afterCborByteString)
    }

    /** Deserializes a program from a CBOR-encoded byte array, returning the bytes after the program
      * inside the CBOR byte string.
      *
      * `cbor` must be exactly one CBOR byte string. For the bytes after the byte string, use
      * [[fromCborPrefix]].
      *
      * @param cbor
      *   the CBOR-encoded byte array
      * @return
      *   the program, with the bytes after its padding as the remainder
      */
    def fromCborWithRemainingBytes(
        cbor: Array[Byte]
    ): ProgramFlatCodec.DecodeResult =
        fromFlatEncodedWithRemainingBytes(Cbor.decode(cbor).to[Array[Byte]].value)

    /** Deserializes a program from a double CBOR-encoded byte array.
      *
      * @param cbor
      *   the CBOR-encoded hex string
      * @return
      *   the program
      */
    def fromDoubleCbor(cbor: Array[Byte]): DeBruijnedProgram =
        fromCbor(Cbor.decode(cbor).to[Array[Byte]].value)

    /** Deserializes a program from a double-CBOR-encoded hex string.
      *
      * @param doubleCborHex
      *   the double-CBOR-encoded hex string
      * @return
      *   the program
      */
    def fromDoubleCborHex(doubleCborHex: String): DeBruijnedProgram =
        fromDoubleCbor(doubleCborHex.hexToBytes)

    /** Deserializes a program from a CBOR-encoded hex string.
      *
      * @param cborHex
      *   the CBOR-encoded hex string
      * @return
      *   the program
      */
    def fromCborHex(cborHex: String): DeBruijnedProgram =
        fromCbor(cborHex.hexToBytes)

    given Flat[DeBruijnedProgram] with
        val fn = summon[Flat[Natural]]
        def bitSize(a: DeBruijnedProgram): Int =
            fn.bitSize(Natural(BigInt(a.version._1))) +
                fn.bitSize(Natural(BigInt(a.version._2))) +
                fn.bitSize(Natural(BigInt(a.version._3))) +
                summon[Flat[Term]].bitSize(a.term)

        def encode(a: DeBruijnedProgram, enc: EncoderState): Unit =
            fn.encode(Natural(BigInt(a.version._1)), enc)
            fn.encode(Natural(BigInt(a.version._2)), enc)
            fn.encode(Natural(BigInt(a.version._3)), enc)
            flat.encode(a.term, enc)

        def decode(decoder: DecoderState): DeBruijnedProgram =
            val v1 = versionComponent(decoder)
            val v2 = versionComponent(decoder)
            val v3 = versionComponent(decoder)
            val term = flat.decode[Term](decoder)
            DeBruijnedProgram((v1, v2, v3), term)

        /** A component of the program version, see [[PlutusCoreVersion.component]] */
        private def versionComponent(decoder: DecoderState): Int =
            PlutusCoreVersion.component(fn.decode(decoder).n)

}
