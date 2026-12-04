package scalus.utils

import scalus.cardano.ledger.Language
import scalus.cardano.ledger.Language.*
import scalus.uplc.DeBruijnedProgram
import scalus.uplc.PlutusCoreVersion
import scalus.uplc.Program
import upickle.default.*

import java.nio.file.*

case class PlutusTextEnvelope(`type`: String, description: String, cborHex: String)
    derives ReadWriter

object Utils:
    export Hex.bytesToHex
    export Hex.hexToBytes
    // First character to lowercase
    def lowerFirst(s: String): String =
        if s == null || s.length == 0 || !s.charAt(0).isUpper then s
        else s.updated(0, s.charAt(0).toLower)

    def sha2_256(bytes: Array[Byte]): Array[Byte] =
        val digest = java.security.MessageDigest.getInstance("SHA-256")
        digest.update(bytes)
        digest.digest()

    def sha2_512(bytes: Array[Byte]): Array[Byte] =
        val digest = java.security.MessageDigest.getInstance("SHA-512")
        digest.update(bytes)
        digest.digest()

    def writePlutusFile(
        path: String,
        program: DeBruijnedProgram,
        plutusVersion: Language
    ): Unit =
        val content = programToPlutusFileContent(program, plutusVersion)
        Files.write(Paths.get(path), content.getBytes("UTF-8"))

    def programToPlutusFileContent(
        program: DeBruijnedProgram,
        plutusVersion: Language
    ): String =
        write(PlutusTextEnvelope(envelopeType(plutusVersion), "", program.doubleCborHex))

    /** The text envelope type of a script, as cardano-api names it (`HasTextEnvelope (Script lang)`
      * in `Cardano.Api.Plutus.Internal.Script`)
      */
    private def envelopeType(plutusVersion: Language): String = plutusVersion match
        case PlutusV1 => "PlutusScriptV1"
        case PlutusV2 => "PlutusScriptV2"
        case PlutusV3 => "PlutusScriptV3"
        case PlutusV4 => "PlutusScriptV4"

    private val supportedEnvelopeTypes: Set[String] = Language.values.map(envelopeType).toSet

    def readPlutusFileContent(content: String): Program =
        val envelope = read[PlutusTextEnvelope](content)
        if !supportedEnvelopeTypes.contains(envelope.`type`) then
            throw new IllegalArgumentException(
              s"Unsupported Plutus text envelope type '${envelope.`type`}', " +
                  s"expected one of ${supportedEnvelopeTypes.mkString(", ")}"
            )
        val program = Program.fromDoubleCborHex(envelope.cborHex)
        // Every released Plutus Core version, whatever the envelope type: which versions a script
        // may declare depends on the protocol version too (PlutusCoreVersion.availableIn), and is
        // checked when it runs. A 1.1.0 V1 script, for example, runs only from protocol
        // version 11, and a 1.2.0 script only from 12, but both are valid and readable here.
        val supportedVersions: Set[(Int, Int, Int)] = PlutusCoreVersion.known
        if !supportedVersions.contains(program.version) then
            throw new IllegalArgumentException(
              s"Unsupported Plutus Core version ${program.version}, " +
                  s"expected one of ${supportedVersions.mkString(", ")}"
            )
        program

    def readPlutusFile(path: String): Program =
        val content = new String(Files.readAllBytes(Paths.get(path)), "UTF-8")
        readPlutusFileContent(content)
