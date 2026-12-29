package scalus.cardano.ledger

import io.bullet.borer.*
import io.bullet.borer.Tag.EmbeddedCBOR
import org.typelevel.paiges.Doc.text
import scalus.utils.Pretty
import scalus.utils.Pretty.{ctr, inParens}
import scalus.uplc.builtin.ByteString

/** Represents a reference to a script in Cardano */
case class ScriptRef(script: Script)

object ScriptRef:
    /** CBOR encoder for ScriptRef */
    given Encoder[ScriptRef] with
        def write(w: Writer, value: ScriptRef): Writer =
            // Tag 24 is used for embedded CBOR
            w.writeTag(EmbeddedCBOR)

            // Serialize the script to CBOR bytes; this encoder writes the original bytes of a
            // native script, which borer's validating writer rejects
            val scriptBytes = scalus.serialization.cbor.Cbor.encode(value.script)

            // Write the bytes
            w.writeBytes(scriptBytes)
            w

    /** CBOR decoder for ScriptRef: the script embedded in tag 24 reads as at the protocol version
      * (see [[Script.decoder]]).
      */
    given decoder(using pv: ProtocolVersion): Decoder[ScriptRef] = Decoder { r =>
        // Check for tag 24 (embedded CBOR)
        val tag = r.readTag()
        if tag != EmbeddedCBOR then r.validationFailure(s"Expected tag 24 for ScriptRef, got $tag")

        // Read the embedded CBOR bytes
        val bytes = r.read[ByteString]().bytes

        // Parse the bytes as a Script, keeping the bytes of a native script
        ScriptRef(Script.fromCbor(bytes, pv))
    }

    /** The given decoder of Scalus 1.5, kept under its name for compiled code. It reads at protocol
      * version 9.
      */
    @deprecated("use ScriptRef.decoder, which takes the protocol version", "1.5.0")
    object given_Decoder_ScriptRef extends Decoder[ScriptRef]:
        def read(r: Reader): ScriptRef = decoder(using ProtocolVersion.conwayPV).read(r)

    /** Pretty prints ScriptRef with script hash (concise) or full hex (detailed) */
    given Pretty[ScriptRef] = Pretty.instanceWithDetailed(
      concise = (ref, style) => Pretty[Script].pretty(ref.script, style),
      detailed = (ref, style) =>
          ref.script match
              case Script.Native(s) =>
                  ctr("Native", style) + inParens(Pretty[Timelock].pretty(s, style))
              case Script.PlutusV1(s) =>
                  ctr("PlutusV1", style) + inParens(text(s.toHex))
              case Script.PlutusV2(s) =>
                  ctr("PlutusV2", style) + inParens(text(s.toHex))
              case Script.PlutusV3(s) =>
                  ctr("PlutusV3", style) + inParens(text(s.toHex))
              case Script.PlutusV4(s) =>
                  ctr("PlutusV4", style) + inParens(text(s.toHex))
    )
