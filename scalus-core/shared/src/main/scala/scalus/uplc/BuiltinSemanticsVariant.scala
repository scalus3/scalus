package scalus.uplc

import scalus.cardano.ledger.*

/** The builtin semantics variants of Plutus (`BuiltinSemanticsVariant DefaultFun` in plutus-core).
  * A variant fixes how each builtin reads its arguments and what it costs; the ledger picks one
  * from the language and the protocol version (see
  * [[BuiltinSemanticsVariant.fromProtocolAndPlutusVersion]]).
  *
  *   - A: PlutusV1 and V2 before protocol version 9.
  *   - B, C: PlutusV1 and V2 (B) and PlutusV3 (C) at protocol versions 9 and 10.
  *   - D, E: PlutusV1 and V2 (D) and PlutusV3 (E) at protocol version 11.
  *   - F, G: PlutusV1 and V2 (F) and PlutusV3 and V4 (G) from protocol version 12. They are D and E
  *     without the bounds on integer arguments, and cost as D and E.
  */
enum BuiltinSemanticsVariant:
    case A, B, C, D, E, F, G

object BuiltinSemanticsVariant:

    def fromProtocolAndPlutusVersion(
        protocolVersion: ProtocolVersion,
        plutusLedgerLanguage: Language
    ): BuiltinSemanticsVariant = fromProtocolAndPlutusVersion(
      MajorProtocolVersion(protocolVersion.major),
      plutusLedgerLanguage
    )

    /** The variant of a script of `plutusLedgerLanguage` at `protocolVersion`, as the
      * `EvaluationContext` of each language in plutus-ledger-api chooses it.
      *
      * @throws IllegalArgumentException
      *   if the language is not available at the protocol version
      */
    def fromProtocolAndPlutusVersion(
        protocolVersion: MajorProtocolVersion,
        plutusLedgerLanguage: Language
    ): BuiltinSemanticsVariant =
        (protocolVersion, plutusLedgerLanguage) match
            case (pv, Language.PlutusV1 | Language.PlutusV2) =>
                if pv < MajorProtocolVersion.changPV then BuiltinSemanticsVariant.A
                else if pv < MajorProtocolVersion.vanRossemPV then BuiltinSemanticsVariant.B
                else if pv < MajorProtocolVersion.dijkstraPV then BuiltinSemanticsVariant.D
                else BuiltinSemanticsVariant.F
            case (pv, Language.PlutusV3) if pv >= MajorProtocolVersion.dijkstraPV =>
                BuiltinSemanticsVariant.G
            case (pv, Language.PlutusV3) if pv >= MajorProtocolVersion.vanRossemPV =>
                BuiltinSemanticsVariant.E
            case (pv, Language.PlutusV3) if pv >= MajorProtocolVersion.changPV =>
                BuiltinSemanticsVariant.C
            case (pv, Language.PlutusV4) if pv >= MajorProtocolVersion.dijkstraPV =>
                BuiltinSemanticsVariant.G
            case _ =>
                throw new IllegalArgumentException(
                  s"Unsupported protocol version and Plutus language combination $protocolVersion $plutusLedgerLanguage"
                )
