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

    /** Plutus `ensurableInteger`: variants D and E, of protocol version 11, unlift some integer
      * arguments as `CInteger`, which fails on an integer outside -2^262143 to 2^262143 - 1.
      * Variants F and G, of protocol version 12, do not.
      */
    private[uplc] def ensurableInteger: Boolean = this match
        case D | E             => true
        case A | B | C | F | G => false

    /** Plutus `ensurableByteString`: variants D to G, of protocol version 11 and later, unlift some
      * bytestring arguments as `CByteString`, which fails on a bytestring of more than 65536 bytes,
      * and take the other forms of the builtins that protocol version 11 changed, gated the same
      * way: `Int` shift amounts, a `Word64` `constrData` index, bounded `scalarMul` scalars and
      * `writeBits` inputs. Their strings cost by byte length too, which Plutus selects per variant,
      * for the same variants.
      */
    private[uplc] def ensurableByteString: Boolean = this match
        case D | E | F | G => true
        case A | B | C     => false

    /** Whether `fun` is total in this variant, i.e. guaranteed to succeed for all well-typed
      * inputs: `DefaultFun.isTotal`, except that a builtin whose arguments this variant does not
      * bound is total here. `addInteger` is total in A to C, F and G but not in D and E, and
      * `sha2_256` in A to C but not in D to G.
      */
    def isTotal(fun: DefaultFun): Boolean = {
        fun.totalForAnyArgumentSize &&
        !(ensurableInteger && fun.hasBoundedIntegerArgument) &&
        !(ensurableByteString && fun.hasBoundedByteStringArgument)
    }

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

    /** The variants a script of `plutusLedgerLanguage` compiled for `protocolVersion` can run
      * under.
      *
      * The ledger evaluates a script under the variant of the protocol version current at the time,
      * not of the one it was compiled for, and the protocol version only grows. So the script runs
      * under the variant of `protocolVersion` and of every later protocol version known here (from
      * the one that introduces the language, if `protocolVersion` is earlier). Never empty.
      */
    def fromProtocolAndPlutusVersionOn(
        protocolVersion: MajorProtocolVersion,
        plutusLedgerLanguage: Language
    ): Set[BuiltinSemanticsVariant] = {
        val introduced = plutusLedgerLanguage.introducedInVersion
        val first = if protocolVersion >= introduced then protocolVersion else introduced
        val last =
            if first >= MajorProtocolVersion.dijkstraPV then first
            else MajorProtocolVersion.dijkstraPV
        (first.version to last.version)
            .map(v => fromProtocolAndPlutusVersion(MajorProtocolVersion(v), plutusLedgerLanguage))
            .toSet
    }
