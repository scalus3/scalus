package scalus.uplc

import scalus.cardano.ledger.{Language, MajorProtocolVersion}

import scala.math.Ordering.Implicits.infixOrderingOps

/** The Plutus Core language versions: the `(major, minor, patch)` that a program declares.
  *
  * The version decides what a program may hold and how it is evaluated:
  *   - `constr` and `case` need 1.1.0 or later. The flat decoder rejects them below it.
  *   - `case` on a `Data.Constr` needs 1.2.0 and protocol version 12. Below either, it fails.
  *   - A script of a ledger language may declare only the versions in [[availableIn]], checked
  *     before the script runs. Another version is a phase 2 failure.
  *
  * Builtins, their semantics and their costs depend on the ledger language and the protocol
  * version, not on the Plutus Core version.
  *
  * As `PlutusCore.Version` in plutus-core, and `plcVersionsIntroducedIn` in plutus-ledger-api
  * (`PlutusLedgerApi/Common/Versions.hs`), plutus 1.71.0.0 and later.
  */
object PlutusCoreVersion {

    /** 1.0.0, the first version */
    val v100: (Int, Int, Int) = (1, 0, 0)

    /** 1.1.0: `constr` and `case` (CIP-85) */
    val v110: (Int, Int, Int) = (1, 1, 0)

    /** 1.2.0: `case` on a `Data.Constr`, from protocol version 12 */
    val v120: (Int, Int, Int) = (1, 2, 0)

    /** The latest version. An evaluation of a term that comes without its program assumes it. */
    val latest: (Int, Int, Int) = v120

    /** The released versions */
    val known: Set[(Int, Int, Int)] = Set(v100, v110, v120)

    /** The versions a script of `language` may declare at `protocolVersion`
      * (`plcVersionsAvailableIn` in plutus-ledger-api)
      */
    def availableIn(
        language: Language,
        protocolVersion: MajorProtocolVersion
    ): Set[(Int, Int, Int)] = {
        introducedIn(language)
            .collect {
                case (introduced, versions) if introduced <= protocolVersion => versions
            }
            .flatten
            .toSet
    }

    /** Whether a `case` on a `Data.Constr` evaluates in a program of `version` at `protocolVersion`
      * (`defaultCaserBuiltinFor` in plutus-ledger-api). Otherwise it fails.
      */
    def casesOnData(version: (Int, Int, Int), protocolVersion: MajorProtocolVersion): Boolean =
        protocolVersion >= MajorProtocolVersion.dijkstraPV && version >= v120

    /** A component of a version as Scalus holds it. Plutus holds a `Natural` of any size; one too
      * large for an `Int` is kept as `Int.MaxValue`, not wrapped: the version stays unknown, and it
      * still compares with the known versions as in Plutus, such as with 1.1.0 for `constr` and
      * `case`. The exact value is lost: such a program prints and re-encodes with `Int.MaxValue`.
      * It runs at no protocol version, and a script keeps its original bytes and hash.
      */
    private[uplc] def component(n: BigInt): Int =
        if n.isValidInt then n.toInt else Int.MaxValue

    /** The protocol version that introduced each Plutus Core version for `language` */
    private def introducedIn(
        language: Language
    ): Seq[(MajorProtocolVersion, Set[(Int, Int, Int)])] =
        language match
            case Language.PlutusV1 =>
                Seq(
                  MajorProtocolVersion.alonzoPV -> Set(v100),
                  MajorProtocolVersion.vanRossemPV -> Set(v110),
                  MajorProtocolVersion.dijkstraPV -> Set(v120)
                )
            case Language.PlutusV2 =>
                Seq(
                  MajorProtocolVersion.vasilPV -> Set(v100),
                  MajorProtocolVersion.vanRossemPV -> Set(v110),
                  MajorProtocolVersion.dijkstraPV -> Set(v120)
                )
            case Language.PlutusV3 =>
                Seq(
                  MajorProtocolVersion.changPV -> Set(v100, v110),
                  MajorProtocolVersion.dijkstraPV -> Set(v120)
                )
            case Language.PlutusV4 =>
                Seq(MajorProtocolVersion.dijkstraPV -> Set(v100, v110, v120))
}
