package scalus.cardano.ledger

import io.bullet.borer.*
import io.bullet.borer.derivation.ArrayBasedCodecs.*
import org.typelevel.paiges.Doc
import scalus.utils.{Pretty, Style}

/** Represents an anchor in the Cardano blockchain.
  *
  * An anchor contains a URL and a data hash that can be used to verify the data retrieved from the
  * URL.
  *
  * @param url
  *   The URL where the data can be retrieved
  * @param dataHash
  *   A 32-byte hash of the data
  */
case class Anchor(url: String, dataHash: DataHash) derives Codec:
    /** Validate the URL length */
    LedgerBounds.requireTextBytes("Anchor URL", url, 128)

    override def toString: String = s"Anchor($url, ${dataHash.toHex})"

object Anchor:
    /** Used by the derived decoder */
    private given Decoder[String] = Decoder(LedgerStrings.readText(_))

    import Doc.*
    import Pretty.inParens

    /** Ordering matches Haskell's derived Ord: compare url first, then dataHash */
    given Ordering[Anchor] = Ordering.by(a => (a.url, a.dataHash))

    /** Pretty prints Anchor as url + hash */
    given Pretty[Anchor] with
        def pretty(a: Anchor, style: Style): Doc =
            text("Anchor") + inParens(text(a.url) + text(", ") + text(a.dataHash.toHex))
