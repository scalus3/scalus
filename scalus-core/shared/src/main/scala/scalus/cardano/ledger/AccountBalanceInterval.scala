package scalus.cardano.ledger

import io.bullet.borer.*
import org.typelevel.paiges.Doc
import scalus.utils.{Pretty, Style}

/** The interval that the balance of an account must lie in, from protocol version 12: an
  * `account_balance_interval` of keys 26 and 27 of a transaction body. The lower bound is
  * inclusive, the upper bound exclusive.
  *
  * Upstream: `AccountBalanceInterval` in cardano-ledger `Dijkstra/Scripts.hs`.
  */
enum AccountBalanceInterval {

    /** A balance of at least `lower`: `[lower, null]` */
    case LowerBound(lower: Coin)

    /** A balance below `upper`: `[null, upper]` */
    case UpperBound(upper: Coin)

    /** A balance of at least `lower` and below `upper`: `[lower, upper]` */
    case BothBounds(lower: Coin, upper: Coin)

    /** A balance of exactly `balance`: a coin */
    case Exact(balance: Coin)
}

object AccountBalanceInterval {

    // Java names a case of a Scala 3 enum only through the module class, so these forward as
    // static methods, `AccountBalanceInterval.lowerBound(lower)`.

    /** [[LowerBound]], for Java. */
    def lowerBound(lower: Coin): AccountBalanceInterval = LowerBound(lower)

    /** [[UpperBound]], for Java. */
    def upperBound(upper: Coin): AccountBalanceInterval = UpperBound(upper)

    /** [[BothBounds]], for Java. */
    def bothBounds(lower: Coin, upper: Coin): AccountBalanceInterval = BothBounds(lower, upper)

    /** [[Exact]], for Java. */
    def exact(balance: Coin): AccountBalanceInterval = Exact(balance)

    /** The CBOR of an interval, as the ledger's `EncCBOR` and `DecCBOR`: a coin is an exact
      * balance; anything else is an array of two bounds, either of which may be null, but not both.
      * The array may have an indefinite length.
      */
    given Codec[AccountBalanceInterval] = Codec(
      Encoder { (w, interval) =>
          interval match
              case LowerBound(lower)        => w.writeArrayHeader(2).write(lower).writeNull()
              case UpperBound(upper)        => w.writeArrayHeader(2).writeNull().write(upper)
              case BothBounds(lower, upper) => w.writeArrayHeader(2).write(lower).write(upper)
              case Exact(balance)           => w.write(balance)
      },
      Decoder { r =>
          if r.hasInt || r.hasLong then Exact(r.read[Coin]())
          else
              val definite = r.hasArrayHeader
              if definite then
                  val size = r.readArrayHeader()
                  if size != 2 then
                      r.validationFailure(s"AccountBalanceInterval has 2 bounds, got $size")
              else r.readArrayStart()
              def bound(): Option[Coin] = if r.tryReadNull() then None else Some(r.read[Coin]())
              val lower = bound()
              val upper = bound()
              if !definite && !r.tryReadBreak() then
                  r.validationFailure("AccountBalanceInterval has 2 bounds, got more")
              (lower, upper) match
                  case (Some(l), Some(u)) => BothBounds(l, u)
                  case (Some(l), None)    => LowerBound(l)
                  case (None, Some(u))    => UpperBound(u)
                  case (None, None) =>
                      r.validationFailure("Both interval bounds cannot be nil.")
      }
    )

    import Doc.*
    import Pretty.formatAda

    /** Pretty prints an interval as `>= lower`, `< upper`, `>= lower, < upper` or `== balance`, in
      * ADA
      */
    given Pretty[AccountBalanceInterval] with
        def pretty(a: AccountBalanceInterval, style: Style): Doc =
            def ada(coin: Coin) = Pretty.lit(text(formatAda(coin.value)), style)
            a match
                case LowerBound(lower) => text(">=") & ada(lower)
                case UpperBound(upper) => text("<") & ada(upper)
                case BothBounds(lower, upper) =>
                    text(">=") & ada(lower) + comma & text("<") & ada(upper)
                case Exact(balance) => text("==") & ada(balance)
}
