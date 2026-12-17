package scalus.statemachine

import scalus.compiler.Compile
import scalus.cardano.onchain.plutus.prelude.*
import scalus.cardano.onchain.plutus.v1.{PosixTime, PubKeyHash}
import scalus.uplc.builtin.{Data, FromData, ToData}
import scalus.uplc.builtin.Data.toData

/** What a step requires of whoever takes it. It gives nothing back to the code of the step. */
enum Requirement:
    case AuthorizedBy(who: PubKeyHash)
    case Before(time: PosixTime)
    case After(time: PosixTime)

@Compile
object Requirement {
    given FromData[Requirement] = FromData.derived
    given ToData[Requirement] = ToData.derived
}

/** An amount that a step transfers. Lovelace for now
  * (docs/design/verification-details/state-machine.md, `Value`).
  */
case class Transfer(to: PubKeyHash, amount: BigInt) derives FromData, ToData

@Compile
object Transfer

/** What a step observes on chain. A placeholder: what it has and how a step names an observation is
  * open (state-machine.md, open question 9).
  */
case class Env(observations: List[Data]) derives FromData, ToData

@Compile
object Env

/** What the lines of a step have asked for so far, the last line first. */
case class Out(requires: List[Requirement], transfers: List[Transfer])

@Compile
object Out {
    val empty: Out = Out(List.Nil, List.Nil)
}

/** What a line of a step gives back, and what has been asked for after it. */
case class Ran[A](value: A, out: Out)

@Compile
object Ran

/** The result of a step that is accepted.
  *
  * @param next
  *   the next state, or `None` where the machine ends
  * @param requires
  *   what the step requires, the last line first
  * @param transfers
  *   what the step transfers, the last line first
  */
case class Step[S](next: Option[S], requires: List[Requirement], transfers: List[Transfer])

@Compile
object Step {
    // Written by hand: `ToData.derived` does not take a case class with a type parameter.
    given [S: ToData]: ToData[Step[S]] = (s: Step[S]) =>
        Data.Constr(0, List(s.next.toData, s.requires.toData, s.transfers.toData))
}
