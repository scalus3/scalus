package scalus.statemachine

import scalus.compiler.{Compile, UplcRepr, UplcRepresentation}
import scalus.cardano.onchain.plutus.prelude.*
import scalus.cardano.onchain.plutus.v1.{PosixTime, PubKeyHash}
import scalus.uplc.builtin.Data

/** What a function with an operation in it returns after the pass, where it returns a value: the
  * value, and what the step has asked for so far. Generic code returns one of a type it does not
  * know, as `map` with an operation in its function does, so the form does not depend on `A`.
  */
@UplcRepr(UplcRepresentation.UplcConstrOnTypeVarRepr)
case class Returned[+A](value: A, out: Out)

@Compile
object Returned

/** The operations as the pass puts them: functions of what the step has asked for so far. */
@Compile
object StepThreaded {

    def requireAuthorizedBy(who: PubKeyHash, out: Out): Out =
        Out(List.Cons(Requirement.AuthorizedBy(who), out.requires), out.transfers)

    def requireBefore(time: PosixTime, out: Out): Out =
        Out(List.Cons(Requirement.Before(time), out.requires), out.transfers)

    def requireAfter(time: PosixTime, out: Out): Out =
        Out(List.Cons(Requirement.After(time), out.requires), out.transfers)

    def transfer(to: PubKeyHash, amount: BigInt, out: Out): Out =
        Out(out.requires, List.Cons(Transfer(to, amount), out.transfers))

    def observe(index: BigInt, env: Env): Data = env.observations.at(index)

    def start(env: Env): Out = Out(List.Nil, List.Nil)

    def accepted[S](next: Option[S], out: Out): Option[Step[S]] =
        Option.Some(Step(next, out.requires, out.transfers))

    def returned[A](value: A, out: Out): Returned[A] = Returned(value, out)
}
