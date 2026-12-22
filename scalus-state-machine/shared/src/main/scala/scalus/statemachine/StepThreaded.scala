package scalus.statemachine

import scalus.compiler.Compile
import scalus.cardano.onchain.plutus.prelude.*
import scalus.cardano.onchain.plutus.v1.{PosixTime, PubKeyHash}
import scalus.uplc.builtin.Data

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
}
