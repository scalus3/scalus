package scalus.statemachine

import scalus.compiler.{Compile, Ignore, OnChainSubstitute}
import scalus.compiler.sir.RemovedByPass
import scalus.cardano.onchain.plutus.prelude.*
import scalus.cardano.onchain.plutus.v1.{PosixTime, PubKeyHash}
import scalus.uplc.builtin.Data

/** The context of a step: its operations are the lines of a step that have an effect.
  *
  * On the JVM a context collects what the step asks for ([[CollectingContext]]). In SIR a call of
  * an operation is a call of a function of [[StepContextOps]] with the context as its first
  * argument, which the pass [[ThreadStepContext]] removes.
  *
  * An operation that rejects the step, `requireThat` or `observe`, gives `None` on the JVM. Any
  * other code that fails, as `require` or `fail` of the prelude does, throws there: the step has no
  * result. On chain both fail the script.
  */
@Compile
@OnChainSubstitute(StepContextOps)
trait StepContext {
    @Ignore def requireThat(condition: Boolean): Unit
    @Ignore def requireAuthorizedBy(who: PubKeyHash): Unit
    @Ignore def requireBefore(time: PosixTime): Unit
    @Ignore def requireAfter(time: PosixTime): Unit
    @Ignore def transfer(to: PubKeyHash, amount: BigInt): Unit
    @Ignore def observe(index: BigInt): Data
}

/** What runs a step: an [[Env]] is one. */
@Compile
@OnChainSubstitute(StepContextOps)
trait StepRunner { self: Env =>

    /** The result of a step whose lines are `body`, or `None` where an operation rejects it. What
      * other code of the lines throws is thrown.
      */
    @Ignore def runStep[S](body: StepContext => Option[S]): Option[Step[S]] = {
        val context = new CollectingContext(self)
        try
            val next = body(context)
            Option.Some(Step(next, context.requires, context.transfers))
        catch case _: CollectingContext.Rejected => Option.None
    }
}

/** The operations as SIR has them before the pass. None is run: the pass replaces each call, and a
  * program compiled without [[ThreadStepContext]] is refused.
  */
@Compile
object StepContextOps {

    private inline def beforeThePass[A]: A = RemovedByPass.removedBy[A]("ThreadStepContext")

    def requireThat(self: Data, condition: Boolean): Unit = beforeThePass
    def requireAuthorizedBy(self: Data, who: PubKeyHash): Unit = beforeThePass
    def requireBefore(self: Data, time: PosixTime): Unit = beforeThePass
    def requireAfter(self: Data, time: PosixTime): Unit = beforeThePass
    def transfer(self: Data, to: PubKeyHash, amount: BigInt): Unit = beforeThePass
    def observe(self: Data, index: BigInt): Data = beforeThePass
    def runStep[S](self: Env, body: StepContext => Option[S]): Option[Step[S]] = beforeThePass
}

/** The context of a step on the JVM. */
final class CollectingContext(env: Env) extends StepContext {
    private var required: List[Requirement] = List.Nil
    private var transferred: List[Transfer] = List.Nil

    /** What the step requires, the last line first. */
    def requires: List[Requirement] = required

    /** What the step transfers, the last line first. */
    def transfers: List[Transfer] = transferred

    def requireThat(condition: Boolean): Unit =
        if !condition then throw new CollectingContext.Rejected
    def requireAuthorizedBy(who: PubKeyHash): Unit =
        required = List.Cons(Requirement.AuthorizedBy(who), required)
    def requireBefore(time: PosixTime): Unit =
        required = List.Cons(Requirement.Before(time), required)
    def requireAfter(time: PosixTime): Unit =
        required = List.Cons(Requirement.After(time), required)
    def transfer(to: PubKeyHash, amount: BigInt): Unit =
        transferred = List.Cons(Transfer(to, amount), transferred)
    def observe(index: BigInt): Data = env.observations.get(index) match
        case Option.Some(value) => value
        case Option.None        => throw new CollectingContext.Rejected
}

object CollectingContext {

    /** An operation of the step rejected it. */
    final class Rejected extends RuntimeException(null, null, false, false)
}

/** A step whose lines are `body`: its result, or `None` where an operation, `requireThat` or
  * `observe`, rejects it.
  *
  * A line that fails in another way, as `require` or `fail` of the prelude does, throws on the JVM.
  * So a check of the step is written with `requireThat`.
  */
inline def machine[S](env: Env)(inline body: StepContext ?=> Option[S]): Option[Step[S]] =
    env.runStep(context => body(using context))

inline def requireThat(condition: Boolean)(using context: StepContext): Unit =
    context.requireThat(condition)
inline def requireAuthorizedBy(who: PubKeyHash)(using context: StepContext): Unit =
    context.requireAuthorizedBy(who)
inline def requireBefore(time: PosixTime)(using context: StepContext): Unit =
    context.requireBefore(time)
inline def requireAfter(time: PosixTime)(using context: StepContext): Unit =
    context.requireAfter(time)
inline def transfer(to: PubKeyHash, amount: BigInt)(using context: StepContext): Unit =
    context.transfer(to, amount)
inline def observe(index: BigInt)(using context: StepContext): Data =
    context.observe(index)

/** The step leaves this state. */
inline def continue[S](state: S): Option[S] = Option.Some(state)

/** The step ends the machine. */
inline def finish[S]: Option[S] = Option.None
