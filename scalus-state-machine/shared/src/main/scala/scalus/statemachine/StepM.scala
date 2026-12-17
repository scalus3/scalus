package scalus.statemachine

import cps.*
import scalus.compiler.Compile
import scalus.cardano.onchain.plutus.prelude.*
import scalus.cardano.onchain.plutus.v1.{PosixTime, PubKeyHash}
import scalus.uplc.builtin.Data

/** A line that gives nothing back: a requirement, a transfer. It reads `Env`, adds to `Out`, and
  * may reject (`None`). Not `Read[Unit]`: a `Unit` in a field of a type parameter does not lower to
  * UPLC, and this shape costs less.
  */
type Line = (Env, Out) => Option[Out]

/** A line that gives a value back: a read. */
type Read[A] = (Env, Out) => Option[Ran[A]]

/** The monad of a step's lines, for dotty-cps-async's transform.
  *
  * It is a class and no alias of a function type: the transform takes a shifted method whose result
  * is a function for an asynchronous function. The `machine` macro removes it, so no value of it is
  * in the code that is compiled. Its instance of `CpsMonad` is the meaning of a step's lines, and
  * what the macro's result is tested against.
  */
final class StepM[A](val run: Read[A])

object StepM {

    given stepMonad: CpsMonad[StepM] with CpsPureMonadInstanceContext[StepM] with {
        override def pure[A](a: A): StepM[A] = StepM((_, out) => Option.Some(Ran(a, out)))
        override def map[A, B](fa: StepM[A])(f: A => B): StepM[B] = StepM((env, out) =>
            fa.run(env, out) match
                case Option.None    => Option.None
                case Option.Some(r) => Option.Some(Ran(f(r.value), r.out))
        )
        override def flatMap[A, B](fa: StepM[A])(f: A => StepM[B]): StepM[B] = StepM((env, out) =>
            fa.run(env, out) match
                case Option.None    => Option.None
                case Option.Some(r) => f(r.value).run(env, r.out)
        )
    }

    /** A line as a value of the monad. The `machine` macro calls the line itself. */
    def line(l: Line): StepM[Unit] = StepM((env, out) =>
        l(env, out) match
            case Option.None       => Option.None
            case Option.Some(out2) => Option.Some(Ran((), out2))
    )

    /** A read as a value of the monad. The `machine` macro calls the read itself. */
    def read[A](r: Read[A]): StepM[A] = StepM(r)

    /** A step written with the monad, run. What `machine` makes of the same lines must agree. */
    def run[S](env: Env)(m: StepM[Option[S]]): Option[Step[S]] =
        m.run(env, Out.empty) match
            case Option.None    => Option.None
            case Option.Some(r) => Option.Some(Step(r.value, r.out.requires, r.out.transfers))
}

/** The operations of a step. These are compiled; a developer calls the functions of the same names
  * without the last letter, which reflect them.
  *
  * A requirement gives nothing back, and is a [[Line]]. A read gives a value back, and is a
  * [[Read]].
  */
@Compile
object StepOps {

    def requireL(condition: Boolean): Line = (env, out) =>
        if condition then Option.Some(out) else Option.None

    def requireAuthorizedByL(who: PubKeyHash): Line = (env, out) =>
        Option.Some(Out(List.Cons(Requirement.AuthorizedBy(who), out.requires), out.transfers))

    def requireBeforeL(time: PosixTime): Line = (env, out) =>
        Option.Some(Out(List.Cons(Requirement.Before(time), out.requires), out.transfers))

    def requireAfterL(time: PosixTime): Line = (env, out) =>
        Option.Some(Out(List.Cons(Requirement.After(time), out.requires), out.transfers))

    def transferL(to: PubKeyHash, amount: BigInt): Line = (env, out) =>
        Option.Some(Out(out.requires, List.Cons(Transfer(to, amount), out.transfers)))

    /** A read: the observation at `index`. The step is rejected where `Env` has none there. */
    def observeR(index: BigInt): Read[Data] = (env, out) =>
        env.observations.get(index) match
            case Option.None    => Option.None
            case Option.Some(d) => Option.Some(Ran(d, out))

    /** `f` for each element, in order, as a step's lines. The form of `List.foreach` with an
      * operation in its function, after the monad is removed.
      */
    def foreachStep[A](list: List[A], out: Out, f: (A, Out) => Option[Out]): Option[Out] =
        list match
            case List.Nil => Option.Some(out)
            case List.Cons(head, tail) =>
                f(head, out) match
                    case Option.None       => Option.None
                    case Option.Some(out2) => foreachStep(tail, out2, f)
}

/** The prelude's `List` with an operation of a step in the function given to it. dotty-cps-async
  * asks for it by the object `List`, whose extension methods the list's are. The `machine` macro
  * replaces a call of it by the compiled loop (`StepOps.foreachStep`), so this is the meaning and
  * is not compiled.
  */
object PreludeListAsyncShift extends AsyncShift[List.type] {
    def foreach[F[_], A](o: List.type, m: CpsMonad[F])(self: List[A])(f: A => F[Unit]): F[Unit] =
        self match
            case List.Nil              => m.pure(())
            case List.Cons(head, tail) => m.flatMap(f(head))(_ => foreach(o, m)(tail)(f))
}

given preludeListAsyncShift: PreludeListAsyncShift.type = PreludeListAsyncShift

/** Rejects the step where `condition` is false. No exception: a step returns on every input.
  *
  * Not named `require`: `scala.Predef` and the prelude have a `require` that throws, and a step
  * that called one of them by mistake would compile. The `machine` macro refuses both.
  */
inline def requireThat(condition: Boolean)(using CpsMonadContext[StepM]): Unit =
    await[StepM, Unit, StepM](StepM.line(StepOps.requireL(condition)))

inline def requireAuthorizedBy(who: PubKeyHash)(using CpsMonadContext[StepM]): Unit =
    await[StepM, Unit, StepM](StepM.line(StepOps.requireAuthorizedByL(who)))

inline def requireBefore(time: PosixTime)(using CpsMonadContext[StepM]): Unit =
    await[StepM, Unit, StepM](StepM.line(StepOps.requireBeforeL(time)))

inline def requireAfter(time: PosixTime)(using CpsMonadContext[StepM]): Unit =
    await[StepM, Unit, StepM](StepM.line(StepOps.requireAfterL(time)))

inline def transfer(to: PubKeyHash, amount: BigInt)(using CpsMonadContext[StepM]): Unit =
    await[StepM, Unit, StepM](StepM.line(StepOps.transferL(to, amount)))

inline def observe(index: BigInt)(using CpsMonadContext[StepM]): Data =
    await[StepM, Data, StepM](StepM.read(StepOps.observeR(index)))

/** The step leaves the state `s`. */
inline def continue[S](s: S): Option[S] = Option.Some(s)

/** The step is the machine's last. */
inline def end[S]: Option[S] = Option.None

/** A step of a machine, written in direct style: a rule a line.
  *
  * {{{
  * def step(s: CounterState, a: CounterAction, env: Env): Option[Step[CounterState]] = machine(env) {
  *     a match
  *         case CounterAction.Increment => continue(CounterState(s.count + 1))
  *         case CounterAction.Reset     => requireAuthorizedBy(s.owner); end
  * }
  * }}}
  *
  * The result is `None` where a line rejects the step.
  */
inline def machine[S](env: Env)(
    inline body: CpsMonadContext[StepM] ?=> Option[S]
): Option[Step[S]] =
    ${ MachineMacros.machineImpl[S]('env, 'body) }
