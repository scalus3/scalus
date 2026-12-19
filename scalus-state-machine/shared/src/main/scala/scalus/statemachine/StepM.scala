package scalus.statemachine

import cps.*
import scalus.compiler.Compile
import scalus.cardano.onchain.plutus.prelude.*
import scalus.cardano.onchain.plutus.v1.{PosixTime, PubKeyHash}
import scalus.uplc.builtin.Data

/** The monad of a step's lines, and its operations. All of it is compiled: what the `machine` macro
  * returns calls these functions, so the SIR of a step has the monad in it, and the effects of a
  * step are values.
  *
  * A developer calls the operations by the names without the last letter (`requireAuthorizedBy`),
  * which reflect them.
  */
@Compile
object StepOps {

    /** A line of a step: it reads `Env`, adds to `Out`, gives a value back, and may reject
      * (`None`).
      *
      * Opaque, so that dotty-cps-async's transform does not take a value of it for a function.
      */
    opaque type M[A] = (Env, Out) => Option[Ran[A]]

    def pure[A](a: A): M[A] = (env, out) => Option.Some(Ran(a, out))

    def map[A, B](fa: M[A])(f: A => B): M[B] = (env, out) =>
        fa(env, out) match
            case Option.None    => Option.None
            case Option.Some(r) => Option.Some(Ran(f(r.value), r.out))

    def flatMap[A, B](fa: M[A])(f: A => M[B]): M[B] = (env, out) =>
        fa(env, out) match
            case Option.None    => Option.None
            case Option.Some(r) => f(r.value)(env, r.out)

    /** The lines of a step, run. */
    def run[S](env: Env)(m: M[Option[S]]): Option[Step[S]] =
        m(env, Out.empty) match
            case Option.None    => Option.None
            case Option.Some(r) => Option.Some(Step(r.value, r.out.requires, r.out.transfers))

    def requireM(condition: Boolean): M[Unit] = (env, out) =>
        if condition then Option.Some(Ran((), out)) else Option.None

    def requireAuthorizedByM(who: PubKeyHash): M[Unit] = (env, out) =>
        Option.Some(
          Ran((), Out(List.Cons(Requirement.AuthorizedBy(who), out.requires), out.transfers))
        )

    def requireBeforeM(time: PosixTime): M[Unit] = (env, out) =>
        Option.Some(Ran((), Out(List.Cons(Requirement.Before(time), out.requires), out.transfers)))

    def requireAfterM(time: PosixTime): M[Unit] = (env, out) =>
        Option.Some(Ran((), Out(List.Cons(Requirement.After(time), out.requires), out.transfers)))

    def transferM(to: PubKeyHash, amount: BigInt): M[Unit] = (env, out) =>
        Option.Some(Ran((), Out(out.requires, List.Cons(Transfer(to, amount), out.transfers))))

    /** A read: the observation at `index`. The step is rejected where `Env` has none there. */
    def observeM(index: BigInt): M[Data] = (env, out) =>
        env.observations.get(index) match
            case Option.None    => Option.None
            case Option.Some(d) => Option.Some(Ran(d, out))

    /** `List.foreach` with an operation of a step in its function.
      *
      * The name is dotty-cps-async's for the form of `foreach` that takes such a function. Its
      * place is beside `foreach` in the prelude's `List`, where the transform finds it by the name;
      * it is here while this module is apart from the prelude, and [[PreludeListAsyncShift]] leads
      * to it.
      */
    def foreach_async[A](self: List[A])(f: A => M[Unit]): M[Unit] =
        self match
            case List.Nil              => pure(())
            case List.Cons(head, tail) => flatMap(f(head))(_ => foreach_async(tail)(f))
}

type StepM[A] = StepOps.M[A]

object StepMonad {

    /** What dotty-cps-async's transform is given. The `machine` macro puts the functions of
      * [[StepOps]] of the same names where the transform calls these.
      */
    given stepMonad: CpsMonad[StepM] with CpsPureMonadInstanceContext[StepM] with {
        override def pure[A](a: A): StepM[A] = StepOps.pure(a)
        override def map[A, B](fa: StepM[A])(f: A => B): StepM[B] = StepOps.map(fa)(f)
        override def flatMap[A, B](fa: StepM[A])(f: A => StepM[B]): StepM[B] =
            StepOps.flatMap(fa)(f)
    }
}

/** The prelude's `List` with an operation of a step in the function given to one of its methods.
  * dotty-cps-async asks for it by the object `List`, whose extension methods the list's are.
  *
  * A method `name` here says that `StepOps.name_async` is the form of the list's `name` that takes
  * such a function, and the `machine` macro calls that one. It goes when `name_async` is beside
  * `name` in the prelude's `List`.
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
    await[StepM, Unit, StepM](StepOps.requireM(condition))

inline def requireAuthorizedBy(who: PubKeyHash)(using CpsMonadContext[StepM]): Unit =
    await[StepM, Unit, StepM](StepOps.requireAuthorizedByM(who))

inline def requireBefore(time: PosixTime)(using CpsMonadContext[StepM]): Unit =
    await[StepM, Unit, StepM](StepOps.requireBeforeM(time))

inline def requireAfter(time: PosixTime)(using CpsMonadContext[StepM]): Unit =
    await[StepM, Unit, StepM](StepOps.requireAfterM(time))

inline def transfer(to: PubKeyHash, amount: BigInt)(using CpsMonadContext[StepM]): Unit =
    await[StepM, Unit, StepM](StepOps.transferM(to, amount))

inline def observe(index: BigInt)(using CpsMonadContext[StepM]): Data =
    await[StepM, Data, StepM](StepOps.observeM(index))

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
