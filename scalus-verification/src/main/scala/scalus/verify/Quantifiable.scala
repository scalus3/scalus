package scalus.verify

import scalus.uplc.builtin.{ByteString, Data}

import scala.compiletime.{erasedValue, error, summonInline}
import scala.deriving.Mirror

/** Marks a type that can be quantified over in a [[Prop]].
  *
  * Reification obtains the SIR type, Lean type and UPLC representation from the static type of the
  * binder. This marker does not generate or enumerate values.
  */
trait Quantifiable[A]

object Quantifiable {
    given Quantifiable[BigInt] = new Quantifiable[BigInt] {}
    given Quantifiable[Boolean] = new Quantifiable[Boolean] {}
    given Quantifiable[ByteString] = new Quantifiable[ByteString] {}
    given Quantifiable[String] = new Quantifiable[String] {}
    given Quantifiable[Data] = new Quantifiable[Data] {}

    /** A case class whose fields can be quantified over. Its values are those of its constructor,
      * with every field in its own domain (prop-semantics.md §1). A direct field of a function type
      * is not: a function is a variable as a quantifier's own, and not inside a value
      * ([[function]]). One deeper, as in an enum's constructor or an `Option`, the tactic refuses.
      */
    inline given product[A](using mirror: Mirror.ProductOf[A]): Quantifiable[A] = {
        fields[mirror.MirroredElemTypes]
        marker[A]
    }

    /** Checks that each of `Fields` can be quantified over as a field: a function cannot. */
    private inline def fields[Fields <: Tuple]: Unit =
        inline erasedValue[Fields] match
            case _: EmptyTuple => ()
            case _: ((? => ?) *: ?) =>
                error(
                  "a field of a function type is not quantified over: quantify over the function " +
                      "itself, as a variable of its own"
                )
            case _: (field *: rest) =>
                summonInline[Quantifiable[field]]
                fields[rest]

    /** An enum, or another type of several constructors. Its values are those of all its
      * constructors (prop-semantics.md §1). The fields of the constructors are not checked here: a
      * type that contains itself, as `List`, would have no end of fields to check. The tactic
      * checks them, and says which one it does not support.
      */
    inline given sum[A](using mirror: Mirror.SumOf[A]): Quantifiable[A] = marker[A]

    /** A function. Its values are every function of the type, of any code: to Lean, the variable is
      * any lambda, `Term.Lam body` for every `body`, which the statement's programs are given as
      * they are given their other arguments. A proof by hand of a statement of every lambda is so
      * of every function. A lambda may be no function of the type, as one that returns a value of
      * another type, so the variable is one only where it stands for every value: in a `forAll` in
      * a positive position, or an `exists` in a negative one. Blaster cannot run a function whose
      * code it does not know: `blaster-uplc` takes such a statement only where no expression of it
      * uses the variable (docs/design/verification-plan.md, §7, decision 10). A function inside a
      * quantified value is no variable ([[product]]).
      */
    given function[A, B]: Quantifiable[A => B] = marker[A => B]

    /** An instance for a type the caller has checked. */
    def marker[A]: Quantifiable[A] = new Quantifiable[A] {}
}
