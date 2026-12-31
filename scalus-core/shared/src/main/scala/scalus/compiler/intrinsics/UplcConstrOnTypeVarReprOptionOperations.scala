package scalus.compiler.intrinsics

import scalus.compiler.Compile
import scalus.cardano.onchain.plutus.prelude.Option
import scalus.compiler.UplcRepr
import scalus.compiler.UplcRepresentation.UplcConstrOnTypeVarRepr

/** The methods of `Option` for an option in the form of `UplcConstrOnTypeVarRepr`, as
  * [[UplcConstrOnTypeVarReprListOperations]] has those of `List`.
  */
@Compile
object UplcConstrOnTypeVarReprOptionOperations {

    extension [A](self: Option[A] @UplcRepr(UplcConstrOnTypeVarRepr)) {

        def isEmpty: Boolean = self match
            case Option.None    => true
            case Option.Some(_) => false

        def get: A = self match
            case Option.None    => throw new NoSuchElementException("None.get")
            case Option.Some(a) => a

        def getOrElse[B >: A](default: B): B = self match
            case Option.None    => default
            case Option.Some(a) => a

        def orElse[B >: A](
            alternative: Option[B] @UplcRepr(UplcConstrOnTypeVarRepr)
        ): Option[B] @UplcRepr(UplcConstrOnTypeVarRepr) = self match
            case Option.None    => alternative
            case Option.Some(a) => Option.Some(a)

        def map[B](mapper: A => B): Option[B] @UplcRepr(UplcConstrOnTypeVarRepr) = self match
            case Option.None    => Option.None
            case Option.Some(a) => Option.Some(mapper(a))

        def flatMap[B](
            mapper: A => Option[B] @UplcRepr(UplcConstrOnTypeVarRepr)
        ): Option[B] @UplcRepr(UplcConstrOnTypeVarRepr) = self match
            case Option.None    => Option.None
            case Option.Some(a) => mapper(a)

        def filter(predicate: A => Boolean): Option[A] @UplcRepr(UplcConstrOnTypeVarRepr) =
            self match
                case Option.None    => Option.None
                case Option.Some(a) => if predicate(a) then self else Option.None

        def filterNot(predicate: A => Boolean): Option[A] @UplcRepr(UplcConstrOnTypeVarRepr) =
            self match
                case Option.None    => Option.None
                case Option.Some(a) => if predicate(a) then Option.None else self

        def exists(p: A => Boolean): Boolean = self match
            case Option.None    => false
            case Option.Some(a) => p(a)

        def forall(p: A => Boolean): Boolean = self match
            case Option.None    => true
            case Option.Some(a) => p(a)
    }
}
