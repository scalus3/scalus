package scalus.compiler.intrinsics

import scalus.compiler.Compile
import scalus.cardano.onchain.plutus.prelude.{List, Option}
import scalus.compiler.UplcRepr
import scalus.compiler.UplcRepresentation.UplcConstrOnTypeVarRepr

/** The sorted parts of a list, in their order, for
  * [[UplcConstrOnTypeVarReprListOperations]].`sortWith`.
  *
  * A list of lists would hold the inner lists as `Data`, at a type parameter's place.
  */
@UplcRepr(UplcConstrOnTypeVarRepr)
private[intrinsics] enum SortedRuns[+A]:
    case End
    case Run(list: List[A] @UplcRepr(UplcConstrOnTypeVarRepr), rest: SortedRuns[A])

/** The methods of `List` for a list in the form of `UplcConstrOnTypeVarRepr`.
  *
  * `IntrinsicResolver` calls them in place of the methods of the same names. Their types are those
  * of the methods, with the annotation on each list and option.
  *
  * The type parameters are ordinary ones: an element is held as generic code holds a value of an
  * abstract type, and the functions among the parameters take and return elements so. Nothing here
  * depends on what `A` is, so the methods work in generic code, and on a list of functions, where
  * the ordinary methods need a list of `Data`.
  *
  * The methods that need an `Eq`, an `Ord` or a pair of elements are not here. The ordinary ones
  * are called for them, on the converted list.
  *
  * A method can call the other ones, but not itself: a binding of a support module is lowered
  * before it has a name. The recursion is in local functions.
  */
@Compile
object UplcConstrOnTypeVarReprListOperations {

    extension [A](self: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)) {

        def isEmpty: Boolean = self match
            case List.Nil        => true
            case List.Cons(_, _) => false

        def head: A = self match
            case List.Nil        => throw new NoSuchElementException("head of empty list")
            case List.Cons(h, _) => h

        def headOption: Option[A] @UplcRepr(UplcConstrOnTypeVarRepr) = self match
            case List.Nil        => Option.None
            case List.Cons(h, _) => Option.Some(h)

        def tail: List[A] @UplcRepr(UplcConstrOnTypeVarRepr) = self match
            case List.Nil        => throw new NoSuchElementException("tail of empty list")
            case List.Cons(_, t) => t

        def last: A = {
            def go(value: A, rest: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)): A = rest match
                case List.Nil        => value
                case List.Cons(h, t) => go(h, t)
            self match
                case List.Nil        => throw new NoSuchElementException("last of empty list")
                case List.Cons(h, t) => go(h, t)
        }

        def lastOption: Option[A] @UplcRepr(UplcConstrOnTypeVarRepr) = {
            def go(
                value: A,
                rest: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)
            ): Option[A] @UplcRepr(UplcConstrOnTypeVarRepr) =
                rest match
                    case List.Nil        => Option.Some(value)
                    case List.Cons(h, t) => go(h, t)
            self match
                case List.Nil        => Option.None
                case List.Cons(h, t) => go(h, t)
        }

        def length: BigInt = {
            def go(lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr), n: BigInt): BigInt = lst match
                case List.Nil        => n
                case List.Cons(_, t) => go(t, n + 1)
            go(self, 0)
        }

        def at(index: BigInt): A = {
            def go(lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr), n: BigInt): A = lst match
                case List.Nil =>
                    throw new NoSuchElementException("Index out of bounds in List.at")
                case List.Cons(h, t) => if n == BigInt(0) then h else go(t, n - 1)
            if index < 0 then throw new NoSuchElementException("Index out of bounds in List.at")
            else go(self, index)
        }

        def get(index: BigInt): Option[A] @UplcRepr(UplcConstrOnTypeVarRepr) = {
            def go(
                lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr),
                n: BigInt
            ): Option[A] @UplcRepr(UplcConstrOnTypeVarRepr) =
                lst match
                    case List.Nil        => Option.None
                    case List.Cons(h, t) => if n == BigInt(0) then Option.Some(h) else go(t, n - 1)
            if index < 0 then Option.None else go(self, index)
        }

        def isDefinedAt(index: BigInt): Boolean = {
            def go(lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr), n: BigInt): Boolean = lst match
                case List.Nil        => false
                case List.Cons(_, t) => if n == BigInt(0) then true else go(t, n - 1)
            if index < 0 then false else go(self, index)
        }

        def appended[B >: A](elem: B): List[B] @UplcRepr(UplcConstrOnTypeVarRepr) = {
            def go(
                lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)
            ): List[B] @UplcRepr(UplcConstrOnTypeVarRepr) =
                lst match
                    case List.Nil        => List.Cons(elem, List.Nil)
                    case List.Cons(h, t) => List.Cons(h, go(t))
            go(self)
        }

        def appendedAll[B >: A](
            other: List[B] @UplcRepr(UplcConstrOnTypeVarRepr)
        ): List[B] @UplcRepr(UplcConstrOnTypeVarRepr) = {
            def go(
                lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)
            ): List[B] @UplcRepr(UplcConstrOnTypeVarRepr) =
                lst match
                    case List.Nil        => other
                    case List.Cons(h, t) => List.Cons(h, go(t))
            go(self)
        }

        def map[B](mapper: A => B): List[B] @UplcRepr(UplcConstrOnTypeVarRepr) = {
            def go(
                lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)
            ): List[B] @UplcRepr(UplcConstrOnTypeVarRepr) =
                lst match
                    case List.Nil        => List.Nil
                    case List.Cons(h, t) => List.Cons(mapper(h), go(t))
            go(self)
        }

        def flatMap[B](
            mapper: A => List[B] @UplcRepr(UplcConstrOnTypeVarRepr)
        ): List[B] @UplcRepr(UplcConstrOnTypeVarRepr) = {
            def go(
                lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)
            ): List[B] @UplcRepr(UplcConstrOnTypeVarRepr) =
                lst match
                    case List.Nil => List.Nil
                    case List.Cons(h, t) =>
                        def prepend(
                            part: List[B] @UplcRepr(UplcConstrOnTypeVarRepr)
                        ): List[B] @UplcRepr(UplcConstrOnTypeVarRepr) =
                            part match
                                case List.Nil        => go(t)
                                case List.Cons(b, r) => List.Cons(b, prepend(r))
                        prepend(mapper(h))
            go(self)
        }

        def filter(predicate: A => Boolean): List[A] @UplcRepr(UplcConstrOnTypeVarRepr) = {
            def go(
                lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)
            ): List[A] @UplcRepr(UplcConstrOnTypeVarRepr) =
                lst match
                    case List.Nil => List.Nil
                    case List.Cons(h, t) =>
                        if predicate(h) then List.Cons(h, go(t)) else go(t)
            go(self)
        }

        def filterNot(predicate: A => Boolean): List[A] @UplcRepr(UplcConstrOnTypeVarRepr) = {
            def go(
                lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)
            ): List[A] @UplcRepr(UplcConstrOnTypeVarRepr) =
                lst match
                    case List.Nil => List.Nil
                    case List.Cons(h, t) =>
                        if predicate(h) then go(t) else List.Cons(h, go(t))
            go(self)
        }

        def filterMap[B](
            predicate: A => Option[B] @UplcRepr(UplcConstrOnTypeVarRepr)
        ): List[B] @UplcRepr(UplcConstrOnTypeVarRepr) = {
            def go(
                lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)
            ): List[B] @UplcRepr(UplcConstrOnTypeVarRepr) =
                lst match
                    case List.Nil => List.Nil
                    case List.Cons(h, t) =>
                        predicate(h) match
                            case Option.None    => go(t)
                            case Option.Some(b) => List.Cons(b, go(t))
            go(self)
        }

        def find(predicate: A => Boolean): Option[A] @UplcRepr(UplcConstrOnTypeVarRepr) = {
            def go(
                lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)
            ): Option[A] @UplcRepr(UplcConstrOnTypeVarRepr) = lst match
                case List.Nil        => Option.None
                case List.Cons(h, t) => if predicate(h) then Option.Some(h) else go(t)
            go(self)
        }

        def findMap[B](
            mapper: A => Option[B] @UplcRepr(UplcConstrOnTypeVarRepr)
        ): Option[B] @UplcRepr(UplcConstrOnTypeVarRepr) = {
            def go(
                lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)
            ): Option[B] @UplcRepr(UplcConstrOnTypeVarRepr) = lst match
                case List.Nil => Option.None
                case List.Cons(h, t) =>
                    mapper(h) match
                        case Option.None    => go(t)
                        case Option.Some(b) => Option.Some(b)
            go(self)
        }

        def findUniqueOrElse(predicate: A => Boolean, orElse: Unit => A): A = {
            def unique(value: A, rest: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)): A = rest match
                case List.Nil => value
                case List.Cons(h, t) =>
                    if predicate(h) then orElse(()) else unique(value, t)
            def go(lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)): A = lst match
                case List.Nil        => orElse(())
                case List.Cons(h, t) => if predicate(h) then unique(h, t) else go(t)
            go(self)
        }

        def foldLeft[B](init: B)(combiner: (B, A) => B): B = {
            def go(lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr), acc: B): B = lst match
                case List.Nil        => acc
                case List.Cons(h, t) => go(t, combiner(acc, h))
            go(self, init)
        }

        def foldRight[B](init: B)(combiner: (A, B) => B): B = {
            def go(lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)): B = lst match
                case List.Nil        => init
                case List.Cons(h, t) => combiner(h, go(t))
            go(self)
        }

        def exists(predicate: A => Boolean): Boolean = {
            def go(lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)): Boolean = lst match
                case List.Nil        => false
                case List.Cons(h, t) => if predicate(h) then true else go(t)
            go(self)
        }

        def forall(predicate: A => Boolean): Boolean = {
            def go(lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)): Boolean = lst match
                case List.Nil        => true
                case List.Cons(h, t) => if predicate(h) then go(t) else false
            go(self)
        }

        def count(p: A => Boolean): BigInt = {
            def go(lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr), n: BigInt): BigInt = lst match
                case List.Nil        => n
                case List.Cons(h, t) => if p(h) then go(t, n + 1) else go(t, n)
            go(self, 0)
        }

        def drop(skip: BigInt): List[A] @UplcRepr(UplcConstrOnTypeVarRepr) = {
            def go(
                lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr),
                n: BigInt
            ): List[A] @UplcRepr(UplcConstrOnTypeVarRepr) =
                if n <= 0 then lst
                else
                    lst match
                        case List.Nil        => List.Nil
                        case List.Cons(_, t) => go(t, n - 1)
            go(self, skip)
        }

        def dropRight(skip: BigInt): List[A] @UplcRepr(UplcConstrOnTypeVarRepr) =
            if skip <= 0 then self else take(length - skip)

        def dropWhile(predicate: A => Boolean): List[A] @UplcRepr(UplcConstrOnTypeVarRepr) = {
            def go(
                lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)
            ): List[A] @UplcRepr(UplcConstrOnTypeVarRepr) =
                lst match
                    case List.Nil        => List.Nil
                    case List.Cons(h, t) => if predicate(h) then go(t) else lst
            go(self)
        }

        def take(count: BigInt): List[A] @UplcRepr(UplcConstrOnTypeVarRepr) = {
            def go(
                lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr),
                n: BigInt
            ): List[A] @UplcRepr(UplcConstrOnTypeVarRepr) =
                if n <= 0 then List.Nil
                else
                    lst match
                        case List.Nil        => List.Nil
                        case List.Cons(h, t) => List.Cons(h, go(t, n - 1))
            go(self, count)
        }

        def takeRight(count: BigInt): List[A] @UplcRepr(UplcConstrOnTypeVarRepr) =
            if count <= 0 then List.Nil else drop(length - count)

        def takeWhile(predicate: A => Boolean): List[A] @UplcRepr(UplcConstrOnTypeVarRepr) = {
            def go(
                lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)
            ): List[A] @UplcRepr(UplcConstrOnTypeVarRepr) =
                lst match
                    case List.Nil => List.Nil
                    case List.Cons(h, t) =>
                        if predicate(h) then List.Cons(h, go(t)) else List.Nil
            go(self)
        }

        def reverse: List[A] @UplcRepr(UplcConstrOnTypeVarRepr) = {
            def go(
                lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr),
                acc: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)
            ): List[A] @UplcRepr(UplcConstrOnTypeVarRepr) = lst match
                case List.Nil        => acc
                case List.Cons(h, t) => go(t, List.Cons(h, acc))
            go(self, List.Nil)
        }

        def foreach(f: A => Unit): Unit = {
            def go(lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)): Unit = lst match
                case List.Nil        => ()
                case List.Cons(h, t) => f(h); go(t)
            go(self)
        }

        /** The stable merge sort of the ascending runs, as `List.sortWith` does it. */
        def sortWith(lt: (A, A) => Boolean): List[A] @UplcRepr(UplcConstrOnTypeVarRepr) = {
            def merge(
                a: List[A] @UplcRepr(UplcConstrOnTypeVarRepr),
                b: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)
            ): List[A] @UplcRepr(UplcConstrOnTypeVarRepr) = a match
                case List.Nil => b
                case List.Cons(x, xs) =>
                    b match
                        case List.Nil => a
                        case List.Cons(y, ys) =>
                            if lt(y, x) then List.Cons(y, merge(a, ys))
                            else List.Cons(x, merge(xs, b))
            def revOnto(
                lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr),
                acc: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)
            ): List[A] @UplcRepr(UplcConstrOnTypeVarRepr) = lst match
                case List.Nil        => acc
                case List.Cons(h, t) => revOnto(t, List.Cons(h, acc))
            def runs(
                lst: List[A] @UplcRepr(UplcConstrOnTypeVarRepr),
                cur: A,
                acc: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)
            ): SortedRuns[A] = lst match
                case List.Nil =>
                    SortedRuns.Run(revOnto(acc, List.Cons(cur, List.Nil)), SortedRuns.End)
                case List.Cons(h, t) =>
                    if lt(h, cur) then
                        SortedRuns.Run(
                          revOnto(acc, List.Cons(cur, List.Nil)),
                          runs(t, h, List.Nil)
                        )
                    else runs(t, h, List.Cons(cur, acc))
            def mergePairs(all: SortedRuns[A]): SortedRuns[A] = all match
                case SortedRuns.End => all
                case SortedRuns.Run(a, rest) =>
                    rest match
                        case SortedRuns.End        => all
                        case SortedRuns.Run(b, tl) => SortedRuns.Run(merge(a, b), mergePairs(tl))
            def mergeAll(all: SortedRuns[A]): List[A] @UplcRepr(UplcConstrOnTypeVarRepr) = all match
                case SortedRuns.End => List.Nil
                case SortedRuns.Run(a, rest) =>
                    rest match
                        case SortedRuns.End       => a
                        case SortedRuns.Run(_, _) => mergeAll(mergePairs(all))
            self match
                case List.Nil        => List.Nil
                case List.Cons(h, t) => mergeAll(runs(t, h, List.Nil))
        }

        def isSortedWith(lt: (A, A) => Boolean): Boolean = {
            def go(prev: A, rest: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)): Boolean = rest match
                case List.Nil        => true
                case List.Cons(h, t) => if lt(h, prev) then false else go(h, t)
            self match
                case List.Nil        => true
                case List.Cons(h, t) => go(h, t)
        }
    }
}
