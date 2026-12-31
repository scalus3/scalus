package scalus.compiler.sir.lowering

import org.scalatest.funsuite.AnyFunSuite
import scalus.*
import scalus.cardano.onchain.plutus.prelude.*
import scalus.compiler.{compile, Compile, Options, UplcRepr}
import scalus.compiler.UplcRepresentation.UplcConstrOnTypeVarRepr
import scalus.compiler.sir.SIR
import scalus.uplc.{Constant, Term}
import scalus.uplc.eval.{PlutusVM, Result}

/** The methods of `List` and `Option` called by generic code. `c` holds four elements, `o` holds
  * one or none, and `v` gives the number that an element stands for.
  */
@Compile
object UplcConstrOnTypeVarReprMethodDefs {
    def four[A](n: BigInt, make: BigInt => A): Listed[A] = Listed(
      List.Cons(
        make(n),
        List.Cons(make(n + 1), List.Cons(make(n + 2), List.Cons(make(n + 3), List.Nil)))
      ),
      n
    )
    def someFrom[A](n: BigInt, make: BigInt => A): Perhaps[A] =
        Perhaps(if n > 2 then Option.Some(make(n)) else Option.None, n)

    def integer(n: BigInt): BigInt = n
    def function(n: BigInt): BigInt => BigInt = (x: BigInt) => x + n
    def ofFunction(f: BigInt => BigInt): BigInt = f(BigInt(0))

    def read[A](list: List[A] @UplcRepr(UplcConstrOnTypeVarRepr), v: A => BigInt): BigInt = {
        def go(l: List[A] @UplcRepr(UplcConstrOnTypeVarRepr), acc: BigInt): BigInt = l match
            case List.Nil        => acc
            case List.Cons(h, t) => go(t, acc * 10 + v(h))
        go(list, 1)
    }
    def readOption[A](
        option: Option[A] @UplcRepr(UplcConstrOnTypeVarRepr),
        v: A => BigInt
    ): BigInt =
        option match
            case Option.None    => BigInt(0)
            case Option.Some(a) => v(a)
    def readIntegers(list: List[BigInt] @UplcRepr(UplcConstrOnTypeVarRepr)): BigInt =
        list.foldLeft(BigInt(1))((a, x) => a * 10 + x)

    def isEmptyOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        if c.list.isEmpty then BigInt(1) else BigInt(2)
    def nonEmptyOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        if c.list.nonEmpty then BigInt(1) else BigInt(2)
    def headOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt = v(c.list.head)
    def headOptionOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        readOption(c.list.headOption, v)
    def tailOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt = read(c.list.tail, v)
    def lastOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt = v(c.list.last)
    def lastOptionOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        readOption(c.list.lastOption, v)
    def lengthOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt = c.list.length
    def atOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt = v(c.list.at(n / 2))
    def indexed[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt = v(c.list !! (n / 2))
    def getOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt = readOption(c.list.get(n), v)
    def getNegative[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        readOption(c.list.get(n - 100), v)
    def isDefinedAtOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        if c.list.isDefinedAt(n) then BigInt(1) else BigInt(2)
    def prependedOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        read(c.list.prepended(c.list.last), v)
    def appendedOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        read(c.list.appended(c.list.head), v)
    def appendedAllOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        read(c.list ++ c.list.tail, v)
    def mapOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt = read(c.list.map(x => x), v)
    def mapToIntegers[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        readIntegers(c.list.map(v))
    def mapToFunctions[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        c.list.map(x => (y: BigInt) => v(x) + y).foldLeft(n)((a, f) => f(a))
    def flatMapOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        read(c.list.flatMap(x => List.Cons(x, List.Cons(x, List.Nil))), v)
    def filterOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        read(c.list.filter(x => v(x) > 4), v)
    def filterNotOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        read(c.list.filterNot(x => v(x) > 4), v)
    def filterMapOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        read(c.list.filterMap(x => if v(x) > 4 then Option.Some(x) else Option.None), v)
    def findOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        readOption(c.list.find(x => v(x) > 4), v)
    def findMapOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        readOption(c.list.findMap(x => if v(x) > 4 then Option.Some(x) else Option.None), v)
    def findUniqueOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        v(c.list.findUniqueOrElse(x => v(x) == BigInt(4), _ => c.list.last))
    def findNotUnique[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        v(c.list.findUniqueOrElse(x => v(x) > n, _ => c.list.head))
    def foldLeftOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        c.list.foldLeft(n)((a, x) => a * 10 + v(x))
    def foldRightOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        c.list.foldRight(n)((x, a) => a * 10 + v(x))
    def existsOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        if c.list.exists(x => v(x) == BigInt(4)) then BigInt(1) else BigInt(2)
    def forallOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        if c.list.forall(x => v(x) > 1) then BigInt(1) else BigInt(2)
    def countOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt = c.list.count(x => v(x) > 4)
    def dropOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt = read(c.list.drop(n - 1), v)
    def dropRightOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        read(c.list.dropRight(n - 1), v)
    def dropWhileOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        read(c.list.dropWhile(x => v(x) < 5), v)
    def takeOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt = read(c.list.take(n - 1), v)
    def takeRightOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        read(c.list.takeRight(n - 1), v)
    def takeWhileOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        read(c.list.takeWhile(x => v(x) < 5), v)
    def initOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt = read(c.list.init, v)
    def reverseOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt = read(c.list.reverse, v)
    def foreachOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt = {
        c.list.foreach(x => if v(x) < 0 then fail("negative") else ())
        n
    }
    def sortWithOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        read((c.list ++ c.list).sortWith((x, y) => v(x) > v(y)), v)
    def isSortedWithOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        if c.list.isSortedWith((x, y) => v(x) > v(y)) then BigInt(1) else BigInt(2)
    def singleOf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        v(c.list.take(1).singleOrFail("not single"))
    def chained[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        read(c.list.map(x => x).filter(x => v(x) > 2).reverse.take(3).tail, v)

    def optionIsEmpty[A](o: Perhaps[A], d: Perhaps[A], v: A => BigInt): BigInt =
        if o.option.isEmpty then BigInt(1) else BigInt(2)
    def optionIsDefined[A](o: Perhaps[A], d: Perhaps[A], v: A => BigInt): BigInt =
        if o.option.isDefined then BigInt(1) else BigInt(2)
    def optionGet[A](o: Perhaps[A], d: Perhaps[A], v: A => BigInt): BigInt =
        v(o.option.orElse(d.option).get)
    def optionGetOrElse[A](o: Perhaps[A], d: Perhaps[A], v: A => BigInt): BigInt =
        v(o.option.getOrElse(d.option.get))
    def optionOrElse[A](o: Perhaps[A], d: Perhaps[A], v: A => BigInt): BigInt =
        readOption(o.option.orElse(d.option), v)
    def optionMap[A](o: Perhaps[A], d: Perhaps[A], v: A => BigInt): BigInt =
        readOption(o.option.map(x => x), v)
    def optionFlatMap[A](o: Perhaps[A], d: Perhaps[A], v: A => BigInt): BigInt =
        readOption(o.option.flatMap(x => if v(x) > 4 then Option.Some(x) else Option.None), v)
    def optionFilter[A](o: Perhaps[A], d: Perhaps[A], v: A => BigInt): BigInt =
        readOption(o.option.filter(x => v(x) > 4), v)
    def optionFilterNot[A](o: Perhaps[A], d: Perhaps[A], v: A => BigInt): BigInt =
        readOption(o.option.filterNot(x => v(x) > 4), v)
    def optionFind[A](o: Perhaps[A], d: Perhaps[A], v: A => BigInt): BigInt =
        readOption(o.option.find(x => v(x) > 4), v)
    def optionExists[A](o: Perhaps[A], d: Perhaps[A], v: A => BigInt): BigInt =
        if o.option.exists(x => v(x) > 4) then BigInt(1) else BigInt(2)
    def optionForall[A](o: Perhaps[A], d: Perhaps[A], v: A => BigInt): BigInt =
        if o.option.forall(x => v(x) > 4) then BigInt(1) else BigInt(2)

    // Concrete code.

    def functionsTake(n: BigInt): BigInt = read(four(n, function).list.take(2), ofFunction)
    def functionsForall(n: BigInt): BigInt =
        if four(n, function).list.forall(f => f(n) > BigInt(2)) then BigInt(1) else BigInt(2)
    def functionOrElse(n: BigInt): BigInt =
        someFrom(n, function).option.orElse(Option.Some((x: BigInt) => x + 7)).get(n)
    def functionGetOrElse(n: BigInt): BigInt =
        someFrom(n, function).option.getOrElse((x: BigInt) => x + 7)(n)
    def functionsAppended(n: BigInt): BigInt =
        read(four(n, function).list.appended((x: BigInt) => x + 7), ofFunction)
    def functionsFilterMap(n: BigInt): BigInt = read(
      four(n, integer).list.filterMap(m =>
          if m > 4 then Option.Some((x: BigInt) => x + m) else Option.None
      ),
      ofFunction
    )

    // The methods that are called on the converted list.

    def containsOf[A: Eq](c: Listed[A], a: A): BigInt =
        if c.list.contains(a) then BigInt(1) else BigInt(2)
    def distinctOf[A: Eq](c: Listed[A], v: A => BigInt): BigInt =
        read((c.list ++ c.list).distinct, v)
    def sortOf[A: Ord](c: Listed[A], v: A => BigInt): BigInt = read(c.list.reverse.sort, v)
    def zipOf[A](c: Listed[A], v: A => BigInt): BigInt =
        c.list.zip(c.list.tail).foldLeft(BigInt(1))((a, p) => a * 100 + v(p._1) * v(p._2))

    def functionsZip(n: BigInt): BigInt =
        four(n, function).list.zip(four(n, function).list).length
    def functionsGroupBy(n: BigInt): BigInt =
        four(n, function).list.groupBy(f => f(n)).toList.length

    // Functions that take a list that is not annotated.

    def second[A](list: List[A]): A = list.tail.head
    def secondOf[A](c: Listed[A], v: A => BigInt): BigInt = v(second(c.list))
    def secondOfCounted[A](k: BigInt, c: Listed[A], v: A => BigInt): BigInt =
        if k <= 0 then secondOf(c, v) else secondOfCounted(k - 1, c, v)
    def secondAnnotated[A](list: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)): A = list.tail.head
    def secondAnnotatedOf[A](c: Listed[A], v: A => BigInt): BigInt = v(secondAnnotated(c.list))
    def functionsSecond(n: BigInt): BigInt = second(four(n, function).list)(n)

    // The list is in a variable: a parameter, or a local value.

    def secondOfParameter[A](
        list: List[A] @UplcRepr(UplcConstrOnTypeVarRepr),
        v: A => BigInt
    ): BigInt = v(
      second(list)
    )
    def secondOfValue[A](c: Listed[A], v: A => BigInt): BigInt = {
        val list = c.list
        v(second(list)) + list.length
    }
    def functionsParameter(
        list: List[BigInt => BigInt] @UplcRepr(UplcConstrOnTypeVarRepr),
        n: BigInt
    ): BigInt =
        second(list)(n) + list.length
    def functionsValue(n: BigInt): BigInt = {
        val list = four(n, function).list
        second(list)(n) + list.length
    }

    // The function that takes the list is recursive. Its parameter is lowered as a `List[A]`, a
    // builtin list, also when it is called with a list of functions.

    def nth[A](list: List[A], n: BigInt): A = list match
        case List.Nil        => fail("nth")
        case List.Cons(h, t) => if n <= 0 then h else nth(t, n - 1)
    def nthByMethods[A](list: List[A], n: BigInt): A =
        if n <= 0 then list.head else nthByMethods(list.tail, n - 1)
    def getAfter[A](option: Option[A], n: BigInt, other: A): A =
        if n <= 0 then option.getOrElse(other) else getAfter(option, n - 1, other)
    def nthAnnotated[A](list: List[A] @UplcRepr(UplcConstrOnTypeVarRepr), n: BigInt): A = list match
        case List.Nil        => fail("nth")
        case List.Cons(h, t) => if n <= 0 then h else nthAnnotated(t, n - 1)
    def nthOf[A](c: Listed[A], v: A => BigInt): BigInt = v(nth(c.list, 1))
    def integersNth(n: BigInt): BigInt = nth(four(n, integer).list, 1)
    def integersNthByMethods(n: BigInt): BigInt = nthByMethods(four(n, integer).list, 1)
    def integersGetAfter(n: BigInt): BigInt = getAfter(someFrom(n, integer).option, 1, n)
    def functionsNth(n: BigInt): BigInt = nth(four(n, function).list, 1)(n)
    def functionsNthByMethods(n: BigInt): BigInt = nthByMethods(four(n, function).list, 1)(n)
    def functionsGetAfter(n: BigInt): BigInt =
        getAfter(someFrom(n, function).option, 1, function(n))(n)
    def functionsNthAnnotated(n: BigInt): BigInt = nthAnnotated(four(n, function).list, 1)(n)

    // The argument for an annotated parameter is an `if` or a `match`.

    def lengthOfPlain[A](list: List[A]): BigInt = list.length
    def lengthOfHeld[A](list: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)): BigInt =
        lengthOfPlain(list)
    def readIf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        read(if n > 2 then c.list else List.Nil, v)
    def readIfNew[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        read(if n > 2 then c.list else List.Cons(c.list.head, List.Nil), v)
    def readMatch[A](c: Listed[A], v: A => BigInt): BigInt = read(
      c.list match
          case List.Nil        => List.Nil
          case List.Cons(_, t) => t
      ,
      v
    )
    def lengthOfHeldIf[A](c: Listed[A], v: A => BigInt, n: BigInt): BigInt =
        lengthOfHeld(if n > 2 then c.list else List.Nil)
    def integersReadIf(n: BigInt): BigInt =
        read(if n > 2 then four(n, integer).list else List.Nil, integer)
    def functionsReadIf(n: BigInt): BigInt =
        read(if n > 2 then four(n, function).list else List.Nil, ofFunction)
    def integersHeldIf(n: BigInt): BigInt =
        lengthOfHeld(if n > 2 then four(n, integer).list else List.Nil)
    def functionsHeldIf(n: BigInt): BigInt =
        lengthOfHeld(if n > 2 then four(n, function).list else List.Nil)
    def firstOfHeld[A](list: List[A] @UplcRepr(UplcConstrOnTypeVarRepr)): A = list.head
    def functionFirstIf(n: BigInt): BigInt = firstOfHeld(
      if n > 2 then four(n, function).list else List.Cons(function(n), List.Nil)
    )(n)
    def functionsHeldMatch(n: BigInt): BigInt = lengthOfHeld(
      four(n, function).list match
          case List.Nil        => List.Nil
          case List.Cons(_, t) => t
    )

    // Two functions that call each other, one of which converts the list.

    def even[A](k: BigInt, c: Listed[A], v: A => BigInt): BigInt =
        if k > 9 then even(k - 1, c, v) + even(k - 2, c, v)
        else if k > 4 then odd(k - 1, c, v) + odd(k - 2, c, v)
        else odd(k - 1, c, v)
    def odd[A](k: BigInt, c: Listed[A], v: A => BigInt): BigInt =
        if k > 9 then odd(k - 1, c, v) + odd(k - 2, c, v)
        else if k <= 0 then v(second(c.list))
        else even(k - 1, c, v) + even(k - 2, c, v)

    /** An argument for an annotated parameter is made in its form. */
    def literalArgument[A](n: BigInt, a: A, v: A => BigInt): BigInt =
        readOption(Option.Some(a), v) * n + readOption(
          {
              val b = a
              Option.Some(b)
          },
          v
        )
}

class UplcConstrOnTypeVarReprMethodsTest extends AnyFunSuite {
    import UplcConstrOnTypeVarReprMethodDefs.*

    private given PlutusVM = PlutusVM.makePlutusV3VM()

    private def run(sir: SIR, n: BigInt)(using Options): Result =
        (sir.toUplc() $ Term.Const(Constant.Integer(n))).evaluateDebug

    private def onInteger(name: String, jvm: BigInt => BigInt, sir: => SIR): Unit =
        for (mode, options) <- scala.List("release" -> Options.release, "debug" -> Options.debug) do
            test(s"$name, $mode") {
                given Options = options
                for n <- scala.List[BigInt](1, 3, 5) do
                    run(sir, n) match
                        case Result.Success(Term.Const(Constant.Integer(result), _), _, _, _) =>
                            assert(result == jvm(n), s"at $n")
                        case other => fail(s"at $n: $other")
            }

    // On integers, and on functions, which have no `Data` form.

    onInteger(
      "List.isEmpty, integers",
      n => isEmptyOf(four(n, integer), integer, n),
      compile((n: BigInt) => isEmptyOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.isEmpty, functions",
      n => isEmptyOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => isEmptyOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.nonEmpty, integers",
      n => nonEmptyOf(four(n, integer), integer, n),
      compile((n: BigInt) => nonEmptyOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.nonEmpty, functions",
      n => nonEmptyOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => nonEmptyOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.head, integers",
      n => headOf(four(n, integer), integer, n),
      compile((n: BigInt) => headOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.head, functions",
      n => headOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => headOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.headOption, integers",
      n => headOptionOf(four(n, integer), integer, n),
      compile((n: BigInt) => headOptionOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.headOption, functions",
      n => headOptionOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => headOptionOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.tail, integers",
      n => tailOf(four(n, integer), integer, n),
      compile((n: BigInt) => tailOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.tail, functions",
      n => tailOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => tailOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.last, integers",
      n => lastOf(four(n, integer), integer, n),
      compile((n: BigInt) => lastOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.last, functions",
      n => lastOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => lastOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.lastOption, integers",
      n => lastOptionOf(four(n, integer), integer, n),
      compile((n: BigInt) => lastOptionOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.lastOption, functions",
      n => lastOptionOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => lastOptionOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.length, integers",
      n => lengthOf(four(n, integer), integer, n),
      compile((n: BigInt) => lengthOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.length, functions",
      n => lengthOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => lengthOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.at, integers",
      n => atOf(four(n, integer), integer, n),
      compile((n: BigInt) => atOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.at, functions",
      n => atOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => atOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.!!, integers",
      n => indexed(four(n, integer), integer, n),
      compile((n: BigInt) => indexed(four(n, integer), integer, n))
    )
    onInteger(
      "List.!!, functions",
      n => indexed(four(n, function), ofFunction, n),
      compile((n: BigInt) => indexed(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.get, integers",
      n => getOf(four(n, integer), integer, n),
      compile((n: BigInt) => getOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.get, functions",
      n => getOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => getOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.get of a negative index, integers",
      n => getNegative(four(n, integer), integer, n),
      compile((n: BigInt) => getNegative(four(n, integer), integer, n))
    )
    onInteger(
      "List.get of a negative index, functions",
      n => getNegative(four(n, function), ofFunction, n),
      compile((n: BigInt) => getNegative(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.isDefinedAt, integers",
      n => isDefinedAtOf(four(n, integer), integer, n),
      compile((n: BigInt) => isDefinedAtOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.isDefinedAt, functions",
      n => isDefinedAtOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => isDefinedAtOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.prepended, integers",
      n => prependedOf(four(n, integer), integer, n),
      compile((n: BigInt) => prependedOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.prepended, functions",
      n => prependedOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => prependedOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.appended, integers",
      n => appendedOf(four(n, integer), integer, n),
      compile((n: BigInt) => appendedOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.appended, functions",
      n => appendedOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => appendedOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.appendedAll, integers",
      n => appendedAllOf(four(n, integer), integer, n),
      compile((n: BigInt) => appendedAllOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.appendedAll, functions",
      n => appendedAllOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => appendedAllOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.map, integers",
      n => mapOf(four(n, integer), integer, n),
      compile((n: BigInt) => mapOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.map, functions",
      n => mapOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => mapOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.map to integers, integers",
      n => mapToIntegers(four(n, integer), integer, n),
      compile((n: BigInt) => mapToIntegers(four(n, integer), integer, n))
    )
    onInteger(
      "List.map to integers, functions",
      n => mapToIntegers(four(n, function), ofFunction, n),
      compile((n: BigInt) => mapToIntegers(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.map to functions, integers",
      n => mapToFunctions(four(n, integer), integer, n),
      compile((n: BigInt) => mapToFunctions(four(n, integer), integer, n))
    )
    onInteger(
      "List.map to functions, functions",
      n => mapToFunctions(four(n, function), ofFunction, n),
      compile((n: BigInt) => mapToFunctions(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.flatMap, integers",
      n => flatMapOf(four(n, integer), integer, n),
      compile((n: BigInt) => flatMapOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.flatMap, functions",
      n => flatMapOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => flatMapOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.filter, integers",
      n => filterOf(four(n, integer), integer, n),
      compile((n: BigInt) => filterOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.filter, functions",
      n => filterOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => filterOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.filterNot, integers",
      n => filterNotOf(four(n, integer), integer, n),
      compile((n: BigInt) => filterNotOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.filterNot, functions",
      n => filterNotOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => filterNotOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.filterMap, integers",
      n => filterMapOf(four(n, integer), integer, n),
      compile((n: BigInt) => filterMapOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.filterMap, functions",
      n => filterMapOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => filterMapOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.find, integers",
      n => findOf(four(n, integer), integer, n),
      compile((n: BigInt) => findOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.find, functions",
      n => findOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => findOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.findMap, integers",
      n => findMapOf(four(n, integer), integer, n),
      compile((n: BigInt) => findMapOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.findMap, functions",
      n => findMapOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => findMapOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.findUniqueOrElse, integers",
      n => findUniqueOf(four(n, integer), integer, n),
      compile((n: BigInt) => findUniqueOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.findUniqueOrElse, functions",
      n => findUniqueOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => findUniqueOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.findUniqueOrElse with two found, integers",
      n => findNotUnique(four(n, integer), integer, n),
      compile((n: BigInt) => findNotUnique(four(n, integer), integer, n))
    )
    onInteger(
      "List.findUniqueOrElse with two found, functions",
      n => findNotUnique(four(n, function), ofFunction, n),
      compile((n: BigInt) => findNotUnique(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.foldLeft, integers",
      n => foldLeftOf(four(n, integer), integer, n),
      compile((n: BigInt) => foldLeftOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.foldLeft, functions",
      n => foldLeftOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => foldLeftOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.foldRight, integers",
      n => foldRightOf(four(n, integer), integer, n),
      compile((n: BigInt) => foldRightOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.foldRight, functions",
      n => foldRightOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => foldRightOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.exists, integers",
      n => existsOf(four(n, integer), integer, n),
      compile((n: BigInt) => existsOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.exists, functions",
      n => existsOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => existsOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.forall, integers",
      n => forallOf(four(n, integer), integer, n),
      compile((n: BigInt) => forallOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.forall, functions",
      n => forallOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => forallOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.count, integers",
      n => countOf(four(n, integer), integer, n),
      compile((n: BigInt) => countOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.count, functions",
      n => countOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => countOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.drop, integers",
      n => dropOf(four(n, integer), integer, n),
      compile((n: BigInt) => dropOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.drop, functions",
      n => dropOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => dropOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.dropRight, integers",
      n => dropRightOf(four(n, integer), integer, n),
      compile((n: BigInt) => dropRightOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.dropRight, functions",
      n => dropRightOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => dropRightOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.dropWhile, integers",
      n => dropWhileOf(four(n, integer), integer, n),
      compile((n: BigInt) => dropWhileOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.dropWhile, functions",
      n => dropWhileOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => dropWhileOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.take, integers",
      n => takeOf(four(n, integer), integer, n),
      compile((n: BigInt) => takeOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.take, functions",
      n => takeOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => takeOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.takeRight, integers",
      n => takeRightOf(four(n, integer), integer, n),
      compile((n: BigInt) => takeRightOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.takeRight, functions",
      n => takeRightOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => takeRightOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.takeWhile, integers",
      n => takeWhileOf(four(n, integer), integer, n),
      compile((n: BigInt) => takeWhileOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.takeWhile, functions",
      n => takeWhileOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => takeWhileOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.init, integers",
      n => initOf(four(n, integer), integer, n),
      compile((n: BigInt) => initOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.init, functions",
      n => initOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => initOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.reverse, integers",
      n => reverseOf(four(n, integer), integer, n),
      compile((n: BigInt) => reverseOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.reverse, functions",
      n => reverseOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => reverseOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.foreach, integers",
      n => foreachOf(four(n, integer), integer, n),
      compile((n: BigInt) => foreachOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.foreach, functions",
      n => foreachOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => foreachOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.sortWith, integers",
      n => sortWithOf(four(n, integer), integer, n),
      compile((n: BigInt) => sortWithOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.sortWith, functions",
      n => sortWithOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => sortWithOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.isSortedWith, integers",
      n => isSortedWithOf(four(n, integer), integer, n),
      compile((n: BigInt) => isSortedWithOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.isSortedWith, functions",
      n => isSortedWithOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => isSortedWithOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.singleOrFail, integers",
      n => singleOf(four(n, integer), integer, n),
      compile((n: BigInt) => singleOf(four(n, integer), integer, n))
    )
    onInteger(
      "List.singleOrFail, functions",
      n => singleOf(four(n, function), ofFunction, n),
      compile((n: BigInt) => singleOf(four(n, function), ofFunction, n))
    )
    onInteger(
      "List.a chain of methods, integers",
      n => chained(four(n, integer), integer, n),
      compile((n: BigInt) => chained(four(n, integer), integer, n))
    )
    onInteger(
      "List.a chain of methods, functions",
      n => chained(four(n, function), ofFunction, n),
      compile((n: BigInt) => chained(four(n, function), ofFunction, n))
    )
    onInteger(
      "Option.isEmpty, integer",
      n => optionIsEmpty(someFrom(n, integer), someFrom(n + 3, integer), integer),
      compile((n: BigInt) => optionIsEmpty(someFrom(n, integer), someFrom(n + 3, integer), integer))
    )
    onInteger(
      "Option.isEmpty, function",
      n => optionIsEmpty(someFrom(n, function), someFrom(n + 3, function), ofFunction),
      compile((n: BigInt) =>
          optionIsEmpty(someFrom(n, function), someFrom(n + 3, function), ofFunction)
      )
    )
    onInteger(
      "Option.isDefined, integer",
      n => optionIsDefined(someFrom(n, integer), someFrom(n + 3, integer), integer),
      compile((n: BigInt) =>
          optionIsDefined(someFrom(n, integer), someFrom(n + 3, integer), integer)
      )
    )
    onInteger(
      "Option.isDefined, function",
      n => optionIsDefined(someFrom(n, function), someFrom(n + 3, function), ofFunction),
      compile((n: BigInt) =>
          optionIsDefined(someFrom(n, function), someFrom(n + 3, function), ofFunction)
      )
    )
    onInteger(
      "Option.get, integer",
      n => optionGet(someFrom(n, integer), someFrom(n + 3, integer), integer),
      compile((n: BigInt) => optionGet(someFrom(n, integer), someFrom(n + 3, integer), integer))
    )
    onInteger(
      "Option.get, function",
      n => optionGet(someFrom(n, function), someFrom(n + 3, function), ofFunction),
      compile((n: BigInt) =>
          optionGet(someFrom(n, function), someFrom(n + 3, function), ofFunction)
      )
    )
    onInteger(
      "Option.getOrElse, integer",
      n => optionGetOrElse(someFrom(n, integer), someFrom(n + 3, integer), integer),
      compile((n: BigInt) =>
          optionGetOrElse(someFrom(n, integer), someFrom(n + 3, integer), integer)
      )
    )
    onInteger(
      "Option.getOrElse, function",
      n => optionGetOrElse(someFrom(n, function), someFrom(n + 3, function), ofFunction),
      compile((n: BigInt) =>
          optionGetOrElse(someFrom(n, function), someFrom(n + 3, function), ofFunction)
      )
    )
    onInteger(
      "Option.orElse, integer",
      n => optionOrElse(someFrom(n, integer), someFrom(n + 3, integer), integer),
      compile((n: BigInt) => optionOrElse(someFrom(n, integer), someFrom(n + 3, integer), integer))
    )
    onInteger(
      "Option.orElse, function",
      n => optionOrElse(someFrom(n, function), someFrom(n + 3, function), ofFunction),
      compile((n: BigInt) =>
          optionOrElse(someFrom(n, function), someFrom(n + 3, function), ofFunction)
      )
    )
    onInteger(
      "Option.map, integer",
      n => optionMap(someFrom(n, integer), someFrom(n + 3, integer), integer),
      compile((n: BigInt) => optionMap(someFrom(n, integer), someFrom(n + 3, integer), integer))
    )
    onInteger(
      "Option.map, function",
      n => optionMap(someFrom(n, function), someFrom(n + 3, function), ofFunction),
      compile((n: BigInt) =>
          optionMap(someFrom(n, function), someFrom(n + 3, function), ofFunction)
      )
    )
    onInteger(
      "Option.flatMap, integer",
      n => optionFlatMap(someFrom(n, integer), someFrom(n + 3, integer), integer),
      compile((n: BigInt) => optionFlatMap(someFrom(n, integer), someFrom(n + 3, integer), integer))
    )
    onInteger(
      "Option.flatMap, function",
      n => optionFlatMap(someFrom(n, function), someFrom(n + 3, function), ofFunction),
      compile((n: BigInt) =>
          optionFlatMap(someFrom(n, function), someFrom(n + 3, function), ofFunction)
      )
    )
    onInteger(
      "Option.filter, integer",
      n => optionFilter(someFrom(n, integer), someFrom(n + 3, integer), integer),
      compile((n: BigInt) => optionFilter(someFrom(n, integer), someFrom(n + 3, integer), integer))
    )
    onInteger(
      "Option.filter, function",
      n => optionFilter(someFrom(n, function), someFrom(n + 3, function), ofFunction),
      compile((n: BigInt) =>
          optionFilter(someFrom(n, function), someFrom(n + 3, function), ofFunction)
      )
    )
    onInteger(
      "Option.filterNot, integer",
      n => optionFilterNot(someFrom(n, integer), someFrom(n + 3, integer), integer),
      compile((n: BigInt) =>
          optionFilterNot(someFrom(n, integer), someFrom(n + 3, integer), integer)
      )
    )
    onInteger(
      "Option.filterNot, function",
      n => optionFilterNot(someFrom(n, function), someFrom(n + 3, function), ofFunction),
      compile((n: BigInt) =>
          optionFilterNot(someFrom(n, function), someFrom(n + 3, function), ofFunction)
      )
    )
    onInteger(
      "Option.find, integer",
      n => optionFind(someFrom(n, integer), someFrom(n + 3, integer), integer),
      compile((n: BigInt) => optionFind(someFrom(n, integer), someFrom(n + 3, integer), integer))
    )
    onInteger(
      "Option.find, function",
      n => optionFind(someFrom(n, function), someFrom(n + 3, function), ofFunction),
      compile((n: BigInt) =>
          optionFind(someFrom(n, function), someFrom(n + 3, function), ofFunction)
      )
    )
    onInteger(
      "Option.exists, integer",
      n => optionExists(someFrom(n, integer), someFrom(n + 3, integer), integer),
      compile((n: BigInt) => optionExists(someFrom(n, integer), someFrom(n + 3, integer), integer))
    )
    onInteger(
      "Option.exists, function",
      n => optionExists(someFrom(n, function), someFrom(n + 3, function), ofFunction),
      compile((n: BigInt) =>
          optionExists(someFrom(n, function), someFrom(n + 3, function), ofFunction)
      )
    )
    onInteger(
      "Option.forall, integer",
      n => optionForall(someFrom(n, integer), someFrom(n + 3, integer), integer),
      compile((n: BigInt) => optionForall(someFrom(n, integer), someFrom(n + 3, integer), integer))
    )
    onInteger(
      "Option.forall, function",
      n => optionForall(someFrom(n, function), someFrom(n + 3, function), ofFunction),
      compile((n: BigInt) =>
          optionForall(someFrom(n, function), someFrom(n + 3, function), ofFunction)
      )
    )

    onInteger(
      "List.take on functions in concrete code",
      n => functionsTake(n),
      compile((n: BigInt) => functionsTake(n))
    )
    onInteger(
      "List.forall on functions in concrete code",
      n => functionsForall(n),
      compile((n: BigInt) => functionsForall(n))
    )
    onInteger(
      "Option.orElse on a function in concrete code",
      n => functionOrElse(n),
      compile((n: BigInt) => functionOrElse(n))
    )
    onInteger(
      "Option.getOrElse on a function in concrete code",
      n => functionGetOrElse(n),
      compile((n: BigInt) => functionGetOrElse(n))
    )
    onInteger(
      "List.filterMap to functions in concrete code",
      n => functionsFilterMap(n),
      compile((n: BigInt) => functionsFilterMap(n))
    )
    onInteger(
      "List.appended on functions in concrete code",
      n => functionsAppended(n),
      compile((n: BigInt) => functionsAppended(n))
    )
    onInteger(
      "List.contains",
      n => containsOf(four(n, integer), BigInt(4)),
      compile((n: BigInt) => containsOf(four(n, integer), BigInt(4)))
    )
    onInteger(
      "List.distinct",
      n => distinctOf(four(n, integer), integer),
      compile((n: BigInt) => distinctOf(four(n, integer), integer))
    )
    onInteger(
      "List.sort",
      n => sortOf(four(n, integer), integer),
      compile((n: BigInt) => sortOf(four(n, integer), integer))
    )
    onInteger(
      "List.zip",
      n => zipOf(four(n, integer), integer),
      compile((n: BigInt) => zipOf(four(n, integer), integer))
    )
    onInteger(
      "a list of integers for a parameter that is not annotated",
      n => secondOf(four(n, integer), integer),
      compile((n: BigInt) => secondOf(four(n, integer), integer))
    )
    onInteger(
      "a list of integers for a parameter that is not annotated, through two generic functions",
      n => secondOfCounted(1, four(n, integer), integer),
      compile((n: BigInt) => secondOfCounted(1, four(n, integer), integer))
    )
    onInteger(
      "a list of integers in a parameter",
      n => secondOfParameter(four(n, integer).list, integer),
      compile((n: BigInt) => secondOfParameter(four(n, integer).list, integer))
    )
    onInteger(
      "a list of integers in a local value",
      n => secondOfValue(four(n, integer), integer),
      compile((n: BigInt) => secondOfValue(four(n, integer), integer))
    )
    onInteger(
      "a list of integers for a recursive function",
      integersNth,
      compile((n: BigInt) => integersNth(n))
    )
    onInteger(
      "a list of integers for a recursive function that calls methods",
      integersNthByMethods,
      compile((n: BigInt) => integersNthByMethods(n))
    )
    onInteger(
      "an option of an integer for a recursive function",
      integersGetAfter,
      compile((n: BigInt) => integersGetAfter(n))
    )
    onInteger(
      "a list of integers for a recursive function, in generic code",
      n => nthOf(four(n, integer), integer),
      compile((n: BigInt) => nthOf(four(n, integer), integer))
    )
    onInteger(
      "a list of functions for an annotated parameter of a recursive function",
      functionsNthAnnotated,
      compile((n: BigInt) => functionsNthAnnotated(n))
    )
    onInteger(
      "an if for an annotated parameter, integers in generic code",
      n => readIf(four(n, integer), integer, n),
      compile((n: BigInt) => readIf(four(n, integer), integer, n))
    )
    onInteger(
      "an if for an annotated parameter, functions in generic code",
      n => readIf(four(n, function), ofFunction, n),
      compile((n: BigInt) => readIf(four(n, function), ofFunction, n))
    )
    onInteger(
      "an if that makes a list for an annotated parameter, integers in generic code",
      n => readIfNew(four(n, integer), integer, n),
      compile((n: BigInt) => readIfNew(four(n, integer), integer, n))
    )
    onInteger(
      "an if that makes a list for an annotated parameter, functions in generic code",
      n => readIfNew(four(n, function), ofFunction, n),
      compile((n: BigInt) => readIfNew(four(n, function), ofFunction, n))
    )
    onInteger(
      "a match for an annotated parameter, integers in generic code",
      n => readMatch(four(n, integer), integer),
      compile((n: BigInt) => readMatch(four(n, integer), integer))
    )
    onInteger(
      "a match for an annotated parameter, functions in generic code",
      n => readMatch(four(n, function), ofFunction),
      compile((n: BigInt) => readMatch(four(n, function), ofFunction))
    )
    onInteger(
      "an if for an annotated parameter, integers",
      n => integersReadIf(n),
      compile((n: BigInt) => integersReadIf(n))
    )
    onInteger(
      "an if for an annotated parameter, functions",
      n => functionsReadIf(n),
      compile((n: BigInt) => functionsReadIf(n))
    )
    onInteger(
      "an if for an annotated parameter, a function is the result",
      n => functionFirstIf(n),
      compile((n: BigInt) => functionFirstIf(n))
    )
    onInteger(
      "an if for an annotated parameter that is converted, integers",
      n => integersHeldIf(n),
      compile((n: BigInt) => integersHeldIf(n))
    )
    onInteger(
      "an if for an annotated parameter that is converted, integers in generic code",
      n => lengthOfHeldIf(four(n, integer), integer, n),
      compile((n: BigInt) => lengthOfHeldIf(four(n, integer), integer, n))
    )
    onInteger(
      "a list of integers for functions that call each other",
      n => even(3, four(n, integer), integer),
      compile((n: BigInt) => even(3, four(n, integer), integer))
    )
    onInteger(
      "a list of functions for an annotated parameter",
      n => secondAnnotatedOf(four(n, function), ofFunction),
      compile((n: BigInt) => secondAnnotatedOf(four(n, function), ofFunction))
    )
    onInteger(
      "an integer in an argument for an annotated parameter",
      n => literalArgument(n, n, integer),
      compile((n: BigInt) => literalArgument(n, n, integer))
    )
    onInteger(
      "a function in an argument for an annotated parameter",
      n => literalArgument(n, function(n), ofFunction),
      compile((n: BigInt) => literalArgument(n, function(n), ofFunction))
    )

    test("a method that needs elements with a Data form is refused on functions") {
        for options <- scala.List(Options.release, Options.debug) do
            given Options = options
            def refused(method: String, sir: SIR): Unit =
                val error = intercept[LoweringException](sir.toUplc())
                assert(error.getMessage.contains(s"The method '$method' can't be called"))
            refused("zip", compile((n: BigInt) => functionsZip(n)))
            refused("groupBy", compile((n: BigInt) => functionsGroupBy(n)))
    }

    test("a list of functions is refused where it is converted to Data") {
        for options <- scala.List(Options.release, Options.debug) do
            given Options = options
            def refused(part: String, sir: SIR): Unit =
                val error = intercept[LoweringException](sir.toUplc())
                assert(error.getMessage.contains(part))
            val inConcrete =
                "A scalus.cardano.onchain.plutus.prelude.List[Int -> Int] can't be converted"
            refused(inConcrete, compile((n: BigInt) => functionsSecond(n)))
            refused(inConcrete, compile((n: BigInt) => functionsValue(n)))
            refused(
              inConcrete,
              compile((n: BigInt) => functionsParameter(four(n, function).list, n))
            )
            refused(inConcrete, compile((n: BigInt) => functionsNth(n)))
            refused(inConcrete, compile((n: BigInt) => functionsNthByMethods(n)))
            refused(
              "A scalus.cardano.onchain.plutus.prelude.Option[Int -> Int] can't be converted",
              compile((n: BigInt) => functionsGetAfter(n))
            )
    }

    test("a list of functions fails in generic code that converts it to Data") {
        // The conversion is right for any other type, and the call does not convert the list.
        for options <- scala.List(Options.release, Options.debug) do
            given Options = options
            def fails(sir: SIR): Unit = {
                val applied = sir.toUplc() $ Term.Const(Constant.Integer(3))
                assert(applied.evaluateDebug.isFailure)
            }
            fails(compile((n: BigInt) => nthOf(four(n, function), ofFunction)))
            fails(compile((n: BigInt) => functionsHeldIf(n)))
            fails(compile((n: BigInt) => functionsHeldMatch(n)))
            fails(compile((n: BigInt) => lengthOfHeldIf(four(n, function), ofFunction, n)))
            fails(compile((n: BigInt) => even(3, four(n, function), ofFunction)))
            fails(compile((n: BigInt) => odd(3, four(n, function), ofFunction)))
            fails(compile((n: BigInt) => secondOf(four(n, function), ofFunction)))
            fails(compile((n: BigInt) => secondOfParameter(four(n, function).list, ofFunction)))
            fails(compile((n: BigInt) => secondOfValue(four(n, function), ofFunction)))
            fails(compile((n: BigInt) => secondOfCounted(1, four(n, function), ofFunction)))
            fails(compile((n: BigInt) => zipOf(four(n, function), ofFunction)))
    }

    test("the messages are those of the ordinary methods") {
        given Options = Options.debug
        def logs(sir: SIR): Seq[String] = run(sir, 1) match
            case failure: Result.Failure => failure.logs
            case other                   => fail(other.toString)
        def isIn(message: String, sir: SIR): Unit =
            val found = logs(sir)
            assert(found.exists(_.contains(message)), found)
        isIn("head of empty list", compile((n: BigInt) => four(n, integer).list.drop(9).head))
        isIn(
          "tail of empty list",
          compile((n: BigInt) => four(n, integer).list.drop(9).tail.length)
        )
        isIn("last of empty list", compile((n: BigInt) => four(n, integer).list.drop(9).last))
        isIn("Index out of bounds in List.at", compile((n: BigInt) => four(n, integer).list.at(9)))
        isIn("None.get", compile((n: BigInt) => someFrom(n, integer).option.get))
    }
}
