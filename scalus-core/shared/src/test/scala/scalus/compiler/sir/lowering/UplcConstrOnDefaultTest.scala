package scalus.compiler.sir.lowering

import org.scalatest.funsuite.AnyFunSuite
import scalus.*
import scalus.cardano.onchain.plutus.prelude.*
import scalus.cardano.onchain.plutus.v1.{Address, Credential, PubKeyHash, Value}
import scalus.cardano.onchain.plutus.v2.TxOut
import scalus.cardano.onchain.plutus.v3.{TxId, TxInInfo, TxOutRef}
import scalus.compiler.{compile, Compile, Options, UplcRepr, UplcRepresentation}
import scalus.compiler.sir.SIR
import scalus.uplc.builtin.{ByteString, Data, FromData, ToData}
import scalus.uplc.builtin.ByteString.hex
import scalus.uplc.builtin.Data.toData
import scalus.uplc.{Constant, Term}
import scalus.uplc.eval.{PlutusVM, Result}

/** What a function returns beside its value. */
@UplcRepr(UplcRepresentation.UplcConstrOnDefault)
case class Counted[A](value: A, count: BigInt)

/** The same with the type argument's own form, for comparison. */
@UplcRepr(UplcRepresentation.UplcConstr)
case class CountedOwn[A](value: A, count: BigInt)

/** Fields that mention the type parameter, and fields with annotations of their own. */
@UplcRepr(UplcRepresentation.UplcConstrOnDefault)
case class Collected[A](
    all: List[A],
    last: Option[A],
    @UplcRepr(UplcRepresentation.UplcConstrOnDefault) native: List[A],
    f: BigInt => BigInt
)

@UplcRepr(UplcRepresentation.UplcConstrOnDefault)
enum Progress[+A]:
    case Start
    case Running(value: A, steps: BigInt)
    case Finished(value: A)

/** A recursive type. */
@UplcRepr(UplcRepresentation.UplcConstrOnDefault)
enum Stack[+A]:
    case Empty
    case Push(top: A, rest: Stack[A])

@UplcRepr(UplcRepresentation.UplcConstr)
case class NativePoint(x: BigInt, y: BigInt)

case class DataPoint(x: BigInt, y: BigInt)

@Compile
object UplcConstrOnDefaultDefs {
    given Eq[NativePoint] = Eq.derived
    given FromData[NativePoint] = FromData.derived
    given ToData[NativePoint] = ToData.derived
    given Eq[DataPoint] = Eq.derived
    given countedEq[A](using Eq[A]): Eq[Counted[A]] = Eq.derived
    given FromData[DataPoint] = FromData.derived
    given ToData[DataPoint] = ToData.derived
    given countedToData[A](using ToData[A]): ToData[Counted[A]] = ToData.derived
    given countedFromData[A](using FromData[A]): FromData[Counted[A]] = FromData.derived

    // The functions are recursive, so that they are not inlined.

    /** Generic code that makes the value. */
    def make[A](n: BigInt, a: A): Counted[A] =
        if n <= BigInt(0) then Counted(a, n) else make(n - 1, a)

    /** Generic code that reads one and makes another. */
    def step[A](n: BigInt, c: Counted[A]): Counted[A] =
        if n <= BigInt(0) then c else step(n - 1, Counted(c.value, c.count + 1))

    def map[A, B](l: List[A], f: (A, BigInt) => Counted[B], n: BigInt): Counted[List[B]] =
        l match
            case List.Nil => Counted(List.Nil, n)
            case List.Cons(h, t) =>
                map(t, f, n) match
                    case Counted(rest, n1) =>
                        f(h, n1) match
                            case Counted(b, n2) => Counted(List.Cons(b, rest), n2)

    def mapOwn[A, B](l: List[A], f: (A, BigInt) => CountedOwn[B], n: BigInt): CountedOwn[List[B]] =
        l match
            case List.Nil => CountedOwn(List.Nil, n)
            case List.Cons(h, t) =>
                mapOwn(t, f, n) match
                    case CountedOwn(rest, n1) =>
                        f(h, n1) match
                            case CountedOwn(b, n2) => CountedOwn(List.Cons(b, rest), n2)

    def find[A](l: List[A], f: (A, BigInt) => Counted[Boolean], n: BigInt): Counted[Option[A]] =
        l match
            case List.Nil => Counted(Option.None, n)
            case List.Cons(h, t) =>
                f(h, n) match
                    case Counted(found, n1) =>
                        if found then Counted(Option.Some(h), n1) else find(t, f, n1)

    def use(i: TxInInfo): BigInt = i.outRef.idx + i.resolved.value.getLovelace

    // Concrete code makes the value, generic code changes it, concrete code reads it.

    def integer(n: BigInt): BigInt = step(3, make(3, n + 1)) match
        case Counted(v, c) => v * 100 + c
    def integerFromConcrete(n: BigInt): BigInt = {
        val c = step(3, Counted(n + 1, n))
        c.value * 100 + c.count
    }
    def boolean(n: BigInt): BigInt = {
        val c = step(3, Counted(n > BigInt(4), n))
        if c.value then c.count else BigInt(0)
    }
    def dataPoint(n: BigInt): BigInt = {
        val c = step(3, Counted(DataPoint(n, n + 1), n))
        c.value.x * 100 + c.value.y * 10 + c.count
    }
    def nativePoint(n: BigInt): BigInt = {
        val c = step(3, Counted(NativePoint(n, n + 1), n))
        c.value.x * 100 + c.value.y * 10 + c.count
    }
    def pubKeyHash(n: BigInt): BigInt = {
        val c = step(3, Counted(PubKeyHash(hex"abcd"), n))
        c.value.hash.length + c.count
    }
    def list(n: BigInt): BigInt = {
        val c = step(3, Counted(List(n, n + 1, n + 2), n))
        c.value.foldLeft(c.count)((a, b) => a * 10 + b)
    }
    def emptyList(n: BigInt): BigInt = {
        val c = step(3, Counted(List.empty[(BigInt, BigInt)], n))
        c.value.length + c.count
    }
    def pairs(n: BigInt): BigInt = {
        val c = step(3, Counted(List((n, n + 1), (n + 2, n + 3)), n))
        c.value.foldLeft(c.count)((a, p) => a * 100 + p._1 * 10 + p._2)
    }
    def option(n: BigInt): BigInt = step(3, Counted(Option.Some(n), n)) match
        case Counted(Option.Some(v), c) => v * 100 + c
        case Counted(Option.None, c)    => c
    def function(n: BigInt): BigInt = {
        val c = step(3, Counted((x: BigInt) => x * 2 + n, n))
        c.value(10) + c.count
    }
    def functionByMatch(n: BigInt): BigInt = step(3, Counted((x: BigInt) => x * 2 + n, n)) match
        case Counted(f, c) => f(10) + c
    def passOwn[A](n: BigInt, c: CountedOwn[A]): CountedOwn[A] =
        if n <= BigInt(0) then c else passOwn(n - 1, c)
    def functionOwnForm(n: BigInt): BigInt =
        passOwn(3, CountedOwn((x: BigInt) => x * 2 + n, n)) match
            case CountedOwn(f, c) => f(10) + c
    def curried(n: BigInt): BigInt = {
        val c = step(3, Counted((x: BigInt) => (p: DataPoint) => x * p.x + p.y, n))
        c.value(10)(DataPoint(n, n + 1)) + c.count
    }

    def makeOwn[A](n: BigInt, a: A): CountedOwn[A] =
        if n <= BigInt(0) then CountedOwn(a, n) else makeOwn(n - 1, a)
    def same[A](n: BigInt, a: A): A = if n <= BigInt(0) then a else same(n - 1, a)
    def functionGiven(n: BigInt): BigInt = make(3, (x: BigInt) => x * 2 + n) match
        case Counted(f, c) => f(10) + c
    def functionGivenSelected(n: BigInt): BigInt = make(3, (x: BigInt) => x * 2 + n).value(10)
    def functionGivenOwn(n: BigInt): BigInt = makeOwn(3, (x: BigInt) => x * 2 + n) match
        case CountedOwn(f, c) => f(10) + c
    def functionGivenOwnSelected(n: BigInt): BigInt = makeOwn(3, (x: BigInt) => x * 2 + n).value(10)
    def curriedGiven(n: BigInt): BigInt =
        make(3, (x: BigInt) => (p: DataPoint) => x * p.x + p.y).value(10)(DataPoint(n, n + 1))
    def functionThroughMany(n: BigInt): BigInt = {
        val f = (x: BigInt) => x * 2 + n
        val g = same(2, make(3, same(2, f)).value)
        val h = step(2, Counted(g, n)).value
        makeOwn(2, h).value(10) * 1000 + step(2, Counted(h, n)).value(f(1)) + g(3)
    }

    /** Generic code that makes a function over its own type parameter. */
    def functionOfAbstract[B](n: BigInt, b: B): Counted[B => B] =
        if n <= BigInt(0) then Counted(x => x, n) else functionOfAbstract(n - 1, b)
    def nested(n: BigInt): BigInt = {
        val c = step(3, Counted(Counted(n, n + 1), n + 2))
        c.value.value * 100 + c.value.count * 10 + c.count
    }

    /** Generic code that uses a field whose type mentions the type parameter. */
    def sizes[A](n: BigInt, c: Collected[A]): BigInt =
        if n <= BigInt(0) then c.native.length * 10 + c.all.length else sizes(n - 1, c)
    def genericSizes(l: List[TxInInfo]): BigInt = sizes(2, addAll(l, none[TxInInfo](_ + 1)))

    /** The gap was the same for a type with its type argument's own form. */
    def ownForm(n: BigInt): BigInt = {
        val c = CountedOwn(DataPoint(n, n + 1), n)
        c.value.x * 100 + c.value.y * 10 + c.count
    }
    def branches(n: BigInt): BigInt = {
        val c =
            if n > BigInt(4) then make(2, n)
            else if n > BigInt(2) then Counted(n * 2, n)
            else step(1, Counted(n * 3, n))
        c.value * 100 + c.count
    }

    // Through the generic functions with a lambda.

    def mapIntegers(l: List[BigInt]): BigInt =
        map(l, (a: BigInt, n) => Counted(a * 2, n + a), 0) match
            case Counted(v, n) => v.foldLeft(n)((a, b) => a * 10 + b)
    def mapIntegersOwn(l: List[BigInt]): BigInt =
        mapOwn(l, (a: BigInt, n) => CountedOwn(a * 2, n + a), 0) match
            case CountedOwn(v, n) => v.foldLeft(n)((a, b) => a * 10 + b)
    def mapInputs(l: List[TxInInfo]): BigInt =
        map(l, (i: TxInInfo, n) => Counted(i, n + use(i)), 0) match
            case Counted(v, n) => v.foldLeft(n)((a, i) => a * 10 + i.outRef.idx)
    def mapInputsToOutputs(l: List[TxInInfo]): BigInt =
        map(l, (i: TxInInfo, n) => Counted(i.resolved, n + i.outRef.idx), 0) match
            case Counted(v, n) => v.foldLeft(n)((a, o) => a + o.value.getLovelace)
    def mapToNative(l: List[BigInt]): BigInt =
        map(l, (a: BigInt, n) => Counted(NativePoint(a, a + 1), n + a), 0) match
            case Counted(v, n) => v.foldLeft(n)((a, p) => a * 10 + p.x + p.y)
    def findInput(l: List[TxInInfo]): BigInt =
        find(l, (i: TxInInfo, n) => Counted(i.outRef.idx == BigInt(1), n + 1), 0) match
            case Counted(Option.Some(i), n) => use(i) + n
            case Counted(Option.None, n)    => n

    // Equality, and Data at the border of the script.

    def equal(n: BigInt): Boolean = step(1, Counted(n, n)) === Counted(n, n + 1)
    def equalPoints(n: BigInt): Boolean =
        step(1, Counted(DataPoint(n, n), n)) === Counted(DataPoint(n, n), n + 1)
    def toAndFromData(d: Data): Data = {
        val c = d.to[Counted[BigInt]]
        step(2, Counted(c.value + 1, c.count)).toData
    }

    // Fields that mention the type parameter.

    def add[A](c: Collected[A], a: A): Collected[A] =
        Collected(List.Cons(a, c.all), Option.Some(a), List.Cons(a, c.native), c.f)
    def addAll[A](l: List[A], c: Collected[A]): Collected[A] = l match
        case List.Nil        => c
        case List.Cons(h, t) => addAll(t, add(c, h))
    def none[A](f: BigInt => BigInt): Collected[A] =
        Collected(List.empty[A], Option.None, List.empty[A], f)

    def collectIntegers(l: List[BigInt]): BigInt = {
        val c = add(addAll(l, none[BigInt](_ + 1)), BigInt(7))
        val last = c.last match
            case Option.Some(v) => v
            case Option.None    => BigInt(0)
        c.f(c.all.foldLeft(last)((a, b) => a * 10 + b) + sum(c.native))
    }
    def sum(@UplcRepr(UplcRepresentation.UplcConstrOnDefault) l: List[BigInt]): BigInt = l match
        case List.Nil        => 0
        case List.Cons(h, t) => h + sum(t)
    def collectInputs(l: List[TxInInfo]): BigInt = {
        val c = addAll(l, none[TxInInfo](_ + 1))
        val last = c.last match
            case Option.Some(i) => use(i)
            case Option.None    => BigInt(0)
        val first = c.native match
            case List.Cons(i, _) => use(i)
            case List.Nil        => BigInt(0)
        c.f(c.all.foldLeft(last)((a, i) => a + use(i)) + first)
    }
    def nativeFold(l: List[TxInInfo]): BigInt =
        addAll(l, none[TxInInfo](_ + 1)).native.foldLeft(BigInt(0))((a, i) => a * 2 + use(i))
    def nativeMap(l: List[TxInInfo]): BigInt =
        addAll(l, none[TxInInfo](_ + 1)).native
            .map(i => i.resolved)
            .foldLeft(BigInt(0))((a, o) => a + o.value.getLovelace)
    def nativeHeads(l: List[TxInInfo]): BigInt = {
        val c = addAll(l, none[TxInInfo](_ + 1))
        val xs = c.native
        val rest = xs.tail
        use(xs.head) + use(c.all.head) * 2 + use(rest.head) + xs.length + c.last.get.outRef.idx
    }
    def nativeFilter(l: List[TxInInfo]): BigInt =
        addAll(l, none[TxInInfo](_ + 1)).native
            .filter(i => i.outRef.idx > BigInt(0))
            .foldLeft(BigInt(0))((a, i) => a + use(i))
    def nativeFind(l: List[TxInInfo]): BigInt =
        addAll(l, none[TxInInfo](_ + 1)).native.find(i => i.outRef.idx == BigInt(1)) match
            case Option.Some(i) => use(i)
            case Option.None    => BigInt(0)
    def nativeIntegersMap(l: List[BigInt]): BigInt =
        addAll(l, none[BigInt](_ + 1)).native.map(_ + 1).foldLeft(BigInt(0))((a, b) => a * 10 + b)
    def nativeListsHead(l: List[BigInt]): BigInt =
        addAll(List(l, l), none[List[BigInt]](_ + 1)).native
            .map(_.head)
            .foldLeft(BigInt(0))((a, b) => a * 10 + b)

    // Enums.

    def advance[A](n: BigInt, p: Progress[A], first: A): Progress[A] = p match
        case Progress.Start => advance(n, Progress.Running(first, 0), first)
        case Progress.Running(v, s) =>
            if s >= n then Progress.Finished(v) else advance(n, Progress.Running(v, s + 1), first)
        case Progress.Finished(_) => p
    def progress(n: BigInt): BigInt = advance(n, Progress.Start, n * 2) match
        case Progress.Start         => 0
        case Progress.Running(_, s) => s
        case Progress.Finished(v)   => v + 1
    def progressInputs(l: List[TxInInfo]): BigInt =
        advance(2, Progress.Running(l.head, 0), l.head) match
            case Progress.Finished(i) => use(i)
            case _                    => 0
    def pushAll[A](l: List[A], s: Stack[A]): Stack[A] = l match
        case List.Nil        => s
        case List.Cons(h, t) => pushAll(t, Stack.Push(h, s))
    def total(s: Stack[BigInt], a: BigInt): BigInt = s match
        case Stack.Empty      => a
        case Stack.Push(t, r) => total(r, a * 10 + t)
    def stack(l: List[BigInt]): BigInt = total(Stack.Push(BigInt(9), pushAll(l, Stack.Empty)), 0)
    def stackOfInputs(l: List[TxInInfo]): BigInt = pushAll(l, Stack.Empty) match
        case Stack.Push(i, Stack.Push(j, _)) => use(i) * 10 + use(j)
        case _                               => 0
}

/** `@UplcRepr(UplcConstrOnDefault)`: generic and concrete code agree on the form of a field whose
  * type is a type parameter, so each program gives on chain what it gives on the JVM.
  */
class UplcConstrOnDefaultTest extends AnyFunSuite {
    import UplcConstrOnDefaultDefs.{*, given}

    private given PlutusVM = PlutusVM.makePlutusV3VM()
    private given Options = Options.release

    private val inputs: List[TxInInfo] = List.from(scala.List.tabulate(3) { i =>
        TxInInfo(
          TxOutRef(TxId(ByteString.fromHex("ab" * 32)), BigInt(i)),
          TxOut(
            Address(
              Credential.PubKeyCredential(PubKeyHash(ByteString.fromHex("cd" * 28))),
              Option.None
            ),
            Value.lovelace(BigInt(1000 + i))
          )
        )
    })
    private val integers: List[BigInt] = List(1, 2, 3)

    private def run(sir: SIR, arg: Term): Result = (sir.toUplc() $ arg).evaluateDebug

    private def check(name: String, sir: => SIR, arg: => Term, expected: => Constant): Unit =
        test(name) {
            run(sir, arg) match
                case Result.Success(Term.Const(c, _), _, _, _) => assert(c == expected)
                case other                                     => fail(other.toString)
        }

    private def int(n: BigInt): Term = Term.Const(Constant.Integer(n))
    private def data(d: Data): Term = Term.Const(Constant.Data(d))

    private def onInteger(name: String, jvm: BigInt => BigInt, sir: => SIR): Unit =
        for n <- scala.List(1, 3, 5) do check(s"$name at $n", sir, int(n), Constant.Integer(jvm(n)))
    private def onIntegers(name: String, jvm: List[BigInt] => BigInt, sir: => SIR): Unit =
        check(name, sir, data(integers.toData), Constant.Integer(jvm(integers)))
    private def onInputs(name: String, jvm: List[TxInInfo] => BigInt, sir: => SIR): Unit =
        check(name, sir, data(inputs.toData), Constant.Integer(jvm(inputs)))

    onInteger("an integer", integer, compile((n: BigInt) => integer(n)))
    onInteger(
      "an integer, made by concrete code",
      integerFromConcrete,
      compile((n: BigInt) => integerFromConcrete(n))
    )
    onInteger("a boolean", boolean, compile((n: BigInt) => boolean(n)))
    onInteger("a case class", dataPoint, compile((n: BigInt) => dataPoint(n)))
    onInteger("a native case class", nativePoint, compile((n: BigInt) => nativePoint(n)))
    onInteger("a wrapper of one field", pubKeyHash, compile((n: BigInt) => pubKeyHash(n)))
    onInteger("a list", list, compile((n: BigInt) => list(n)))
    onInteger("an empty list of pairs", emptyList, compile((n: BigInt) => emptyList(n)))
    onInteger("a list of pairs", pairs, compile((n: BigInt) => pairs(n)))
    onInteger("an option", option, compile((n: BigInt) => option(n)))
    onInteger("a function", function, compile((n: BigInt) => function(n)))
    onInteger("a function, by match", functionByMatch, compile((n: BigInt) => functionByMatch(n)))
    onInteger(
      "a function of a value in its own form, by match",
      functionOwnForm,
      compile((n: BigInt) => functionOwnForm(n))
    )
    onInteger("a curried function", curried, compile((n: BigInt) => curried(n)))
    onInteger(
      "a function given to generic code, by match",
      functionGiven,
      compile((n: BigInt) => functionGiven(n))
    )
    onInteger(
      "a function given to generic code, by selection",
      functionGivenSelected,
      compile((n: BigInt) => functionGivenSelected(n))
    )
    onInteger(
      "a function given to generic code that makes a value in its own form, by match",
      functionGivenOwn,
      compile((n: BigInt) => functionGivenOwn(n))
    )
    onInteger(
      "a function given to generic code that makes a value in its own form, by selection",
      functionGivenOwnSelected,
      compile((n: BigInt) => functionGivenOwnSelected(n))
    )
    onInteger(
      "a curried function given to generic code",
      curriedGiven,
      compile((n: BigInt) => curriedGiven(n))
    )
    onInteger(
      "a function through generic code many times",
      functionThroughMany,
      compile((n: BigInt) => functionThroughMany(n))
    )
    onInteger(
      "a function over an abstract type",
      n => functionOfAbstract(n, n).value(n),
      compile((n: BigInt) => functionOfAbstract(n, n).value(n))
    )
    onInteger("a value of the same type", nested, compile((n: BigInt) => nested(n)))
    onInteger("a field of a value in its own form", ownForm, compile((n: BigInt) => ownForm(n)))
    onInteger("branches made in different ways", branches, compile((n: BigInt) => branches(n)))

    onIntegers(
      "map over integers",
      mapIntegers,
      compile((d: Data) => mapIntegers(d.to[List[BigInt]]))
    )
    onInputs("map over inputs", mapInputs, compile((d: Data) => mapInputs(d.to[List[TxInInfo]])))
    onInputs(
      "map from inputs to outputs",
      mapInputsToOutputs,
      compile((d: Data) => mapInputsToOutputs(d.to[List[TxInInfo]]))
    )
    onIntegers(
      "map to a native case class",
      mapToNative,
      compile((d: Data) => mapToNative(d.to[List[BigInt]]))
    )
    onInputs("find an input", findInput, compile((d: Data) => findInput(d.to[List[TxInInfo]])))

    check("equality", compile((n: BigInt) => equal(n)), int(3), Constant.Bool(true))
    check(
      "equality of case classes",
      compile((n: BigInt) => equalPoints(n)),
      int(3),
      Constant.Bool(true)
    )
    check(
      "to and from Data",
      compile((d: Data) => toAndFromData(d)),
      data(Counted(BigInt(4), BigInt(5)).toData),
      Constant.Data(Counted(BigInt(5), BigInt(7)).toData)
    )

    onIntegers(
      "fields that mention the type parameter, at an integer",
      collectIntegers,
      compile((d: Data) => collectIntegers(d.to[List[BigInt]]))
    )
    onInputs(
      "fields that mention the type parameter, at an input",
      collectInputs,
      compile((d: Data) => collectInputs(d.to[List[TxInInfo]]))
    )
    onInputs(
      "a native list: fold",
      nativeFold,
      compile((d: Data) => nativeFold(d.to[List[TxInInfo]]))
    )
    onInputs("a native list: map", nativeMap, compile((d: Data) => nativeMap(d.to[List[TxInInfo]])))
    onInputs(
      "a native list: head, tail and length, through a local value",
      nativeHeads,
      compile((d: Data) => nativeHeads(d.to[List[TxInInfo]]))
    )
    onInputs(
      "a native list in generic code",
      genericSizes,
      compile((d: Data) => genericSizes(d.to[List[TxInInfo]]))
    )
    onInputs(
      "a native list: filter",
      nativeFilter,
      compile((d: Data) => nativeFilter(d.to[List[TxInInfo]]))
    )
    onInputs(
      "a native list: find",
      nativeFind,
      compile((d: Data) => nativeFind(d.to[List[TxInInfo]]))
    )
    onIntegers(
      "a native list of integers: map",
      nativeIntegersMap,
      compile((d: Data) => nativeIntegersMap(d.to[List[BigInt]]))
    )
    onIntegers(
      "a native list of lists: map",
      nativeListsHead,
      compile((d: Data) => nativeListsHead(d.to[List[BigInt]]))
    )

    onInteger("an enum", progress, compile((n: BigInt) => progress(n)))
    onInputs(
      "an enum of inputs",
      progressInputs,
      compile((d: Data) => progressInputs(d.to[List[TxInInfo]]))
    )
    onIntegers("a recursive enum", stack, compile((d: Data) => stack(d.to[List[BigInt]])))
    onInputs(
      "a recursive enum of inputs",
      stackOfInputs,
      compile((d: Data) => stackOfInputs(d.to[List[TxInInfo]]))
    )

    test("a lambda given to generic code does not rebuild its result") {
        val arg = data(integers.toData)
        val onDefault = run(compile((d: Data) => mapIntegers(d.to[List[BigInt]])), arg)
        val own = run(compile((d: Data) => mapIntegersOwn(d.to[List[BigInt]])), arg)
        info(s"on default ${onDefault.budget}, own form ${own.budget}")
        assert(own.isSuccess)
        assert(onDefault.budget.memory < own.budget.memory)
        assert(onDefault.budget.steps < own.budget.steps)
    }
}
