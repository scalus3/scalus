package scalus.compiler.sir.lowering

import org.scalatest.funsuite.AnyFunSuite
import scalus.*
import scalus.cardano.ledger.{Language, MajorProtocolVersion}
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
@UplcRepr(UplcRepresentation.UplcConstrOnData)
case class Counted[A](value: A, count: BigInt)

/** The same with the type argument's own form, for comparison. */
@UplcRepr(UplcRepresentation.UplcConstr)
case class CountedOwn[A](value: A, count: BigInt)

/** Fields that mention the type parameter, and fields with annotations of their own. */
@UplcRepr(UplcRepresentation.UplcConstrOnData)
case class Collected[A](
    all: List[A],
    last: Option[A],
    @UplcRepr(UplcRepresentation.UplcConstrOnData) native: List[A],
    f: BigInt => BigInt
)

@UplcRepr(UplcRepresentation.UplcConstrOnData)
enum Progress[+A]:
    case Start
    case Running(value: A, steps: BigInt)
    case Finished(value: A)

/** A recursive type. */
@UplcRepr(UplcRepresentation.UplcConstrOnData)
enum Stack[+A]:
    case Empty
    case Push(top: A, rest: Stack[A])

/** A list in the form of its annotation, in a generic type. */
@UplcRepr(UplcRepresentation.UplcConstrOnData)
case class Listed[A](@UplcRepr(UplcRepresentation.UplcConstrOnData) list: List[A], n: BigInt)

@UplcRepr(UplcRepresentation.UplcConstrOnData)
case class Perhaps[A](@UplcRepr(UplcRepresentation.UplcConstrOnData) option: Option[A], n: BigInt)

/** A list with `UplcConstr`, whose scripts must not depend on `UplcConstrOnData`. */
@UplcRepr(UplcRepresentation.UplcConstr)
case class ListedOwn[A](@UplcRepr(UplcRepresentation.UplcConstr) list: List[A], n: BigInt)

/** Recursive types whose recursive field has other type arguments. */
@UplcRepr(UplcRepresentation.UplcConstrOnData)
enum Nest[A]:
    case Flat(a: A)
    case Deep(n: Nest[Option[A]])

@UplcRepr(UplcRepresentation.UplcConstrOnData)
enum Swap[A, B]:
    case End(a: A, b: B)
    case Next(a: A, s: Swap[B, A])

/** A recursive type with two recursive fields. */
@UplcRepr(UplcRepresentation.UplcConstrOnData)
enum Tree[+A]:
    case Leaf(value: A)
    case Node(left: Tree[A], right: Tree[A])

/** Types that are in this form only at an annotated place. */
case class Cell[A](value: A, n: BigInt)
enum Choice[+A]:
    case Neither
    case One(value: A)
    case Many(value: A, n: BigInt)

@UplcRepr(UplcRepresentation.UplcConstrOnData)
case class Holder[A](
    @UplcRepr(UplcRepresentation.UplcConstrOnData) cell: Cell[A],
    @UplcRepr(UplcRepresentation.UplcConstrOnData) choice: Choice[A],
    @UplcRepr(UplcRepresentation.UplcConstrOnData) pair: (A, BigInt)
)

/** Types with `UplcConstr`, from which generic code moves a value to `UplcConstrOnData`. */
@UplcRepr(UplcRepresentation.UplcConstr)
enum ChoiceOwn[+A]:
    case Neither
    case Has(value: A, n: BigInt)

/** Types with no `Data` form. */
case class Doing(f: BigInt => BigInt, n: BigInt)
case class DoingTo[A](f: A => A, a: A)

@UplcRepr(UplcRepresentation.UplcConstr)
case class NativePoint(x: BigInt, y: BigInt)

case class DataPoint(x: BigInt, y: BigInt)

@Compile
object UplcConstrOnDataDefs {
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
    def curriedGiven(n: BigInt): BigInt =
        make(3, (x: BigInt) => (p: DataPoint) => x * p.x + p.y).value(10)(DataPoint(n, n + 1))
    def functionThroughMany(n: BigInt): BigInt = {
        val f = (x: BigInt) => x * 2 + n
        val g = same(2, make(3, same(2, f)).value)
        val h = step(2, Counted(g, n)).value
        h(10) * 1000 + step(2, Counted(h, n)).value(f(1)) + g(3)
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
    def sum(@UplcRepr(UplcRepresentation.UplcConstrOnData) l: List[BigInt]): BigInt = l match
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

    // An element added by concrete code.

    def listed[A](k: BigInt, a: A, c: Listed[A]): Listed[A] =
        if k <= BigInt(0) then c else listed(k - 1, a, Listed(List.Cons(a, c.list), c.n + 1))
    def three(n: BigInt): Listed[BigInt] = listed(3, n, Listed(List.empty[BigInt], 0))
    def digits(l: List[BigInt]): BigInt = l.foldLeft(BigInt(0))((a, b) => a * 10 + b)
    def prepend(n: BigInt): BigInt = digits(Listed(List.Cons(BigInt(7), three(n).list), n).list)
    def prependValue(n: BigInt): BigInt = {
        val l = List.Cons(BigInt(7), three(n).list)
        digits(l) + l.length
    }
    def prependByMethod(n: BigInt): BigInt = digits(three(n).list.prepended(BigInt(7)))
    def prependMany(n: BigInt): BigInt =
        digits(List.Cons(BigInt(7), List.Cons(BigInt(8), three(n).list)))
    def prependToBranch(n: BigInt): BigInt = {
        val c = three(n)
        val l = if n > BigInt(2) then c.list else c.list.tail
        digits(List.Cons(BigInt(7), l))
    }
    def prependInBranch(n: BigInt): BigInt = {
        val c = three(n)
        digits(if n > BigInt(2) then List.Cons(BigInt(7), c.list) else c.list)
    }
    def prependToMatched(n: BigInt): BigInt = {
        val l = three(n).list match
            case List.Cons(_, t) => t
            case List.Nil        => List.empty[BigInt]
        digits(List.Cons(BigInt(7), l))
    }
    def prependInput(l: List[TxInInfo]): BigInt = {
        val c = addAll(l, none[TxInInfo](_ + 1))
        List.Cons(l.head, c.native).foldLeft(BigInt(0))((a, i) => a * 2 + use(i))
    }

    // A list or a field that a pattern has bound.

    def boundTail(n: BigInt): BigInt = three(n).list match
        case List.Nil        => BigInt(0)
        case List.Cons(h, t) => t.foldLeft(h)((a, b) => a * 10 + b) + t.length
    def boundTailInput(l: List[TxInInfo]): BigInt = addAll(l, none[TxInInfo](_ + 1)).native match
        case List.Nil        => BigInt(0)
        case List.Cons(h, t) => use(h) + use(t.head) * 2 + t.map(i => i.outRef.idx).length
    def boundField(n: BigInt): BigInt = three(n) match
        case Listed(l, m) => digits(l) + l.length + m
    def boundFieldInGeneric[A](k: BigInt, c: Listed[A]): BigInt =
        if k <= BigInt(0) then
            c match
                case Listed(l, m) => l.length * 10 + m
        else boundFieldInGeneric(k - 1, c)
    def boundParameter(@UplcRepr(UplcRepresentation.UplcConstrOnData) l: List[BigInt]): BigInt =
        l match
            case List.Nil        => BigInt(0)
            case List.Cons(h, t) => h * 10 + t.length

    // The empty list.

    def emptyField(n: BigInt): BigInt = Listed[BigInt](List.Nil, n).list.length + n
    def emptyFieldInGeneric[A](k: BigInt, a: A): Listed[A] =
        if k <= BigInt(0) then listed(2, a, Listed(List.Nil, k)) else emptyFieldInGeneric(k - 1, a)
    def emptyParameter(n: BigInt): BigInt = sum(List.Nil) + n

    // Lists of functions.

    def functions(n: BigInt): Listed[BigInt => BigInt] =
        Listed(List.Cons((x: BigInt) => x + n, List.Cons((x: BigInt) => x * n, List.Nil)), n)
    def functionsHead(n: BigInt): BigInt = functions(n).list.head(BigInt(2))
    def functionsIsEmpty(n: BigInt): BigInt =
        if functions(n).list.isEmpty then BigInt(1) else BigInt(2)
    def functionsLength(n: BigInt): BigInt = functions(n).list.length
    def functionsFold(n: BigInt): BigInt = functions(n).list.foldLeft(BigInt(5))((a, f) => f(a))
    def functionsByMatch(n: BigInt): BigInt = functions(n).list match
        case List.Cons(f, List.Cons(g, _)) => f(g(BigInt(5)))
        case _                             => BigInt(0)

    // Lists and options that generic code makes, of values that can be functions.

    def twoOf[A](k: BigInt, a: A, b: A): Listed[A] =
        if k <= BigInt(0) then Listed(List.Cons(a, List.Cons(b, List.Nil)), k)
        else twoOf(k - 1, a, b)
    def perhaps[A](k: BigInt, a: A): Perhaps[A] =
        if k <= BigInt(0) then Perhaps(Option.Some(a), k) else perhaps(k - 1, a)
    def perhapsNot[A](k: BigInt, a: A): Perhaps[A] =
        Perhaps(if k <= BigInt(2) then Option.None else Option.Some(a), k)
    def someOf[A](k: BigInt, a: A): Option[A] @UplcRepr(UplcRepresentation.UplcConstrOnData) =
        if k <= BigInt(0) then Option.Some(a) else someOf(k - 1, a)

    def twoIntegers(n: BigInt): BigInt = digits(twoOf(1, n, n + 1).list)
    def twoFunctions(n: BigInt): BigInt =
        twoOf(1, (x: BigInt) => x + n, (x: BigInt) => x * 5).list
            .foldLeft(BigInt(1))((a, f) => f(a))
    def optionOfFunction(n: BigInt): BigInt = perhaps(1, (x: BigInt) => x + n).option match
        case Option.Some(f) => f(BigInt(3))
        case Option.None    => BigInt(0)
    def optionOfFunctionGet(n: BigInt): BigInt =
        perhaps(1, (x: BigInt) => x + n).option.get(BigInt(3))
    def optionOfFunctionIsEmpty(n: BigInt): BigInt =
        if perhaps(1, (x: BigInt) => x + n).option.isEmpty then BigInt(1) else BigInt(2)
    def optionInBranch(n: BigInt): BigInt = perhapsNot(n, (x: BigInt) => x + n).option match
        case Option.Some(f) => f(BigInt(3))
        case Option.None    => BigInt(8)
    def returnedInteger(n: BigInt): BigInt = someOf(1, n).get
    def returnedFunction(n: BigInt): BigInt = someOf(1, (x: BigInt) => x + n).get(BigInt(2))

    def prependedFunctionMatch(n: BigInt): BigInt =
        List.Cons((x: BigInt) => x + 1, functions(n).list) match
            case List.Cons(f, t) => f(n) + t.length
            case List.Nil        => BigInt(0)
    def prependedFunctionLength(n: BigInt): BigInt =
        List.Cons((x: BigInt) => x + 1, functions(n).list).length
    def prependedFunctionFold(n: BigInt): BigInt =
        List.Cons((x: BigInt) => x + 1, functions(n).list).foldLeft(BigInt(1))((a, f) => f(a))

    // Generic functions that take a value and a function on what it holds.

    def valueOf[A](k: BigInt, c: Counted[A]): A =
        if k <= BigInt(0) then c.value else valueOf(k - 1, c)
    def update[A](c: Counted[A], k: BigInt, f: A => A): Counted[A] =
        if k <= BigInt(0) then c else update(Counted(f(c.value), c.count + 1), k - 1, f)
    def useFirst[A, B](f: A => B, k: BigInt, c: Counted[A]): B =
        if k <= BigInt(0) then f(c.value) else useFirst(f, k - 1, c)
    def repeated[A](
        k: BigInt,
        a: A
    ): List[A] @UplcRepr(UplcRepresentation.UplcConstrOnData) =
        if k <= BigInt(0) then List.Nil else List.Cons(a, repeated(k - 1, a))
    def mapped[A, B](
        l: List[A] @UplcRepr(UplcRepresentation.UplcConstrOnData),
        f: A => B
    ): List[B] @UplcRepr(UplcRepresentation.UplcConstrOnData) = l match
        case List.Nil        => List.Nil
        case List.Cons(h, t) => List.Cons(f(h), mapped(t, f))
    def even[A](k: BigInt, a: A): Option[A] @UplcRepr(UplcRepresentation.UplcConstrOnData) =
        if k <= BigInt(0) then Option.Some(a) else odd(k - 1, a)
    def odd[A](k: BigInt, a: A): Option[A] @UplcRepr(UplcRepresentation.UplcConstrOnData) =
        if k <= BigInt(0) then Option.None else even(k - 1, a)

    def valueOfFunction(n: BigInt): BigInt =
        valueOf(1, Counted((x: BigInt) => x + n, n))(BigInt(3))
    def updateInteger(n: BigInt): BigInt = update(Counted(n, n), 2, (x: BigInt) => x * 2).value
    def updateFunction(n: BigInt): BigInt =
        update(
          Counted((x: BigInt) => x + n, n),
          2,
          (g: BigInt => BigInt) => (x: BigInt) => g(x) * 2
        ).value(BigInt(3))
    def useFunction(n: BigInt): BigInt =
        useFirst((g: BigInt => BigInt) => g(BigInt(1)), 1, Counted((x: BigInt) => x + n, n))
    def useCurried(n: BigInt): BigInt =
        useFirst(
          (g: BigInt => BigInt => BigInt) => g(BigInt(2))(BigInt(3)),
          1,
          Counted((x: BigInt) => (y: BigInt) => x * y + n, n)
        )
    def mappedIntegers(n: BigInt): BigInt =
        digits(mapped(repeated(3, n), (x: BigInt) => x + 1))
    def mappedFromFunctions(n: BigInt): BigInt =
        digits(mapped(repeated(3, (x: BigInt) => x + n), (f: BigInt => BigInt) => f(BigInt(1))))
    def mappedToFunctions(n: BigInt): BigInt =
        mapped(repeated(3, n), (x: BigInt) => (y: BigInt) => x + y).head(BigInt(5))
    def mutualInteger(n: BigInt): BigInt = even(2, n).getOrElse(BigInt(9))
    def mutualFunction(n: BigInt): BigInt = even(2, (x: BigInt) => x + n).get(BigInt(2))

    // The same list with UplcConstr.

    def fillOwn[A](k: BigInt, a: A, l: ListedOwn[A]): ListedOwn[A] =
        if k <= BigInt(0) then l else fillOwn(k - 1, a, ListedOwn(List.Cons(a, l.list), l.n + 1))
    def startOwn(n: BigInt): ListedOwn[BigInt] = fillOwn(8, n, ListedOwn(List.empty[BigInt], 0))

    // Types with no Data form.

    def functionInPairs(n: BigInt): BigInt = {
        val c = Counted(Counted((x: BigInt) => x + n, n + 1), n + 2)
        c.value.value(10) * 100 + c.value.count * 10 + c.count
    }
    def functionInClass(n: BigInt): BigInt = {
        val c = Counted(Doing((x: BigInt) => x + n, n + 1), n + 2)
        c.value.f(10) * 100 + c.value.n * 10 + c.count
    }
    def functionInClassByMatch(n: BigInt): BigInt =
        Counted(Doing((x: BigInt) => x + n, n + 1), n + 2) match
            case Counted(Doing(f, m), c) => f(10) * 100 + m * 10 + c
    def functionInClassGiven(n: BigInt): BigInt =
        make(3, Doing((x: BigInt) => x + n, n + 1)).value.f(10)
    def functionInGenericClass(n: BigInt): BigInt = {
        val c = Counted(DoingTo((x: BigInt) => x + n, n + 1), n + 2)
        c.value.f(c.value.a) + c.count
    }
    def functionInOption(n: BigInt): BigInt =
        Counted(Option.Some((x: BigInt) => x + n), n) match
            case Counted(Option.Some(f), c) => f(10) + c
            case Counted(Option.None, c)    => c
    def ownFormOfAbstract[B](n: BigInt, b: B): Counted[DoingTo[B]] =
        if n <= BigInt(0) then Counted(DoingTo(x => x, b), n) else ownFormOfAbstract(n - 1, b)
    def curriedInBranch(n: BigInt): BigInt = {
        val c = Counted((x: BigInt) => (p: DataPoint) => x * p.x + p.y, n)
        val f = if n > BigInt(2) then c.value else (x: BigInt) => (p: DataPoint) => x + p.x
        f(10)(DataPoint(n, n + 1))
    }
    def functionOfFunction(n: BigInt): BigInt = {
        val c = step(1, Counted((f: BigInt => BigInt) => f(n) + 1, n))
        c.value(x => x * 2)
    }

    // Enums.

    def nest(n: BigInt): BigInt = {
        val v: Nest[BigInt] = Nest.Deep(Nest.Flat(Option.Some(n)))
        v match
            case Nest.Flat(a)                         => a
            case Nest.Deep(Nest.Flat(Option.Some(a))) => a * 2
            case _                                    => BigInt(0)
    }
    def swap(n: BigInt): BigInt = {
        val v: Swap[BigInt, Boolean] = Swap.Next(n, Swap.End(true, n + 1))
        v match
            case Swap.Next(a, Swap.End(b, c)) => if b then a * 10 + c else BigInt(0)
            case _                            => BigInt(0)
    }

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

    // Recursive types at a type parameter's place, where they are `Data`.

    def stackInCounted(n: BigInt): BigInt =
        total(make(2, Stack.Push(n, Stack.Push(n + 1, Stack.Empty))).value, 0)
    def push[A](k: BigInt, a: A, s: Stack[A]): Stack[A] =
        if k <= BigInt(0) then Stack.Push(a, s) else push(k - 1, a, s)
    def stackFromData(n: BigInt): BigInt =
        total(push(1, n, make(2, Stack.Push(n + 1, Stack.Push(n + 2, Stack.Empty))).value), 0)
    def boundRestInCounted(n: BigInt): BigInt =
        push(1, n, Stack.Push(n + 1, Stack.Empty)) match
            case Stack.Push(_, rest) => total(make(1, rest).value, 0)
            case Stack.Empty         => BigInt(0)
    def stackOfStacks(n: BigInt): BigInt =
        push(
          2,
          Stack.Push(n, Stack.Push(n + 1, Stack.Empty)),
          Stack.Push(Stack.Empty, Stack.Empty)
        ) match
            case Stack.Push(s, Stack.Push(Stack.Empty, _)) => total(s, 0)
            case _                                         => BigInt(0)
    def totalOfTree(t: Tree[BigInt]): BigInt = t match
        case Tree.Leaf(a)    => a
        case Tree.Node(l, r) => totalOfTree(l) * 10 + totalOfTree(r)
    def treeInCounted(n: BigInt): BigInt =
        totalOfTree(
          make(1, Tree.Node(Tree.Leaf(n), Tree.Node(Tree.Leaf(n + 1), Tree.Leaf(n)))).value
        )
    def nestInCounted(n: BigInt): BigInt = {
        val v: Nest[BigInt] = Nest.Deep(Nest.Flat(Option.Some(n)))
        make(1, v).value match
            case Nest.Deep(Nest.Flat(Option.Some(a))) => a * 2
            case _                                    => BigInt(0)
    }
    def swapInCounted(n: BigInt): BigInt = {
        val v: Swap[BigInt, Boolean] = Swap.Next(n, Swap.End(true, n + 1))
        make(1, v).value match
            case Swap.Next(a, Swap.End(b, c)) => if b then a * 10 + c else BigInt(0)
            case _                            => BigInt(0)
    }

    // A value defined before the result.

    def someAfter[A](
        k: BigInt,
        a: A
    ): Option[A] @UplcRepr(UplcRepresentation.UplcConstrOnData) = {
        val next = k - 1
        val twice = next * 2
        if twice < BigInt(0) then Option.Some(a) else someAfter(next, a)
    }
    def someInBranch[A](
        k: BigInt,
        a: A
    ): Option[A] @UplcRepr(UplcRepresentation.UplcConstrOnData) =
        if k <= BigInt(0) then
            val next = k + 1
            if next > BigInt(100) then Option.None else Option.Some(a)
        else
            val next = k - 1
            someInBranch(next, a)
    def repeatedAfter[A](
        k: BigInt,
        a: A
    ): List[A] @UplcRepr(UplcRepresentation.UplcConstrOnData) = {
        val next = k - 1
        if k <= BigInt(0) then List.Nil else List.Cons(a, repeatedAfter(next, a))
    }

    // A case class, an enum and a pair at an annotated place.

    def holder[A](k: BigInt, a: A): Holder[A] =
        if k <= BigInt(0) then
            Holder(
              {
                  val n = k + 1
                  Cell(a, n)
              },
              Choice.Many(a, k + 2),
              (a, k + 3)
            )
        else holder(k - 1, a)
    def held(n: BigInt): BigInt = {
        val h = holder(1, n)
        val c = h.choice match
            case Choice.Many(a, m) => a * 10 + m
            case Choice.One(a)     => a
            case Choice.Neither    => BigInt(0)
        (h.cell.value * 10 + h.cell.n) * 10000 + c * 100 + h.pair._1 * 10 + h.pair._2
    }
    def heldFunction(n: BigInt): BigInt = {
        val h = holder(1, (x: BigInt) => x + n)
        val c = h.choice match
            case Choice.Many(f, m) => f(m)
            case Choice.One(f)     => f(BigInt(0))
            case Choice.Neither    => BigInt(0)
        h.cell.value(BigInt(3)) * 10000 + c * 100 + h.pair._1(BigInt(5))
    }
    def heldFunctionConcrete(n: BigInt): BigInt = {
        val f = (x: BigInt) => x + n
        val h = Holder(Cell(f, 1), Choice.One(f), (f, BigInt(2)))
        val c = h.choice match
            case Choice.One(g) => g(BigInt(1))
            case _             => BigInt(0)
        h.cell.value(BigInt(3)) * 10000 + c * 100 + h.pair._1(BigInt(5))
    }
    def cellOf[A](k: BigInt, a: A): Cell[A] @UplcRepr(UplcRepresentation.UplcConstrOnData) =
        if k <= BigInt(0) then Cell(a, k) else cellOf(k - 1, a)
    def returnedCell(n: BigInt): BigInt = cellOf(1, n).value
    def returnedCellOfFunction(n: BigInt): BigInt =
        cellOf(1, (x: BigInt) => x + n).value(BigInt(3))

    // Generic code that moves a value between this form and `UplcConstr`.

    def fromOwn[A](k: BigInt, c: CountedOwn[A]): Counted[A] =
        if k <= BigInt(0) then Counted(c.value, c.count) else fromOwn(k - 1, c)
    def toOwn[A](k: BigInt, c: Counted[A]): CountedOwn[A] =
        if k <= BigInt(0) then CountedOwn(c.value, c.count) else toOwn(k - 1, c)
    def fromOwnChoice[A](k: BigInt, c: ChoiceOwn[A], other: Counted[A]): Counted[A] = c match
        case ChoiceOwn.Neither => other
        case ChoiceOwn.Has(a, n) =>
            if k <= BigInt(0) then Counted(a, n) else fromOwnChoice(k - 1, c, other)
    def integerFromOwn(n: BigInt): BigInt = fromOwn(1, CountedOwn(n + 1, n)).value
    def functionFromOwn(n: BigInt): BigInt =
        fromOwn(1, CountedOwn((x: BigInt) => x + n, n)).value(BigInt(3))
    def functionFromOwnChoice(n: BigInt): BigInt = {
        val f = (x: BigInt) => x + n
        fromOwnChoice(1, ChoiceOwn.Has(f, n), Counted(f, n)).value(BigInt(3))
    }
    def functionToOwn(n: BigInt): BigInt =
        toOwn(1, Counted((x: BigInt) => x + n, n)) match
            case CountedOwn(f, c) => f(BigInt(3)) + c
    def functionBothWays(n: BigInt): BigInt =
        fromOwn(1, toOwn(1, Counted((x: BigInt) => x + n, n))).value(BigInt(3))

    // Methods with no native version.

    def functionsTake(n: BigInt): BigInt = functions(n).list.take(1).length
    def functionsForall(n: BigInt): Boolean = functions(n).list.forall(f => f(n) > BigInt(0))
    def optionOfFunctionOrElse(n: BigInt): Boolean =
        perhaps(1, (x: BigInt) => x + n).option.orElse(Option.None).isEmpty

    def stackOfInputs(l: List[TxInInfo]): BigInt = pushAll(l, Stack.Empty) match
        case Stack.Push(i, Stack.Push(j, _)) => use(i) * 10 + use(j)
        case _                               => 0
}

/** `@UplcRepr(UplcConstrOnData)`: generic and concrete code agree on the form of a field whose type
  * is a type parameter, so each program gives on chain what it gives on the JVM.
  */
class UplcConstrOnDataTest extends AnyFunSuite {
    import UplcConstrOnDataDefs.{*, given}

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

    private def run(sir: SIR, arg: Term)(using Options): Result =
        (sir.toUplc() $ arg).evaluateDebug

    private def check(name: String, sir: => SIR, arg: => Term, expected: => Constant): Unit =
        test(name) {
            // The optimizer changes the program before its forms are chosen, so both are checked.
            for options <- scala.List(Options.release, Options.debug) do
                run(sir, arg)(using options) match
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

    onInteger("prepend in concrete code", prepend, compile((n: BigInt) => prepend(n)))
    onInteger("prepend, as a value", prependValue, compile((n: BigInt) => prependValue(n)))
    onInteger("prepend, by method", prependByMethod, compile((n: BigInt) => prependByMethod(n)))
    onInteger("prepend twice", prependMany, compile((n: BigInt) => prependMany(n)))
    onInteger("prepend to a branch", prependToBranch, compile((n: BigInt) => prependToBranch(n)))
    onInteger("prepend in a branch", prependInBranch, compile((n: BigInt) => prependInBranch(n)))
    onInteger(
      "prepend to a tail that a match gives",
      prependToMatched,
      compile((n: BigInt) => prependToMatched(n))
    )
    onInputs(
      "prepend an input",
      prependInput,
      compile((d: Data) => prependInput(d.to[List[TxInInfo]]))
    )

    onInteger("methods of a bound tail", boundTail, compile((n: BigInt) => boundTail(n)))
    onInputs(
      "methods of a bound tail of inputs",
      boundTailInput,
      compile((d: Data) => boundTailInput(d.to[List[TxInInfo]]))
    )
    onInteger("methods of a bound field", boundField, compile((n: BigInt) => boundField(n)))
    onInteger(
      "methods of a bound field in generic code",
      n => boundFieldInGeneric(1, three(n)),
      compile((n: BigInt) => boundFieldInGeneric(1, three(n)))
    )
    onInteger(
      "methods of a bound tail of a parameter",
      n => boundParameter(three(n).list),
      compile((n: BigInt) => boundParameter(three(n).list))
    )

    onInteger("List.Nil as a field", emptyField, compile((n: BigInt) => emptyField(n)))
    onInteger(
      "List.Nil as a field in generic code",
      n => digits(emptyFieldInGeneric(1, n).list),
      compile((n: BigInt) => digits(emptyFieldInGeneric(1, n).list))
    )
    onInteger("List.Nil as a parameter", emptyParameter, compile((n: BigInt) => emptyParameter(n)))

    onInteger("a list of functions: head", functionsHead, compile((n: BigInt) => functionsHead(n)))
    onInteger(
      "a list of functions: isEmpty",
      functionsIsEmpty,
      compile((n: BigInt) => functionsIsEmpty(n))
    )
    onInteger(
      "a list of functions: length",
      functionsLength,
      compile((n: BigInt) => functionsLength(n))
    )
    onInteger("a list of functions: fold", functionsFold, compile((n: BigInt) => functionsFold(n)))
    onInteger(
      "a list of functions: match",
      functionsByMatch,
      compile((n: BigInt) => functionsByMatch(n))
    )

    onInteger(
      "two integers made by generic code",
      twoIntegers,
      compile((n: BigInt) => twoIntegers(n))
    )
    onInteger(
      "two functions made into a list by generic code",
      twoFunctions,
      compile((n: BigInt) => twoFunctions(n))
    )
    onInteger(
      "an option of a function: match",
      optionOfFunction,
      compile((n: BigInt) => optionOfFunction(n))
    )
    onInteger(
      "an option of a function: get",
      optionOfFunctionGet,
      compile((n: BigInt) => optionOfFunctionGet(n))
    )
    onInteger(
      "an option of a function: isEmpty",
      optionOfFunctionIsEmpty,
      compile((n: BigInt) => optionOfFunctionIsEmpty(n))
    )
    onInteger(
      "an option of a function, made in a branch",
      optionInBranch,
      compile((n: BigInt) => optionInBranch(n))
    )
    onInteger(
      "an option of an integer that is returned",
      returnedInteger,
      compile((n: BigInt) => returnedInteger(n))
    )
    onInteger(
      "an option of a function that is returned",
      returnedFunction,
      compile((n: BigInt) => returnedFunction(n))
    )
    onInteger(
      "a function added to a list of functions: match",
      prependedFunctionMatch,
      compile((n: BigInt) => prependedFunctionMatch(n))
    )
    onInteger(
      "a function added to a list of functions: length",
      prependedFunctionLength,
      compile((n: BigInt) => prependedFunctionLength(n))
    )
    onInteger(
      "a function added to a list of functions: fold",
      prependedFunctionFold,
      compile((n: BigInt) => prependedFunctionFold(n))
    )

    onInteger(
      "a function that generic code returns",
      valueOfFunction,
      compile((n: BigInt) => valueOfFunction(n))
    )
    onInteger(
      "an integer that a given function changes",
      updateInteger,
      compile((n: BigInt) => updateInteger(n))
    )
    onInteger(
      "a function that a given function changes",
      updateFunction,
      compile((n: BigInt) => updateFunction(n))
    )
    onInteger(
      "a function that a given function uses",
      useFunction,
      compile((n: BigInt) => useFunction(n))
    )
    onInteger(
      "a curried function that a given function uses",
      useCurried,
      compile((n: BigInt) => useCurried(n))
    )
    onInteger(
      "a returned list of integers, mapped",
      mappedIntegers,
      compile((n: BigInt) => mappedIntegers(n))
    )
    onInteger(
      "a returned list of functions, mapped",
      mappedFromFunctions,
      compile((n: BigInt) => mappedFromFunctions(n))
    )
    onInteger(
      "a returned list, mapped to functions",
      mappedToFunctions,
      compile((n: BigInt) => mappedToFunctions(n))
    )
    onInteger(
      "an integer from mutually recursive functions",
      mutualInteger,
      compile((n: BigInt) => mutualInteger(n))
    )
    onInteger(
      "a function from mutually recursive functions",
      mutualFunction,
      compile((n: BigInt) => mutualFunction(n))
    )

    onInteger(
      "a function in a value of the same type",
      functionInPairs,
      compile((n: BigInt) => functionInPairs(n))
    )
    onInteger(
      "a function in a case class, selected",
      functionInClass,
      compile((n: BigInt) => functionInClass(n))
    )
    onInteger(
      "a function in a case class, by match",
      functionInClassByMatch,
      compile((n: BigInt) => functionInClassByMatch(n))
    )
    onInteger(
      "a function in a case class given to generic code",
      functionInClassGiven,
      compile((n: BigInt) => functionInClassGiven(n))
    )
    onInteger(
      "a function in a generic case class",
      functionInGenericClass,
      compile((n: BigInt) => functionInGenericClass(n))
    )
    onInteger(
      "a function in an option",
      functionInOption,
      compile((n: BigInt) => functionInOption(n))
    )
    onInteger(
      "a curried function in a branch",
      curriedInBranch,
      compile((n: BigInt) => curriedInBranch(n))
    )
    onInteger(
      "a function that takes a function",
      functionOfFunction,
      compile((n: BigInt) => functionOfFunction(n))
    )
    test("a type with no Data form that depends on a type parameter is refused") {
        val e = intercept[LoweringException] {
            compile((n: BigInt) => ownFormOfAbstract(n, n).value.a).toUplc()
        }
        assert(e.getMessage.contains("can't hold a"), e.getMessage)
    }

    onInteger("an enum with other type arguments inside", nest, compile((n: BigInt) => nest(n)))
    onInteger("an enum that swaps its type arguments", swap, compile((n: BigInt) => swap(n)))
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

    onInteger(
      "a recursive value at a type parameter's place",
      stackInCounted,
      compile((n: BigInt) => stackInCounted(n))
    )
    onInteger(
      "a recursive value from Data",
      stackFromData,
      compile((n: BigInt) => stackFromData(n))
    )
    onInteger(
      "the rest of a recursive value at a type parameter's place",
      boundRestInCounted,
      compile((n: BigInt) => boundRestInCounted(n))
    )
    onInteger(
      "a recursive type as its own type argument",
      stackOfStacks,
      compile((n: BigInt) => stackOfStacks(n))
    )
    onInteger(
      "two recursive fields at a type parameter's place",
      treeInCounted,
      compile((n: BigInt) => treeInCounted(n))
    )
    onInteger(
      "a recursive field with other type arguments at a type parameter's place",
      nestInCounted,
      compile((n: BigInt) => nestInCounted(n))
    )
    onInteger(
      "a recursive field with swapped type arguments at a type parameter's place",
      swapInCounted,
      compile((n: BigInt) => swapInCounted(n))
    )
    onInteger("an integer at annotated places", held, compile((n: BigInt) => held(n)))
    onInteger(
      "a function at annotated places",
      heldFunction,
      compile((n: BigInt) => heldFunction(n))
    )
    onInteger(
      "a function at annotated places, made by concrete code",
      heldFunctionConcrete,
      compile((n: BigInt) => heldFunctionConcrete(n))
    )
    onInteger("a returned case class", returnedCell, compile((n: BigInt) => returnedCell(n)))
    onInteger(
      "a returned case class with a function",
      returnedCellOfFunction,
      compile((n: BigInt) => returnedCellOfFunction(n))
    )
    onInteger(
      "an integer moved from UplcConstr",
      integerFromOwn,
      compile((n: BigInt) => integerFromOwn(n))
    )
    onInteger(
      "a function moved from UplcConstr",
      functionFromOwn,
      compile((n: BigInt) => functionFromOwn(n))
    )
    onInteger(
      "a function moved from an enum with UplcConstr",
      functionFromOwnChoice,
      compile((n: BigInt) => functionFromOwnChoice(n))
    )
    onInteger(
      "a function moved to UplcConstr",
      functionToOwn,
      compile((n: BigInt) => functionToOwn(n))
    )
    onInteger(
      "a function moved to UplcConstr and back",
      functionBothWays,
      compile((n: BigInt) => functionBothWays(n))
    )
    onInteger(
      "a returned option, after a value",
      n => someAfter(3, n).get,
      compile((n: BigInt) => someAfter(3, n).get)
    )
    onInteger(
      "a returned option with a function, after a value",
      n => someAfter(3, (x: BigInt) => x + n).get(BigInt(3)),
      compile((n: BigInt) => someAfter(3, (x: BigInt) => x + n).get(BigInt(3)))
    )
    onInteger(
      "a returned option with a function, after a value in a branch",
      n => someInBranch(3, (x: BigInt) => x + n).get(BigInt(3)),
      compile((n: BigInt) => someInBranch(3, (x: BigInt) => x + n).get(BigInt(3)))
    )
    onInteger(
      "a returned list, after a value",
      n => digits(repeatedAfter(3, n)),
      compile((n: BigInt) => digits(repeatedAfter(3, n)))
    )
    onInteger(
      "a returned list of functions, after a value",
      n => repeatedAfter(3, (x: BigInt) => x + n).foldLeft(BigInt(1))((a, f) => f(a)),
      compile((n: BigInt) =>
          repeatedAfter(3, (x: BigInt) => x + n).foldLeft(BigInt(1))((a, f) => f(a))
      )
    )

    test("a returned value is made in its form at once, after a value") {
        for options <- scala.List(Options.release, Options.debug) do
            given Options = options
            val result = run(compile((n: BigInt) => someAfter(5, n).get), int(7))
            val more = run(compile((n: BigInt) => someAfter(10, n).get), int(7))
            assert(result.isSuccess && more.isSuccess)
            assert(more.budget.steps < result.budget.steps * 3)
    }

    test("a method with no native version is refused on functions") {
        for options <- scala.List(Options.release, Options.debug) do
            given Options = options
            def refused(method: String, sir: SIR): Unit =
                val error = intercept[LoweringException](sir.toUplc())
                assert(error.getMessage.contains(s"The method '$method' can't be called"))
            refused("take", compile((n: BigInt) => functionsTake(n)))
            refused("forall", compile((n: BigInt) => functionsForall(n)))
            refused("orElse", compile((n: BigInt) => optionOfFunctionOrElse(n)))
    }

    test("the annotation is ignored where there is no constr") {
        val v2 = Options.release.copy(
          targetLanguage = Language.PlutusV2,
          targetProtocolVersion = MajorProtocolVersion.plominPV
        )
        def ignored(jvm: BigInt => BigInt, sir: SIR): Unit =
            for options <- scala.List(v2, v2.copy(optimizeUplc = false)) do
                val term = sir.toUplc(using options)()
                assert(!term.usesConstrOrCase)
                (term $ int(4)).evaluateDebug match
                    case Result.Success(Term.Const(c, _), _, _, _) =>
                        assert(c == Constant.Integer(jvm(4)))
                    case other => fail(other.toString)
        ignored(integer, compile((n: BigInt) => integer(n)))
        ignored(prepend, compile((n: BigInt) => prepend(n)))
        ignored(returnedInteger, compile((n: BigInt) => returnedInteger(n)))
        ignored(n => someAfter(3, n).get, compile((n: BigInt) => someAfter(3, n).get))
        ignored(
          n => digits(repeatedAfter(3, n)),
          compile((n: BigInt) => digits(repeatedAfter(3, n)))
        )
        ignored(held, compile((n: BigInt) => held(n)))
        ignored(returnedCell, compile((n: BigInt) => returnedCell(n)))
        ignored(stackFromData, compile((n: BigInt) => stackFromData(n)))
    }

    test("a returned value is made in its form at once") {
        val result = run(compile((n: BigInt) => someOf(5, n).get), int(7))
        val more = run(compile((n: BigInt) => someOf(10, n).get), int(7))
        info(s"${result.budget}, ${more.budget}")
        assert(result.isSuccess && more.isSuccess)
        // the body of the function was evaluated twice in each call, so 32 times more
        assert(more.budget.steps < result.budget.steps * 3)
    }

    test("a list with UplcConstr is read by the native methods") {
        val byMatch = run(
          compile((n: BigInt) =>
              startOwn(n).list match
                  case List.Cons(h, _) => h
                  case List.Nil        => BigInt(0)
          ),
          int(3)
        )
        val head = run(compile((n: BigInt) => startOwn(n).list.head), int(3))
        val isEmpty = run(
          compile((n: BigInt) => if startOwn(n).list.isEmpty then BigInt(1) else BigInt(2)),
          int(3)
        )
        info(s"match ${byMatch.budget}, head ${head.budget}, isEmpty ${isEmpty.budget}")
        assert(byMatch.isSuccess && head.isSuccess && isEmpty.isSuccess)
        assert(head.budget == byMatch.budget)
        assert(isEmpty.budget.memory <= byMatch.budget.memory)
    }

    test("a lambda given to generic code does not rebuild its result") {
        val arg = data(integers.toData)
        val onData = run(compile((d: Data) => mapIntegers(d.to[List[BigInt]])), arg)
        val own = run(compile((d: Data) => mapIntegersOwn(d.to[List[BigInt]])), arg)
        info(s"on data ${onData.budget}, own form ${own.budget}")
        assert(own.isSuccess)
        assert(onData.budget.memory < own.budget.memory)
        assert(onData.budget.steps < own.budget.steps)
    }
}
