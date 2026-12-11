package scalus.json

import com.github.plokhotnyuk.jsoniter_scala.core.{readFromArrayReentrant, readFromStreamReentrant, readFromStringReentrant, writeToArrayReentrant, writeToStringReentrant, JsonReader, JsonReaderException, JsonValueCodec, JsonWriter, ReaderConfig}

import java.io.InputStream
import java.math.{BigDecimal as JBigDecimal, BigInteger, MathContext}
import scala.collection.mutable
import scala.language.dynamics
import scala.util.control.NonFatal

/** What the builders and the updates of [[Json]] take: a tree, or a literal that becomes one. So
  * `Json.obj("zip" -> 94306)` and `json("name") = "Tom"` need no conversion and no import.
  */
// Not a `given Conversion[String, Json]`: with `-feature`, Scala 3 warns at each use of one, also
// when it is in the companion of `Json`, unless the caller imports `language.implicitConversions`.
type JsonLike = Json | String | Boolean | Byte | Short | Int | Long | Float | Double | BigInt |
    BigDecimal | BigInteger | JBigDecimal

/** A mutable JSON value, read and written with jsoniter-scala.
  *
  * It has the shape of `ujson.Value`: an object holds its fields in a mutable map that keeps the
  * document order, and an array holds its items in a mutable buffer. Unlike `ujson.Value`, a number
  * stays exact. It holds the `BigDecimal` of its text, where a `Double` rounds a decimal such as
  * `0.123456789012345678` and every integer above 2^53.
  *
  * {{{
  * val cat = Json.read("""{"name": "Tom", "tags": ["a"]}""")
  * cat("name").str                    // "Tom"
  * cat("tags")(0) = "b"               // mutable
  * cat("vet") = Json.obj("zip" -> 94306)
  * cat.dyn.vet.zip.num                // BigDecimal(94306), see DynJson
  * cat("vet").to[Vet]                 // needs a JsonValueCodec[Vet]
  * Json.write(cat)
  * }}}
  *
  * A read of a key that the object does not have, and a read of a value as another kind than it is,
  * throw. The `Opt` accessors and `get` return `None` instead.
  *
  * This package is experimental. It is not part of the binary compatibility promise, because it is
  * meant to move to jsoniter-scala.
  */
sealed trait Json {
    import Json.{readerConfig, write, Arr, Bool, Null, Num, Obj, Str}

    /** The value of `key`. Throws `NoSuchElementException`, naming the key, when this object has
      * none, and `IllegalArgumentException` when this is not an object.
      */
    def apply(key: String): Json = {
        obj.getOrElse(key, throw new NoSuchElementException(s"key not found: $key"))
    }

    /** The item at `index`. Throws `IndexOutOfBoundsException` when the array has no such index,
      * and `IllegalArgumentException` when this is not an array.
      */
    def apply(index: Int): Json = arr(index)

    /** Sets the value of `key`, at the end of the object when the key is new. */
    def update(key: String, value: JsonLike): Unit = obj(key) = Json(value)

    /** Replaces the item at `index`, which must exist. */
    def update(index: Int, value: JsonLike): Unit = arr(index) = Json(value)

    /** The value of `key`, if this is an object that has it. */
    def get(key: String): Option[Json] = this match
        case Obj(fields) => fields.get(key)
        case _           => None

    def str: String = this match
        case Str(value) => value
        case _          => wrongKind("string")

    def num: BigDecimal = this match
        case Num(value) => value
        case _          => wrongKind("number")

    def bool: Boolean = this match
        case Bool(value) => value
        case _           => wrongKind("boolean")

    def arr: mutable.ArrayBuffer[Json] = this match
        case Arr(items) => items
        case _          => wrongKind("array")

    def obj: mutable.LinkedHashMap[String, Json] = this match
        case Obj(fields) => fields
        case _           => wrongKind("object")

    def isNull: Boolean = this == Null

    def strOpt: Option[String] = this match
        case Str(value) => Some(value)
        case _          => None

    def numOpt: Option[BigDecimal] = this match
        case Num(value) => Some(value)
        case _          => None

    def boolOpt: Option[Boolean] = this match
        case Bool(value) => Some(value)
        case _           => None

    def arrOpt: Option[mutable.ArrayBuffer[Json]] = this match
        case Arr(items) => Some(items)
        case _          => None

    def objOpt: Option[mutable.LinkedHashMap[String, Json]] = this match
        case Obj(fields) => Some(fields)
        case _           => None

    /** What sort of JSON value this is, for error messages: "an object", "a string", "null". */
    def kind: String = this match
        case Obj(_)  => "an object"
        case Arr(_)  => "an array"
        case Str(_)  => "a string"
        case Num(_)  => "a number"
        case Bool(_) => "a boolean"
        case Null    => "null"

    /** This value as an `A`.
      *
      * A jsoniter reader takes bytes only, so this writes the value and reads the bytes again. It
      * is safe inside a codec, see [[Json.read]]. Throws `JsonReaderException` when the value does
      * not have the shape of `A`.
      */
    def to[A](using codec: JsonValueCodec[A])(using tree: JsonValueCodec[Json]): A =
        readFromArrayReentrant(writeToArrayReentrant(this)(using tree), readerConfig)(using codec)

    /** A view of this value that reads and writes its fields with dot syntax. */
    def dyn: DynJson = new DynJson(this)

    /** The compact JSON text of this value, as [[Json.write]] with [[Json.codec]] gives it.
      *
      * It never throws. A value that the default codec cannot write, because it is nested deeper
      * than the limit or contains itself, gives a text that names its kind and the cause.
      */
    override def toString: String =
        try write(this)(using Json.codec)
        catch case NonFatal(e) => s"<JSON $kind: ${e.getMessage}>"

    private def wrongKind(expected: String): Nothing =
        throw new IllegalArgumentException(s"expected a JSON $expected, got $kind")
}

object Json {
    final case class Obj(value: mutable.LinkedHashMap[String, Json]) extends Json
    final case class Arr(value: mutable.ArrayBuffer[Json]) extends Json
    final case class Str(value: String) extends Json
    final case class Num(value: BigDecimal) extends Json
    final case class Bool(value: Boolean) extends Json
    case object Null extends Json

    /** An object of `fields`, in the given order. */
    def obj(fields: (String, JsonLike)*): Obj =
        Obj(mutable.LinkedHashMap.from(fields.iterator.map((key, value) => key -> Json(value))))

    /** An array of `items`. */
    def arr(items: JsonLike*): Arr = Arr(mutable.ArrayBuffer.from(items.iterator.map(Json(_))))

    /** The value of the JSON text `json`.
      *
      * `read`, `write`, `from` and `Json.to` take the codec of the tree as a `using` parameter. It
      * is [[Json.codec]], or a `given` of [[Json.makeCodec]] with other limits. Java and Kotlin
      * pass it as the last argument: `Json.read(text, Json.codec())`.
      *
      * They use the reentrant entry points of jsoniter, which make a reader or a writer per call.
      * The pooled ones, as `readFromString`, share one reader and one writer per thread: a call of
      * them inside a codec, such as in a function of `bimap`, overwrites the buffer of the read or
      * write that is in progress.
      */
    def read(json: String)(using tree: JsonValueCodec[Json]): Json =
        readFromStringReentrant(json, readerConfig)(using tree)

    def read(json: Array[Byte])(using tree: JsonValueCodec[Json]): Json =
        readFromArrayReentrant(json, readerConfig)(using tree)

    def read(json: InputStream)(using tree: JsonValueCodec[Json]): Json =
        readFromStreamReentrant(json, readerConfig)(using tree)

    /** The compact JSON text of `json`. */
    def write(json: Json)(using tree: JsonValueCodec[Json]): String =
        writeToStringReentrant(json)(using tree)

    /** The tree of a typed value. It writes the value and reads the bytes again, as `Json.to`. */
    def from[A](value: A)(using codec: JsonValueCodec[A])(using tree: JsonValueCodec[Json]): Json =
        readFromArrayReentrant(writeToArrayReentrant(value)(using codec), readerConfig)(using tree)

    /** The tree of a literal: `Json(94306)` is a number, `Json("Tom")` is a string. A tree is
      * returned as it is.
      */
    def apply(value: JsonLike): Json = value match
        case json: Json          => json
        case text: String        => of(text)
        case flag: Boolean       => of(flag)
        case number: Byte        => of(number.toInt)
        case number: Short       => of(number.toInt)
        case number: Int         => of(number)
        case number: Long        => of(number)
        case number: Float       => of(number)
        case number: Double      => of(number)
        case number: BigInt      => of(number)
        case number: BigDecimal  => of(number)
        case number: BigInteger  => of(number)
        case number: JBigDecimal => of(number)

    // `of` is the typed form of `apply` for Java and Kotlin, which see [[JsonLike]] as `Object`.
    // It is not an overload of `apply`: the trait has `apply(key)` and `apply(index)`, and Scala
    // makes no static method of a name that the trait has.

    // A Java caller can pass null where Scala sees a non-null type. `of` refuses it at once: a
    // null inside a tree fails only later, inside jsoniter, on a write.

    /** `value` as it is. */
    def of(value: Json): Json = nonNull(value)
    def of(value: String): Json = Str(nonNull(value))
    def of(value: Boolean): Json = Bool(value)
    def of(value: Int): Json = Num(BigDecimal(value))
    def of(value: Long): Json = Num(BigDecimal(value))

    /** The number of the shortest decimal text of `value`: `Json(0.1f)` is `0.1`. Throws
      * `IllegalArgumentException` for a NaN and an infinity, which JSON does not have.
      */
    def of(value: Float): Json = Num(
      BigDecimal.decimal(finite(value, value.isNaN || value.isInfinite))
    )

    /** The number of the shortest decimal text of `value`: `Json(0.1)` is `0.1`. Throws
      * `IllegalArgumentException` for a NaN and an infinity, which JSON does not have.
      */
    def of(value: Double): Json = Num(
      BigDecimal.decimal(finite(value, value.isNaN || value.isInfinite))
    )
    def of(value: BigInt): Json = Num(BigDecimal(nonNull(value)))
    def of(value: BigDecimal): Json = Num(nonNull(value))
    def of(value: BigInteger): Json = Num(BigDecimal(BigInt(nonNull(value))))
    def of(value: JBigDecimal): Json = Num(BigDecimal(nonNull(value)))

    // Not `Objects.requireNonNull`: a NullPointerException is undefined behaviour in Scala.js.
    private def nonNull[A](value: A): A =
        if (value: Any) == null then
            throw new IllegalArgumentException("null is not a JSON value, use Json.Null")
        else value

    private def finite[A](value: A, notFinite: Boolean): A =
        if notFinite then throw new IllegalArgumentException(s"$value is not a JSON number")
        else value

    /** Without the hex dump, a parse error is a message and an offset, and it does not repeat the
      * input, which can hold a secret.
      */
    private val readerConfig = ReaderConfig.withAppendHexDumpToParseException(false)

    /** The default codec: [[makeCodec]] with its default limits. */
    given codec: JsonValueCodec[Json] = makeCodec()

    /** A codec of [[Json]] with the given limits. Make it a `given` to read with it:
      *
      * {{{
      * given JsonValueCodec[Json] = Json.makeCodec(maxDepth = 512)
      * Json.read(text)
      * }}}
      *
      * @param maxDepth
      *   nesting deeper than this fails instead of exhausting the stack, on a read of hostile input
      *   and on a write of a value that contains itself
      * @param bigDecimalScaleLimit
      *   the largest exponent of a number, by default the one of jsoniter
      * @param bigDecimalDigitsLimit
      *   the largest count of mantissa digits of a number, by default the one of jsoniter
      */
    def makeCodec(
        maxDepth: Int = 64,
        bigDecimalScaleLimit: Int = JsonReader.bigDecimalScaleLimit,
        bigDecimalDigitsLimit: Int = JsonReader.bigDecimalDigitsLimit
    ): JsonValueCodec[Json] = {
        require(maxDepth >= 0, s"maxDepth must not be negative: $maxDepth")
        require(
          bigDecimalScaleLimit > 0,
          s"bigDecimalScaleLimit must be positive: $bigDecimalScaleLimit"
        )
        require(
          bigDecimalDigitsLimit > 0,
          s"bigDecimalDigitsLimit must be positive: $bigDecimalDigitsLimit"
        )
        new TreeCodec(maxDepth, bigDecimalScaleLimit, bigDecimalDigitsLimit)
    }

    private final class TreeCodec(maxDepth: Int, scaleLimit: Int, digitsLimit: Int)
        extends JsonValueCodec[Json] {
        // jsoniter's value for "no default"; a JSON null reads as `Null`, never as this.
        override def nullValue: Json = null

        override def decodeValue(in: JsonReader, default: Json): Json = readValue(in, 0)

        override def encodeValue(json: Json, out: JsonWriter): Unit = writeValue(json, out, 0)

        private def readValue(in: JsonReader, depth: Int): Json = {
            if depth > maxDepth then in.decodeError(s"JSON nested deeper than $maxDepth levels")
            val token = in.nextToken()
            if token == '"' then
                in.rollbackToken()
                Str(in.readString(null))
            else if token == '{' then readObject(in, depth)
            else if token == '[' then readArray(in, depth)
            else if token == 't' || token == 'f' then
                in.rollbackToken()
                Bool(in.readBoolean())
            else if token == 'n' then in.readNullOrError(Null, "expected a JSON value")
            else
                in.rollbackToken()
                Num(in.readBigDecimal(null, MathContext.UNLIMITED, scaleLimit, digitsLimit))
        }

        private def readObject(in: JsonReader, depth: Int): Json = {
            val fields = mutable.LinkedHashMap.empty[String, Json]
            if !in.isNextToken('}') then
                in.rollbackToken()
                var more = true
                while more do
                    val key = in.readKeyAsString()
                    fields(key) = readValue(in, depth + 1)
                    more = in.isNextToken(',')
                if !in.isCurrentToken('}') then in.objectEndOrCommaError()
            Obj(fields)
        }

        private def readArray(in: JsonReader, depth: Int): Json = {
            val items = mutable.ArrayBuffer.empty[Json]
            if !in.isNextToken(']') then
                in.rollbackToken()
                var more = true
                while more do
                    items += readValue(in, depth + 1)
                    more = in.isNextToken(',')
                if !in.isCurrentToken(']') then in.arrayEndOrCommaError()
            Arr(items)
        }

        private def writeValue(json: Json, out: JsonWriter, depth: Int): Unit = {
            if depth > maxDepth then out.encodeError(s"JSON nested deeper than $maxDepth levels")
            json match
                case Obj(fields) =>
                    out.writeObjectStart()
                    for (key, value) <- fields do
                        out.writeKey(key)
                        writeValue(value, out, depth + 1)
                    out.writeObjectEnd()
                case Arr(items) =>
                    out.writeArrayStart()
                    items.foreach(writeValue(_, out, depth + 1))
                    out.writeArrayEnd()
                case Str(value)  => out.writeVal(value)
                case Num(value)  => out.writeVal(value)
                case Bool(value) => out.writeVal(value)
                case Null        => out.writeNull()
        }
    }
}

/** A view of a [[Json]] value that reads and writes its fields with dot syntax.
  *
  * {{{
  * val cat = Json.read("""{"name": "Tom", "tags": ["a"], "vet": {"zip": 94306}}""").dyn
  * cat.name.str           // "Tom"
  * cat.tags(0).str        // "a"
  * cat.vet.zip.num        // BigDecimal(94306)
  * cat.vet.zip = 10001    // writes into the wrapped value
  * cat.vet.to[Vet]
  * }}}
  *
  * A name that is a member of this class is the member, not the key: `cat.str` is the accessor.
  * Read such a key with `cat("str")`. The view is separate from [[Json]] so that this list of
  * members stays short and fixed.
  *
  * It fails as [[Json]] does: on a missing key, and on a value of another kind.
  */
final class DynJson(val value: Json) extends Dynamic {

    def selectDynamic(name: String): DynJson = new DynJson(value(name))

    /** `json.name(0)` and `json.name("key")`. */
    def applyDynamic(name: String)(at: Int | String): DynJson = selectDynamic(name)(at)

    /** `json.name = value`. */
    def updateDynamic(name: String)(to: JsonLike): Unit = value(name) = to

    def apply(at: Int | String): DynJson = at match
        case index: Int  => new DynJson(value(index))
        case key: String => new DynJson(value(key))

    /** `json.name(0) = value` and `json.name("key") = value`. */
    def update(at: Int | String, to: JsonLike): Unit = at match
        case index: Int  => value(index) = to
        case key: String => value(key) = to

    def str: String = value.str
    def num: BigDecimal = value.num
    def bool: Boolean = value.bool
    def arr: mutable.ArrayBuffer[Json] = value.arr
    def obj: mutable.LinkedHashMap[String, Json] = value.obj
    def isNull: Boolean = value.isNull

    def strOpt: Option[String] = value.strOpt
    def numOpt: Option[BigDecimal] = value.numOpt
    def boolOpt: Option[Boolean] = value.boolOpt
    def arrOpt: Option[mutable.ArrayBuffer[Json]] = value.arrOpt
    def objOpt: Option[mutable.LinkedHashMap[String, Json]] = value.objOpt

    /** The wrapped value as an `A`, see [[Json.to]]. */
    def to[A](using codec: JsonValueCodec[A])(using tree: JsonValueCodec[Json]): A = value.to[A]

    override def toString: String = value.toString
}

extension [A](codec: JsonValueCodec[A]) {

    /** A codec of `B` that reads an `A` and converts it with `from`, and writes the `A` that `to`
      * makes of a `B`. It is the `bimap` of upickle's `ReadWriter`.
      *
      * {{{
      * given JsonValueCodec[Quantity] =
      *     Json.codec.bimap[Quantity](q => Json.Str(q.toString), json => Quantity(json.str.toLong))
      * }}}
      *
      * An exception that `from` throws becomes a `JsonReaderException` with the same message and
      * the offset of the value.
      */
    def bimap[B](to: B => A, from: A => B): JsonValueCodec[B] = new JsonValueCodec[B] {
        // jsoniter's value for "no default".
        override def nullValue: B = null.asInstanceOf[B]

        override def decodeValue(in: JsonReader, default: B): B = {
            val read = codec.decodeValue(in, codec.nullValue)
            try from(read)
            catch
                case e: JsonReaderException => throw e
                case NonFatal(e)            => in.decodeError(String.valueOf(e.getMessage))
        }

        override def encodeValue(value: B, out: JsonWriter): Unit =
            codec.encodeValue(to(value), out)
    }
}
