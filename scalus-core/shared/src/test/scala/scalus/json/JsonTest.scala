package scalus.json

import com.github.plokhotnyuk.jsoniter_scala.core.{readFromString, writeToString, JsonReaderException, JsonValueCodec}
import com.github.plokhotnyuk.jsoniter_scala.macros.JsonCodecMaker
import org.scalatest.funsuite.AnyFunSuite

import scalus.json.Json.{Arr, Bool, Null, Num, Obj, Str}

class JsonTest extends AnyFunSuite {

    private def cat(): Json = Json.read(
      """{"name": "Tom", "age": 3, "tags": ["a", "b"], "vet": {"zip": 94306}, "str": "key", "none": null}"""
    )

    test("numbers keep the exact value of their text") {
        val json = Json.read("""[0.123456789012345678, 9007199254740993, 1e-30, -7.21E-5]""")
        assert(
          json == Json.arr(
            Num(BigDecimal("0.123456789012345678")),
            Num(BigDecimal(9007199254740993L)),
            Num(BigDecimal("1e-30")),
            Num(BigDecimal("-0.0000721"))
          )
        )
    }

    test("objects keep their keys in document order, and a repeated key keeps its last value") {
        val json = Json.read("""{"b": 1, "a": "x", "c": [true, null], "b": 2}""")
        assert(json.obj.keys.toList == List("b", "a", "c"))
        assert(json("b") == Num(2))
        assert(json("a") == Str("x"))
        assert(json("c") == Json.arr(Bool(true), Null))
        assert(json.get("missing").isEmpty)
    }

    test("write gives the text that read took") {
        val text =
            """{"n":9007199254740993,"d":0.0000721,"s":"q\"uote","e":{},"a":[],"t":true,"f":false,"z":null}"""
        assert(Json.write(Json.read(text)) == text)
        assert(Json.read(text).toString == text)
    }

    test("read takes bytes and a stream") {
        val bytes = """{"a":[1]}""".getBytes("UTF-8")
        assert(Json.read(bytes) == Json.obj("a" -> Json.arr(1)))
        assert(Json.read(new java.io.ByteArrayInputStream(bytes)) == Json.obj("a" -> Json.arr(1)))
    }

    test("accessors return the value of the matching kind") {
        val json = cat()
        assert(json("name").str == "Tom")
        assert(json("age").num == BigDecimal(3))
        assert(json("tags")(1).str == "b")
        assert(json("tags").arr.length == 2)
        assert(json("vet").obj.keys.toList == List("zip"))
        assert(json("none").isNull)
        assert(!json("name").isNull)
        assert(Json.read("true").bool)
    }

    test("Opt accessors return None for a value of another kind") {
        val json = cat()
        assert(json("name").strOpt.contains("Tom"))
        assert(json("name").numOpt.isEmpty)
        assert(json("age").numOpt.contains(BigDecimal(3)))
        assert(json("age").boolOpt.isEmpty)
        assert(json("tags").arrOpt.isDefined)
        assert(json("tags").objOpt.isEmpty)
        assert(json("vet").objOpt.isDefined)
        assert(json("vet").arrOpt.isEmpty)
        assert(json("vet").strOpt.isEmpty)
    }

    test("a missing key fails and names it") {
        val thrown = intercept[NoSuchElementException](Json.read("{}")("rho"))
        assert(thrown.getMessage == "key not found: rho")
    }

    test("a value of the wrong kind fails and says what it was") {
        assert(
          intercept[IllegalArgumentException](Json.read("\"0.3\"").num).getMessage ==
              "expected a JSON number, got a string"
        )
        assert(
          intercept[IllegalArgumentException](cat()("name")("zip")).getMessage ==
              "expected a JSON object, got a string"
        )
        assert(
          intercept[IllegalArgumentException](cat()("vet")(0)).getMessage ==
              "expected a JSON array, got an object"
        )
        assert(
          intercept[IllegalArgumentException](cat()("age").str).getMessage ==
              "expected a JSON string, got a number"
        )
        assert(
          intercept[IllegalArgumentException](cat()("none").bool).getMessage ==
              "expected a JSON boolean, got null"
        )
        assert(Json.read("[]").get("x").isEmpty)
    }

    test("an index outside the array fails") {
        intercept[IndexOutOfBoundsException](cat()("tags")(2))
    }

    test("a value is mutable in place") {
        val json = cat()
        json("name") = "Jerry"
        json("vet")("zip") = 10001
        json("tags")(0) = true
        json("tags").arr += Json.Null
        json("new") = Json.obj("x" -> BigDecimal("0.1"), "y" -> 2L)
        json.obj.remove("str")
        assert(
          Json.write(json) ==
              """{"name":"Jerry","age":3,"tags":[true,"b",null],"vet":{"zip":10001},"none":null,"new":{"x":0.1,"y":2}}"""
        )
    }

    test("an update of a value of the wrong kind fails") {
        intercept[IllegalArgumentException](cat()("name")("zip") = 1)
        intercept[IllegalArgumentException](cat()("vet")(0) = 1)
        intercept[IndexOutOfBoundsException](cat()("tags")(5) = 1)
    }

    test("a value built in code renders its fields in order") {
        val json =
            Json.obj("z" -> 1, "a" -> Json.obj(), "s" -> "text", "b" -> false, "l" -> Json.arr())
        assert(json.isInstanceOf[Obj])
        assert(Json.write(json) == """{"z":1,"a":{},"s":"text","b":false,"l":[]}""")
    }

    test("a match on the cases takes a value apart") {
        def describe(json: Json): String = json match
            case Obj(fields) => s"object of ${fields.size}"
            case Arr(items)  => s"array of ${items.size}"
            case Str(value)  => s"string $value"
            case Num(value)  => s"number $value"
            case Bool(value) => s"boolean $value"
            case Null        => "null"
        assert(describe(cat()) == "object of 6")
        assert(describe(cat()("tags")) == "array of 2")
        assert(describe(cat()("age")) == "number 3")
        assert(describe(cat()("none")) == "null")
    }

    test("nesting past the bound fails instead of exhausting the stack") {
        val thrown = intercept[Exception](Json.read("[" * 100 + "]" * 100))
        assert(thrown.getMessage.contains("nested deeper"), thrown.getMessage)
    }

    test("a value that contains itself fails to write instead of exhausting the stack") {
        val json = Json.arr()
        json.arr += json
        val thrown = intercept[Exception](Json.write(json))
        assert(thrown.getMessage.contains("nested deeper"), thrown.getMessage)
    }

    test("malformed JSON and trailing text fail, without a hex dump of the input") {
        val thrown = intercept[JsonReaderException](Json.read("""{"a": }"""))
        assert(!thrown.getMessage.contains("+----"), thrown.getMessage)
        intercept[JsonReaderException](Json.read("""{"a": 1} x"""))
        intercept[JsonReaderException](Json.read("""[1, 2"""))
    }

    test("a literal of each type becomes a tree") {
        assert(Json("Tom") == Str("Tom"))
        assert(Json(true) == Bool(true))
        assert(Json(7.toByte) == Num(7))
        assert(Json(7.toShort) == Num(7))
        assert(Json(7) == Num(7))
        assert(Json(7L) == Num(7))
        assert(Json(1.5f) == Num(BigDecimal("1.5")))
        assert(Json(0.1) == Num(BigDecimal("0.1")))
        assert(Json(BigInt(7)) == Num(7))
        assert(Json(BigDecimal("0.1")) == Num(BigDecimal("0.1")))
        assert(Json(new java.math.BigInteger("9007199254740993")) == Num(9007199254740993L))
        assert(Json(new java.math.BigDecimal("0.1")) == Num(BigDecimal("0.1")))
        assert(Json(Null) eq Null)
        // the typed form, which Java and Kotlin call
        assert(Json.of("Tom") == Str("Tom"))
        assert(Json.of(7) == Num(7))
        assert(Json.of(0.1) == Num(BigDecimal("0.1")))
        assert(Json.of(new java.math.BigInteger("7")) == Num(7))
    }

    test("a value known only as JsonLike becomes the same tree as its typed form") {
        val values: List[JsonLike] = List(
          "Tom",
          true,
          7.toByte,
          7.toShort,
          7,
          7L,
          1.5f,
          0.1,
          BigInt(7),
          BigDecimal("0.1"),
          new java.math.BigInteger("7"),
          new java.math.BigDecimal("0.1"),
          Json.arr(1)
        )
        assert(
          Json.arr(values*) == Json.arr(
            Str("Tom"),
            Bool(true),
            Num(7),
            Num(7),
            Num(7),
            Num(7),
            Num(BigDecimal("1.5")),
            Num(BigDecimal("0.1")),
            Num(7),
            Num(BigDecimal("0.1")),
            Num(7),
            Num(BigDecimal("0.1")),
            Json.arr(Num(1))
          )
        )
    }

    test("a NaN and an infinity are not JSON numbers") {
        assert(
          intercept[IllegalArgumentException](Json(Double.NaN)).getMessage ==
              "NaN is not a JSON number"
        )
        intercept[IllegalArgumentException](Json(Double.PositiveInfinity))
        intercept[IllegalArgumentException](Json(Float.NaN))
        intercept[IllegalArgumentException](Json.obj("x" -> Double.NegativeInfinity))
    }

    test("a codec made with other limits reads and writes what the default one refuses") {
        val deep = "[" * 100 + "]" * 100
        val codec = Json.makeCodec(maxDepth = 200)
        val tree = Json.read(deep)(using codec)
        assert(Json.write(tree)(using codec) == deep)
        assert(intercept[Exception](Json.write(tree)).getMessage.contains("nested deeper than 64"))
        val shallow = intercept[Exception](Json.read("[[1]]")(using Json.makeCodec(maxDepth = 1)))
        assert(shallow.getMessage.contains("nested deeper than 1"), shallow.getMessage)
        // to and from of a tree deeper than the default limit
        given JsonValueCodec[List[List[List[Int]]]] = JsonCodecMaker.make
        val two = Json.makeCodec(maxDepth = 1)
        intercept[Exception](
          Json.read("[[[1]]]").to[List[List[List[Int]]]](using summon)(using two)
        )
        assert(Json.read("[[[1]]]").to[List[List[List[Int]]]] == List(List(List(1))))
        intercept[Exception](Json.from(List(List(List(1))))(using summon)(using two))
        val digits = "1" * 400
        // jsoniter 2.41.6 refuses a number that has as many digits as the limit, so 400 is too low
        intercept[JsonReaderException](Json.read(digits))
        assert(
          Json.read(digits)(using Json.makeCodec(bigDecimalDigitsLimit = 500)) ==
              Num(BigDecimal(digits))
        )
        intercept[IllegalArgumentException](Json.makeCodec(maxDepth = -1))
        intercept[IllegalArgumentException](Json.makeCodec(bigDecimalDigitsLimit = 0))
        intercept[IllegalArgumentException](Json.makeCodec(bigDecimalScaleLimit = 0))
    }

    test("toString never throws: a value that the default codec cannot write names the cause") {
        val deep = Json.read("[" * 100 + "]" * 100)(using Json.makeCodec(maxDepth = 200))
        assert(deep.toString == "<JSON an array: JSON nested deeper than 64 levels>")
        val self = Json.obj()
        self("me") = self
        assert(self.toString == "<JSON an object: JSON nested deeper than 64 levels>")
        assert(s"${deep.dyn}" == deep.toString)
    }

    test("of refuses a null, which a Java caller can pass") {
        val thrown = intercept[IllegalArgumentException](Json.of(null.asInstanceOf[String]))
        assert(thrown.getMessage == "null is not a JSON value, use Json.Null")
        intercept[IllegalArgumentException](Json.of(null.asInstanceOf[Json]))
        intercept[IllegalArgumentException](Json.of(null.asInstanceOf[java.math.BigInteger]))
        intercept[IllegalArgumentException](Json.of(null.asInstanceOf[BigDecimal]))
    }

    test("a given codec of the tree is the one that read, write, to and from use") {
        given JsonValueCodec[Json] = Json.makeCodec(maxDepth = 200)
        val deep = "[" * 100 + "]" * 100
        assert(Json.write(Json.read(deep)) == deep)
        assert(Json.from(Json.read(deep)) == Json.read(deep))
        assert(Json.read(deep).to[Json] == Json.read(deep))
    }

    // --- typed values

    private case class Vet(zip: Int, name: Option[String])
    private given JsonValueCodec[Vet] = JsonCodecMaker.make

    test("to reads a typed value out of a tree, and from makes a tree of one") {
        assert(cat()("vet").to[Vet] == Vet(94306, None))
        assert(cat()("tags").to[List[String]](using JsonCodecMaker.make) == List("a", "b"))
        assert(Json.from(Vet(1, Some("Kitty"))) == Json.obj("zip" -> 1, "name" -> "Kitty"))
    }

    test("to fails when the tree does not have the shape of the type") {
        intercept[JsonReaderException](cat()("tags").to[Vet])
    }

    test("the codec of Json reads and writes with jsoniter directly") {
        val json = readFromString[Json]("""{"a":[1,2]}""")
        assert(json == Json.obj("a" -> Json.arr(1, 2)))
        assert(writeToString(json) == """{"a":[1,2]}""")
    }

    // --- bimap

    private case class Quantity(value: Long)
    private given JsonValueCodec[Quantity] = Json.codec.bimap[Quantity](
      q => Str(q.value.toString),
      {
          case Str(text) => Quantity(text.toLong)
          case Num(n)    => Quantity(n.toLongExact)
          case other     => throw new IllegalArgumentException(s"got ${other.kind}")
      }
    )

    test("bimap makes a codec of one type from the codec of another") {
        assert(readFromString[Quantity](""""42"""") == Quantity(42))
        assert(readFromString[Quantity]("42") == Quantity(42))
        assert(writeToString(Quantity(42)) == """"42"""")
    }

    test("a failure in the function of a bimap codec is a parse error with its message") {
        val thrown = intercept[JsonReaderException](readFromString[Quantity]("true"))
        assert(thrown.getMessage.startsWith("got a boolean"), thrown.getMessage)
    }

    test("to and from are safe inside a codec that a read or a write is running") {
        // Each function converts through a second read or write, while the outer one is in progress.
        case class Wrapped(vet: Vet)
        given JsonValueCodec[Wrapped] = Json.codec.bimap[Wrapped](
          wrapped => Json.obj("wrapped" -> Json.from(wrapped.vet)),
          json => Wrapped(json("wrapped").to[Vet])
        )
        given JsonValueCodec[List[Wrapped]] = JsonCodecMaker.make
        val values = List(Wrapped(Vet(1, None)), Wrapped(Vet(2, Some("Kitty"))))
        val text = """[{"wrapped":{"zip":1}},{"wrapped":{"zip":2,"name":"Kitty"}}]"""
        assert(writeToString(values) == text)
        assert(readFromString[List[Wrapped]](text) == values)
    }

    test("a bimap codec works inside a derived codec") {
        case class Asset(unit: String, quantity: Quantity)
        given JsonValueCodec[Asset] = JsonCodecMaker.make
        assert(
          readFromString[Asset]("""{"unit":"lovelace","quantity":"7"}""") ==
              Asset("lovelace", Quantity(7))
        )
    }

    // --- dyn

    test("dyn reads fields with dot syntax") {
        val json = cat().dyn
        assert(json.name.str == "Tom")
        assert(json.age.num == BigDecimal(3))
        assert(json.vet.zip.num == BigDecimal(94306))
        assert(json.tags(1).str == "b")
        assert(json.tags.arr.length == 2)
        assert(json.none.isNull)
        assert(json.vet.to[Vet] == Vet(94306, None))
        assert(json.name.strOpt.contains("Tom"))
        assert(json.name.numOpt.isEmpty)
    }

    test("dyn fails on a missing key and on a value of the wrong kind") {
        val json = cat().dyn
        assert(intercept[NoSuchElementException](json.nmae).getMessage == "key not found: nmae")
        intercept[IllegalArgumentException](json.name.zip)
        intercept[IllegalArgumentException](json.vet(0))
    }

    test("dyn writes fields with dot syntax, into the tree it wraps") {
        val tree = cat()
        val json = tree.dyn
        json.name = "Jerry"
        json.vet.zip = 10001
        json.tags(0) = "z"
        json.owner = Json.obj("id" -> 1)
        assert(tree("name") == Str("Jerry"))
        assert(tree("vet")("zip") == Num(10001))
        assert(tree("tags")(0) == Str("z"))
        assert(tree("owner")("id") == Num(1))
    }

    test("a member of dyn hides the key of its name, and apply still reads the key") {
        val tree = cat()
        // `str` is the accessor here, and the tree is an object, not a string.
        assert(
          intercept[IllegalArgumentException](tree.dyn.str).getMessage ==
              "expected a JSON string, got an object"
        )
        assert(tree.dyn("str").str == "key")
        assert(tree("str").str == "key")
        assert(tree.dyn.value eq tree)
    }

    test("a field of a field is reached by key as well as by index") {
        assert(cat().dyn.vet("zip").num == BigDecimal(94306))
    }
}
