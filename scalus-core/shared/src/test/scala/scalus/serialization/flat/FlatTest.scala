package scalus.serialization.flat

import org.scalacheck.{Arbitrary, Gen, Shrink}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import scalus.cardano.ledger.Word64
import scalus.uplc.builtin
import scalus.uplc.*
import scalus.uplc.Constant.given
import scalus.uplc.Term.asTerm
import scalus.uplc.test.ArbitraryInstances
import scalus.utils.Utils

import scala.util.Random

class FlatTest extends AnyFunSuite with ScalaCheckPropertyChecks with ArbitraryInstances:
    test("truncated flat input retains its diagnostic") {
        val error = intercept[RuntimeException] {
            DecoderState(Array.emptyByteArray).bits8(1)
        }
        assert(
          error.getMessage == "DecoderState: Not enough data available: " +
              "DecoderState(currPtr:0,usedBits:0,buffer:)"
        )
        assert(error.isInstanceOf[FlatDecodingError])
    }

    test("the diagnostic shows the bytes around the cursor, not the whole input") {
        val atEnd = DecoderState(Array.fill(1000)(0.toByte))
        atEnd.currPtr = 1000
        val error = intercept[FlatDecodingError](atEnd.bits8(1))
        assert(
          error.getMessage.contains("DecoderState(currPtr:1000,usedBits:0,buffer:...992 bytes,")
        )
        assert(error.getMessage.length < 200)

        val inside = DecoderState(Array.fill(1000)(0.toByte))
        inside.currPtr = 500
        assert(inside.toString.contains("buffer:...492 bytes,"))
        assert(inside.toString.endsWith(",...492 bytes)"))
    }

    test("type tags left over after a constant's type fail to decode") {
        // The verdicts are those of `uplc convert --if flat-deBruijn` of plutus 1.70.0.0, which
        // fails on the first program of each pair with "Failed to decode a universe".
        def decode(hex: String) =
            ProgramFlatCodec.decodeFlat(builtin.ByteString.fromHex(hex).bytes).term
        // (con integer 0), with the type tags [0, 0] and [0]
        intercept[FlatDecodingError](decode("010000484001"))
        assert(decode("010000480001") == Term.Const(Constant.Integer(0)))
        // (con (list integer) []), with the type tags [7, 5, 0, 0] and [7, 5, 0]
        intercept[FlatDecodingError](decode("0100004bd61001"))
        assert(decode("0100004bd601") == Term.Const(Constant.List(DefaultUni.Integer, Nil)))
    }

    test("malformed Flat tags use typed decoding failures") {
        intercept[FlatDecodingError] { summon[Flat[Term]].decode(DecoderState(Array(0xa0.toByte))) }
        intercept[FlatDecodingError] {
            summon[Flat[DefaultFun]].decode(DecoderState(Array(0xfe.toByte)))
        }
        intercept[FlatDecodingError] { DefaultUni.decodeUni(List(99)) }
    }

    test("a constant tag naming an unapplied type constructor is a decoding failure") {
        // decodeUni returns a bare ProtoList, ProtoPair or ProtoArray for tags 5, 6 and 12, none
        // of which names a constant type. Reachable from any untrusted script, so it has to be
        // the type callers report as a bad script rather than something that escapes as a defect.
        for uni <- Seq(DefaultUni.ProtoList, DefaultUni.ProtoPair, DefaultUni.ProtoArray) do
            val failure = intercept[FlatDecodingError](DefaultUni.flatForUni(uni))
            assert(failure.getMessage == s"Unsupported uni: $uni")
    }

    test("BLS constants have no flat encoding, and the two directions fail differently") {
        for uni <- Seq(
              DefaultUni.BLS12_381_G1_Element,
              DefaultUni.BLS12_381_G2_Element,
              DefaultUni.BLS12_381_MlResult
            )
        do
            val flat = DefaultUni.flatForUni(uni)
            // Asking to encode one is a caller mistake: there is no encoding to produce.
            intercept[UnsupportedOperationException](flat.bitSize(null))
            intercept[UnsupportedOperationException](flat.encode(null, EncoderState(1)))
            // A script claiming a BLS constant is malformed input rather than a defect, so this
            // stays the type callers report as a bad script.
            intercept[FlatDecodingError](flat.decode(DecoderState(Array(0.toByte))))
    }

    test("byte arrays size all chunks before copying") {
        val malformed = Array[Byte](1, 1, 0xaa.toByte, 1, 0xbb.toByte, 0)
        assert(
          summon[Flat[Array[Byte]]]
              .decode(DecoderState(malformed))
              .sameElements(Array(0xaa.toByte, 0xbb.toByte))
        )
    }

    test("byte arrays reject truncated chunks and missing terminators") {
        List(
          Array[Byte](1, 2, 0xaa.toByte),
          Array[Byte](1, 1, 0xaa.toByte)
        ).foreach { bytes =>
            intercept[FlatDecodingError] {
                summon[Flat[Array[Byte]]].decode(DecoderState(bytes))
            }
        }
    }

    test("Flat bits") {
        val enc = new EncoderState(3)
        enc.bits(7, 64)
//    println(enc)
        enc.bits(5, 22)
//    println(enc)
        enc.bits(6, 47)
        enc.nextWord()
        val dec = new DecoderState(enc.buffer)
        assert(dec.bits8(7) == 64)
        assert(dec.bits8(5) == 22)
        assert(dec.bits8(6) == 47)
    }

    test("encode/decode random bytes") {
        val gen = Gen.nonEmptyListOf(Arbitrary.arbitrary[Byte])
        given noShrink[T]: Shrink[T] = Shrink.shrinkAny

        forAll(gen) { bs =>
            val bitlens =
                bs.map(b =>
                    if b == 0 then 1
                    else if b < 0 then 8
                    else Integer.numberOfTrailingZeros(Integer.highestOneBit(b)) + 1
                )
            val enc = new EncoderState(bs.length + 1)
            val valuesWithBitSizes = bs.zip(bitlens)
//      println(valuesWithBitSizes)
            valuesWithBitSizes.foreach { case (vl, sz) => enc.bits(sz, vl) }
            enc.nextWord()
//      println(enc)
            val dec = new DecoderState(enc.buffer)
            valuesWithBitSizes.foreach { case (vl, sz) =>
                val decodedValue = dec.bits8(sz)
                assert(decodedValue == vl)
            }
        }
    }

    test("encode/decode Array[Byte]") {
        val fl = summon[Flat[Array[Byte]]]

        {
            val arr = Array.empty[Byte]
            assert(fl.bitSize(arr) == 16)
            val enc = EncoderState(2)
            fl.encode(arr, enc)
            assert(Utils.bytesToHex(enc.result) == "0100")
            val dec = DecoderState(enc.result)
            assert(fl.decode(dec).length == 0)
        }

        {
            val arr = Array[Byte](11, 22, 33)
            assert(fl.bitSize(arr) == 6 * 8)
            val enc = EncoderState(6)
            fl.encode(arr, enc)
            assert(Utils.bytesToHex(enc.result) == "01030b162100")
            val dec = DecoderState(enc.result)
            assert(Utils.bytesToHex(fl.decode(dec)) == "0b1621")
        }

        def check(n: Int) =
            val arr = new Array[Byte](n)
            Random.nextBytes(arr)
            val enc = EncoderState(fl.bitSize(arr) / 8 + 1)
            fl.encode(arr, enc)
            val result = enc.result
            val dec = DecoderState(result)
            val decoded = fl.decode(dec)
            assert(decoded.sameElements(arr))

        check(1)
        check(255)
        check(256)
        check(510)
        check(Random.between(1, 3 * 255))

        enum Val:
            case Bit(b: Boolean)
            case ByteArray(arr: Array[Byte])

        given Arbitrary[Val] = Arbitrary(
          Gen.oneOf(
            Gen.oneOf(true, false).map(Val.Bit.apply),
            Gen.containerOf[Array, Byte](Arbitrary.arbitrary[Byte]).map(Val.ByteArray.apply)
          )
        )
        forAll { (v: List[Val]) =>
            val size = v.map {
                case Val.Bit(_)         => 1
                case Val.ByteArray(arr) => summon[Flat[Array[Byte]]].bitSize(arr)
            }.sum
            val enc = new EncoderState(size / 8 + 1)
            v.foreach {
                case Val.Bit(b)         => summon[Flat[Boolean]].encode(b, enc)
                case Val.ByteArray(arr) => summon[Flat[Array[Byte]]].encode(arr, enc)
            }
            enc.nextWord()
            val result = enc.result
            val dec = DecoderState(result)
            v.foreach(_ match {
                case Val.Bit(b) => assert(summon[Flat[Boolean]].decode(dec) == b)
                case Val.ByteArray(arr) =>
                    assert(summon[Flat[Array[Byte]]].decode(dec).sameElements(arr))
            })
        }
    }

    test("word7Bytes encodes 7-bit groups little-endian with continuation bits") {
        assert(word7Bytes(0L).toList == List(0x00.toByte))
        assert(word7Bytes(127L).toList == List(0x7f.toByte))
        assert(word7Bytes(128L).toList == List(0x80.toByte, 0x01.toByte))
        assert(word7Bytes(-1L).length == 10) // treated as unsigned 2^64 - 1
        assert(word7BytesCount(0L) == 1)
        assert(word7BytesCount(Long.MaxValue) == 9)
        assert(word7BytesCount(-1L) == 10)
        forAll { (n: Long) =>
            // reference implementation: unsigned base-128, LSB group first
            val expected = List.newBuilder[Byte]
            var v = n
            while
                val low = (v & 0x7f).toByte
                v = v >>> 7
                if v == 0 then expected += low else expected += (low | 0x80).toByte
                v != 0
            do ()
            assert(word7Bytes(n).toList == expected.result())
            assert(word7BytesCount(n) == word7Bytes(n).length)
        }
        forAll { (n: BigInt) =>
            whenever(n >= 0) {
                assert(word7BytesCount(n) == word7Bytes(n).length)
                if n.isValidLong then assert(word7Bytes(n).toList == word7Bytes(n.toLong).toList)
            }
        }
    }

    test("Word64 decodes every 64-bit value and rejects a larger one, as Plutus's dWord64 does") {
        val flat = summon[Flat[Word64]]
        def decode(bytes: Int*): Word64 = flat.decode(DecoderState(bytes.map(_.toByte).toArray))
        forAll { (n: Long) => assert(decode(word7Bytes(n).map(_ & 0xff)*) == Word64(n)) }
        val nineGroups = Seq.fill(9)(0xff)
        assert(decode(nineGroups :+ 0x01*) == Word64.MaxValue) // 2^64 - 1
        assert(decode(0x80, 0x00) == Word64(0)) // a redundant zero group is accepted
        // 2^64, the corpus case term/constr/constr-08: the tenth group may only hold bit 63
        intercept[FlatDecodingError](decode(Seq.fill(9)(0x80) :+ 0x02*))
        // an eleventh group
        intercept[FlatDecodingError](decode(Seq.fill(10)(0x80) :+ 0x00*))
    }

    test("a variable index above Int.MaxValue decodes out of scope, not to its low 32 bits") {
        // (program 1.0.0 (lam x [var 2^32 + 1])): a lam (tag 2) over a var (tag 0)
        val enc = EncoderState(16)
        enc.bits(8, 1); enc.bits(8, 0); enc.bits(8, 0) // version 1.0.0
        enc.bits(4, 2)
        enc.bits(4, 0)
        summon[Flat[Word64]].encode(Word64((1L << 32) + 1), enc)
        enc.filler()
        val program = DeBruijnedProgram.fromFlatEncoded(enc.result)
        val Term.LamAbs(_, Term.Var(name, _), _) = program.term: @unchecked
        assert(name.index == Int.MaxValue)
        assert(DeBruijn.checkScope(program.term).contains(name))
    }

    test("EncoderState.result includes the trailing partial byte") {
        val enc = EncoderState(2)
        enc.bits(4, 0x0b) // 1011____
        val result = enc.result
        assert(result.length == 1)
        assert(result(0) == 0xb0.toByte)
    }

    test("Zagzig/zigZag Int") {
        assert(zigZag(0) == 0 && zigZag(-1) == 1 && zigZag(1) == 2 && zigZag(-2) == 3)
        for n <- List(Int.MinValue, Int.MaxValue, 1 << 30, -(1 << 30), (1 << 30) + 1) do
            assert(zagZig(zigZag(n)) == n, s"for $n")
        forAll { (n: Int) =>
            assert(zagZig(zigZag(n)) == n)
        }
    }

    test("encode/decode Long 58003") {
        val l0 = 58003L
        val l1 = 489L
        val bitSizel0 = summon[Flat[Long]].bitSize(l0)
        val bitSizel1 = summon[Flat[Long]].bitSize(l1)
        val encoderState = EncoderState((bitSizel0 + bitSizel1) / 8 + 1)
        summon[Flat[Long]].encode(l0, encoderState)
        summon[Flat[Long]].encode(l1, encoderState)
        val bytes = encoderState.result
        val decoderState = DecoderState(bytes)
        val lout0 = summon[Flat[Long]].decode(decoderState)
        assert(l0 == lout0)
        val lout1 = summon[Flat[Long]].decode(decoderState)
        assert(l1 == lout1)
    }

    test("encode/decode Long round-trips large values") {
        val fl = summon[Flat[Long]]
        def roundTrip(x: Long): Long =
            val enc = EncoderState(fl.bitSize(x) / 8 + 1)
            fl.encode(x, enc)
            fl.decode(DecoderState(enc.result))
        for x <- List(1L << 34, 1L << 40, 123456789012345L, -(1L << 40), (1L << 61) - 1) do
            assert(roundTrip(x) == x, s"for $x")
    }

    test("encode/decode two strings sequence") {
        val s1 = "A"
        val s2 = "B"
        val bitSizes1 = summon[Flat[String]].bitSize(s1)
        val bitSizes2 = summon[Flat[String]].bitSize(s2)
        val encoderState = EncoderState((bitSizes1 + bitSizes2) / 8 + 1)
        summon[Flat[String]].encode(s1, encoderState)
        summon[Flat[String]].encode(s2, encoderState)
        val bytes = encoderState.result
        val decoderState = DecoderState(bytes)
        val sout1 = summon[Flat[String]].decode(decoderState)
        assert(s1 == sout1)
        val sout2 = summon[Flat[String]].decode(decoderState)
        assert(s2 == sout2)

    }

    test("Zagzig/zigZag Long") {
        for n <- List(Long.MinValue, Long.MaxValue, 1L << 62, -(1L << 62), (1L << 62) + 1) do
            assert(zagZig(zigZag(n)) == n, s"for $n")
        forAll { (n: Long) =>
            assert(zagZig(zigZag(n)) == n)
        }
    }

    test("encode/decode full Int and Long range") {
        val fi = summon[Flat[Int]]
        val fLong = summon[Flat[Long]]
        def roundTripInt(x: Int): Int =
            val enc = EncoderState(fi.bitSize(x) / 8 + 1)
            fi.encode(x, enc)
            fi.decode(DecoderState(enc.result))
        def roundTripLong(x: Long): Long =
            val enc = EncoderState(fLong.bitSize(x) / 8 + 1)
            fLong.encode(x, enc)
            fLong.decode(DecoderState(enc.result))
        for x <- List(Int.MinValue, Int.MaxValue, 1 << 30, -(1 << 30) - 1) do
            assert(roundTripInt(x) == x, s"for Int $x")
        for x <- List(Long.MinValue, Long.MaxValue, 1L << 62, -(1L << 62) - 1) do
            assert(roundTripLong(x) == x, s"for Long $x")
        forAll { (x: Int) => assert(roundTripInt(x) == x) }
        forAll { (x: Long) => assert(roundTripLong(x) == x) }
    }

    test("Zagzig/zigZag BigInt") {
        forAll { (n: BigInt) =>
            assert(zagZig(zigZag(n)) == n)
        }
    }

    test("encode/decode BigInt") {
        val fl = summon[Flat[BigInt]]
        assert(fl.bitSize(BigInt(0)) == 8)
        assert(fl.bitSize(BigInt(1)) == 8)
        assert(fl.bitSize(BigInt(-1)) == 8)
        assert(fl.bitSize(BigInt(2) << 120) == 144)

        def check(n: BigInt, encodedHex: String) =
            val enc = EncoderState(fl.bitSize(n) / 8 + 1)
            fl.encode(n, enc)
            assert(Utils.bytesToHex(enc.result) == encodedHex)
            val dec = DecoderState(enc.result)
            assert(fl.decode(dec) == n)

        check(BigInt(0), "00")
        check(BigInt(1), "02")
        check(BigInt(-1), "01")
        check(BigInt(64), "8001")
        check(BigInt(-80), "9f01")

        forAll { (n: BigInt) =>
            val enc = EncoderState(fl.bitSize(n) / 8 + 1)
            fl.encode(n, enc)
            val result = enc.result
            val dec = DecoderState(result)
            val decoded = fl.decode(dec)
            assert(decoded == n)
        }
    }

    test("encode/decode String") {
        val fl = summon[Flat[String]]
        assert(fl.bitSize("") == 16)
        assert(fl.bitSize("aaa") == 6 * 8)

        def check(n: String, encodedHex: String) =
            val enc = EncoderState(fl.bitSize(n) / 8 + 1)
            fl.encode(n, enc)
            assert(Utils.bytesToHex(enc.result) == encodedHex)
            val dec = DecoderState(enc.result)
            assert(fl.decode(dec) == n)

        check("", "0100")
        check("a", "01016100")
        check("Ї", "0102d08700")

        forAll { (n: String) =>
            val enc = EncoderState(fl.bitSize(n) / 8 + 1)
            fl.encode(n, enc)
            val result = enc.result
            val dec = DecoderState(result)
            val decoded = fl.decode(dec)
            assert(decoded == n)
        }
    }

    test("encode/decode List") {
        val fl = summon[Flat[List[Boolean]]]
        assert(fl.bitSize(List.empty[Boolean]) == 1)
        assert(fl.bitSize(List(true, false, true)) == 7)

        def check(n: List[Boolean], encodedHex: String) =
            val enc = EncoderState(fl.bitSize(n) / 8 + 1)
            fl.encode(n, enc)
            enc.nextWord()
            assert(Utils.bytesToHex(enc.result) == encodedHex)
            val dec = DecoderState(enc.result)
            assert(fl.decode(dec) == n)

        check(List.empty[Boolean], "00")
        check(List(true, false, true), "ec")

        forAll { (n: List[Boolean]) =>
            val enc = EncoderState(fl.bitSize(n) / 8 + 1)
            fl.encode(n, enc)
            enc.nextWord()
            val result = enc.result
            val dec = DecoderState(result)
            val decoded = fl.decode(dec)
            assert(decoded == n)
        }
    }

    test("encode/decode DefaulnUni") {
        import scalus.uplc.DefaultFun.*
        val fl = summon[Flat[DefaultFun]]
        assert(fl.bitSize(AddInteger) == 7)
        forAll(Gen.oneOf(DefaultFun.values.toSeq)) { (f: DefaultFun) =>
            val enc = EncoderState(1)
            fl.encode(f, enc)
            enc.nextWord()
            val result = enc.result
            val dec = DecoderState(result)
            val decoded = fl.decode(dec)
            assert(decoded == f)
        }
    }

    test("encode/decode Constant") {
        import scalus.uplc.builtin.Data.*
        val fl = summon[Flat[Constant]]
        assert(fl.bitSize(Constant.Unit) == 6)
        assert(fl.bitSize(Constant.Bool(true)) == 7)
        assert(fl.bitSize(Constant.Integer(1)) == 14)
        assert(fl.bitSize(Constant.ByteString(scalus.uplc.builtin.ByteString.empty)) == 22)
        assert(fl.bitSize(Constant.ByteString(scalus.uplc.builtin.ByteString(11, 22, 33))) == 54)
        assert(fl.bitSize(Constant.String("Ї")) == 46)
        assert(fl.bitSize(Constant.Data(1.toData)) == 38)
        forAll { (c: Constant) =>
            val enc = EncoderState(fl.bitSize(c) / 8 + 10)
            fl.encode(c, enc)
            enc.nextWord()
            val result = enc.result
            val dec = DecoderState(result)
            val decoded = fl.decode(dec)
            assert(decoded == c)
        }
    }

    test("encode/decode Term") {
        import scalus.uplc.builtin.Data.toData
        val fl = summon[Flat[Term]]
        assert(fl.bitSize(Term.Error()) == 4)
        assert(fl.bitSize(Term.Var(NamedDeBruijn("any name", 12))) == 12)
        // 4 bits for Const tag + 1 bit Cons of type tags list + 4 bits for Unit tag + 1 bit for Nil
        assert(fl.bitSize(().asTerm) == 10)
        // 10 bits as above + 1 bit for Bool
        assert(fl.bitSize(true.asTerm) == 11)
        // 10 bits as above + 8 bit for small integer
        assert(fl.bitSize(1.asTerm) == 18)
        // 10 bits as above + 16 bits for 0 length byte array (as in Flat implementation)
        assert(fl.bitSize(scalus.uplc.builtin.ByteString.empty.asTerm) == 26)
        assert(fl.bitSize(scalus.uplc.builtin.ByteString(11, 22, 33).asTerm) == 58)
        assert(fl.bitSize("Ї".asTerm) == 50)
        assert(fl.bitSize(1.toData.asTerm) == 42)
        forAll { (t: Term) =>
            // 1. Serialize initial Term
            val enc = EncoderState(fl.bitSize(t) / 8 + 2)
            fl.encode(t, enc)
            enc.nextWord()
            // 2. Deserialize Term with only indices in names
            val result = enc.result
            val dec = DecoderState(result)
            val decoded = fl.decode(dec)
            // 3. Serialize Term with only indices in names
            val enc2 = EncoderState(fl.bitSize(decoded) / 8 + 2)
            fl.encode(decoded, enc2)
            enc2.nextWord()
            val result2 = enc.result
            // 4. Deserialize Term with only indices in names again
            val dec2 = DecoderState(result2)
            val decoded2 = fl.decode(dec2)
            // 5. Compare
            assert(decoded == decoded2)
        }
    }
