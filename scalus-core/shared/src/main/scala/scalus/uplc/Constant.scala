package scalus.uplc

import scalus.serialization.flat.{DecoderState, EncoderState, Flat, FlatDecodingError, given}
import scalus.uplc.DefaultUni.{decodeUni, encodeUni, flatForUni}
import scalus.uplc.builtin.bls12_381.{G1Element, G2Element, MLResult}

import scala.collection.immutable

sealed trait Constant {
    def tpe: DefaultUni
}

object Constant {

    trait LiftValue[-A]:
        def lift(a: A): Constant

    given LiftValue[BigInt] with {
        def lift(a: BigInt): Constant = Integer(a)
    }

    given LiftValue[Int] with {
        def lift(a: Int): Constant = Integer(a)
    }

    given LiftValue[Long] with {
        def lift(a: Long): Constant = Integer(a)
    }

    given LiftValue[scalus.uplc.builtin.ByteString] with {
        def lift(a: scalus.uplc.builtin.ByteString): Constant = ByteString(a)
    }

    given LiftValue[java.lang.String] with {
        def lift(a: java.lang.String): Constant = String(a)
    }

    given LiftValue[Boolean] with {
        def lift(a: Boolean): Constant = Bool(a)
    }

    given LiftValue[Unit] with {
        def lift(a: Unit): Constant = Unit
    }

    // Note: BLS12-381 elements can be lifted to UPLC constants for in-memory evaluation,
    // but cannot be serialized to flat/CBOR format (matching the Plutus specification).
    // For on-chain scripts, use compressed ByteString parameters with uncompress builtins instead.
    given LiftValue[scalus.uplc.builtin.bls12_381.G1Element] with {
        def lift(a: scalus.uplc.builtin.bls12_381.G1Element): Constant = BLS12_381_G1_Element(a)
    }

    given LiftValue[scalus.uplc.builtin.bls12_381.G2Element] with {
        def lift(a: scalus.uplc.builtin.bls12_381.G2Element): Constant = BLS12_381_G2_Element(a)
    }

    given LiftValueData[A <: scalus.uplc.builtin.Data]: LiftValue[A] = new LiftValue[A] {
        def lift(a: A): Constant = Data(a)
    }

    given seqLiftValue[A: LiftValue: DefaultUni.Lift]: LiftValue[Seq[A]] with {
        def lift(a: Seq[A]): Constant =
            List(
              summon[DefaultUni.Lift[A]].defaultUni,
              a.view.map(summon[LiftValue[A]].lift).toList
            )
    }

    given indexedSeqLiftValue[A: LiftValue: DefaultUni.Lift]: LiftValue[IndexedSeq[A]] with {
        def lift(a: IndexedSeq[A]): Constant =
            Array(
              summon[DefaultUni.Lift[A]].defaultUni,
              a.view.map(summon[LiftValue[A]].lift).toIndexedSeq
            )
    }

    given tupleLiftValue[A: LiftValue: DefaultUni.Lift, B: LiftValue: DefaultUni.Lift]
        : LiftValue[(A, B)] = new LiftValue[(A, B)] {
        def lift(a: (A, B)): Constant = Pair(
          summon[LiftValue[A]].lift(a._1),
          summon[LiftValue[B]].lift(a._2)
        )
    }

    case class Integer(value: BigInt) extends Constant:
        def tpe = DefaultUni.Integer

    case class ByteString(value: scalus.uplc.builtin.ByteString) extends Constant:
        def tpe = DefaultUni.ByteString

    case class String(value: java.lang.String) extends Constant:
        def tpe = DefaultUni.String

    case object Unit extends Constant:
        def tpe = DefaultUni.Unit

    case class Bool(value: Boolean) extends Constant:
        def tpe = DefaultUni.Bool

    case class Data(value: scalus.uplc.builtin.Data) extends Constant:
        def tpe = DefaultUni.Data

    case class List(elemType: DefaultUni, value: immutable.List[Constant]) extends Constant:
        def tpe = DefaultUni.Apply(DefaultUni.ProtoList, elemType)

    case class Pair(a: Constant, b: Constant) extends Constant:
        def tpe = DefaultUni.Apply(DefaultUni.Apply(DefaultUni.ProtoPair, a.tpe), b.tpe)

    case class Array(elemType: DefaultUni, value: IndexedSeq[Constant]) extends Constant:
        def tpe = DefaultUni.Apply(DefaultUni.ProtoArray, elemType)

    case class BLS12_381_G1_Element(value: G1Element) extends Constant:
        def tpe = DefaultUni.BLS12_381_G1_Element

    case class BLS12_381_G2_Element(value: G2Element) extends Constant:
        def tpe = DefaultUni.BLS12_381_G2_Element

    case class BLS12_381_MlResult(value: MLResult) extends Constant:
        def tpe = DefaultUni.BLS12_381_MlResult

    case class BuiltinValue(value: builtin.BuiltinValue) extends Constant:
        def tpe = DefaultUni.BuiltinValue

    extension [A: LiftValue](c: A) {

        /** Extension method to convert a Scala value to a UPLC [[Constant]].
          *
          * Provides a convenient syntax for lifting Scala values into the Plutus constant
          * representation. The conversion is type-safe and requires an implicit [[LiftValue]]
          * instance for the value type.
          *
          * Supported types include:
          *   - Numeric types: [[BigInt]], [[Int]], [[Long]]
          *   - [[scalus.uplc.builtin.ByteString]]
          *   - [[java.lang.String]]
          *   - [[Boolean]]
          *   - [[Unit]]
          *   - [[scalus.uplc.builtin.Data]] and its subtypes
          *   - Collections: [[Seq]] (requires element type to have LiftValue)
          *   - Tuples: pairs of values with LiftValue instances
          *
          * @example
          *   {{{
          *   import scalus.uplc.Constant.*
          *
          *   val intConst = 42.asConstant
          *   // Integer(42)
          *
          *   val strConst = "hello".asConstant
          *   // String("hello")
          *
          *   val listConst = Seq(1, 2, 3).asConstant
          *   // List(Integer, List(Integer(1), Integer(2), Integer(3)))
          *   }}}
          *
          * @tparam A
          *   the type of the value to convert, must have an implicit [[LiftValue]] instance
          * @return
          *   a [[Constant]] representing the lifted value
          * @see
          *   [[LiftValue]] for defining custom value conversions
          */

        def asConstant: Constant = summon[LiftValue[A]].lift(c)
    }

    def fromValue(tpe: DefaultUni, a: Any): Constant = tpe match {
        case DefaultUni.Integer    => Integer(a.asInstanceOf[BigInt])
        case DefaultUni.ByteString => ByteString(a.asInstanceOf[scalus.uplc.builtin.ByteString])
        case DefaultUni.String     => String(a.asInstanceOf[java.lang.String])
        case DefaultUni.Unit       => Unit
        case DefaultUni.Bool       => Bool(a.asInstanceOf[Boolean])
        case DefaultUni.Data =>
            Data(a.asInstanceOf[scalus.uplc.builtin.Data])
        case DefaultUni.Apply(DefaultUni.ProtoList, elemType) =>
            List(elemType, a.asInstanceOf[Seq[Any]].view.map(fromValue(elemType, _)).toList)
        case DefaultUni.Apply(DefaultUni.Apply(DefaultUni.ProtoPair, aType), bType) =>
            Pair(
              fromValue(aType, a.asInstanceOf[(Any, Any)]._1),
              fromValue(bType, a.asInstanceOf[(Any, Any)]._2)
            )
        case DefaultUni.Apply(DefaultUni.ProtoArray, elemType) =>
            Array(
              elemType,
              a.asInstanceOf[IndexedSeq[Any]].view.map(fromValue(elemType, _)).toIndexedSeq
            )
        case DefaultUni.BLS12_381_G1_Element =>
            BLS12_381_G1_Element(a.asInstanceOf[G1Element])
        case DefaultUni.BLS12_381_G2_Element =>
            BLS12_381_G2_Element(a.asInstanceOf[G2Element])
        case DefaultUni.BLS12_381_MlResult =>
            throw new IllegalArgumentException("Cannot convert to BLS12_381_MlResult")
        case DefaultUni.BuiltinValue =>
            BuiltinValue(a.asInstanceOf[builtin.BuiltinValue])
        case _ => throw new IllegalArgumentException(s"Cannot convert $a to $tpe")
    }

    def toValue(c: Constant): Any = c match
        case Integer(value)              => value
        case ByteString(value)           => value
        case String(value)               => value
        case Unit                        => ()
        case Bool(value)                 => value
        case Data(value)                 => value
        case List(_, value)              => value.map(toValue)
        case Pair(a, b)                  => (toValue(a), toValue(b))
        case Array(_, value)             => value.map(toValue)
        case BLS12_381_G1_Element(value) => value
        case BLS12_381_G2_Element(value) => value
        case BLS12_381_MlResult(value) =>
            throw new IllegalArgumentException("Cannot convert BLS12_381_MlResult")
        case BuiltinValue(value) => value

    given flatConstant(using Flat[builtin.Data]): Flat[Constant] = new Flat[Constant]:
        val constantWidth = 4
        val constantTypeTagFlat = new Flat[Int]:
            def bitSize(a: Int): Int = constantWidth

            def encode(a: Int, encode: EncoderState): Unit = encode.bits(constantWidth, a.toByte)

            def decode(decode: DecoderState): Int = decode.bits8(constantWidth)

        def bitSize(a: Constant): Int =
            val uniSize = encodeUni(
              a.tpe
            ).length * (1 + constantWidth) + 1 // List Cons (1 bit) + constant + List Nil (1 bit)
            val valueSize = flatForUni(a.tpe).bitSize(Constant.toValue(a))
            val retval = uniSize + valueSize
            retval

        def encode(a: Constant, encoder: EncoderState): Unit =
            val tags = encodeUni(a.tpe)
            listFlat[Int](using constantTypeTagFlat).encode(tags, encoder)
            flatForUni(a.tpe).encode(Constant.toValue(a), encoder)

        def decode(decoder: DecoderState): Constant =
            val tags = listFlat[Int](using constantTypeTagFlat).decode(decoder)
            // Tags left over after the type fail, as `decodeKindedUni` in plutus Universe/Core.hs
            val tpe = decodeUni(tags) match
                case (tpe, Nil) => tpe
                case (_, rest) =>
                    throw new FlatDecodingError(
                      s"${rest.size} type tags left over after the type of a constant"
                    )
            val decoded = flatForUni(tpe).decode(decoder)
            Constant.fromValue(tpe, decoded)

}
