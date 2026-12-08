package scalus.uplc

import scalus.uplc.builtin.*
import scalus.uplc.builtin.Builtins.*
import scalus.cardano.ledger.ExUnits
import scalus.cardano.onchain.plutus.prelude.List as PList
import scalus.uplc.Constant.given
import scalus.uplc.Constant.asConstant
import scalus.uplc.DefaultUni.{Bool, Integer}
import scalus.uplc.eval.CekValue.*
import scalus.uplc.eval.*
import scalus.utils.Macros

import scala.annotation.tailrec
import scala.collection.immutable.ArraySeq
import scala.collection.mutable.ListBuffer
import scala.language.implicitConversions

case class BuiltinRuntime(
    typeScheme: TypeScheme,
    f: (Logger, Seq[CekValue]) => CekValue,
    args: Seq[CekValue],
    costFunction: CostingFun
) {
    def apply(logger: Logger): CekValue = f(logger, args)

    def calculateCost: ExUnits = costFunction.calculateCost(args*)

    /** What the builtin takes, in order: `true` for a term argument, `false` for a type argument (a
      * `force`). The CEK machine counts its way through this instead of the type scheme.
      */
    private[uplc] val argKinds: Array[Boolean] = {
        val kinds = Array.newBuilder[Boolean]
        @tailrec def go(t: TypeScheme): Unit = t match
            case TypeScheme.Arrow(_, rest) => kinds += true; go(rest)
            case TypeScheme.All(_, rest)   => kinds += false; go(rest)
            case _                         => ()
        go(typeScheme)
        kinds.result()
    }
}

class CardanoBuiltins(
    builtinCostModel: BuiltinCostModel,
    platformSpecific: PlatformSpecific,
    semanticVariant: BuiltinSemanticsVariant
):
    // Local conversion so DefaultUni operands resolve to TypeScheme's right-associative `->:`
    // member methods. Do NOT replace this with an `extension (x: DefaultUni) def ->:` — Scala 3.3
    // and 3.4+ disagree on the operand order of right-associative extension methods, which
    // silently swapped the last argument type with the result type in every scheme whose tail
    // was built from two DefaultUni operands (e.g. EqualsInteger became Int -> Bool -> Int).
    private given Conversion[DefaultUni, TypeScheme] = TypeScheme.Type(_)
    extension (x: DefaultUni)
        infix def $(t: TypeScheme): TypeScheme = TypeScheme.Type(x) $ t
        infix def $(t: String): TypeScheme = TypeScheme.Type(x) $ t

    def mkMeaning(
        t: TypeScheme,
        f: (logger: Logger, args: Seq[CekValue]) => CekValue,
        costFunction: CostingFun
    ) =
        BuiltinRuntime(t, f, ArraySeq.empty, costFunction)

    /** See [[BuiltinSemanticsVariant.ensurableInteger]]: variants D and E */
    private val ensurableInteger = semanticVariant.ensurableInteger

    /** See [[BuiltinSemanticsVariant.ensurableByteString]]: variants D to G */
    private val ensurableByteString = semanticVariant.ensurableByteString

    private def stringCostingFun[M <: CostModel](
        costFunction: DefaultCostingFun[M],
        argIndices: Int*
    ): CostingFun =
        if ensurableByteString then StringByByteLengthCostingFun(costFunction, argIndices*)
        else costFunction

    /** Variants D to G unlift the shiftByteString/rotateByteString amount as a machine `Int`, so an
      * amount outside the Int64 range fails evaluation. Variants A to C keep it as an unbounded
      * Integer (a shift larger than the bit length yields all-zeroes; a rotation is reduced modulo
      * the bit length). Matches Plutus `ensurableByteString`-gated
      * `ShiftByteString`/`RotateByteString` denotations.
      */
    private val Int64Min = BigInt(Long.MinValue)
    private val Int64Max = BigInt(Long.MaxValue)

    private def requireInt64ShiftAmount(name: String, amount: BigInt): BigInt =
        if ensurableByteString && (amount < Int64Min || amount > Int64Max) then
            throw new BuiltinException(s"$name: shift amount out of Int64 range: $amount")
        else amount

    /** Variants D and E unlift some integer arguments as Plutus `CInteger`, and variants D to G
      * some bytestring arguments as `CByteString` (`PlutusCore.Default.Universe.Cardano`): an
      * integer outside -2^262143 to 2^262143 - 1, or a bytestring longer than 65536 bytes, fails
      * the builtin. Which arguments are the `ensurableInteger` and `ensurableByteString` branches
      * of `toBuiltinMeaning` in Plutus `PlutusCore/Default/Builtins.hs`: those of the integer
      * arithmetic and comparisons (not `equalsInteger`) and of most bytestring builtins. Results
      * are not checked. Variants A to C take any integer and bytestring, and F and G any integer.
      */
    private val IntegerBoundBits = 262143

    private val MaxBoundByteString = 65536

    /** The integer argument `value` of `fun`, a `CInteger` in variants D and E */
    private def cInteger(fun: DefaultFun, value: CekValue): BigInt = {
        val i = value.asInteger
        // -2^262143 and 2^262143 - 1 have bit length 262143, anything beyond has more
        if ensurableInteger && i.bitLength > IntegerBoundBits then
            throw new BuiltinException(
              s"$fun: an integer argument is outside -2^262143 to 2^262143 - 1"
            )
        i
    }

    /** The bytestring argument `value` of `fun`, a `CByteString` in variants D to G */
    private def cByteString(fun: DefaultFun, value: CekValue): ByteString = {
        val bs = value.asByteString
        if ensurableByteString && bs.size > MaxBoundByteString then
            throw new BuiltinException(
              s"$fun: a bytestring argument has ${bs.size} bytes, more than $MaxBoundByteString"
            )
        bs
    }

    /** Variants D to G unlift the `constrData` index as a `Word64`, so an index outside 0 to 2^64 -
      * 1 fails evaluation. Variants A to C take any Integer, a negative one included. Matches
      * Plutus `ensurableByteString`-gated `ConstrData` denotation.
      */
    private val Word64Max = (BigInt(1) << 64) - 1

    private def requireWord64ConstrIndex(index: BigInt): BigInt = {
        if ensurableByteString && (index.signum < 0 || index > Word64Max) then
            throw new BuiltinException(s"constrData: index out of Word64 range: $index")
        else index
    }

    /** Variants D to G fail `writeBits` on an input of more than 4096 bytes
      * (`Bitwise.maximumInputLength`), before they look at the indexes. Variants A to C take any
      * input. Matches Plutus `ensurableByteString`-gated `WriteBits` denotation.
      */
    private val WriteBitsMaxInputLength = 4096

    // bls12_381_G{1,2}_multiScalarMul rejects scalars outside a signed 4096-bit (512-byte) range.
    // Matches Plutus `msmScalarOutOfBounds` (PlutusCore.Crypto.BLS12_381.Bounds).
    private val MsmScalarUb = (BigInt(1) << 4095) - 1
    private val MsmScalarLb = -(BigInt(1) << 4095)

    private def requireMsmScalarsInBounds(group: String, scalars: collection.Seq[BigInt]): Unit =
        if scalars.exists(s => s < MsmScalarLb || s > MsmScalarUb) then
            throw new BuiltinException(s"Scalar exceeds 512-byte bound for $group.multiScalarMul")

    /** Variants D to G apply the same 512-byte bound to `bls12_381_G{1,2}_scalarMul`. Variants A to
      * C accept any scalar. Matches Plutus `ensurableByteString`-gated `scalarMulE`.
      */
    private def requireScalarMulScalarInBounds(group: String, scalar: BigInt): Unit =
        if ensurableByteString && (scalar < MsmScalarLb || scalar > MsmScalarUb) then
            throw new BuiltinException(s"Scalar exceeds 512-byte bound for $group.scalarMul")

    import TypeScheme.*

    val AddInteger: BuiltinRuntime =
        mkMeaning(
          Integer ->: Integer ->: Integer,
          (_: Logger, args: Seq[CekValue]) =>
              val a = cInteger(DefaultFun.AddInteger, args(0))
              val b = cInteger(DefaultFun.AddInteger, args(1))
              VCon(asConstant(addInteger(a, b)))
          ,
          builtinCostModel.addInteger
        )

    val SubtractInteger: BuiltinRuntime =
        mkMeaning(
          Integer ->: Integer ->: Integer,
          (_: Logger, args: Seq[CekValue]) =>
              val a = cInteger(DefaultFun.SubtractInteger, args(0))
              val b = cInteger(DefaultFun.SubtractInteger, args(1))
              VCon(asConstant(subtractInteger(a, b)))
          ,
          builtinCostModel.subtractInteger
        )

    val MultiplyInteger: BuiltinRuntime =
        mkMeaning(
          Integer ->: Integer ->: Integer,
          (_: Logger, args: Seq[CekValue]) =>
              val a = cInteger(DefaultFun.MultiplyInteger, args(0))
              val b = cInteger(DefaultFun.MultiplyInteger, args(1))
              VCon(asConstant(multiplyInteger(a, b)))
          ,
          builtinCostModel.multiplyInteger
        )

    val DivideInteger: BuiltinRuntime =
        mkMeaning(
          Integer ->: Integer ->: Integer,
          (_: Logger, args: Seq[CekValue]) =>
              val a = cInteger(DefaultFun.DivideInteger, args(0))
              val b = cInteger(DefaultFun.DivideInteger, args(1))
              VCon(asConstant(divideInteger(a, b)))
          ,
          builtinCostModel.divideInteger
        )

    val QuotientInteger: BuiltinRuntime =
        mkMeaning(
          Integer ->: Integer ->: Integer,
          (_: Logger, args: Seq[CekValue]) =>
              val a = cInteger(DefaultFun.QuotientInteger, args(0))
              val b = cInteger(DefaultFun.QuotientInteger, args(1))
              VCon(asConstant(quotientInteger(a, b)))
          ,
          builtinCostModel.quotientInteger
        )

    val RemainderInteger: BuiltinRuntime =
        mkMeaning(
          Integer ->: Integer ->: Integer,
          (_: Logger, args: Seq[CekValue]) =>
              val a = cInteger(DefaultFun.RemainderInteger, args(0))
              val b = cInteger(DefaultFun.RemainderInteger, args(1))
              VCon(asConstant(remainderInteger(a, b)))
          ,
          builtinCostModel.remainderInteger
        )

    val ModInteger: BuiltinRuntime =
        mkMeaning(
          Integer ->: Integer ->: Integer,
          (_: Logger, args: Seq[CekValue]) =>
              val a = cInteger(DefaultFun.ModInteger, args(0))
              val b = cInteger(DefaultFun.ModInteger, args(1))
              VCon(asConstant(modInteger(a, b)))
          ,
          builtinCostModel.modInteger
        )

    val EqualsInteger: BuiltinRuntime =
        mkMeaning(
          Integer ->: Integer ->: Bool,
          (_: Logger, args: Seq[CekValue]) =>
              val a = args(0).asInteger
              val b = args(1).asInteger
              VCon(asConstant(equalsInteger(a, b)))
          ,
          builtinCostModel.equalsInteger
        )

    val LessThanEqualsInteger: BuiltinRuntime =
        mkMeaning(
          Integer ->: Integer ->: Bool,
          (_: Logger, args: Seq[CekValue]) =>
              val aa = cInteger(DefaultFun.LessThanEqualsInteger, args(0))
              val bb = cInteger(DefaultFun.LessThanEqualsInteger, args(1))
              VCon(asConstant(lessThanEqualsInteger(aa, bb)))
          ,
          builtinCostModel.lessThanEqualsInteger
        )

    val LessThanInteger: BuiltinRuntime =
        mkMeaning(
          Integer ->: Integer ->: Bool,
          (_: Logger, args: Seq[CekValue]) =>
              val a = cInteger(DefaultFun.LessThanInteger, args(0))
              val b = cInteger(DefaultFun.LessThanInteger, args(1))
              VCon(asConstant(lessThanInteger(a, b)))
          ,
          builtinCostModel.lessThanInteger
        )

    val AppendByteString: BuiltinRuntime =
        mkMeaning(
          DefaultUni.ByteString ->: DefaultUni.ByteString ->: DefaultUni.ByteString,
          (_: Logger, args: Seq[CekValue]) =>
              val a = cByteString(DefaultFun.AppendByteString, args(0))
              val b = cByteString(DefaultFun.AppendByteString, args(1))
              VCon(asConstant(appendByteString(a, b)))
          ,
          builtinCostModel.appendByteString
        )

    val ConsByteString: BuiltinRuntime =
        mkMeaning(
          DefaultUni.Integer ->: DefaultUni.ByteString ->: DefaultUni.ByteString,
          (_: Logger, args: Seq[CekValue]) =>
              // a `CInteger` in variant D, a `Word8` in C, E and G (checked below), any
              // integer in A, B and F
              val char = cInteger(DefaultFun.ConsByteString, args(0))
              val byteString = cByteString(DefaultFun.ConsByteString, args(1))
              val result = semanticVariant match
                  case BuiltinSemanticsVariant.A | BuiltinSemanticsVariant.B |
                      BuiltinSemanticsVariant.D | BuiltinSemanticsVariant.F =>
                      // essentially, char % 256
                      ByteString.unsafeFromArray(char.toByte +: byteString.bytes)
                  case BuiltinSemanticsVariant.C | BuiltinSemanticsVariant.E |
                      BuiltinSemanticsVariant.G =>
                      if char < 0 || char > 255 then
                          throw new BuiltinException(s"consByteString: invalid byte value: $char")
                      ByteString.unsafeFromArray(char.toByte +: byteString.bytes)
              VCon(asConstant(result))
          ,
          builtinCostModel.consByteString
        )

    val SliceByteString: BuiltinRuntime =
        mkMeaning(
          DefaultUni.Integer ->: DefaultUni.Integer ->: DefaultUni.ByteString ->: DefaultUni.ByteString,
          (_: Logger, args: Seq[CekValue]) =>
              val start = args(0).asInteger
              val n = args(1).asInteger
              val bs = cByteString(DefaultFun.SliceByteString, args(2))
              VCon(asConstant(sliceByteString(start, n, bs)))
          ,
          builtinCostModel.sliceByteString
        )

    val IndexByteString: BuiltinRuntime =
        mkMeaning(
          DefaultUni.ByteString ->: DefaultUni.Integer ->: DefaultUni.Integer,
          (_: Logger, args: Seq[CekValue]) =>
              val aa = cByteString(DefaultFun.IndexByteString, args(0))
              val bb = args(1).asInteger
              VCon(asConstant(indexByteString(aa, bb)))
          ,
          builtinCostModel.indexByteString
        )

    val LengthOfByteString: BuiltinRuntime =
        mkMeaning(
          DefaultUni.ByteString ->: DefaultUni.Integer,
          (_: Logger, args: Seq[CekValue]) =>
              val aa = args(0).asByteString
              VCon(asConstant(lengthOfByteString(aa)))
          ,
          builtinCostModel.lengthOfByteString
        )

    val EqualsByteString: BuiltinRuntime =
        mkMeaning(
          DefaultUni.ByteString ->: DefaultUni.ByteString ->: Bool,
          (_: Logger, args: Seq[CekValue]) =>
              val aa = cByteString(DefaultFun.EqualsByteString, args(0))
              val bb = cByteString(DefaultFun.EqualsByteString, args(1))
              VCon(asConstant(aa == bb))
          ,
          builtinCostModel.equalsByteString
        )

    val LessThanByteString: BuiltinRuntime =
        mkMeaning(
          DefaultUni.ByteString ->: DefaultUni.ByteString ->: Bool,
          (_: Logger, args: Seq[CekValue]) =>
              val aa = cByteString(DefaultFun.LessThanByteString, args(0))
              val bb = cByteString(DefaultFun.LessThanByteString, args(1))
              VCon(asConstant(lessThanByteString(aa, bb)))
          ,
          builtinCostModel.lessThanByteString
        )

    val LessThanEqualsByteString: BuiltinRuntime =
        mkMeaning(
          DefaultUni.ByteString ->: DefaultUni.ByteString ->: Bool,
          (_: Logger, args: Seq[CekValue]) =>
              val aa = cByteString(DefaultFun.LessThanEqualsByteString, args(0))
              val bb = cByteString(DefaultFun.LessThanEqualsByteString, args(1))
              VCon(asConstant(lessThanEqualsByteString(aa, bb)))
          ,
          builtinCostModel.lessThanEqualsByteString
        )

    val Sha2_256: BuiltinRuntime =
        mkMeaning(
          DefaultUni.ByteString ->: DefaultUni.ByteString,
          (_: Logger, args: Seq[CekValue]) =>
              val aa = cByteString(DefaultFun.Sha2_256, args(0))
              VCon(asConstant(platformSpecific.sha2_256(aa)))
          ,
          builtinCostModel.sha2_256
        )

    val Sha3_256: BuiltinRuntime =
        mkMeaning(
          DefaultUni.ByteString ->: DefaultUni.ByteString,
          (_: Logger, args: Seq[CekValue]) =>
              val aa = cByteString(DefaultFun.Sha3_256, args(0))
              VCon(asConstant(platformSpecific.sha3_256(aa)))
          ,
          builtinCostModel.sha3_256
        )

    val Blake2b_256: BuiltinRuntime =
        mkMeaning(
          DefaultUni.ByteString ->: DefaultUni.ByteString,
          (_: Logger, args: Seq[CekValue]) =>
              val aa = cByteString(DefaultFun.Blake2b_256, args(0))
              VCon(asConstant(platformSpecific.blake2b_256(aa)))
          ,
          builtinCostModel.blake2b_256
        )

    val Blake2b_224: BuiltinRuntime =
        mkMeaning(
          DefaultUni.ByteString ->: DefaultUni.ByteString,
          (_: Logger, args: Seq[CekValue]) =>
              val aa = cByteString(DefaultFun.Blake2b_224, args(0))
              VCon(asConstant(platformSpecific.blake2b_224(aa)))
          ,
          builtinCostModel.blake2b_224
        )

    val VerifyEd25519Signature: BuiltinRuntime =
        mkMeaning(
          DefaultUni.ByteString ->: DefaultUni.ByteString ->: DefaultUni.ByteString ->: DefaultUni.Bool,
          (_: Logger, args: Seq[CekValue]) =>
              val pk = args(0).asByteString
              val msg = cByteString(DefaultFun.VerifyEd25519Signature, args(1))
              val sig = args(2).asByteString
              VCon(asConstant(platformSpecific.verifyEd25519Signature(pk, msg, sig)))
          ,
          builtinCostModel.verifyEd25519Signature
        )

    val VerifyEcdsaSecp256k1Signature: BuiltinRuntime =
        mkMeaning(
          DefaultUni.ByteString ->: DefaultUni.ByteString ->: DefaultUni.ByteString ->: DefaultUni.Bool,
          (_: Logger, args: Seq[CekValue]) =>
              val pk = args(0).asByteString
              val msg = args(1).asByteString
              val sig = args(2).asByteString
              VCon(asConstant(platformSpecific.verifyEcdsaSecp256k1Signature(pk, msg, sig)))
          ,
          builtinCostModel.verifyEcdsaSecp256k1Signature
        )

    val VerifySchnorrSecp256k1Signature: BuiltinRuntime =
        mkMeaning(
          DefaultUni.ByteString ->: DefaultUni.ByteString ->: DefaultUni.ByteString ->: DefaultUni.Bool,
          (_: Logger, args: Seq[CekValue]) =>
              val pk = args(0).asByteString
              val msg = cByteString(DefaultFun.VerifySchnorrSecp256k1Signature, args(1))
              val sig = args(2).asByteString
              VCon(asConstant(platformSpecific.verifySchnorrSecp256k1Signature(pk, msg, sig)))
          ,
          builtinCostModel.verifySchnorrSecp256k1Signature
        )

    val AppendString: BuiltinRuntime =
        mkMeaning(
          DefaultUni.String ->: DefaultUni.String ->: DefaultUni.String,
          (_: Logger, args: Seq[CekValue]) =>
              val aa = args(0).asString
              val bb = args(1).asString
              VCon(asConstant(appendString(aa, bb)))
          ,
          stringCostingFun(builtinCostModel.appendString, 0, 1)
        )

    val EqualsString: BuiltinRuntime =
        mkMeaning(
          DefaultUni.String ->: DefaultUni.String ->: Bool,
          (_: Logger, args: Seq[CekValue]) =>
              val aa = args(0).asString
              val bb = args(1).asString
              VCon(asConstant(equalsString(aa, bb)))
          ,
          stringCostingFun(builtinCostModel.equalsString, 0, 1)
        )

    val EncodeUtf8: BuiltinRuntime =
        mkMeaning(
          DefaultUni.String ->: DefaultUni.ByteString,
          (_: Logger, args: Seq[CekValue]) =>
              val aa = args(0).asString
              VCon(asConstant(encodeUtf8(aa)))
          ,
          stringCostingFun(builtinCostModel.encodeUtf8, 0)
        )

    val DecodeUtf8: BuiltinRuntime =
        mkMeaning(
          DefaultUni.ByteString ->: DefaultUni.String,
          (_: Logger, args: Seq[CekValue]) =>
              val aa = cByteString(DefaultFun.DecodeUtf8, args(0))
              VCon(asConstant(decodeUtf8(aa)))
          ,
          builtinCostModel.decodeUtf8
        )

    val IfThenElse: BuiltinRuntime =
        mkMeaning(
          All("a", Bool ->: TVar("a") ->: TVar("a") ->: TVar("a")),
          (_: Logger, args: Seq[CekValue]) =>
              val bb = args(0).asBool
              val t = args(1)
              val f = args(2)
              ifThenElse(bb, t, f)
          ,
          builtinCostModel.ifThenElse
        )

    val ChooseUnit: BuiltinRuntime =
        mkMeaning(
          All("a", DefaultUni.Unit ->: TVar("a") ->: TVar("a")),
          (_: Logger, args: Seq[CekValue]) =>
              args(0) match
                  case VCon(Constant.Unit) => args(1)
                  case _ => throw new DeserializationError(DefaultFun.ChooseUnit, args(0))
          ,
          builtinCostModel.chooseUnit
        )

    val Trace: BuiltinRuntime =
        mkMeaning(
          All("a", DefaultUni.String ->: TVar("a") ->: TVar("a")),
          (logger: Logger, args: Seq[CekValue]) =>
              val aa = args(0).asString
              logger.log(aa)
              args(1)
          ,
          builtinCostModel.trace
        )

    // [ forall a, forall b, pair(a, b) ] -> a
    val FstPair: BuiltinRuntime =
        mkMeaning(
          All("a", All("b", (DefaultUni.ProtoPair $ "a" $ "b") ->: TVar("a"))),
          (_: Logger, args: Seq[CekValue]) =>
              val (fst, _) = args(0).asPair
              VCon(fst)
          ,
          builtinCostModel.fstPair
        )

    // [ forall a, forall b, pair(a, b) ] -> b
    val SndPair: BuiltinRuntime =
        mkMeaning(
          All("a", All("b", (DefaultUni.ProtoPair $ "a" $ "b") ->: TVar("b"))),
          (_: Logger, args: Seq[CekValue]) =>
              val (_, snd) = args(0).asPair
              VCon(snd)
          ,
          builtinCostModel.sndPair
        )

    // [ forall a, forall b, list(a), b, b ] -> b
    val ChooseList: BuiltinRuntime =
        mkMeaning(
          All(
            "a",
            All("b", (DefaultUni.ProtoList $ "a") ->: TVar("b") ->: TVar("b") ->: TVar("b"))
          ),
          (_: Logger, args: Seq[CekValue]) =>
              val ls = args(0).asList
              if ls.isEmpty then args(1) else args(2)
          ,
          builtinCostModel.chooseList
        )

    // [ forall a, a, list(a) ] -> list(a)
    val MkCons: BuiltinRuntime =
        mkMeaning(
          All("a", TVar("a") ->: (DefaultUni.ProtoList $ "a") ->: (DefaultUni.ProtoList $ "a")),
          (_: Logger, args: Seq[CekValue]) =>
              (args(0), args(1)) match
                  // Checking that the type of the constant is the same as the type of the elements
                  // of the unlifted list. Note that there's no way we could enforce this statically
                  // since in UPLC one can create an ill-typed program that attempts to prepend
                  // a value of the wrong type to a list.
                  case (VCon(aCon), VCon(Constant.List(tp, l))) =>
                      if aCon.tpe != tp then throw new KnownTypeUnliftingError(tp, args(0))
                      else VCon(Constant.List(tp, aCon :: l))
                  // The tail is not a list constant.
                  case (VCon(_), _) => throw new DeserializationError(DefaultFun.MkCons, args(1))
                  // The head is not a constant, such as a `constr` value. Plutus unlifts both
                  // arguments as constants, so this fails even on a `(list value)`.
                  case _ => throw new DeserializationError(DefaultFun.MkCons, args(0))
          ,
          builtinCostModel.mkCons
        )

    // [ forall a, list(a) ] -> a
    val HeadList: BuiltinRuntime =
        mkMeaning(
          All("a", (DefaultUni.ProtoList $ "a") ->: TVar("a")),
          (_: Logger, args: Seq[CekValue]) => VCon(args(0).asList.head),
          builtinCostModel.headList
        )

    // [ forall a, list(a) ] -> list(a)
    val TailList: BuiltinRuntime =
        mkMeaning(
          All("a", (DefaultUni.ProtoList $ "a") ->: (DefaultUni.ProtoList $ "a")),
          (_: Logger, args: Seq[CekValue]) =>
              args(0) match
                  case VCon(Constant.List(tpe, ls)) => VCon(Constant.List(tpe, ls.tail))
                  case _ => throw new DeserializationError(DefaultFun.TailList, args(0))
          ,
          builtinCostModel.tailList
        )

    // [ forall a, list(a) ] -> bool
    val NullList: BuiltinRuntime =
        mkMeaning(
          All("a", (DefaultUni.ProtoList $ "a") ->: Type(Bool)),
          (_: Logger, args: Seq[CekValue]) => VCon(asConstant(args(0).asList.isEmpty)),
          builtinCostModel.nullList
        )

    val ChooseData: BuiltinRuntime =
        mkMeaning(
          All(
            "a",
            DefaultUni.Data ->: TVar("a") ->: TVar("a") ->: TVar("a") ->: TVar("a") ->: TVar(
              "a"
            ) ->: TVar("a")
          ),
          (_: Logger, args: Seq[CekValue]) =>
              val aa = args(0).asData
              chooseData(aa, args(1), args(2), args(3), args(4), args(5))
          ,
          builtinCostModel.chooseData
        )

    val ConstrData: BuiltinRuntime =
        mkMeaning(
          Integer ->: DefaultUni.List(DefaultUni.Data) ->: DefaultUni.Data,
          (_: Logger, args: Seq[CekValue]) =>
              val i = requireWord64ConstrIndex(args(0).asInteger)
              val argsList = args(1).asList.map {
                  case Constant.Data(d) => d
                  case _ => throw new DeserializationError(DefaultFun.ConstrData, args(1))
              }
              VCon(Constant.Data(Data.Constr(i, PList.from(argsList))))
          ,
          builtinCostModel.constrData
        )

    val MapData: BuiltinRuntime =
        mkMeaning(
          DefaultUni.List(DefaultUni.Pair(DefaultUni.Data, DefaultUni.Data)) ->: DefaultUni.Data,
          (_: Logger, args: Seq[CekValue]) =>
              val aa = args(0).asList
              VCon(
                Constant.Data(Data.Map(PList.from(aa.map {
                    case Constant.Pair(Constant.Data(a), Constant.Data(b)) => (a, b)
                    case _ =>
                        throw new KnownTypeUnliftingError(
                          DefaultUni.Pair(DefaultUni.Data, DefaultUni.Data),
                          args(0)
                        )
                })))
              )
          ,
          builtinCostModel.mapData
        )

    val ListData: BuiltinRuntime =
        mkMeaning(
          DefaultUni.List(DefaultUni.Data) ->: DefaultUni.Data,
          (_: Logger, args: Seq[CekValue]) =>
              val aa = args(0).asList
              VCon(Constant.Data(Data.List(PList.from(aa.map {
                  case Constant.Data(value) => value
                  case _ => throw new KnownTypeUnliftingError(DefaultUni.Data, args(0))
              }))))
          ,
          builtinCostModel.listData
        )

    val IData: BuiltinRuntime =
        mkMeaning(
          Integer ->: DefaultUni.Data,
          (_: Logger, args: Seq[CekValue]) =>
              val aa = args(0).asInteger
              VCon(Constant.Data(Data.I(aa)))
          ,
          builtinCostModel.iData
        )

    val BData: BuiltinRuntime =
        mkMeaning(
          DefaultUni.ByteString ->: DefaultUni.Data,
          (_: Logger, args: Seq[CekValue]) =>
              val aa = args(0).asByteString
              VCon(Constant.Data(Data.B(aa)))
          ,
          builtinCostModel.bData
        )

    /** A `Data` list as a list constant, in one pass: builtins that take a `Data` apart call this
      * for every constructor's fields, so it is on the hot path of most scripts.
      */
    private def dataListConstant(values: PList[Data]): Constant.List = {
        val elems = ListBuffer.empty[Constant]
        values.foreach(d => elems += Constant.Data(d))
        Constant.List(DefaultUni.Data, elems.toList)
    }

    /** A `Data` map as a list constant of pairs, in one pass, as [[dataListConstant]]. */
    private def dataPairListConstant(values: PList[(Data, Data)]): Constant.List = {
        val pairs = ListBuffer.empty[Constant]
        values.foreach((k, v) => pairs += Constant.Pair(Constant.Data(k), Constant.Data(v)))
        Constant.List(DefaultUni.Pair(DefaultUni.Data, DefaultUni.Data), pairs.toList)
    }

    /*
    unConstrData : [ data ] -> pair(integer, list(data))
     */
    val UnConstrData: BuiltinRuntime =
        mkMeaning(
          DefaultUni.Data ->: DefaultUni.Pair(Integer, DefaultUni.List(DefaultUni.Data)),
          (_: Logger, args: Seq[CekValue]) =>
              args(0) match
                  case VCon(Constant.Data(Data.Constr(i, ls))) =>
                      VCon(Constant.Pair(asConstant(i), dataListConstant(ls)))
                  case _ => throw new DeserializationError(DefaultFun.UnConstrData, args(0))
          ,
          builtinCostModel.unConstrData
        )

    val UnMapData: BuiltinRuntime =
        mkMeaning(
          DefaultUni.Data ->: DefaultUni.List(DefaultUni.Pair(DefaultUni.Data, DefaultUni.Data)),
          (_: Logger, args: Seq[CekValue]) =>
              args(0) match
                  case VCon(Constant.Data(Data.Map(values))) => VCon(dataPairListConstant(values))
                  case _ => throw new DeserializationError(DefaultFun.UnMapData, args(0))
          ,
          builtinCostModel.unMapData
        )

    val UnListData: BuiltinRuntime =
        mkMeaning(
          DefaultUni.Data ->: DefaultUni.List(DefaultUni.Data),
          (_: Logger, args: Seq[CekValue]) =>
              args(0) match
                  case VCon(Constant.Data(Data.List(values))) =>
                      VCon(dataListConstant(values))
                  case _ => throw new DeserializationError(DefaultFun.UnListData, args(0))
          ,
          builtinCostModel.unListData
        )

    val UnIData: BuiltinRuntime =
        mkMeaning(
          DefaultUni.Data ->: DefaultUni.Integer,
          (_: Logger, args: Seq[CekValue]) =>
              args(0) match
                  case VCon(Constant.Data(Data.I(i))) =>
                      VCon(asConstant(i))
                  case _ => throw new DeserializationError(DefaultFun.UnIData, args(0))
          ,
          builtinCostModel.unIData
        )

    val UnBData: BuiltinRuntime =
        mkMeaning(
          DefaultUni.Data ->: DefaultUni.ByteString,
          (_: Logger, args: Seq[CekValue]) =>
              args(0) match
                  case VCon(Constant.Data(Data.B(b))) =>
                      VCon(asConstant(b))
                  case _ => throw new DeserializationError(DefaultFun.UnBData, args(0))
          ,
          builtinCostModel.unBData
        )

    val EqualsData: BuiltinRuntime =
        mkMeaning(
          DefaultUni.Data ->: DefaultUni.Data ->: DefaultUni.Bool,
          (_: Logger, args: Seq[CekValue]) =>
              args(0) match
                  case VCon(Constant.Data(aa)) =>
                      args(1) match
                          case VCon(Constant.Data(bb)) =>
                              VCon(Constant.Bool(equalsData(aa, bb)))
                          case _ => throw new DeserializationError(DefaultFun.EqualsData, args(1))

                  case _ => throw new DeserializationError(DefaultFun.EqualsData, args(0))
          ,
          builtinCostModel.equalsData
        )

    val SerialiseData: BuiltinRuntime =
        mkMeaning(
          DefaultUni.Data ->: DefaultUni.ByteString,
          (_: Logger, args: Seq[CekValue]) =>
              args(0) match
                  case VCon(Constant.Data(data)) =>
                      VCon(Constant.ByteString(serialiseData(data)))
                  case _ => throw new DeserializationError(DefaultFun.SerialiseData, args(0))
          ,
          builtinCostModel.serialiseData
        )

    val MkPairData: BuiltinRuntime =
        mkMeaning(
          DefaultUni.Data ->: DefaultUni.Data ->: DefaultUni.Pair(DefaultUni.Data, DefaultUni.Data),
          (_: Logger, args: Seq[CekValue]) =>
              val aa = args(0).asData
              val bb = args(1).asData
              VCon(Constant.Pair(asConstant(aa), asConstant(bb)))
          ,
          builtinCostModel.mkPairData
        )

    val MkNilData: BuiltinRuntime =
        mkMeaning(
          DefaultUni.Unit ->: DefaultUni.List(DefaultUni.Data),
          (_: Logger, args: Seq[CekValue]) =>
              val _ = args(0).asUnit
              VCon(Constant.List(DefaultUni.Data, Nil))
          ,
          builtinCostModel.mkNilData
        )

    val MkNilPairData: BuiltinRuntime = mkMeaning(
      DefaultUni.Unit ->: DefaultUni.List(DefaultUni.Pair(DefaultUni.Data, DefaultUni.Data)),
      (_: Logger, args: Seq[CekValue]) =>
          val _ = args(0).asUnit
          VCon(Constant.List(DefaultUni.Pair(DefaultUni.Data, DefaultUni.Data), Nil))
      ,
      builtinCostModel.mkNilPairData
    )

    val Keccak_256: BuiltinRuntime =
        mkMeaning(
          DefaultUni.ByteString ->: DefaultUni.ByteString,
          (_: Logger, args: Seq[CekValue]) =>
              val aa = cByteString(DefaultFun.Keccak_256, args(0))
              VCon(asConstant(platformSpecific.keccak_256(aa)))
          ,
          builtinCostModel.keccak_256
        )

    val Bls12_381_G1_add: BuiltinRuntime = mkMeaning(
      DefaultUni.BLS12_381_G1_Element ->: DefaultUni.BLS12_381_G1_Element ->: DefaultUni.BLS12_381_G1_Element,
      (_: Logger, args: Seq[CekValue]) =>
          val aa = args(0) match {
              case VCon(Constant.BLS12_381_G1_Element(p)) => p
              case _ => throw new KnownTypeUnliftingError(DefaultUni.BLS12_381_G1_Element, args(0))
          }
          val bb = args(1) match {
              case VCon(Constant.BLS12_381_G1_Element(p)) => p
              case _ => throw new KnownTypeUnliftingError(DefaultUni.BLS12_381_G1_Element, args(1))
          }
          VCon(Constant.BLS12_381_G1_Element(platformSpecific.bls12_381_G1_add(aa, bb)))
      ,
      builtinCostModel.bls12_381_G1_add
    )

    val Bls12_381_G1_neg: BuiltinRuntime = mkMeaning(
      DefaultUni.BLS12_381_G1_Element ->: DefaultUni.BLS12_381_G1_Element,
      (_: Logger, args: Seq[CekValue]) =>
          val aa = args(0) match {
              case VCon(Constant.BLS12_381_G1_Element(p)) => p
              case _ => throw new KnownTypeUnliftingError(DefaultUni.BLS12_381_G1_Element, args(0))
          }
          VCon(Constant.BLS12_381_G1_Element(platformSpecific.bls12_381_G1_neg(aa)))
      ,
      builtinCostModel.bls12_381_G1_neg
    )

    val Bls12_381_G1_scalarMul: BuiltinRuntime = mkMeaning(
      DefaultUni.Integer ->: DefaultUni.BLS12_381_G1_Element ->: DefaultUni.BLS12_381_G1_Element,
      (_: Logger, args: Seq[CekValue]) =>
          val aa = args(0).asInteger
          val bb = args(1) match {
              case VCon(Constant.BLS12_381_G1_Element(p)) => p
              case _ => throw new KnownTypeUnliftingError(DefaultUni.BLS12_381_G1_Element, args(1))
          }
          requireScalarMulScalarInBounds("G1", aa)
          VCon(Constant.BLS12_381_G1_Element(platformSpecific.bls12_381_G1_scalarMul(aa, bb)))
      ,
      builtinCostModel.bls12_381_G1_scalarMul
    )

    val Bls12_381_G1_equal: BuiltinRuntime = mkMeaning(
      DefaultUni.BLS12_381_G1_Element ->: DefaultUni.BLS12_381_G1_Element ->: DefaultUni.Bool,
      (_: Logger, args: Seq[CekValue]) =>
          val aa = args(0) match {
              case VCon(Constant.BLS12_381_G1_Element(p)) => p
              case _ => throw new KnownTypeUnliftingError(DefaultUni.BLS12_381_G1_Element, args(0))
          }
          val bb = args(1) match {
              case VCon(Constant.BLS12_381_G1_Element(p)) => p
              case _ => throw new KnownTypeUnliftingError(DefaultUni.BLS12_381_G1_Element, args(1))
          }
          VCon(asConstant(platformSpecific.bls12_381_G1_equal(aa, bb)))
      ,
      builtinCostModel.bls12_381_G1_equal
    )

    val Bls12_381_G1_compress: BuiltinRuntime = mkMeaning(
      DefaultUni.BLS12_381_G1_Element ->: DefaultUni.ByteString,
      (_: Logger, args: Seq[CekValue]) =>
          val aa = args(0) match {
              case VCon(Constant.BLS12_381_G1_Element(p)) => p
              case _ => throw new KnownTypeUnliftingError(DefaultUni.BLS12_381_G1_Element, args(0))
          }
          VCon(Constant.ByteString(platformSpecific.bls12_381_G1_compress(aa)))
      ,
      builtinCostModel.bls12_381_G1_compress
    )

    val Bls12_381_G1_uncompress: BuiltinRuntime = mkMeaning(
      DefaultUni.ByteString ->: DefaultUni.BLS12_381_G1_Element,
      (_: Logger, args: Seq[CekValue]) =>
          val aa = args(0).asByteString
          VCon(Constant.BLS12_381_G1_Element(platformSpecific.bls12_381_G1_uncompress(aa)))
      ,
      builtinCostModel.bls12_381_G1_uncompress
    )

    val Bls12_381_G1_hashToGroup: BuiltinRuntime = mkMeaning(
      DefaultUni.ByteString ->: DefaultUni.ByteString ->: DefaultUni.BLS12_381_G1_Element,
      (_: Logger, args: Seq[CekValue]) =>
          val aa = cByteString(DefaultFun.Bls12_381_G1_hashToGroup, args(0))
          val bb = args(1).asByteString
          VCon(Constant.BLS12_381_G1_Element(platformSpecific.bls12_381_G1_hashToGroup(aa, bb)))
      ,
      builtinCostModel.bls12_381_G1_hashToGroup
    )

    val Bls12_381_G2_add: BuiltinRuntime = mkMeaning(
      DefaultUni.BLS12_381_G2_Element ->: DefaultUni.BLS12_381_G2_Element ->: DefaultUni.BLS12_381_G2_Element,
      (_: Logger, args: Seq[CekValue]) =>
          val aa = args(0) match {
              case VCon(Constant.BLS12_381_G2_Element(p)) => p
              case _ => throw new KnownTypeUnliftingError(DefaultUni.BLS12_381_G2_Element, args(0))
          }
          val bb = args(1) match {
              case VCon(Constant.BLS12_381_G2_Element(p)) => p
              case _ => throw new KnownTypeUnliftingError(DefaultUni.BLS12_381_G2_Element, args(1))
          }
          VCon(Constant.BLS12_381_G2_Element(platformSpecific.bls12_381_G2_add(aa, bb)))
      ,
      builtinCostModel.bls12_381_G2_add
    )

    val Bls12_381_G2_neg: BuiltinRuntime = mkMeaning(
      DefaultUni.BLS12_381_G2_Element ->: DefaultUni.BLS12_381_G2_Element,
      (_: Logger, args: Seq[CekValue]) =>
          val aa = args(0) match {
              case VCon(Constant.BLS12_381_G2_Element(p)) => p
              case _ => throw new KnownTypeUnliftingError(DefaultUni.BLS12_381_G2_Element, args(0))
          }
          VCon(Constant.BLS12_381_G2_Element(platformSpecific.bls12_381_G2_neg(aa)))
      ,
      builtinCostModel.bls12_381_G2_neg
    )

    val Bls12_381_G2_scalarMul: BuiltinRuntime = mkMeaning(
      DefaultUni.Integer ->: DefaultUni.BLS12_381_G2_Element ->: DefaultUni.BLS12_381_G2_Element,
      (_: Logger, args: Seq[CekValue]) =>
          val aa = args(0).asInteger
          val bb = args(1) match {
              case VCon(Constant.BLS12_381_G2_Element(p)) => p
              case _ => throw new KnownTypeUnliftingError(DefaultUni.BLS12_381_G2_Element, args(1))
          }
          requireScalarMulScalarInBounds("G2", aa)
          VCon(Constant.BLS12_381_G2_Element(platformSpecific.bls12_381_G2_scalarMul(aa, bb)))
      ,
      builtinCostModel.bls12_381_G2_scalarMul
    )

    val Bls12_381_G2_equal: BuiltinRuntime = mkMeaning(
      DefaultUni.BLS12_381_G2_Element ->: DefaultUni.BLS12_381_G2_Element ->: DefaultUni.Bool,
      (_: Logger, args: Seq[CekValue]) =>
          val aa = args(0) match {
              case VCon(Constant.BLS12_381_G2_Element(p)) => p
              case _ => throw new KnownTypeUnliftingError(DefaultUni.BLS12_381_G2_Element, args(0))
          }
          val bb = args(1) match {
              case VCon(Constant.BLS12_381_G2_Element(p)) => p
              case _ => throw new KnownTypeUnliftingError(DefaultUni.BLS12_381_G2_Element, args(1))
          }
          VCon(asConstant(platformSpecific.bls12_381_G2_equal(aa, bb)))
      ,
      builtinCostModel.bls12_381_G2_equal
    )

    val Bls12_381_G2_compress: BuiltinRuntime = mkMeaning(
      DefaultUni.BLS12_381_G2_Element ->: DefaultUni.ByteString,
      (_: Logger, args: Seq[CekValue]) =>
          val aa = args(0) match {
              case VCon(Constant.BLS12_381_G2_Element(p)) => p
              case _ => throw new KnownTypeUnliftingError(DefaultUni.BLS12_381_G2_Element, args(0))
          }
          VCon(Constant.ByteString(platformSpecific.bls12_381_G2_compress(aa)))
      ,
      builtinCostModel.bls12_381_G2_compress
    )

    val Bls12_381_G2_uncompress: BuiltinRuntime = mkMeaning(
      DefaultUni.ByteString ->: DefaultUni.BLS12_381_G2_Element,
      (_: Logger, args: Seq[CekValue]) =>
          val aa = args(0).asByteString
          VCon(Constant.BLS12_381_G2_Element(platformSpecific.bls12_381_G2_uncompress(aa)))
      ,
      builtinCostModel.bls12_381_G2_uncompress
    )

    val Bls12_381_G2_hashToGroup: BuiltinRuntime = mkMeaning(
      DefaultUni.ByteString ->: DefaultUni.ByteString ->: DefaultUni.BLS12_381_G2_Element,
      (_: Logger, args: Seq[CekValue]) =>
          val aa = cByteString(DefaultFun.Bls12_381_G2_hashToGroup, args(0))
          val bb = args(1).asByteString
          VCon(Constant.BLS12_381_G2_Element(platformSpecific.bls12_381_G2_hashToGroup(aa, bb)))
      ,
      builtinCostModel.bls12_381_G2_hashToGroup
    )

    val Bls12_381_millerLoop: BuiltinRuntime = mkMeaning(
      DefaultUni.BLS12_381_G1_Element ->: DefaultUni.BLS12_381_G2_Element ->: DefaultUni.BLS12_381_MlResult,
      (_: Logger, args: Seq[CekValue]) =>
          val aa = args(0) match {
              case VCon(Constant.BLS12_381_G1_Element(p)) => p
              case _ => throw new KnownTypeUnliftingError(DefaultUni.BLS12_381_G1_Element, args(0))
          }
          val bb = args(1) match {
              case VCon(Constant.BLS12_381_G2_Element(p)) => p
              case _ => throw new KnownTypeUnliftingError(DefaultUni.BLS12_381_G2_Element, args(1))
          }
          VCon(Constant.BLS12_381_MlResult(platformSpecific.bls12_381_millerLoop(aa, bb)))
      ,
      builtinCostModel.bls12_381_millerLoop
    )

    val Bls12_381_mulMlResult: BuiltinRuntime = mkMeaning(
      DefaultUni.BLS12_381_MlResult ->: DefaultUni.BLS12_381_MlResult ->: DefaultUni.BLS12_381_MlResult,
      (_: Logger, args: Seq[CekValue]) =>
          val aa = args(0) match {
              case VCon(Constant.BLS12_381_MlResult(p)) => p
              case _ => throw new KnownTypeUnliftingError(DefaultUni.BLS12_381_MlResult, args(0))
          }
          val bb = args(1) match {
              case VCon(Constant.BLS12_381_MlResult(p)) => p
              case _ => throw new KnownTypeUnliftingError(DefaultUni.BLS12_381_MlResult, args(1))
          }
          VCon(Constant.BLS12_381_MlResult(platformSpecific.bls12_381_mulMlResult(aa, bb)))
      ,
      builtinCostModel.bls12_381_mulMlResult
    )

    val Bls12_381_finalVerify: BuiltinRuntime = mkMeaning(
      DefaultUni.BLS12_381_MlResult ->: DefaultUni.BLS12_381_MlResult ->: DefaultUni.Bool,
      (_: Logger, args: Seq[CekValue]) =>
          val aa = args(0) match {
              case VCon(Constant.BLS12_381_MlResult(p)) => p
              case _ => throw new KnownTypeUnliftingError(DefaultUni.BLS12_381_MlResult, args(0))
          }
          val bb = args(1) match {
              case VCon(Constant.BLS12_381_MlResult(p)) => p
              case _ => throw new KnownTypeUnliftingError(DefaultUni.BLS12_381_MlResult, args(1))
          }
          VCon(asConstant(platformSpecific.bls12_381_finalVerify(aa, bb)))
      ,
      builtinCostModel.bls12_381_finalVerify
    )

    val Bls12_381_G1_multiScalarMul: BuiltinRuntime = mkMeaning(
      DefaultUni.List(DefaultUni.Integer) ->: DefaultUni.List(
        DefaultUni.BLS12_381_G1_Element
      ) ->: DefaultUni.BLS12_381_G1_Element,
      (_: Logger, args: Seq[CekValue]) =>
          val scalars = args(0).asList.map {
              case Constant.Integer(i) => i
              case _ => throw new KnownTypeUnliftingError(DefaultUni.Integer, args(0))
          }
          val points = args(1).asList.map {
              case Constant.BLS12_381_G1_Element(p) => p
              case _ => throw new KnownTypeUnliftingError(DefaultUni.BLS12_381_G1_Element, args(1))
          }
          requireMsmScalarsInBounds("G1", scalars)
          VCon(
            Constant.BLS12_381_G1_Element(
              platformSpecific.bls12_381_G1_multiScalarMul(scalars, points)
            )
          )
      ,
      builtinCostModel.bls12_381_G1_multiScalarMul
    )

    val Bls12_381_G2_multiScalarMul: BuiltinRuntime = mkMeaning(
      DefaultUni.List(DefaultUni.Integer) ->: DefaultUni.List(
        DefaultUni.BLS12_381_G2_Element
      ) ->: DefaultUni.BLS12_381_G2_Element,
      (_: Logger, args: Seq[CekValue]) =>
          val scalars = args(0).asList.map {
              case Constant.Integer(i) => i
              case _ => throw new KnownTypeUnliftingError(DefaultUni.Integer, args(0))
          }
          val points = args(1).asList.map {
              case Constant.BLS12_381_G2_Element(p) => p
              case _ => throw new KnownTypeUnliftingError(DefaultUni.BLS12_381_G2_Element, args(1))
          }
          requireMsmScalarsInBounds("G2", scalars)
          VCon(
            Constant.BLS12_381_G2_Element(
              platformSpecific.bls12_381_G2_multiScalarMul(scalars, points)
            )
          )
      ,
      builtinCostModel.bls12_381_G2_multiScalarMul
    )

    val IntegerToByteString: BuiltinRuntime =
        mkMeaning(
          Bool ->: Integer ->: Integer ->: DefaultUni.ByteString,
          (_: Logger, args: Seq[CekValue]) =>
              val endianness = args(0).asBool
              val length = args(1).asInteger
              val input = args(2).asInteger
              VCon(asConstant(integerToByteString(endianness, length, input)))
          ,
          builtinCostModel.integerToByteString
        )

    val ByteStringToInteger: BuiltinRuntime =
        mkMeaning(
          Bool ->: DefaultUni.ByteString ->: Integer,
          (_: Logger, args: Seq[CekValue]) =>
              val endianness = args(0).asBool
              val input = cByteString(DefaultFun.ByteStringToInteger, args(1))
              VCon(asConstant(byteStringToInteger(endianness, input)))
          ,
          builtinCostModel.byteStringToInteger
        )

    val AndByteString: BuiltinRuntime =
        mkMeaning(
          DefaultUni.Bool ->: DefaultUni.ByteString ->: DefaultUni.ByteString ->: DefaultUni.ByteString,
          (_: Logger, args: Seq[CekValue]) =>
              val shouldPad = args(0).asBool
              val lhs = cByteString(DefaultFun.AndByteString, args(1))
              val rhs = cByteString(DefaultFun.AndByteString, args(2))
              VCon(asConstant(andByteString(shouldPad, lhs, rhs)))
          ,
          builtinCostModel.andByteString
        )

    val OrByteString: BuiltinRuntime =
        mkMeaning(
          DefaultUni.Bool ->: DefaultUni.ByteString ->: DefaultUni.ByteString ->: DefaultUni.ByteString,
          (_: Logger, args: Seq[CekValue]) =>
              val shouldPad = args(0).asBool
              val lhs = cByteString(DefaultFun.OrByteString, args(1))
              val rhs = cByteString(DefaultFun.OrByteString, args(2))
              VCon(asConstant(orByteString(shouldPad, lhs, rhs)))
          ,
          builtinCostModel.orByteString
        )

    val XorByteString: BuiltinRuntime =
        mkMeaning(
          DefaultUni.Bool ->: DefaultUni.ByteString ->: DefaultUni.ByteString ->: DefaultUni.ByteString,
          (_: Logger, args: Seq[CekValue]) =>
              val shouldPad = args(0).asBool
              val lhs = cByteString(DefaultFun.XorByteString, args(1))
              val rhs = cByteString(DefaultFun.XorByteString, args(2))
              VCon(asConstant(xorByteString(shouldPad, lhs, rhs)))
          ,
          builtinCostModel.xorByteString
        )

    val ComplementByteString: BuiltinRuntime =
        mkMeaning(
          DefaultUni.ByteString ->: DefaultUni.ByteString,
          (_: Logger, args: Seq[CekValue]) =>
              val byteString = cByteString(DefaultFun.ComplementByteString, args(0))
              VCon(asConstant(complementByteString(byteString)))
          ,
          builtinCostModel.complementByteString
        )

    val ReadBit: BuiltinRuntime =
        mkMeaning(
          DefaultUni.ByteString ->: DefaultUni.Integer ->: DefaultUni.Bool,
          (_: Logger, args: Seq[CekValue]) =>
              val byteString = cByteString(DefaultFun.ReadBit, args(0))
              val index = args(1).asInteger
              VCon(asConstant(readBit(byteString, index)))
          ,
          builtinCostModel.readBit
        )

    val WriteBits: BuiltinRuntime =
        mkMeaning(
          DefaultUni.ByteString ->: DefaultUni.List(
            DefaultUni.Integer
          ) ->: DefaultUni.Bool ->: DefaultUni.ByteString,
          (_: Logger, args: Seq[CekValue]) =>
              val byteString = args(0).asByteString
              val indexes = args(1).asList.map {
                  case Constant.Integer(i) => i
                  case _ => throw new KnownTypeUnliftingError(DefaultUni.Integer, args(1))
              }
              val bit = args(2).asBool
              if ensurableByteString && byteString.size > WriteBitsMaxInputLength then
                  throw new BuiltinException(
                    s"writeBits: input too long (maximum is $WriteBitsMaxInputLength bytes)\n" +
                        s"Length: ${byteString.size}"
                  )
              VCon(asConstant(writeBits(byteString, BuiltinList.from(indexes), bit)))
          ,
          builtinCostModel.writeBits
        )

    val ReplicateByte: BuiltinRuntime =
        mkMeaning(
          DefaultUni.Integer ->: DefaultUni.Integer ->: DefaultUni.ByteString,
          (_: Logger, args: Seq[CekValue]) =>
              val length = args(0).asInteger
              val byte = args(1).asInteger
              VCon(asConstant(replicateByte(length, byte)))
          ,
          builtinCostModel.replicateByte
        )

    val ShiftByteString: BuiltinRuntime =
        mkMeaning(
          DefaultUni.ByteString ->: DefaultUni.Integer ->: DefaultUni.ByteString,
          (_: Logger, args: Seq[CekValue]) =>
              val byteString = args(0).asByteString
              val shift = requireInt64ShiftAmount("shiftByteString", args(1).asInteger)
              VCon(asConstant(shiftByteString(byteString, shift)))
          ,
          builtinCostModel.shiftByteString
        )

    val RotateByteString: BuiltinRuntime =
        mkMeaning(
          DefaultUni.ByteString ->: DefaultUni.Integer ->: DefaultUni.ByteString,
          (_: Logger, args: Seq[CekValue]) =>
              val byteString = args(0).asByteString
              val rotation = requireInt64ShiftAmount("rotateByteString", args(1).asInteger)
              VCon(asConstant(rotateByteString(byteString, rotation)))
          ,
          builtinCostModel.rotateByteString
        )

    val CountSetBits: BuiltinRuntime =
        mkMeaning(
          DefaultUni.ByteString ->: DefaultUni.Integer,
          (_: Logger, args: Seq[CekValue]) =>
              val byteString = cByteString(DefaultFun.CountSetBits, args(0))
              VCon(asConstant(countSetBits(byteString)))
          ,
          builtinCostModel.countSetBits
        )

    val FindFirstSetBit: BuiltinRuntime =
        mkMeaning(
          DefaultUni.ByteString ->: DefaultUni.Integer,
          (_: Logger, args: Seq[CekValue]) =>
              val byteString = cByteString(DefaultFun.FindFirstSetBit, args(0))
              VCon(asConstant(findFirstSetBit(byteString)))
          ,
          builtinCostModel.findFirstSetBit
        )

    val Ripemd_160: BuiltinRuntime =
        mkMeaning(
          DefaultUni.ByteString ->: DefaultUni.ByteString,
          (_: Logger, args: Seq[CekValue]) =>
              val byteString = cByteString(DefaultFun.Ripemd_160, args(0))
              VCon(asConstant(platformSpecific.ripemd_160(byteString)))
          ,
          builtinCostModel.ripemd_160
        )

    // CIP-109 modular exponentiation
    val ExpModInteger: BuiltinRuntime =
        mkMeaning(
          Integer ->: Integer ->: Integer ->: Integer,
          (_: Logger, args: Seq[CekValue]) =>
              val base = args(0).asInteger
              val exponent = args(1).asInteger
              val modulus = args(2).asInteger
              VCon(asConstant(expModInteger(base, exponent, modulus)))
          ,
          builtinCostModel.expModInteger
        )

    // Plutus 1.53 new builtins

    // [ forall a, integer, list(a) ] -> list(a)
    val DropList: BuiltinRuntime =
        mkMeaning(
          All("a", Integer ->: (DefaultUni.ProtoList $ "a") ->: (DefaultUni.ProtoList $ "a")),
          (_: Logger, args: Seq[CekValue]) =>
              val n = args(0).asInteger
              args(1) match
                  case VCon(Constant.List(tpe, ls)) =>
                      // If n is negative or zero, don't drop anything
                      // If n is larger than Int.MaxValue, drop Int.MaxValue elements
                      // (same as Plutus reference implementation)
                      val dropCount =
                          if n.signum <= 0 then 0
                          else if n.isValidInt then n.toInt
                          else Int.MaxValue
                      VCon(Constant.List(tpe, ls.drop(dropCount)))
                  case _ => throw new DeserializationError(DefaultFun.DropList, args(1))
          ,
          builtinCostModel.dropList
        )

    // Array builtins

    // [ forall a, array(a) ] -> integer
    val LengthOfArray: BuiltinRuntime =
        mkMeaning(
          All("a", (DefaultUni.ProtoArray $ "a") ->: Type(Integer)),
          (_: Logger, args: Seq[CekValue]) =>
              args(0) match
                  case VCon(Constant.Array(_, arr)) =>
                      VCon(asConstant(BigInt(arr.length)))
                  case _ => throw new DeserializationError(DefaultFun.LengthOfArray, args(0))
          ,
          builtinCostModel.lengthOfArray
        )

    // [ forall a, list(a) ] -> array(a)
    val ListToArray: BuiltinRuntime =
        mkMeaning(
          All("a", (DefaultUni.ProtoList $ "a") ->: (DefaultUni.ProtoArray $ "a")),
          (_: Logger, args: Seq[CekValue]) =>
              args(0) match
                  case VCon(Constant.List(tpe, ls)) =>
                      VCon(Constant.Array(tpe, ls.toVector))
                  case _ => throw new DeserializationError(DefaultFun.ListToArray, args(0))
          ,
          builtinCostModel.listToArray
        )

    // [ forall a, array(a), integer ] -> a
    val IndexArray: BuiltinRuntime =
        mkMeaning(
          All("a", (DefaultUni.ProtoArray $ "a") ->: Integer ->: TVar("a")),
          (_: Logger, args: Seq[CekValue]) =>
              args(0) match
                  case VCon(Constant.Array(_, arr)) =>
                      val idx = args(1).asInteger
                      if idx < 0 || idx >= arr.length then
                          throw new BuiltinException(
                            s"indexArray: index $idx out of bounds for array of length ${arr.length}"
                          )
                      VCon(arr(idx.toInt))
                  case _ => throw new DeserializationError(DefaultFun.IndexArray, args(0))
          ,
          builtinCostModel.indexArray
        )

    // MaryEraValue builtins (CIP-0153)

    // ByteString -> ByteString -> Integer -> BuiltinValue -> BuiltinValue
    val InsertCoin: BuiltinRuntime =
        mkMeaning(
          DefaultUni.ByteString ->: DefaultUni.ByteString ->: Integer ->: DefaultUni.BuiltinValue ->: DefaultUni.BuiltinValue,
          (_: Logger, args: Seq[CekValue]) =>
              val currency = args(0).asByteString
              val token = args(1).asByteString
              val amount = args(2).asInteger
              val value = args(3) match {
                  case VCon(Constant.BuiltinValue(v)) => v
                  case _ => throw new KnownTypeUnliftingError(DefaultUni.BuiltinValue, args(3))
              }
              VCon(
                Constant.BuiltinValue(BuiltinValueOps.insertCoin(currency, token, amount, value))
              )
          ,
          ValueMaxDepthCostingFun(builtinCostModel.insertCoin, valueArgIndex = 3)
        )

    // ByteString -> ByteString -> BuiltinValue -> Integer
    val LookupCoin: BuiltinRuntime =
        mkMeaning(
          DefaultUni.ByteString ->: DefaultUni.ByteString ->: DefaultUni.BuiltinValue ->: Integer,
          (_: Logger, args: Seq[CekValue]) =>
              val currency = args(0).asByteString
              val token = args(1).asByteString
              val value = args(2) match {
                  case VCon(Constant.BuiltinValue(v)) => v
                  case _ => throw new KnownTypeUnliftingError(DefaultUni.BuiltinValue, args(2))
              }
              VCon(asConstant(BuiltinValueOps.lookupCoin(currency, token, value)))
          ,
          ValueMaxDepthCostingFun(builtinCostModel.lookupCoin, valueArgIndex = 2)
        )

    // BuiltinValue -> BuiltinValue -> BuiltinValue
    val UnionValue: BuiltinRuntime =
        mkMeaning(
          DefaultUni.BuiltinValue ->: DefaultUni.BuiltinValue ->: DefaultUni.BuiltinValue,
          (_: Logger, args: Seq[CekValue]) =>
              val v1 = args(0) match {
                  case VCon(Constant.BuiltinValue(v)) => v
                  case _ => throw new KnownTypeUnliftingError(DefaultUni.BuiltinValue, args(0))
              }
              val v2 = args(1) match {
                  case VCon(Constant.BuiltinValue(v)) => v
                  case _ => throw new KnownTypeUnliftingError(DefaultUni.BuiltinValue, args(1))
              }
              VCon(Constant.BuiltinValue(BuiltinValueOps.unionValue(v1, v2)))
          ,
          builtinCostModel.unionValue
        )

    // BuiltinValue -> BuiltinValue -> Bool
    val ValueContains: BuiltinRuntime =
        mkMeaning(
          DefaultUni.BuiltinValue ->: DefaultUni.BuiltinValue ->: Bool,
          (_: Logger, args: Seq[CekValue]) =>
              val v1 = args(0) match {
                  case VCon(Constant.BuiltinValue(v)) => v
                  case _ => throw new KnownTypeUnliftingError(DefaultUni.BuiltinValue, args(0))
              }
              val v2 = args(1) match {
                  case VCon(Constant.BuiltinValue(v)) => v
                  case _ => throw new KnownTypeUnliftingError(DefaultUni.BuiltinValue, args(1))
              }
              VCon(asConstant(BuiltinValueOps.valueContains(v1, v2)))
          ,
          builtinCostModel.valueContains
        )

    // BuiltinValue -> Data
    val ValueData: BuiltinRuntime =
        mkMeaning(
          DefaultUni.BuiltinValue ->: DefaultUni.Data,
          (_: Logger, args: Seq[CekValue]) =>
              val value = args(0) match {
                  case VCon(Constant.BuiltinValue(v)) => v
                  case _ => throw new KnownTypeUnliftingError(DefaultUni.BuiltinValue, args(0))
              }
              VCon(Constant.Data(BuiltinValueOps.toData(value)))
          ,
          builtinCostModel.valueData
        )

    // Data -> BuiltinValue
    val UnValueData: BuiltinRuntime =
        mkMeaning(
          DefaultUni.Data ->: DefaultUni.BuiltinValue,
          (_: Logger, args: Seq[CekValue]) =>
              val data = args(0).asData
              VCon(Constant.BuiltinValue(BuiltinValueOps.fromData(data)))
          ,
          // Plutus costs unValueData by the input Data's node count (DataNodeCount), not its full
          // memoryUsage (which also counts integer/bytestring leaf sizes).
          DataNodeCountCostingFun(builtinCostModel.unValueData, 0)
        )

    // Integer -> BuiltinValue -> BuiltinValue
    val ScaleValue: BuiltinRuntime =
        mkMeaning(
          Integer ->: DefaultUni.BuiltinValue ->: DefaultUni.BuiltinValue,
          (_: Logger, args: Seq[CekValue]) =>
              val scalar = args(0).asInteger
              val value = args(1) match {
                  case VCon(Constant.BuiltinValue(v)) => v
                  case _ => throw new KnownTypeUnliftingError(DefaultUni.BuiltinValue, args(1))
              }
              VCon(Constant.BuiltinValue(BuiltinValueOps.scaleValue(scalar, value)))
          ,
          builtinCostModel.scaleValue
        )

    // Batch 7 (CIP-168), as plutus 1.73 defines them

    /** The most indices `multiIndexArray` takes (Plutus `maximumIndexCount`) */
    private val MaximumIndexCount = 1024

    // [ forall a, array(a), list(integer) ] -> list(a)
    val MultiIndexArray: BuiltinRuntime =
        mkMeaning(
          All(
            "a",
            (DefaultUni.ProtoArray $ "a") ->: DefaultUni.List(
              Integer
            ) ->: (DefaultUni.ProtoList $ "a")
          ),
          (_: Logger, args: Seq[CekValue]) =>
              args(0) match
                  case VCon(Constant.Array(tpe, arr)) =>
                      val indices = integerList(args(1))
                      // as Plutus, index by index: the count first, then the bounds
                      val elements = indices.zipWithIndex.map { (idx, n) =>
                          if n >= MaximumIndexCount then
                              throw new BuiltinException(
                                s"multiIndexArray: too many indices (maximum is $MaximumIndexCount)"
                              )
                          if idx < 0 || idx >= arr.length then
                              throw new BuiltinException(
                                s"multiIndexArray: index $idx out of bounds for array of length ${arr.length}"
                              )
                          arr(idx.toInt)
                      }
                      VCon(Constant.List(tpe, elements))
                  case _ => throw new DeserializationError(DefaultFun.MultiIndexArray, args(0))
          ,
          builtinCostModel.multiIndexArray
        )

    // BuiltinValue -> list(bytestring)
    val Policies: BuiltinRuntime =
        mkMeaning(
          DefaultUni.BuiltinValue ->: DefaultUni.List(DefaultUni.ByteString),
          (_: Logger, args: Seq[CekValue]) =>
              val value = args(0) match {
                  case VCon(Constant.BuiltinValue(v)) => v
                  case _ => throw new KnownTypeUnliftingError(DefaultUni.BuiltinValue, args(0))
              }
              VCon(
                Constant.List(
                  DefaultUni.ByteString,
                  BuiltinValueOps.policies(value).map(Constant.ByteString(_))
                )
              )
          ,
          // Plutus costs it by `ValueOuterSize`
          ValueMeasureCostingFun(builtinCostModel.policies, 0, BuiltinValueOps.valueOuterSize)
        )

    // BuiltinValue -> Integer
    val AssetCount: BuiltinRuntime =
        mkMeaning(
          DefaultUni.BuiltinValue ->: Integer,
          (_: Logger, args: Seq[CekValue]) =>
              val value = args(0) match {
                  case VCon(Constant.BuiltinValue(v)) => v
                  case _ => throw new KnownTypeUnliftingError(DefaultUni.BuiltinValue, args(0))
              }
              VCon(asConstant(BuiltinValueOps.assetCount(value)))
          ,
          builtinCostModel.assetCount
        )

    /** The integers of an argument of type `list integer`. Plutus unlifts it by the type of the
      * list, so a list of another type fails, empty or not.
      */
    private def integerList(arg: CekValue): List[BigInt] = {
        arg match
            case VCon(Constant.List(DefaultUni.Integer, elements)) =>
                elements.map {
                    case Constant.Integer(i) => i
                    case _ => throw new KnownTypeUnliftingError(DefaultUni.List(Integer), arg)
                }
            case _ => throw new KnownTypeUnliftingError(DefaultUni.List(Integer), arg)
    }

    /** The policy ids of the first argument of `keepPolicies` and `dropPolicies`, of type
      * `list bytestring`. Plutus unlifts it by the type of the list, so a list of another type
      * fails, empty or not.
      */
    private def policyIds(arg: CekValue): List[ByteString] = {
        arg match
            case VCon(Constant.List(DefaultUni.ByteString, elements)) =>
                elements.map {
                    case Constant.ByteString(id) => id
                    case _ =>
                        throw new KnownTypeUnliftingError(
                          DefaultUni.List(DefaultUni.ByteString),
                          arg
                        )
                }
            case _ =>
                throw new KnownTypeUnliftingError(DefaultUni.List(DefaultUni.ByteString), arg)
    }

    /** The value argument of `keepPolicies` and `dropPolicies` */
    private def policyFilterValue(arg: CekValue): scalus.uplc.builtin.BuiltinValue =
        arg match
            case VCon(Constant.BuiltinValue(v)) => v
            case _ => throw new KnownTypeUnliftingError(DefaultUni.BuiltinValue, arg)

    // list(bytestring) -> BuiltinValue -> BuiltinValue
    val KeepPolicies: BuiltinRuntime =
        mkMeaning(
          DefaultUni.List(
            DefaultUni.ByteString
          ) ->: DefaultUni.BuiltinValue ->: DefaultUni.BuiltinValue,
          (_: Logger, args: Seq[CekValue]) =>
              val ids = policyIds(args(0))
              val value = policyFilterValue(args(1))
              VCon(Constant.BuiltinValue(BuiltinValueOps.keepPolicies(ids, value)))
          ,
          // Plutus costs the value by `ValueOuterDepth`
          ValueMeasureCostingFun(builtinCostModel.keepPolicies, 1, BuiltinValueOps.valueOuterDepth)
        )

    // list(bytestring) -> BuiltinValue -> BuiltinValue
    val DropPolicies: BuiltinRuntime =
        mkMeaning(
          DefaultUni.List(
            DefaultUni.ByteString
          ) ->: DefaultUni.BuiltinValue ->: DefaultUni.BuiltinValue,
          (_: Logger, args: Seq[CekValue]) =>
              val ids = policyIds(args(0))
              val value = policyFilterValue(args(1))
              VCon(Constant.BuiltinValue(BuiltinValueOps.dropPolicies(ids, value)))
          ,
          ValueMeasureCostingFun(builtinCostModel.dropPolicies, 1, BuiltinValueOps.valueOuterDepth)
        )

    private inline def mkGetBuiltinRuntime: DefaultFun => BuiltinRuntime = ${
        Macros.mkGetBuiltinRuntime('this)
    }

    def getBuiltinRuntime(fun: DefaultFun): BuiltinRuntime = mkGetBuiltinRuntime(fun)

    /** A map of all UPLC builtins to their forced versions.
      *
      * In UPLC, built-in functions can have polymorphic types, which means they can operate on
      * different types of data, like:
      *
      * `ifThenElse : forall a. Boolean -> a -> a -> a`
      *
      * During erasure, type abstractions are replaced with `delay` and type applications with
      * `force`. So on each use of a polymorphic builtin, we need to `force` all its type arguments.
      *
      * This map provides the forced versions of all builtins.
      */
    lazy val forcedBuiltins: collection.Map[DefaultFun, Term] = {
        def forceBuiltin(scheme: TypeScheme, term: Term): Term = scheme match
            case TypeScheme.All(_, t) => Term.Force(forceBuiltin(t, term))
            case _                    => term

        val hm = scala.collection.mutable.HashMap.empty[DefaultFun, Term]
        for bi <- DefaultFun.values do
            val rt = getBuiltinRuntime(bi)
            val forced = forceBuiltin(rt.typeScheme, Term.Builtin(bi))
            hm.put(bi, forced)
        hm
    }
