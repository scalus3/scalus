package scalus.uplc.builtin

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.onchain.plutus.prelude.{List as PList, Option as POption}
import scalus.compiler.sir.{AnnotationsDecl, SIR, SIRType}
import scalus.compiler.{compile, Compile, UplcRepr, UplcRepresentation}
import scalus.toUplc
import scalus.uplc.{Constant, Term}
import scalus.uplc.builtin.Data.*
import scalus.uplc.eval.PlutusVM

import scala.compiletime.testing.typeCheckErrors

/** A case class with a type parameter, with instances for every `A` that has one. */
case class TpBox[A](value: A, count: BigInt)

@Compile
object TpBox {
    given [A: ToData]: ToData[TpBox[A]] = ToData.derived
    given [A: FromData]: FromData[TpBox[A]] = FromData.derived
}

/** Two type parameters, one of them also inside a field type; instances from a `derives` clause. */
case class TpPair[A, B](first: A, second: B, more: PList[A]) derives FromData, ToData

@Compile
object TpPair

/** Instances for one application of a class with a type parameter. */
case class TpCell[A](value: A, tag: ByteString)

@Compile
object TpCellInstances {
    given ToData[TpCell[BigInt]] = ToData.derived
    given FromData[TpCell[BigInt]] = FromData.derived
}

/** A type parameter that no field uses. */
case class TpTagged[A](amount: BigInt)

// Not @Compile: its givens take no parameter, and the SIR type checker reports such a polymorphic
// definition as a forall move on Scala 3.9 and later but not on 3.3, while sir-types-flows.txt
// is one file for all versions. Only the off-chain encoding is tested here.
object TpTagged {
    given [A]: ToData[TpTagged[A]] = ToData.derived
    given [A]: FromData[TpTagged[A]] = FromData.derived
}

@UplcRepr(UplcRepresentation.ProductCaseOneElement)
case class TpWrapped[A](inner: A)

@Compile
object TpWrapped {
    given [A: ToData]: ToData[TpWrapped[A]] = ToData.derived
    given [A: FromData]: FromData[TpWrapped[A]] = FromData.derived
}

/** A class with a type parameter in the UplcConstr representation, whose data is a case class's. */
@UplcRepr(UplcRepresentation.UplcConstr)
case class TpConstrCell[A](value: A, count: BigInt)

@Compile
object TpConstrCell {
    given [A: ToData]: ToData[TpConstrCell[A]] = ToData.derived
    given [A: FromData]: FromData[TpConstrCell[A]] = FromData.derived
}

/** A trailing empty parameter list. */
case class TpEmptyTail(a: BigInt)()

object TpEmptyTail {
    given ToData[TpEmptyTail] = ToData.derived
    given FromData[TpEmptyTail] = FromData.derived
}

/** A recursive case class with a type parameter. */
case class TpTree[A](value: A, children: PList[TpTree[A]])

@Compile
object TpTree {
    given [A: ToData]: ToData[TpTree[A]] = ToData.derived
    given [A: FromData]: FromData[TpTree[A]] = FromData.derived
}

/** A sum type with a type parameter. */
enum TpMaybe[+A] {
    case TpJust(value: A)
    case TpNothing
}

@Compile
object TpMaybe {
    given [A: ToData]: ToData[TpMaybe[A]] = ToData.derived
    given [A: FromData]: FromData[TpMaybe[A]] = FromData.derived
}

/** Cases that take different type parameters of the sum type; instances from a `derives` clause. */
enum TpEither[+A, +B] derives FromData, ToData {
    case TpLeft(left: A)
    case TpRight(right: B, count: BigInt)
}

@Compile
object TpEither

/** A sealed trait of case classes with a type parameter. */
sealed trait TpShape[A]
case class TpCircle[A](radius: A) extends TpShape[A]
case class TpRect[A](width: A, height: A) extends TpShape[A]

@Compile
object TpShape {
    given [A: ToData]: ToData[TpShape[A]] = ToData.derived
}

/** A case whose type parameter `B` its parent type does not give. */
sealed trait TpOpen[A]
case class TpOpenCase[A, B](a: A, b: B) extends TpOpen[A]

/** `ToData.derived` and `FromData.derived` for case classes and sum types with type parameters
  * (issue #551).
  *
  * The field of type `A` is encoded with the instance for the type argument, so the derived
  * encoding is the default data representation of the applied type: on-chain, the V3 lowering
  * replaces each use of an instance with that representation, and both have to agree.
  */
class TypeParamDataDerivationTest extends AnyFunSuite {

    private def constr(tag: Int, fields: Data*): Data =
        Data.Constr(BigInt(tag), PList.from(fields.toList))

    private val bs = ByteString.fromHex("cafe")

    test("a field of the type parameter is encoded with the instance of the type argument") {
        assert(TpBox(BigInt(5), BigInt(7)).toData == constr(0, Data.I(5), Data.I(7)))
        assert(TpBox(bs, BigInt(7)).toData == constr(0, Data.B(bs), Data.I(7)))
        assert(
          TpBox(TpBox(true, BigInt(1)), BigInt(2)).toData ==
              constr(0, constr(0, constr(1), Data.I(1)), Data.I(2))
        )
        assert(
          TpBox(POption.Some(BigInt(3)), BigInt(4)).toData ==
              constr(0, constr(0, Data.I(3)), Data.I(4))
        )
    }

    test("a case class with a type parameter round-trips through Data") {
        val box = TpBox(BigInt(5), BigInt(7))
        assert(fromData[TpBox[BigInt]](box.toData) == box)
        val bytesBox = TpBox(bs, BigInt(-1))
        assert(fromData[TpBox[ByteString]](bytesBox.toData) == bytesBox)
        val nested = TpBox(TpBox(PList(BigInt(1), BigInt(2)), BigInt(3)), BigInt(4))
        assert(fromData[TpBox[TpBox[PList[BigInt]]]](nested.toData) == nested)
    }

    test("derives clause on a case class with two type parameters") {
        val pair = TpPair(BigInt(1), bs, PList(BigInt(2), BigInt(3)))
        val d = pair.toData
        assert(d == constr(0, Data.I(1), Data.B(bs), Data.List(PList(Data.I(2), Data.I(3)))))
        assert(fromData[TpPair[BigInt, ByteString]](d) == pair)
    }

    test("instances for one application of a class with a type parameter") {
        import TpCellInstances.given
        val cell = TpCell(BigInt(9), bs)
        assert(cell.toData == constr(0, Data.I(9), Data.B(bs)))
        assert(fromData[TpCell[BigInt]](cell.toData) == cell)
    }

    test("a type parameter that no field uses") {
        val tagged = TpTagged[ByteString](BigInt(11))
        assert(tagged.toData == constr(0, Data.I(11)))
        assert(fromData[TpTagged[ByteString]](tagged.toData) == tagged)
    }

    test("ProductCaseOneElement with a type parameter is the data of its field") {
        assert(TpWrapped(bs).toData == Data.B(bs))
        assert(fromData[TpWrapped[ByteString]](Data.B(bs)) == TpWrapped(bs))
    }

    test("UplcConstr with a type parameter has the data of a case class") {
        val cell = TpConstrCell(bs, BigInt(2))
        assert(cell.toData == constr(0, Data.B(bs), Data.I(2)))
        assert(fromData[TpConstrCell[ByteString]](cell.toData) == cell)
    }

    test("a trailing empty parameter list") {
        val tail = TpEmptyTail(BigInt(4))()
        assert(tail.toData == constr(0, Data.I(4)))
        assert(fromData[TpEmptyTail](tail.toData) == tail)
    }

    test("a recursive case class with a type parameter") {
        val tree = TpTree(BigInt(1), PList(TpTree(BigInt(2), PList.Nil)))
        assert(
          tree.toData == constr(
            0,
            Data.I(1),
            Data.List(PList(constr(0, Data.I(2), Data.List(PList.Nil))))
          )
        )
        assert(fromData[TpTree[BigInt]](tree.toData) == tree)
    }

    test("a sum type with a type parameter") {
        val just: TpMaybe[BigInt] = TpMaybe.TpJust(BigInt(5))
        val nothing: TpMaybe[BigInt] = TpMaybe.TpNothing
        assert(just.toData == constr(0, Data.I(5)))
        assert(nothing.toData == constr(1))
        assert(fromData[TpMaybe[BigInt]](just.toData) == just)
        assert(fromData[TpMaybe[BigInt]](nothing.toData) == nothing)
        val nested: TpMaybe[TpBox[ByteString]] = TpMaybe.TpJust(TpBox(bs, BigInt(1)))
        assert(nested.toData == constr(0, constr(0, Data.B(bs), Data.I(1))))
        assert(fromData[TpMaybe[TpBox[ByteString]]](nested.toData) == nested)
    }

    test("derives clause on a sum type whose cases take different type parameters") {
        val left: TpEither[ByteString, BigInt] = TpEither.TpLeft(bs)
        val right: TpEither[ByteString, BigInt] = TpEither.TpRight(BigInt(1), BigInt(2))
        assert(left.toData == constr(0, Data.B(bs)))
        assert(right.toData == constr(1, Data.I(1), Data.I(2)))
        assert(fromData[TpEither[ByteString, BigInt]](left.toData) == left)
        assert(fromData[TpEither[ByteString, BigInt]](right.toData) == right)
    }

    test("a sealed trait of case classes with a type parameter") {
        assert((TpCircle(BigInt(3)): TpShape[BigInt]).toData == constr(0, Data.I(3)))
        assert((TpRect(bs, bs): TpShape[ByteString]).toData == constr(1, Data.B(bs), Data.B(bs)))
    }

    test("a case whose type parameter the sum type does not give is reported") {
        val errors = typeCheckErrors("given [A: ToData]: ToData[TpOpen[A]] = ToData.derived")
        assert(
          errors.exists(
            _.message.contains("the type parameter B of scalus.uplc.builtin.TpOpenCase")
          ),
          errors.map(_.message)
        )
    }

    // With the V3 backend, the default, the plugin and linker replace each use of a ToData or
    // FromData instance on-chain with the default data representation of the type, so these
    // programs check that the representation of the applied type agrees with the derived
    // instances that run off-chain.
    private def run(sirFun: SIR, arg: Data): Term = {
        given PlutusVM = PlutusVM.makePlutusV3VM()
        val applied = sirFun $ SIR.Const(Constant.Data(arg), SIRType.Data.tp, AnnotationsDecl.empty)
        applied.toUplc(generateErrorTraces = true).evaluate
    }

    private def dataTerm(d: Data): Term = Term.Const(Constant.Data(d))

    private def integerTerm(i: Int): Term = Term.Const(Constant.Integer(i))

    test("on-chain, a box read from Data and written back agrees with the derived instances") {
        val bumpBox = compile { (d: Data) =>
            val box = d.to[TpBox[BigInt]]
            TpBox(box.value + 1, box.count + 1).toData
        }
        val box = TpBox(BigInt(5), BigInt(7))
        assert(run(bumpBox, box.toData) == dataTerm(TpBox(BigInt(6), BigInt(8)).toData))
    }

    test("on-chain, two type parameters and a list of one of them") {
        val bumpPair = compile { (d: Data) =>
            val pair = d.to[TpPair[BigInt, ByteString]]
            TpPair(pair.first + 1, pair.second, PList.Cons(pair.first, pair.more)).toData
        }
        val pair = TpPair(BigInt(1), bs, PList(BigInt(2)))
        val expected = TpPair(BigInt(2), bs, PList(BigInt(1), BigInt(2)))
        assert(run(bumpPair, pair.toData) == dataTerm(expected.toData))
    }

    test("on-chain, a type argument that is itself a case class or a sum type") {
        val nestedCount = compile { (d: Data) =>
            val box = d.to[TpBox[TpBox[ByteString]]]
            box.value.count + box.count
        }
        assert(run(nestedCount, TpBox(TpBox(bs, BigInt(3)), BigInt(4)).toData) == integerTerm(7))

        val optionValue = compile { (d: Data) =>
            val box = d.to[TpBox[POption[BigInt]]]
            box.value.getOrElse(BigInt(0)) + box.count
        }
        assert(run(optionValue, TpBox(POption.Some(BigInt(3)), BigInt(4)).toData) == integerTerm(7))
        assert(
          run(optionValue, TpBox(POption.None: POption[BigInt], BigInt(4)).toData) == integerTerm(4)
        )
    }

    test("on-chain, ProductCaseOneElement with a type parameter") {
        val build = compile { (d: Data) => TpWrapped(d.to[BigInt] + 1).toData }
        assert(run(build, Data.I(1)) == dataTerm(TpWrapped(BigInt(2)).toData))

        val read = compile { (d: Data) => d.to[TpWrapped[BigInt]].inner + 1 }
        assert(run(read, TpWrapped(BigInt(4)).toData) == integerTerm(5))

        val inBox = compile { (d: Data) =>
            val box = d.to[TpBox[TpWrapped[ByteString]]]
            TpBox(TpWrapped(box.value.inner), box.count + 1).toData
        }
        val box = TpBox(TpWrapped(bs), BigInt(1))
        assert(run(inBox, box.toData) == dataTerm(TpBox(TpWrapped(bs), BigInt(2)).toData))
    }

    test("on-chain, UplcConstr with a type parameter") {
        val build = compile { (d: Data) =>
            val x = d.to[BigInt]
            TpConstrCell(x + 1, x).toData
        }
        assert(run(build, Data.I(3)) == dataTerm(TpConstrCell(BigInt(4), BigInt(3)).toData))

        val bump = compile { (d: Data) =>
            val cell = d.to[TpConstrCell[BigInt]]
            TpConstrCell(cell.value + 1, cell.count).toData
        }
        val cell = TpConstrCell(BigInt(1), BigInt(2))
        assert(run(bump, cell.toData) == dataTerm(TpConstrCell(BigInt(2), BigInt(2)).toData))
    }

    test("on-chain, a sum type with a type parameter") {
        val justOrZero = compile { (d: Data) =>
            d.to[TpMaybe[BigInt]] match
                case TpMaybe.TpJust(v) => v
                case TpMaybe.TpNothing => BigInt(0)
        }
        val just: TpMaybe[BigInt] = TpMaybe.TpJust(BigInt(5))
        val nothing: TpMaybe[BigInt] = TpMaybe.TpNothing
        assert(run(justOrZero, just.toData) == integerTerm(5))
        assert(run(justOrZero, nothing.toData) == integerTerm(0))

        val swap = compile { (d: Data) =>
            val swapped: TpEither[BigInt, ByteString] = d.to[TpEither[ByteString, BigInt]] match
                case TpEither.TpLeft(l)         => TpEither.TpRight(l, BigInt(0))
                case TpEither.TpRight(r, count) => TpEither.TpLeft(r + count)
            swapped.toData
        }
        val left: TpEither[ByteString, BigInt] = TpEither.TpLeft(bs)
        val right: TpEither[ByteString, BigInt] = TpEither.TpRight(BigInt(1), BigInt(2))
        val leftSwapped: TpEither[BigInt, ByteString] = TpEither.TpRight(bs, BigInt(0))
        val rightSwapped: TpEither[BigInt, ByteString] = TpEither.TpLeft(BigInt(3))
        assert(run(swap, left.toData) == dataTerm(leftSwapped.toData))
        assert(run(swap, right.toData) == dataTerm(rightSwapped.toData))
    }
}
