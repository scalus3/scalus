package scalus.compiler.sir

import scalus.compiler.sir.SIRType.TypeVar
import scalus.uplc.{DefaultUni, TypeScheme as UplcTypeScheme}

import java.util
import scala.annotation.tailrec

sealed trait SIRType {

    def show: String

    def showDebug: String

    infix def ~=~(that: SIRType): Boolean =
        SIRUnify.topLevelUnifyType(this, that, SIRUnify.Env.empty).isSuccess

    infix def ->:(that: SIRType): SIRType.Fun =
        SIRType.Fun(that, this)

    inline def =>>:(that: SIRType): SIRType.TypeLambda =
        this match
            case x: SIRType.TypeVar => SIRType.TypeLambda(scala.List(x), that)
            case other =>
                throw new IllegalArgumentException(
                  s"Expected type variable at the left of =>>:, got $other"
                )

}

sealed trait SIRVarStorage

object SIRVarStorage {
    case object Data extends SIRVarStorage
    case object ScottEncoding extends SIRVarStorage
    case object Cases extends SIRVarStorage

    val DEFAULT = ScottEncoding
}

object SIRType {

    sealed trait Primitive extends SIRType {
        def uplcType: DefaultUni
        override def showDebug: String = show
    }

    case object ByteString extends Primitive {
        override def uplcType: DefaultUni = DefaultUni.ByteString
        override def show: String = "ByteString"
    }
    given ByteString.type = ByteString

    case object Integer extends Primitive {
        override def uplcType: DefaultUni = DefaultUni.Integer
        override def show: String = "Int"
    }
    given Integer.type = Integer

    case object String extends Primitive {
        override def uplcType: DefaultUni = DefaultUni.String
        override def show: String = "String"
    }
    given String.type = String

    case object Boolean extends Primitive {
        override def uplcType: DefaultUni = DefaultUni.Bool
        override def show: String = "Boolean"
    }
    given Boolean.type = Boolean
    case object Unit extends Primitive {
        override def uplcType: DefaultUni = DefaultUni.Unit
        override def show: String = "Unit"
    }

    // sealed trait MappedBuiltin[T] extends Lifted[T] with ULPCMapped

    object Data {
        val name = "scalus.uplc.builtin.Data"

        object Constr {
            val name = "scalus.uplc.builtin.Data$.Constr"

            def buildConstrDecl(dataType: SIRType): ConstrDecl = {
                ConstrDecl(
                  name,
                  scala.List(
                    TypeBinding("constr", Integer),
                    TypeBinding("args", SIRType.List(dataType))
                  ),
                  scala.Nil,
                  scala.Nil,
                  AnnotationsDecl.empty
                )
            }
        }

        object Map {
            val name = "scalus.uplc.builtin.Data$.Map"

            def buildConstrDecl(dataType: SIRType): ConstrDecl = {
                ConstrDecl(
                  name,
                  scala.List(
                    TypeBinding("values", SIRType.List(BuiltinPair(dataType, dataType)))
                  ),
                  scala.Nil,
                  scala.Nil,
                  AnnotationsDecl.empty
                )
            }
        }

        object List {
            val name = "scalus.uplc.builtin.Data$.List"

            def buildConstrDecl(dataType: SIRType): ConstrDecl = {
                ConstrDecl(
                  name,
                  scala.List(TypeBinding("values", SIRType.List(dataType))),
                  scala.Nil,
                  scala.Nil,
                  AnnotationsDecl.empty
                )
            }
        }

        object I {
            val name = "scalus.uplc.builtin.Data$.I"

            val constrDecl: ConstrDecl = {
                ConstrDecl(
                  name,
                  scala.List(TypeBinding("value", Integer)),
                  scala.Nil,
                  scala.Nil,
                  AnnotationsDecl.empty
                )
            }
        }

        object B {
            val name = "scalus.uplc.builtin.Data$.B"

            val constrDecl: ConstrDecl = {
                ConstrDecl(
                  name,
                  scala.List(TypeBinding("value", ByteString)),
                  scala.Nil,
                  scala.Nil,
                  AnnotationsDecl.empty
                )
            }
        }

        lazy val dataDecl: DataDecl = {
            val proxy = new TypeProxy(null)
            val retval = DataDecl(
              name,
              scala.List(
                Constr.buildConstrDecl(proxy),
                Map.buildConstrDecl(proxy),
                List.buildConstrDecl(proxy),
                I.constrDecl,
                B.constrDecl
              ),
              scala.Nil,
              AnnotationsDecl.empty
            )
            proxy.ref = SumCaseClass(retval, scala.Nil)
            retval
        }

        def apply(): SumCaseClass = SumCaseClass(dataDecl, scala.Nil)

        lazy val tp: SIRType = dataDecl.tp

        def unapply(tp: SIRType): Boolean = {
            tp match
                case SumCaseClass(decl, scala.Nil) if decl.name == name => true
                case CaseClass(constrDecl, _, _)
                    if constrDecl.name == Constr.name ||
                        constrDecl.name == Map.name ||
                        constrDecl.name == List.name ||
                        constrDecl.name == I.name ||
                        constrDecl.name == B.name =>
                    true
                case _ => false
        }
    }

    case object BLS12_381_G1_Element extends Primitive {
        override def uplcType: DefaultUni = DefaultUni.BLS12_381_G1_Element
        override def show: String = "BLS12_381_G1_Element"
    }

    case object BLS12_381_G2_Element extends Primitive {

        override def uplcType: DefaultUni = DefaultUni.BLS12_381_G2_Element
        override def show: String = "BLS12_381_G2_Element"
    }

    case object BLS12_381_MlResult extends Primitive {

        override def uplcType: DefaultUni = DefaultUni.BLS12_381_MlResult
        override def show: String = "BLS12_381_MlResult"
    }

    case object BuiltinValue extends Primitive {

        override def uplcType: DefaultUni = DefaultUni.BuiltinValue
        override def show: String = "BuiltinValue"
    }

    /** True for the name of a `scala.TupleN` class. */
    private def isTupleClassName(name: String): Boolean = {
        val prefix = "scala.Tuple"
        name.length > prefix.length && name.startsWith(prefix) &&
        name.drop(prefix.length).forall(_.isDigit)
    }

    case class CaseClass(
        constrDecl: ConstrDecl,
        typeArgs: scala.List[SIRType],
        parent: Option[SIRType]
    ) extends SIRType {

        // A tuple is a product type on its own, not a case of a sum type. The plugin keeps tuples
        // out of the parent detection (`SIRTyper.isTupleClass`), and `Tuple2.unapply` matches only
        // a tuple without a parent.
        parent match
            case Some(parentType) if isTupleClassName(constrDecl.name) =>
                throw new IllegalArgumentException(
                  s"The tuple type ${constrDecl.name} cannot have a parent type, got ${parentType.show}"
                )
            case _ =>

        override def show: String =
            if typeArgs.isEmpty then constrDecl.name
            else s"${constrDecl.name}[${typeArgs.map(_.show).mkString(", ")}]"

        override def showDebug: String =
            if typeArgs.isEmpty then constrDecl.name
            else s"${constrDecl.name}[${typeArgs.map(_.showDebug).mkString(", ")}]"

    }

    case class SumCaseClass(decl: DataDecl, typeArgs: scala.List[SIRType]) extends SIRType {

        override def show: String =
            if typeArgs.isEmpty then decl.name
            else s"${decl.name}[${typeArgs.map(_.show).mkString(", ")}]"

        override def showDebug: String =
            if typeArgs.isEmpty then decl.name
            else s"${decl.name}[${typeArgs.map(_.showDebug).mkString(", ")}]"

    }

    case class Fun(in: SIRType, out: SIRType) extends SIRType {

        override def show: String = {
            in match
                // Without parentheses `([A] =>> A) -> Int` prints as `[A] =>> (A -> Int)`, and
                // `(@[a] Int) -> Int` prints as `@[a] (Int -> Int)`.
                case _: Fun | _: SIRType.TypeLambda | _: SIRType.Annotated =>
                    s"(${in.show}) -> ${out.show}"
                case _ => s"${in.show} -> ${out.show}"
        }

        override def showDebug: String = {
            in match
                case _: Fun | _: SIRType.TypeLambda =>
                    s"(${in.showDebug}) -> ${out.showDebug}"
                case _ => s"${in.showDebug} -> ${out.showDebug}"
        }

    }

    /** Kind of a type variable, controlling its representation during lowering.
      */
    enum TypeVarKind {

        /** Unknown representation. The inliner substitutes the caller's concrete repr at the
          * inlining site. Used by public-facing intrinsic dispatcher signatures
          * (`IntrinsicsUplcConstrList`, `IntrinsicsNativeList`, etc.) and by builtin UPLC functions
          * (e.g., headList, chooseList).
          */
        case Transparent

        /** Value travels in the concrete type's default representation; no wrapping is ever
          * applied. The repr is looked up via `lctx.typeUnifyEnv.filledTypes` at every
          * representation-picking site. Used by internal implementation modules
          * (`UplcConstrListOperations`, `NativeListOperations`, etc.) whose bodies are polymorphic
          * but never Data-wrap their type-param values.
          */
        case Unwrapped

        /** Type variable with a fixed representation determined by the lowering context. The
          * representation is chosen based on the concrete type when known, or defaults to Data when
          * the type is abstract.
          */
        case Fixed
    }

    object TypeVarKind {

        /** Convert from legacy isBuiltin flag */
        def fromIsBuiltin(isBuiltin: Boolean): TypeVarKind =
            if isBuiltin then Transparent else Fixed
    }

    /** Type variable have two forms: when id is not set, that means that for each instantiation of
      * type-lambda, a new set of type-variables with fresh id-s are created. when id is set, that
      * means that computations are situated in the process of instantiation of some type-lambda.
      *
      * Equality (`equals`/`hashCode`) deliberately ignores `kind` — substitution and unification
      * key on identity `(name, optId)`, while `kind` is semantic metadata about the representation
      * policy. A Transparent and an Unwrapped TypeVar with the same `(name, optId)` are the SAME
      * variable from substitution's point of view, differing only in how lowering picks its runtime
      * representation.
      *
      * Not a `case class` because the auto-generated equals/hashCode include every field; custom
      * apply/unapply/copy are provided for source-level compatibility.
      *
      * @param name
      * @param optId
      * @param kind
      *   controls representation during lowering. See [[TypeVarKind]].
      */
    class TypeVar(val name: String, val optId: Option[Long], val kind: TypeVarKind)
        extends SIRType {

        override def show: String = name

        override def showDebug: String = s"${name}#${optId.getOrElse(0L)}"

        def :=>>(body: SIRType): TypeLambda = TypeLambda(scala.List(this), body)

        /** Backward-compatible check: true only for Transparent ("unknown — will be substituted at
          * inline time"). Unwrapped, like Fixed, is a CONCRETE target form (concrete type's default
          * repr); it requires conversion at boundaries, not passthrough relabeling.
          */
        inline def isBuiltin: Boolean = kind == TypeVarKind.Transparent

        def copy(
            name: String = this.name,
            optId: Option[Long] = this.optId,
            kind: TypeVarKind = this.kind
        ): TypeVar = new TypeVar(name, optId, kind)

        override def equals(other: Any): Boolean = other match
            case that: TypeVar => this.name == that.name && this.optId == that.optId
            case _             => false

        override def hashCode(): Int = name.## * 31 + optId.##

        override def toString: String = s"TypeVar($name,$optId,$kind)"
    }

    object TypeVar {
        def apply(
            name: String,
            optId: Option[Long] = None,
            kind: TypeVarKind = TypeVarKind.Fixed
        ): TypeVar = new TypeVar(name, optId, kind)

        /** Destructures to `(name, optId, kind)` for pattern matching. */
        def unapply(tv: TypeVar): (String, Option[Long], TypeVarKind) =
            (tv.name, tv.optId, tv.kind)
    }

    trait TypeVarGenerationContext {

        def contains(tv: TypeVar): Boolean

        def freshCopy(tv: TypeVar): TypeVar

    }

    /** Type lambda (always curried).
      */
    case class TypeLambda(params: scala.List[TypeVar], body: SIRType) extends SIRType {

        override def show: String = s" [${params.map(_.show).mkString(",")}] =>> ${body.show}"

        override def showDebug: String =
            s" [${params.map(_.showDebug).mkString(",")}] =>> ${body.showDebug}"

    }

    object TypeLambda {
        def apply(param: String, body: TypeVar => SIRType, kind: TypeVarKind): TypeLambda = {
            val tv = TypeVar(param, None, kind)
            TypeLambda(scala.List(tv), body(tv))
        }

        def apply(param: String, body: TypeVar => SIRType, isBuiltin: Boolean): TypeLambda =
            apply(param, body, TypeVarKind.fromIsBuiltin(isBuiltin))
    }

    object TypeLambda2 {
        def apply(
            param1: String,
            param2: String,
            body: (TypeVar, TypeVar) => SIRType,
            kind: TypeVarKind
        ): TypeLambda = {
            val tv1 = TypeVar(param1, None, kind)
            val tv2 = TypeVar(param2, None, kind)
            TypeLambda(scala.List(tv1, tv2), body(tv1, tv2))
        }

        def apply(
            param1: String,
            param2: String,
            body: (TypeVar, TypeVar) => SIRType,
            isBuiltin: Boolean
        ): TypeLambda =
            apply(param1, param2, body, TypeVarKind.fromIsBuiltin(isBuiltin))
    }

    case object FreeUnificator extends SIRType {
        override def show: String = "*"
        override def showDebug: String = show
    }

    class TypeProxy(
        private var _ref: SIRType | Null,
        private var _freezed: Boolean = false,
        private var callbacks: scala.List[TypeProxy => Unit] = Nil
    ) extends SIRType {

        val createEx = new RuntimeException("type-proxy-created")

        override def hashCode(): Int = {
            if ref == null then 0
            else
                // do not call ref.hashCode because it will be recursively called
                //  TODO: actually this breaks case-class contract
                //    (equal recursive base-classes become unequal)
                //    (maybe pass some hashcode to the constructor)
                java.lang.System.identityHashCode(ref)

        }

        override def show: String = {
            if ref eq null then "Proxy(unresolved)"
            else "Proxy"
        }

        override def showDebug: String = {
            val internal =
                if ref eq null then "null" else java.lang.System.identityHashCode(ref).toString
            s"Proxy($internal)"
        }

        def ref: SIRType | Null = _ref

        def ref_=(value: SIRType | Null): Unit = {
            value match
                case tp: TypeProxy =>
                    throw new IllegalArgumentException(
                      s"TypeProxy cannot be assigned to TypeProxy: $tp, tp.ref=${tp.ref}"
                    )
                case _ =>
            if _ref != null && _freezed then
                throw new IllegalStateException(
                  s"TypeProxy is freezed, cannot change ref from ${_ref} to $value",
                  createEx
                )
            _ref = value
            callbacks.foreach(f => f(this))
        }

        def freeze: Unit = {
            _freezed = true
        }

        def setCallback(f: TypeProxy => Unit): Unit = {
            callbacks = f :: callbacks
        }

    }

    object TypeProxy {

        def apply(ref: SIRType | Null): TypeProxy = {
            ref match
                case TypeProxy(ref1) =>
                    throw new IllegalArgumentException(
                      s"TypeProxy cannot be created from another TypeProxy: $ref1"
                    )
                case _: Primitive =>
                    throw new IllegalArgumentException(
                      s"TypeProxy cannot be created from Primitive: $ref"
                    )
                case _ =>
            val proxy = new TypeProxy(ref)
            ref match {
                case tp: TypeProxy =>
                    proxy.ref = tp.ref
                case _ =>
            }
            proxy
        }

        def unapply(tp: SIRType): Option[SIRType | Null] = tp match {
            case tp: TypeProxy => Some(tp.ref)
            case _             => None
        }

    }

    /** Represents a package or companion object of a case class. Note, that case objects going to
      * case-class.
      * @param name
      */
    case class TypeNonCaseModule(name: String) extends SIRType {
        override def show: String = s"PackageOrEnclosingObject($name)"
        override def showDebug: String = show
    }

    case object TypeNothing extends SIRType {
        override def show: String = "Nothing"
        override def showDebug: String = show
    }

    /** Type wrapper carrying annotations (e.g., @UplcRepr on function parameters). Transparent in
      * most contexts — unwrap like TypeProxy. The annotation is meaningful when computing
      * representations.
      */
    case class Annotated(tp: SIRType, annotations: AnnotationsDecl) extends SIRType {
        override def show: String = s"@[${annotations.data.keys.mkString(",")}] ${tp.show}"
        override def showDebug: String = s"Annotated(${tp.showDebug}, ${annotations.data})"
    }

    object List {

        lazy val dataDecl: DataDecl = {
            val proxy = new TypeProxy(null)
            val aInCons = TypeVar("A", Some(1), TypeVarKind.Fixed)
            val retval = DataDecl(
              "scalus.cardano.onchain.plutus.prelude.List",
              scala.List(NilConstr, Cons.buildConstr(aInCons, proxy)),
              scala.List(TypeVar("A", Some(2), TypeVarKind.Fixed)),
              AnnotationsDecl.empty
            )
            proxy.ref = SumCaseClass(
              retval,
              scala.List(TypeVar("A", Some(1), TypeVarKind.Fixed))
            )
            if !checkAllProxiesFilled(retval.tp) then
                throw new IllegalStateException(s"List dataDecl has unfilled proxies: ${retval.tp}")
            retval
        }

        def apply(a: SIRType): SumCaseClass =
            SumCaseClass(dataDecl, scala.List(a))

        def unapply(l: SIRType): Option[SIRType] = l match {
            case SumCaseClass(dataDecl, scala.List(a)) =>
                if dataDecl.name == "scalus.cardano.onchain.plutus.prelude.List" then Some(a)
                else None
            case this.Cons(a) => Some(a)
            case this.Nil     => Some(Unit)
            case _            => None
        }

        object Cons {

            val name = "scalus.cardano.onchain.plutus.prelude.List$.Cons"

            def buildConstr(a: TypeVar, listSum: SIRType): ConstrDecl = {
                ConstrDecl(
                  name,
                  scala.List(TypeBinding("head", a), TypeBinding("tail", listSum)),
                  scala.List(a),
                  scala.List(a),
                  AnnotationsDecl.empty
                )
            }

            // TODO:  remove duplication via cache
            lazy val constr = {
                dataDecl.constructors
                    .find(_.name == "scalus.cardano.onchain.plutus.prelude.List$.Cons")
                    .getOrElse(
                      throw new IllegalStateException("Cons constructor not found in List.dataDecl")
                    )
            }

            def apply(a: SIRType) =
                CaseClass(constr, scala.List(a), Some(List.apply(a)))

            def unapply(x: SIRType): Option[SIRType] = x match {
                case CaseClass(constr, scala.List(a), _) =>
                    if constr.name == "scalus.cardano.onchain.plutus.prelude.List$.Cons" then
                        Some(a)
                    else None
                case _ => None
            }

        }

        // val NilConstr = ConstrDecl("Nil", SIRVarStorage.DEFAULT, scala.Nil, scala.Nil, scala.Nil)
        val NilConstr =
            ConstrDecl(
              "scalus.cardano.onchain.plutus.prelude.List$.Nil",
              scala.Nil,
              scala.Nil,
              scala.List(SIRType.TypeNothing),
              AnnotationsDecl.empty
            )

        val Nil = CaseClass(NilConstr, scala.Nil, Some(List.apply(SIRType.TypeNothing)))

    }

    object PairList {
        val DataDeclName = "scalus.cardano.onchain.plutus.prelude.PairList"
        val PairNilName = "scalus.cardano.onchain.plutus.prelude.PairList$.PairNil"
        val PairConsName = "scalus.cardano.onchain.plutus.prelude.PairList$.PairCons"

        /** Names of PairList conversion functions that are always noops in UPLC. Used by the linker
          * (to skip linking) and both lowering backends (to emit noop).
          */
        val ConversionNames: Set[String] = Set(
          "scalus.cardano.onchain.plutus.prelude.PairList$.toList",
          "scalus.cardano.onchain.plutus.prelude.PairList$.toPairList",
          "scalus.cardano.onchain.plutus.prelude.PairList$.unsafeToSortedMap",
          "scalus.cardano.onchain.plutus.prelude.PairList$.unsafeToAssocMap"
        )

        val ToMapNames: Set[String] = Set(
          "scalus.cardano.onchain.plutus.prelude.PairList$.unsafeToSortedMap",
          "scalus.cardano.onchain.plutus.prelude.PairList$.unsafeToAssocMap"
        )
    }

    object BuiltinPair {

        val name = "scalus.uplc.builtin.BuiltinPair"

        val constrDecl = {
            val A = TypeVar("A", None, TypeVarKind.Transparent)
            val B = TypeVar("B", None, TypeVarKind.Transparent)
            ConstrDecl(
              name,
              scala.List(TypeBinding("fst", A), TypeBinding("snd", B)),
              scala.List(A, B),
              scala.Nil,
              AnnotationsDecl.empty
            )
        }

        def apply(a: SIRType, b: SIRType): SIRType =
            CaseClass(constrDecl, scala.List(a, b), None)

        def unapply(x: SIRType): Option[(SIRType, SIRType)] = x match {
            case CaseClass(`constrDecl`, scala.List(a, b), None) => Some((a, b))
            case _                                               => None
        }

    }

    object Tuple2 {

        val name = "scala.Tuple2"

        val constrDecl = {
            val tuple2Hash = name.hashCode
            val A = TypeVar("A", Some(tuple2Hash), TypeVarKind.Transparent)
            val B = TypeVar("B", Some(tuple2Hash + 1), TypeVarKind.Transparent)
            ConstrDecl(
              name,
              scala.List(TypeBinding("_1", A), TypeBinding("_2", B)),
              scala.List(A, B),
              scala.Nil,
              AnnotationsDecl.empty
            )
        }

        def apply(a: SIRType, b: SIRType): SIRType =
            CaseClass(constrDecl, scala.List(a, b), None)

        def unapply(x: SIRType): Option[(SIRType, SIRType)] = x match {
            case CaseClass(`constrDecl`, scala.List(a, b), None) => Some((a, b))
            case _                                               => None
        }

    }

    object Varargs {
        val name = "scalus.cardano.onchain.plutus.prelude.Varargs"

        private val uplcReprAnnotation = AnnotationsDecl(
          SIRPosition.empty,
          data = Map(
            "uplcRepr" -> SIR.Const(
              scalus.uplc.Constant.String("ProductCaseOneElement"),
              SIRType.String,
              AnnotationsDecl.emptyModule
            )
          )
        )

        val constrDecl = {
            val hash = name.hashCode
            val a = TypeVar("A", Some(hash), TypeVarKind.Transparent)
            ConstrDecl(
              name,
              scala.List(TypeBinding("list", SIRType.List(a))),
              scala.List(a),
              scala.Nil,
              uplcReprAnnotation
            )
        }

        val dataDecl = {
            DataDecl(name, scala.List(constrDecl), scala.Nil, uplcReprAnnotation)
        }

        def apply(a: SIRType): SIRType =
            CaseClass(constrDecl, scala.List(a), None)

        def unapply(x: SIRType): Option[SIRType] = {
            x match
                case CaseClass(constrDecl, scala.List(a), scala.None) if constrDecl.name == name =>
                    Some(a)
                case _ => scala.None
        }

    }

    object BuiltinArray {
        val name = "scalus.uplc.builtin.BuiltinArray"

        val constrDecl = {
            val A = TypeVar("A", None, TypeVarKind.Transparent)
            ConstrDecl(
              name,
              scala.List(TypeBinding("A", A)),
              scala.List(A),
              scala.Nil,
              AnnotationsDecl.empty
            )
        }

        def apply(a: SIRType): SIRType =
            CaseClass(constrDecl, scala.List(a), None)

        def unapply(x: SIRType): Option[SIRType] = x match {
            case CaseClass(`constrDecl`, scala.List(a), None) => Some(a)
            case _                                            => None
        }

    }

    object BuiltinList {
        val name = "scalus.uplc.builtin.BuiltinList"

        object Nil {
            val name = "scalus.uplc.builtin.BuiltinList$.Nil"
            lazy val constrDecl: ConstrDecl = {
                ConstrDecl(
                  name,
                  scala.Nil,
                  scala.Nil,
                  scala.List(SIRType.TypeNothing),
                  AnnotationsDecl.empty
                )
            }
            def tp = BuiltinList.dataDecl.constrType(name)
            def apply(): SIRType = tp
        }

        object Cons {
            val name = "scalus.uplc.builtin.BuiltinList$.Cons"

            def buildConstrDecl(tv: TypeVar, listType: SIRType) = {
                ConstrDecl(
                  name,
                  scala.List(TypeBinding("h", tv), TypeBinding("tl", listType)),
                  scala.List(tv),
                  scala.List(tv),
                  AnnotationsDecl.empty
                )
            }

        }

        lazy val dataDecl: DataDecl = {
            val consProxy = new TypeProxy(null)
            val a = TypeVar("A", Some(2), TypeVarKind.Fixed)
            val consA: SIRType.TypeVar =
                TypeVar("A", Some(1), TypeVarKind.Fixed)
            val retval = DataDecl(
              name,
              scala.List(
                BuiltinList.Nil.constrDecl,
                BuiltinList.Cons.buildConstrDecl(consA, consProxy)
              ),
              scala.List(a),
              AnnotationsDecl.empty
            )
            consProxy.ref = typeApply(retval.tp, scala.List(consA))
            retval
        }

        def apply(elemType: SIRType) =
            SumCaseClass(dataDecl, scala.List(elemType))

        def unapply(tp: SIRType): Option[SIRType] = {
            tp match
                case SumCaseClass(dataDecl, scala.List(elemType)) if dataDecl.name == name =>
                    Some(elemType)
                case CaseClass(constrDecl, typeArgs, optParent) =>
                    if constrDecl.name == Cons.name then Some(typeArgs.head)
                    else if constrDecl.name == Nil.name then Some(SIRType.TypeNothing)
                    else None
                case _ => None
        }

    }

    /** Check if the type is a function or a polymorphic function without unfolding type arguments.
      * (i.e. isPolyFunOrFun(SIRType.Fun(SIRType.Unit, SIRType.Unit)) == true,
      * isPolyFunOrFun(SIRType.TypeVar("A")) == false even if A is a needed function)
      * @param tp - type to check
      * @param trace - trace for recursive entries
      * @return
      */
    @scala.annotation.tailrec
    def isPolyFunOrFun(
        tp: SIRType,
        trace: java.util.IdentityHashMap[SIRType, SIRType] = new util.IdentityHashMap()
    ): Boolean = {
        if trace.containsKey(tp) then false
        else
            trace.put(tp, tp)
            tp match {
                case SIRType.Fun(_, _)           => true
                case SIRType.TypeLambda(_, body) => isPolyFunOrFun(body, trace)
                case SIRType.Annotated(tp1, _)   => isPolyFunOrFun(tp1, trace)
                case SIRType.TypeProxy(ref) =>
                    if ref == null then false
                    else isPolyFunOrFun(ref, trace)
                case _ => false
            }
    }

    def collectPolyOrFun(tp: SIRType): Option[(scala.List[TypeVar], SIRType, SIRType)] = {

        @tailrec
        def collect(
            tp: SIRType,
            acc: scala.List[TypeVar]
        ): Option[(scala.List[TypeVar], SIRType, SIRType)] = {
            tp match {
                case SIRType.Fun(in, out) =>
                    Some((acc, in, out))
                case SIRType.TypeLambda(params, body) =>
                    collect(body, acc ++ params)
                case SIRType.Annotated(tp1, _) =>
                    collect(tp1, acc)
                case SIRType.TypeProxy(ref) if ref != null =>
                    collect(ref, acc)
                case _ =>
                    None
            }
        }

        collect(tp, scala.List.empty)

    }

    /** The type of a function of the type `tp` after `arity` arguments, or `None` if it takes
      * fewer. The type parameters of `tp` stay free in the result, also those after the last
      * argument, as in `def f(x: A)[B]: C`. The annotations of the result type are kept. To apply a
      * function to an argument of a known type, use [[calculateApplyType]].
      */
    @tailrec
    private[scalus] def resultType(tp: SIRType, arity: Int): Option[SIRType] =
        if arity == 0 then
            tp match
                case TypeLambda(_, body) => resultType(body, 0)
                case _                   => Some(tp)
        else
            collectPolyOrFun(tp) match
                case Some((_, _, out)) => resultType(out, arity - 1)
                case None              => None

    @tailrec
    def isSum(tp: SIRType): Boolean = {
        tp match {
            case SIRType.SumCaseClass(_, _)  => true
            case SIRType.TypeLambda(_, body) => isSum(body)
            case SIRType.Annotated(tp1, _)   => isSum(tp1)
            case SIRType.TypeProxy(ref) =>
                if ref == null then false
                else isSum(ref)
            case _ => false
        }
    }

    def collectSumCaseClass(tp: SIRType): Option[(scala.List[SIRType.TypeVar], SumCaseClass)] = {

        @tailrec
        def go(
            tp: SIRType,
            acc: scala.List[SIRType.TypeVar]
        ): Option[(scala.List[SIRType.TypeVar], SumCaseClass)] = {
            tp match {
                case cc: SumCaseClass                 => Some((acc, cc))
                case SIRType.TypeLambda(params, body) => go(body, acc ++ params)
                case SIRType.Annotated(tp1, _)        => go(tp1, acc)
                case SIRType.TypeProxy(ref) =>
                    if ref == null then None
                    else go(ref, acc)
                case _ => None
            }
        }

        go(tp, scala.List.empty)

    }

    @tailrec
    def isProd(tp: SIRType): Boolean = {
        tp match {
            case SIRType.CaseClass(_, _, _)  => true
            case SIRType.TypeLambda(_, body) => isProd(body)
            case SIRType.Annotated(tp1, _)   => isProd(tp1)
            case SIRType.TypeProxy(ref) =>
                if ref == null then false
                else isProd(ref)
            case _ => false
        }
    }

    /** Return CaseClass, leave free type-vars in type-lambda
      * @param tp
      * @return
      */
    def collectProdCaseClass(tp: SIRType): Option[(scala.List[SIRType.TypeVar], CaseClass)] = {

        @tailrec
        def go(
            tp: SIRType,
            acc: scala.List[SIRType.TypeVar]
        ): Option[(scala.List[SIRType.TypeVar], CaseClass)] = {
            tp match {
                case cc: CaseClass                    => Some((acc, cc))
                case SIRType.TypeLambda(params, body) => go(body, acc ++ params)
                case SIRType.Annotated(tp1, _)        => go(tp1, acc)
                case SIRType.TypeProxy(ref) =>
                    if ref == null then None
                    else go(ref, acc)
                case _ => None
            }
        }

        go(tp, scala.List.empty)

    }

    /** Check if the type is a function or a polymorphic function  from unit without unfolding type arguments.
      * (i.e. isPolyFunOrFunUnit(SIRType.Fun(SIRType.Unit, SIRType.Unit)) == true,
      *       isPolyFunOrFunInut(SIRType.Fun(SIRType.Integer, SIRType.Unit)) == false,
      * isPolyFunOrFunUnt(SIRType.TypeVar("A")) == false even if A is a needed function)
      *
      * @param tp    - type to check
      * @param trace - trace for recursive entries
      * @return
      */
    @tailrec
    def isPolyFunOrFunUnit(
        tp: SIRType,
        trace: java.util.IdentityHashMap[SIRType, SIRType] = new util.IdentityHashMap()
    ): Boolean = {
        if trace.containsKey(tp) then false
        else
            trace.put(tp, tp)
            tp match
                case SIRType.Fun(SIRType.Unit, _) => true
                case SIRType.TypeLambda(_, body)  => isPolyFunOrFunUnit(body, trace)
                case SIRType.Annotated(tp1, _)    => isPolyFunOrFunUnit(tp1, trace)
                case SIRType.TypeProxy(ref) =>
                    if ref == null then false
                    else isPolyFunOrFunUnit(ref, trace)
                case _ => false
    }

    case class TypeApplyException(msg: String, cause: Throwable | Null = null)
        extends RuntimeException(msg, cause)

    @tailrec
    def typeApply(tpl: SIRType, args: List[SIRType]): SIRType =
        if args.isEmpty then tpl
        else
            tpl match
                case TypeLambda(params, body) =>
                    if params.length != args.length then
                        throw TypeApplyException(
                          s"length of type-lambda parameter list is differ then args list. tpl=${tpl.show}, args=${args
                                  .map(_.show)}"
                        )
                    else
                        val env = params.zip(args).toMap
                        substitute(body, env, Map.empty)
                case Annotated(tp, _) =>
                    typeApply(tp, args)
                case TypeProxy(ref) if ref != null =>
                    typeApply(ref, args)
                case _ =>
                    throw TypeApplyException(
                      s"type-lambda should be the first argument of typeApply,  we have ${tpl.show}"
                    )

    case class CaclulateApplyTypeException(msg: String, cause: Throwable | Null = null)
        extends RuntimeException(msg, cause)

    def calculateApplyType(
        f: SIRType,
        arg: SIRType,
        env: Map[TypeVar, SIRType],
        debug: Boolean = false
    ): SIRType = {
        val maxTypeVarIdInEnv = env.keys
            .map(_.optId.getOrElse(0L))
            .maxOption
            .getOrElse(0L)
        calculateApplyTypeWithUnifyEnv(
          f,
          arg,
          new CalculateApplyTypeContext(
            SIRUnify.Env.empty.copy(filledTypes = env),
            createMinimalTypeVarGenerationContext(maxTypeVarIdInEnv, scala.List(f, arg)),
            reportUngrounded = debug,
            debug = debug
          )
        )
    }

    class CalculateApplyTypeContext(
        var env: SIRUnify.Env,
        val tvGen: SetBasedTypeVarGenerationContext,
        var tvSubst: Map[SIRType.TypeVar, SIRType.TypeVar] = Map.empty,
        val tvAlreadyUnique: Boolean = false,
        val reportUngrounded: Boolean = false,
        val debug: Boolean = false
    )

    /** Calculate the type of the application of function f to argument arg.
      *
      * @param f
      * @param arg
      * @param ctx
      * @return
      */
    @tailrec
    def calculateApplyTypeWithUnifyEnv(
        f: SIRType,
        arg: SIRType,
        ctx: CalculateApplyTypeContext
    ): SIRType = {

        def freshTypeLambda(tl: TypeLambda): (SIRType, scala.List[TypeVar]) = {
            val newMappingPairs = tl.params.map(tv => (tv, ctx.tvGen.freshCopy(tv)))
            val newMapping = newMappingPairs.toMap
            ctx.tvSubst = ctx.tvSubst ++ newMapping
            val renamingContext = RenamingTypeVars.makeContext(newMapping, ctx.tvGen)
            (RenamingTypeVars.inType(tl.body, renamingContext), newMappingPairs.map(_._2).toList)
        }

        def unrollTypeLambda(
            x: SIRType,
            freshCondition: => Boolean
        ): (SIRType, scala.List[TypeVar]) =
            x match {
                case tl: SIRType.TypeLambda =>
                    if freshCondition then freshTypeLambda(tl)
                    else (tl.body, tl.params)
                case TypeProxy(ref) if ref != null =>
                    unrollTypeLambda(ref, freshCondition)
                case _ =>
                    (x, scala.List.empty)
            }

        val argOverlapp = ctx.tvGen.importSetFromType(arg)
        val fOverlapp = ctx.tvGen.importSetFromType(f)

        val (uniqueArg, argTps) = unrollTypeLambda(arg, argOverlapp)
        val (uniqueF, fTps) = unrollTypeLambda(f, fOverlapp)

        if ctx.debug then
            println(
              s"calculateApplyTypeWithUnifyEnv: f=${uniqueF.show}, arg=${uniqueArg.show}, " +
                  s"argTps=${argTps.map(_.show).mkString(",")}, fTps=${fTps.map(_.show).mkString(",")}"
            )

        uniqueF match
            case SIRType.Fun(in, out) =>
                val (uniqueIn, inTps) = unrollTypeLambda(in, true)
                val (uniqueOut, outTps) = unrollTypeLambda(out, true)
                SIRUnify.topLevelUnifyType(
                  uniqueIn,
                  uniqueArg,
                  ctx.env.withUpcasting.setDebug(ctx.debug)
                ) match
                    case SIRUnify.UnificationSuccess(env, unificator) =>
                        ctx.env = env
                        val argTpsRest = argTps.filterNot(ctx.env.filledTypes.contains)
                        val inTvSubst = inTps.flatMap { tv =>
                            ctx.env.eqTypes.get(tv) match {
                                case Some(eqTypes) =>
                                    eqTypes.find(etv => argTps.contains(etv)).map((tv, _))
                                case None => None
                            }
                        }.toMap
                        val inTpsRest = inTps.filterNot(x =>
                            inTvSubst.contains(x) || env.filledTypes.contains(x)
                        )
                        val fTvSubst = fTps.flatMap { tv =>
                            ctx.env.eqTypes.get(tv) match {
                                case Some(eqTypes) =>
                                    eqTypes
                                        .find(etv => argTps.contains(etv))
                                        .orElse(eqTypes.find(etv => inTps.contains(etv)))
                                        .map((tv, _))
                                case None => None
                            }
                        }
                        val fTvRest =
                            fTps.filterNot(x => fTvSubst.contains(x) || env.filledTypes.contains(x))
                        val resBody = substitute(
                          uniqueOut,
                          env.filledTypes ++ inTvSubst ++ fTvSubst,
                          Map.empty
                        )
                        val resParams0 = argTpsRest ++ inTpsRest ++ fTvRest ++ outTps
                        val (ground, unground) = partitionGround(resParams0, resBody)
                        if unground.nonEmpty && ctx.reportUngrounded then
                            println(
                              "type parameters are not ground in the result type: " +
                                  s"${unground.map(_.show).mkString(", ")} in ${resBody.show}"
                            )
                        val resParams = ground
                        if resParams.isEmpty then resBody
                        else SIRType.TypeLambda(resParams, resBody)
                    case SIRUnify.UnificationFailure(path, left, right) =>
                        if ctx.debug then {
                            println(
                              s"Failed unification ${uniqueIn.show} and ${uniqueArg.show}, path= ${path.mkString(".")}"
                            )
                            println(s"left = ${left}")
                            println(s"right= ${right}")
                        }
                        throw CaclulateApplyTypeException(
                          s"Cannot calculate apply type for ${f.show} to ${arg.show}, function type does not match argument type.\n" +
                              s"Failed unification ${uniqueIn.show} and ${uniqueArg.show}, path= ${path.mkString(".")}, "
                        )
            case tv: TypeVar =>
                ctx.env.filledTypes.get(tv) match
                    case Some(filledType) =>
                        calculateApplyTypeWithUnifyEnv(filledType, arg, ctx)
                    case None =>
                        throw CaclulateApplyTypeException(
                          s"Cannot calculate apply type for $f to $arg, type variable $tv is not filled in the environment"
                        )
            case _ =>
                throw CaclulateApplyTypeException(
                  s"Cannot calculate apply type for $f to $arg, expected a function type, got ${f.show}"
                )

    }

    /** Trip-wire helper: returns true if `tp` contains anywhere a `List[List[…List[X]…]]` chain of
      * at least `depth` nested List applications. Walks through Fun, TypeLambda, CaseClass,
      * SumCaseClass arguments, and TypeProxy. Used by diagnostic assertions that catch runaway type
      * wrapping.
      */
    def hasDeepListChain(tp: SIRType, depth: Int): Boolean = {
        def isList(t: SIRType): Boolean = t match
            case SumCaseClass(decl, _) =>
                decl.name == "scalus.cardano.onchain.plutus.prelude.List" ||
                decl.name == "scalus.uplc.List" || decl.name == BuiltinList.name
            case _ => false
        def listElem(t: SIRType): Option[SIRType] = t match
            case SumCaseClass(_, args) if isList(t) => args.headOption
            case _                                  => None
        val seen = new java.util.IdentityHashMap[SIRType, SIRType]()
        def walk(t: SIRType): Boolean =
            if seen.containsKey(t) then false
            else {
                val _ = seen.put(t, t)
                def chainLen(x: SIRType, acc: Int): Int = x match
                    case TypeLambda(_, body)           => chainLen(body, acc)
                    case TypeProxy(ref) if ref != null => chainLen(ref, acc)
                    case _ =>
                        listElem(x) match
                            case Some(e) => chainLen(e, acc + 1)
                            case None    => acc
                if chainLen(t, 0) >= depth then return true
                t match
                    case Fun(a, b)                     => walk(a) || walk(b)
                    case TypeLambda(_, body)           => walk(body)
                    case CaseClass(_, tArgs, p)        => tArgs.exists(walk) || p.exists(walk)
                    case SumCaseClass(_, tArgs)        => tArgs.exists(walk)
                    case TypeProxy(ref) if ref != null => walk(ref)
                    case _                             => false
            }
        walk(tp)
    }

    /** Transform all TypeVars in a type using the given function. Uses IdentityHashMap to prevent
      * infinite recursion on TypeProxy cycles.
      */
    def mapTypeVars(tp: SIRType, f: TypeVar => TypeVar): SIRType = {
        val visited = new java.util.IdentityHashMap[TypeProxy, TypeProxy]()
        def go(t: SIRType): SIRType = t match
            case tv: TypeVar              => f(tv)
            case TypeLambda(params, body) => TypeLambda(params.map(f), go(body))
            case CaseClass(cd, tArgs, parent) =>
                CaseClass(cd, tArgs.map(go), parent.map(go))
            case SumCaseClass(decl, tArgs) => SumCaseClass(decl, tArgs.map(go))
            case Fun(in, out)              => Fun(go(in), go(out))
            case tp: TypeProxy =>
                val seen = visited.get(tp)
                if seen != null then seen
                else
                    val newProxy = new TypeProxy(null)
                    visited.put(tp, newProxy)
                    val ref = tp.ref
                    if ref != null then newProxy.ref = go(ref)
                    newProxy
            case other => other
        go(tp)
    }

    def substitute(
        rType: SIRType,
        env: Map[SIRType.TypeVar, SIRType],
        proxyEnv: Map[SIRType.TypeProxy, SIRType.TypeProxy]
    ): SIRType = {
        rType match
            case tv: TypeVar =>
                env.get(tv) match
                    case Some(t) => t
                    case None    => tv
            case TypeLambda(params, body) =>
                val intersected = params.filter(tv => env.contains(tv))
                val reducedEnv = if intersected.isEmpty then env else env -- intersected
                // Capture avoidance (audit T5): a binder occurring in a replacement value
                // would capture it — alpha-rename such binders before substituting,
                // e.g. [B] =>> Fun(A, B) under A -> List[B] must not become
                // [B] =>> Fun(List[B], B).
                val replacementVars = {
                    val acc = new SetBasedTypeVarGenerationContext(Set.empty, 0L)
                    reducedEnv.values.foreach(acc.importSetFromType)
                    acc.typeVars
                }
                val captured = params.filter(replacementVars.contains)
                if captured.isEmpty then TypeLambda(params, substitute(body, reducedEnv, proxyEnv))
                else
                    val tvGen = createMinimalTypeVarGenerationContext(
                      0L,
                      body :: (params ++ reducedEnv.keys ++ reducedEnv.values)
                    )
                    val renames = captured.map(p => (p, tvGen.freshCopy(p))).toMap
                    val renamedBody =
                        RenamingTypeVars.inType(body, RenamingTypeVars.makeContext(renames, tvGen))
                    TypeLambda(
                      params.map(p => renames.getOrElse(p, p)),
                      substitute(renamedBody, reducedEnv, proxyEnv)
                    )
            case CaseClass(constrDecl, typeArgs, optParent) =>
                CaseClass(
                  constrDecl,
                  typeArgs.map(substitute(_, env, proxyEnv)),
                  optParent.map(c => substitute(c, env, proxyEnv))
                )
            case SumCaseClass(decl, typeArgs) =>
                SumCaseClass(decl, typeArgs.map(substitute(_, env, proxyEnv)))
            case Fun(in, out) =>
                Fun(substitute(in, env, proxyEnv), substitute(out, env, proxyEnv))
            case Annotated(tp, anns) =>
                Annotated(substitute(tp, env, proxyEnv), anns)
            case tp: TypeProxy =>
                proxyEnv.get(tp) match
                    case Some(t) => t
                    case None =>
                        val newProxy = new TypeProxy(null)
                        val ref = tp.ref
                        if ref != null then
                            newProxy.ref = substitute(ref, env, proxyEnv.updated(tp, newProxy))
                        newProxy
            case other =>
                other
    }

    /** The type constructor `constructor` with the type arguments `args`. `whole` is the text of
      * the type under conversion, for the error message.
      *
      * With fewer arguments than parameters the result is a type lambda over the other parameters:
      * `pair x` is `[B] =>> pair(x, B)`. Each argument is a complete type.
      */
    private def applyTypeConstructor(
        constructor: SIRType,
        args: List[SIRType],
        whole: => String
    ): SIRType = {
        def notAType(reason: String): Nothing =
            throw new IllegalArgumentException(s"$reason, so $whole is not a type")
        args.foreach {
            case arg: TypeLambda => notAType(s"${arg.show} needs a type argument")
            case _               => ()
        }
        constructor match
            case TypeLambda(params, body) if args.length <= params.length =>
                val (applied, missing) = params.splitAt(args.length)
                val env = applied.zip(args).toMap
                if missing.isEmpty then substitute(body, env, Map.empty)
                else substitute(TypeLambda(missing, body), env, Map.empty)
            case _: TypeLambda =>
                notAType(s"${constructor.show} cannot take ${args.length} type arguments")
            case _ => notAType(s"${constructor.show} takes no type argument")
    }

    def fromDefaultUni(uplcType: DefaultUni): SIRType = {
        uplcType match
            case DefaultUni.ByteString           => ByteString
            case DefaultUni.Integer              => Integer
            case DefaultUni.String               => String
            case DefaultUni.Bool                 => Boolean
            case DefaultUni.Unit                 => Unit
            case DefaultUni.Data                 => Data.tp
            case DefaultUni.BLS12_381_G1_Element => BLS12_381_G1_Element
            case DefaultUni.BLS12_381_G2_Element => BLS12_381_G2_Element
            case DefaultUni.BLS12_381_MlResult   => BLS12_381_MlResult
            case DefaultUni.BuiltinValue         => BuiltinValue
            case DefaultUni.ProtoList =>
                val a = TypeVar("A", Some(DefaultUni.ProtoList.hashCode()), TypeVarKind.Transparent)
                TypeLambda(scala.List(a), SumCaseClass(BuiltinList.dataDecl, scala.List(a)))
            case DefaultUni.ProtoPair =>
                val a =
                    TypeVar("A", Some(DefaultUni.ProtoPair.hashCode()), TypeVarKind.Transparent)
                val b =
                    TypeVar("B", Some(DefaultUni.ProtoPair.hashCode() + 1), TypeVarKind.Transparent)
                TypeLambda(scala.List(a, b), BuiltinPair(a, b))
            case DefaultUni.ProtoArray =>
                val a =
                    TypeVar("A", Some(DefaultUni.ProtoArray.hashCode()), TypeVarKind.Transparent)
                TypeLambda(scala.List(a), BuiltinArray(a))
            case DefaultUni.Apply(f, arg) =>
                // A type argument is a complete type: `list list` is not a type.
                def typeArgument(uni: DefaultUni): SIRType = fromDefaultUni(uni) match
                    case _: TypeLambda =>
                        throw new IllegalArgumentException(
                          s"$uni needs a type argument, so $uplcType is not a type"
                        )
                    case tp => tp
                f match
                    case DefaultUni.ProtoList =>
                        BuiltinList(typeArgument(arg))
                    case DefaultUni.ProtoArray =>
                        BuiltinArray(typeArgument(arg))
                    case DefaultUni.Apply(DefaultUni.ProtoPair, a) =>
                        BuiltinPair(typeArgument(a), typeArgument(arg))
                    case DefaultUni.ProtoPair =>
                        // `pair arg` has its first component and waits for the second one.
                        applyTypeConstructor(
                          fromDefaultUni(f),
                          scala.List(typeArgument(arg)),
                          uplcType.toString
                        )
                    case _ =>
                        // Only `list`, `pair` and `array` take a type argument.
                        throw new IllegalArgumentException(
                          s"$f takes no type argument, so $uplcType is not a type"
                        )
    }

    /** The SIR type of a builtin, from its UPLC type scheme. The result has the form of the types
      * in `SIRBuiltins`, up to the names of the bound type variables.
      *
      * The names are not unique. Each result binds the variables of its scheme (`a`, `b`) with no
      * id, and a type variable is identified by its name and id. `SIRBuiltins` gives each builtin
      * its own variable names. Two results in one unification environment share their variables.
      */
    def fromUplcTypeScheme(uplcTypeSchema: UplcTypeScheme): SIRType = {
        def typeVar(name: String): TypeVar = TypeVar(name, None, TypeVarKind.Transparent)

        // `All(a, All(b, t))` is one type lambda with the parameters `a` and `b`. A type lambda
        // in a type lambda is not the same type here: `calculateApplyType` and `SIR.$` open one
        // type lambda only.
        @tailrec
        def paramsAndBody(
            scheme: UplcTypeScheme,
            params: List[TypeVar]
        ): (List[TypeVar], UplcTypeScheme) = scheme match
            case UplcTypeScheme.All(name, body) => paramsAndBody(body, typeVar(name) :: params)
            case _                              => (params.reverse, scheme)

        // `App(App(pair, a), b)` is the type constructor `pair` with the arguments `a` and `b`.
        @tailrec
        def constructorAndArgs(
            scheme: UplcTypeScheme,
            args: List[UplcTypeScheme]
        ): (UplcTypeScheme, List[UplcTypeScheme]) = scheme match
            case UplcTypeScheme.App(f, arg) => constructorAndArgs(f, arg :: args)
            case _                          => (scheme, args)

        uplcTypeSchema match
            case UplcTypeScheme.Type(argType) => fromDefaultUni(argType)
            case UplcTypeScheme.Arrow(argType, resType) =>
                Fun(fromUplcTypeScheme(argType), fromUplcTypeScheme(resType))
            case _: UplcTypeScheme.All =>
                val (params, body) = paramsAndBody(uplcTypeSchema, Nil)
                TypeLambda(params, fromUplcTypeScheme(body))
            case _: UplcTypeScheme.App =>
                val (constructor, args) = constructorAndArgs(uplcTypeSchema, Nil)
                applyTypeConstructor(
                  fromUplcTypeScheme(constructor),
                  args.map(fromUplcTypeScheme),
                  uplcTypeSchema.toString
                )
            case UplcTypeScheme.TVar(name) => typeVar(name)
    }

    def parentsEqSeq(input: SIRType, parent: SIRType): List[SIRType] = {
        SIRUnify.subtypeSeq(input, parent, SIRUnify.Env.empty)
    }

    def parentsNoEqSeq(input: SIRType, parent: SIRType): List[SIRType] = {
        parentsEqSeq(input, parent) match
            case Nil => Nil
            case x :: xs =>
                if x ~=~ parent then xs
                else x :: xs
    }

    def leastUpperBound(left: SIRType, right: SIRType): SIRType = {
        SIRUnify.topLevelUnifyType(left, right, SIRUnify.Env.empty.withUpcasting) match {
            case SIRUnify.UnificationSuccess(env, res) => res
            case SIRUnify.UnificationFailure(_, _, _) =>
                SIRType.FreeUnificator
        }
    }

    def leastUpperBoundSeq(types: scala.List[SIRType]): SIRType = {
        types match {
            case Nil => SIRType.TypeNothing
            case x :: xs =>
                xs.foldLeft(x) { (acc, tp) =>
                    leastUpperBound(acc, tp)
                }
        }
    }

    @scala.annotation.tailrec
    def retrieveDataDecl(tp: SIRType): Either[String, DataDecl] = {
        tp match {
            case tp: SumCaseClass  => Right(tp.decl)
            case Annotated(tp1, _) => retrieveDataDecl(tp1)
            case TypeProxy(ref) =>
                if ref == null then Left("TypeProxy is not resolved")
                else retrieveDataDecl(ref)
            case TypeLambda(_, body) => retrieveDataDecl(body)
            case _                   => Left(s"Expected SumCaseClass, got $tp")
        }
    }

    @scala.annotation.tailrec
    def retrieveConstrDecl(tp: SIRType): Either[String, ConstrDecl] = {
        tp match {
            case tp: CaseClass     => Right(tp.constrDecl)
            case Annotated(tp1, _) => retrieveConstrDecl(tp1)
            case TypeProxy(ref) =>
                if ref == null then Left("TypeProxy is not resolved")
                else retrieveConstrDecl(ref)
            case TypeLambda(_, body) => retrieveConstrDecl(body)
            case _ => Left(s"Expected CaseClass, got ${tp.show} (${tp.getClass.getSimpleName}")
        }
    }

    def collectProd(tp: SIRType): Option[(scala.List[TypeVar], ConstrDecl, scala.List[SIRType])] = {
        tp match {
            case CaseClass(constrDecl, typeArgs, _) =>
                Some(
                  (
                    scala.List.empty,
                    constrDecl,
                    typeArgs
                  )
                )
            case Annotated(tp1, _) => collectProd(tp1)
            case TypeProxy(ref) =>
                if ref == null then None
                else collectProd(ref)
            case TypeLambda(tps, body) =>
                collectProd(body) match
                    case Some((accTps, constrDecl, typeArgs)) =>
                        Some((tps ++ accTps, constrDecl, typeArgs))
                    case None => None
            case _ => None
        }
    }

    @tailrec
    def prodParent(tp: SIRType): Option[SIRType] = {
        tp match {
            case CaseClass(_, _, Some(parent)) => Some(parent)
            case Annotated(tp1, _)             => prodParent(tp1)
            case TypeProxy(ref) =>
                if ref == null then None
                else prodParent(ref)
            case TypeLambda(_, body) => prodParent(body)
            case _                   => None
        }
    }

    def collectSum(tp: SIRType): Option[(scala.List[TypeVar], DataDecl, scala.List[SIRType])] = {
        tp match {
            case SumCaseClass(decl, typeArgs) =>
                Some((scala.List.empty, decl, typeArgs))
            case Annotated(tp1, _) => collectSum(tp1)
            case TypeProxy(ref) =>
                if ref == null then None
                else collectSum(ref)
            case TypeLambda(tps, body) =>
                collectSum(body) match
                    case Some((accTps, decl, typeArgs)) =>
                        Some((tps ++ accTps, decl, typeArgs))
                    case None => None
            case _ => None
        }
    }

    def checkAllProxiesFilled(tp: SIRType): Boolean = {
        checkAllProxiesFilledTraced(tp, new util.IdentityHashMap[SIRType, SIRType], Nil)
    }

    def checkAllProxiesFilledTraced(
        tp: SIRType,
        traceloops: java.util.IdentityHashMap[SIRType, SIRType],
        log: List[String]
    ): Boolean = {
        if traceloops.get(tp) != null then true
        else
            traceloops.put(tp, tp)
            tp match
                case tp: TypeProxy =>
                    val ref = tp.ref
                    if ref == null then
                        println("Found null typeproxe, created at: ")
                        tp.createEx.printStackTrace()
                        false
                    else if traceloops.get(ref) != null then
                        checkAllProxiesFilledTraced(ref, traceloops, log)
                    else true
                case Fun(in, out) =>
                    checkAllProxiesFilledTraced(in, traceloops, "in" :: log) &&
                    checkAllProxiesFilledTraced(out, traceloops, "out" :: log)
                case CaseClass(constrDecl, typeArgs, optParent) =>
                    constrDecl.params.forall(x =>
                        checkAllProxiesFilledTraced(
                          x.tp,
                          traceloops,
                          s"${constrDecl.name} param" :: log
                        )
                    ) &&
                    typeArgs.forall(x =>
                        checkAllProxiesFilledTraced(x, traceloops, "typeArgs" :: log)
                    )
                case SumCaseClass(dataDecl: DataDecl, typeArgs) =>
                    checkAllProxiesFilledTraced(
                      dataDecl.tp,
                      traceloops,
                      s"dataDecl ${dataDecl.name}" :: log
                    ) &&
                    dataDecl.constructors.forall { constrDecl =>
                        constrDecl.params.forall(x =>
                            checkAllProxiesFilledTraced(
                              x.tp,
                              traceloops,
                              s"${constrDecl.name}" :: log
                            )
                        )
                    } &&
                    typeArgs.forall(x =>
                        checkAllProxiesFilledTraced(x, traceloops, "typeArgs" :: log)
                    )
                case TypeLambda(params, body) =>
                    checkAllProxiesFilledTraced(body, traceloops, "type-lambda bofy" :: log)
                case _ => true
    }

    /** Unroll TypeProxy to get the actual type it references
      *
      * Follows TypeProxy.ref chain until a non-proxy type is found. Returns the original type if
      * it's not a TypeProxy.
      *
      * @param tp
      *   The type to unroll
      * @return
      *   The unrolled type (non-proxy)
      */
    def unrollTypeProxy(tp: SIRType): SIRType = tp match {
        case proxy: TypeProxy =>
            val ref = proxy.ref
            if ref == null then tp
            else unrollTypeProxy(ref)
        case _ => tp
    }

    def syntheticNarrowConstrDeclName(childDataDeclName: String): String = {
        s"z_narrow$$${childDataDeclName}"
    }

    def isSynteticNarrowConstrDeclName(name: String): Boolean = {
        name.startsWith("z_narrow$$")
    }

    class SetBasedTypeVarGenerationContext(
        var typeVars: Set[TypeVar],
        var maxCounter: Long,
    ) extends TypeVarGenerationContext {

        override def contains(tv: TypeVar): Boolean =
            typeVars.contains(tv)

        override def freshCopy(tv: TypeVar): TypeVar = {
            if maxCounter == -1 then
                throw new IllegalStateException(
                  "Cannot create fresh copy of type variable when maxCounter is -1"
                )
            maxCounter += 1
            val freshTypeVar = TypeVar(tv.name, Some(maxCounter), tv.kind)
            typeVars += freshTypeVar
            freshTypeVar
        }

        def updateMaxCounter(id: Long): Unit = {
            if id > maxCounter then maxCounter = id
        }

        def importSetFromType(tp: SIRType): Boolean = {
            val proxySet = new util.IdentityHashMap[SIRType, SIRType]()

            val prevTypeVars = typeVars
            var foundCollision = false

            def accept(tp: SIRType): Unit = {
                tp match {
                    case TypeLambda(tps, body) =>
                        tps.foreach { tv =>
                            if !contains(tv) then
                                typeVars += tv
                                updateMaxCounter(tv.optId.getOrElse(0L))
                            else if !foundCollision && prevTypeVars.contains(tv) then
                                foundCollision = true
                        }
                        accept(body)
                    case tv: TypeVar =>
                        if !contains(tv) then
                            typeVars += tv
                            updateMaxCounter(tv.optId.getOrElse(0L))
                        else if !foundCollision && prevTypeVars.contains(tv) then
                            foundCollision = true
                    case Fun(in, out) =>
                        accept(in)
                        accept(out)
                    case CaseClass(constrDecl, typeArgs, optParent) =>
                        typeArgs.foreach(accept)
                        optParent.foreach(accept)
                        proxySet.put(tp, tp)
                    case SumCaseClass(dataDecl, typeArgs) =>
                        typeArgs.foreach(accept)
                        proxySet.put(tp, tp)
                    case Annotated(tp1, _) =>
                        accept(tp1)
                    case proxy: TypeProxy =>
                        val ref = proxy.ref.nn
                        Option(proxySet.get(ref)) match {
                            case Some(visited) =>
                            // do nothing, already visited
                            case None =>
                                proxySet.put(ref, ref)
                                accept(ref)
                        }
                    case TypeNonCaseModule(_) =>
                    case FreeUnificator | TypeNothing | Unit | Integer | String | Boolean |
                        ByteString | BLS12_381_G1_Element | BLS12_381_G2_Element |
                        BLS12_381_MlResult | BuiltinValue =>
                    // do nothing, these types are not type variables
                }
            }

            accept(tp)
            foundCollision
        }

    }

    def createMinimalTypeVarGenerationContext(
        initCounter: Long,
        initTypes: scala.List[SIRType]
    ): SetBasedTypeVarGenerationContext = {

        @tailrec
        def advance(
            acc: SetBasedTypeVarGenerationContext,
            dataDeclNames: Set[String],
            constrDeclNames: Set[String],
            proxiedRefs: util.IdentityHashMap[SIRType, SIRType],
            initTypes: LazyList[SIRType]
        ): SetBasedTypeVarGenerationContext = {
            if initTypes.isEmpty then acc
            else
                initTypes.head match {
                    case TypeVar(name, Some(id), kind) =>
                        if id > acc.maxCounter then acc.maxCounter = id
                        acc.typeVars += TypeVar(name, Some(id), kind)
                        advance(acc, dataDeclNames, constrDeclNames, proxiedRefs, initTypes.tail)
                    case TypeLambda(params, body) =>
                        params.foreach { tv =>
                            if !acc.contains(tv) then
                                acc.typeVars += tv
                                if tv.optId.isDefined && tv.optId.get > acc.maxCounter then
                                    acc.maxCounter = tv.optId.get
                        }
                        advance(
                          acc,
                          dataDeclNames,
                          constrDeclNames,
                          proxiedRefs,
                          initTypes.tail.prepended(body)
                        )
                    case CaseClass(constrDecl, typeArgs, optParent) =>
                        if !constrDeclNames.contains(constrDecl.name) then {
                            val nConstrDeclNames = constrDeclNames + constrDecl.name
                            advance(
                              acc,
                              dataDeclNames,
                              nConstrDeclNames,
                              proxiedRefs,
                              LazyList[SIRType](typeArgs*) ++
                                  optParent.to(LazyList) ++
                                  constrDecl.typeParams ++
                                  constrDecl.params.map(_.tp).to(LazyList) ++ initTypes.tail
                            )
                        } else
                            advance(
                              acc,
                              dataDeclNames,
                              constrDeclNames,
                              proxiedRefs,
                              initTypes.tail
                            )
                    case SumCaseClass(dataDecl, typeArgs) =>
                        if !dataDeclNames.contains(dataDecl.name) then {
                            val nDataDeclNames = dataDeclNames + dataDecl.name
                            val nConstrDeclNames =
                                dataDecl.constructors.map(_.name).toSet ++ constrDeclNames
                            advance(
                              acc,
                              nDataDeclNames,
                              nConstrDeclNames,
                              proxiedRefs,
                              typeArgs.to(LazyList) ++ dataDecl.typeParams ++
                                  dataDecl.constructors
                                      .flatMap { constrDecl =>
                                          constrDecl.params.map(_.tp) ++ constrDecl.typeParams
                                      }
                                      .to(LazyList) ++ initTypes.tail
                            )
                        } else
                            advance(
                              acc,
                              dataDeclNames,
                              constrDeclNames,
                              proxiedRefs,
                              initTypes.tail
                            )
                    case Fun(in, out) =>
                        advance(
                          acc,
                          dataDeclNames,
                          constrDeclNames,
                          proxiedRefs,
                          LazyList(in) ++ LazyList(out) ++ initTypes.tail
                        )
                    case TypeProxy(ref) if ref != null =>
                        Option(proxiedRefs.get(ref)) match
                            case Some(visited) =>
                                advance(
                                  acc,
                                  dataDeclNames,
                                  constrDeclNames,
                                  proxiedRefs,
                                  initTypes.tail
                                )
                            case None =>
                                proxiedRefs.put(ref, ref)
                                advance(
                                  acc,
                                  dataDeclNames,
                                  constrDeclNames,
                                  proxiedRefs,
                                  LazyList(ref) ++ initTypes.tail
                                )
                    case _ =>
                        advance(acc, dataDeclNames, constrDeclNames, proxiedRefs, initTypes.tail)
                }

        }

        advance(
          new SetBasedTypeVarGenerationContext(Set.empty, initCounter),
          Set.empty,
          Set.empty,
          new util.IdentityHashMap[SIRType, SIRType](),
          initTypes.to(LazyList)
        )

    }

    def isGround(tv: TypeVar, tp: SIRType): Boolean = {
        var found = false
        val typeProxies = new util.IdentityHashMap[SIRType, SIRType]()
        val stack = scala.collection.mutable.Stack[SIRType](tp)

        @scala.annotation.tailrec
        def advance(tp: SIRType): Unit = {
            if !found then
                tp match {
                    case tv1: SIRType.TypeVar =>
                        if tv1 == tv then found = true
                    case TypeLambda(params, body) =>
                        if !params.contains(tv) then advance(body)
                    case TypeProxy(ref) if ref != null =>
                        Option(typeProxies.get(ref)) match {
                            case Some(visited) =>
                            // do nothing, already visited
                            case None =>
                                typeProxies.put(ref, ref)
                                advance(ref)
                        }
                    case Fun(in, out) =>
                        stack.push(out)
                        advance(in)
                    case CaseClass(constrDecl, typeArgs, optParent) =>
                        typeArgs.foreach { arg =>
                            stack.push(arg)
                        }
                        optParent.foreach { parent =>
                            stack.push(parent)
                        }
                    case SumCaseClass(dataDecl, typeArgs) =>
                        typeArgs.foreach { arg =>
                            stack.push(arg)
                        }
                    case Annotated(tp1, _) => advance(tp1)
                    case _                 =>
                }
        }

        stack.push(tp)
        while stack.nonEmpty && !found do
            val tp = stack.pop()
            advance(tp)
        found
    }

    def partitionGround(tvs: List[TypeVar], tp: SIRType): (List[TypeVar], List[TypeVar]) = {
        var grounded: Set[TypeVar] = Set.empty
        var ungrounded: Set[TypeVar] = tvs.toSet

        val typeProxies = new util.IdentityHashMap[SIRType, SIRType]()

        val stack = scala.collection.mutable.Stack[(SIRType, Set[TypeVar])]()

        @tailrec
        def advance(tp: SIRType, unshadowedSet: Set[TypeVar]): Unit = {
            if false then
                println(
                  s"advance: ${tp.show}, unshadowedSet=${unshadowedSet.map(_.show).mkString(", ")}"
                )
            if unshadowedSet.nonEmpty && ungrounded.nonEmpty then
                tp match
                    case TypeLambda(params, body) =>
                        val unshadowed = unshadowedSet -- params
                        advance(body, unshadowed)
                    case tv: TypeVar =>
                        if unshadowedSet.contains(tv) then
                            if ungrounded.contains(tv) then
                                grounded += tv
                                ungrounded -= tv
                    case TypeProxy(ref) if ref != null =>
                        Option(typeProxies.get(ref)) match {
                            case Some(visited) =>
                            // do nothing
                            case None =>
                                typeProxies.put(ref, ref)
                                advance(ref, unshadowedSet)
                        }
                    case Fun(in, out) =>
                        stack.push((out, unshadowedSet))
                        advance(in, unshadowedSet)
                    case CaseClass(constrDecl, typeArgs, optParent) =>
                        typeArgs.foreach { arg =>
                            stack.push((arg, unshadowedSet))
                        }
                        optParent.foreach { parent =>
                            stack.push((parent, unshadowedSet))
                        }
                    case SumCaseClass(dataDecl, typeArgs) =>
                        typeArgs.foreach { arg =>
                            stack.push((arg, unshadowedSet))
                        }
                    case Annotated(tp1, _) => advance(tp1, unshadowedSet)
                    case other             =>
        }

        stack.push((tp, ungrounded))
        while stack.nonEmpty && ungrounded.nonEmpty do
            val (tp, unshadowedSet) = stack.pop()
            advance(tp, unshadowedSet)
        (grounded.toList, ungrounded.toList)

    }

    def isTypeVarsUsedIn(tvs: List[SIRType.TypeVar], tp: SIRType): Boolean = {
        partitionGround(tvs, tp)._1.nonEmpty
    }

}
