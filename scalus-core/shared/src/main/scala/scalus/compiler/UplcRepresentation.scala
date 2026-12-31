package scalus.compiler

/** Specification of UPLC type representations.
  *
  * Used with the [[UplcRepr]] annotation to customize how a type or field is represented in UPLC.
  * Also used in `@Compile` intrinsic code via `typeProxyRepr`.
  *
  * This enum uses `EnumCase` flags so the compiler plugin recognizes its cases as constructors and
  * produces `SIR.Constr` nodes. The lowering interprets these via `interpretReprSIR` to reconstruct
  * the actual `LoweredValueRepresentation`.
  */
enum UplcRepresentation {
    // Primitive/data representations (used in typeProxyRepr and field annotations)
    case DataData, Constant, PackedData, DataConstr, PackedSumDataList
    // Parameterized representations
    /** A builtin list. A builtin list holds constants only, so `elemRepr` is a `Data`, primitive or
      * pair representation. The compiler rejects `SumBuiltinList(UplcConstr)`: for a list of native
      * `constr` values, annotate the list with `UplcConstr`.
      */
    case SumBuiltinList(elemRepr: UplcRepresentation)
    case ProdBuiltinPair(fstRepr: UplcRepresentation, sndRepr: UplcRepresentation)
    // Type-level representations (used in @UplcRepr annotations on types/fields)
    case ProductCase, SumCase, PackedDataMap, Data, BuiltinArray, ProductCaseOneElement
    case SumPairDataList

    /** A native `constr`, whose fields have their types' own forms: an integer is a plain integer.
      *
      * For a field whose type is a type parameter, that form depends on the type argument, which
      * generic code does not know. Use [[UplcConstrOnTypeVarRepr]] for a type with type parameters
      * that generic code makes or reads.
      */
    case UplcConstr

    /** A native `constr`, whose fields have forms that do not depend on the type arguments.
      *
      * A field whose type is a type parameter has the type variable's representation, the form in
      * which generic code holds a value of an abstract type:
      *   - a value that has a `Data` form is held as `Data`: a `BigInt` there is `I 5`, not `5`;
      *   - a function is held as a function, which takes and returns its values in this form.
      *
      * Any other field has the form of its declared type, as with [[UplcConstr]]: a field declared
      * `BigInt` is a plain integer.
      *
      * So a value made by concrete code goes to generic code, and back, with no conversion. The
      * cost is that a `BigInt` at a type parameter's place is wrapped as `Data`.
      *
      * The methods of an annotated `List[A]` or `Option[A]` read it as it is. Those that compare or
      * pair elements, as `contains`, `sort` and `zip`, convert it to `Data` first.
      *
      * A type that has no `Data` form, as a case class with a function, is held in its own form. An
      * annotated value that holds functions can't be converted to `Data`: the compiler reports an
      * error, for example where a list of functions is passed for a `List[A]` that is not
      * annotated.
      *
      * Generic code takes its own type parameter for a type with a `Data` form. With a function for
      * `A` the script fails, and the compiler reports nothing, where such code:
      *   - converts an annotated `List[A]` to `Data`, for example to pass it to a function whose
      *     parameter is not annotated;
      *   - makes a value without the annotation, as `Option.Some(a)`.
      *
      * PlutusV1 and PlutusV2 have no `constr` before protocol version 11. The annotation is ignored
      * there, and the value is `Data`.
      */
    case UplcConstrOnTypeVarRepr

    /** TypeVar representation marker for `@UplcRepr(TypeVar(kind))` on type parameters.
      *
      * The plugin reads the annotation and stamps the corresponding `SIRType.TypeVarKind` on the
      * emitted `SIRType.TypeVar` instead of the default `Fixed`.
      */
    case TypeVar(kind: UplcRepresentation.TypeVarKind)
}

object UplcRepresentation {

    /** Mirror of `scalus.compiler.sir.SIRType.TypeVarKind` for the surface
      * `@UplcRepr(TypeVar(...))` annotation. Kept distinct so user-code references don't pull in
      * `SIRType` (which lives in the lowering layer).
      */
    enum TypeVarKind {
        case Transparent, Unwrapped, Fixed
    }
}
