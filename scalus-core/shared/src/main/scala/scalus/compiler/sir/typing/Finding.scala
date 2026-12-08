package scalus.compiler.sir.typing

import scalus.compiler.sir.{SIRPosition, SIRType}

/** The verdict of a check that is not ok.
  *
  * spec [sir-types.verdict.one]
  */
private[scalus] enum Verdict {

    /** The rule fails only because the SIR of today leaves a step out. */
    case ImplicitStep

    case Violation
}

/** The step that an implicit step leaves out. */
private[scalus] enum Category {
    case Instantiation, Upcast, Partial, Depth, ForallMove

    /** The name of the design, for example `forall-move`. */
    def label: String = this match
        case ForallMove => "forall-move"
        case other      => other.toString.toLowerCase

    /** A pass must not add a step of this category, and a file of flows pins it. An instantiation
      * and an upcast are sound steps that no test pins.
      *
      * spec [sir-types.test.flows-pinned] [sir-types.test.pass-adds-none]
      */
    def pinned: Boolean = this == Depth || this == Partial || this == ForallMove
}

/** A step of the path from a type to one of its parts.
  *
  * spec [sir-types.measure.flow-path]
  */
private[scalus] enum Step {

    /** A type parameter of a declaration, or of a constructor of a constructor type.
      *
      * spec [sir-types.measure.depth-variance]
      *
      * @param declaration
      *   the name of the declaration, or of the constructor
      * @param covariant
      *   whether each occurrence of the parameter in the field types is positive
      */
    case TypeParameter(declaration: String, index: Int, covariant: Boolean)

    /** The parameter of a function type. A value flows through it in the opposite direction. */
    case FunctionParameter

    case FunctionResult
}

/** The report of a check whose verdict is not ok.
  *
  * spec [sir-types.finding.content]
  *
  * @param rule
  *   the rule ID without brackets, for example `sir-types.term.if.condition`
  * @param category
  *   the category of an implicit step; a violation has none
  * @param definition
  *   the name of the definition that holds the term, or the name of the declaration
  * @param paths
  *   for a depth flow and a partial flow: the path to each part where the two types differ
  * @param variable
  *   the name of the variable that is not in scope, for the rules that compare no types
  */
private[scalus] final case class Finding(
    rule: String,
    verdict: Verdict,
    category: Option[Category],
    definition: String,
    pos: SIRPosition,
    actual: Option[SIRType],
    expected: Option[SIRType],
    paths: List[List[Step]],
    variable: Option[String] = None
) {

    /** A finding of a declaration: its `definition` is the name of the declaration. */
    def isDeclaration: Boolean = rule.startsWith("sir-types.decl.")
}
