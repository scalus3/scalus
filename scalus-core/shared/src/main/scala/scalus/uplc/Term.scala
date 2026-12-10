package scalus.uplc

import org.typelevel.paiges
import org.typelevel.paiges.Doc
import org.typelevel.paiges.Doc.*
import org.typelevel.paiges.Style.XTerm.Fg
import scalus.*
import scalus.cardano.ledger.Word64
import scalus.compiler.sir.PrettyPrinter
import scalus.serialization.flat
import scalus.serialization.flat.{DecoderState, EncoderState, Flat, FlatDecodingError, given}
import scalus.uplc.Constant.flatConstant
import scalus.uplc.eval.*
import scalus.uplc.internal.TermTraversal.{exists, foreach}
import scalus.utils.{Macros, Pretty, ScalusSourcePos, Style}

import scala.annotation.targetName
import scala.collection.immutable

case class NamedDeBruijn(name: String, index: Int = 0):
    override def toString: String =
        if index == 0 then s"NamedDeBruijn(\"$name\")"
        else s"NamedDeBruijn(\"$name\", $index)"

enum Term:
    def annotation: UplcAnnotation

    case Var(name: NamedDeBruijn, annotation: UplcAnnotation = UplcAnnotation.empty) extends Term
    case LamAbs(name: String, term: Term, annotation: UplcAnnotation = UplcAnnotation.empty)
        extends Term
    case Apply(f: Term, arg: Term, annotation: UplcAnnotation = UplcAnnotation.empty) extends Term
    case Force(term: Term, annotation: UplcAnnotation = UplcAnnotation.empty) extends Term
    case Delay(term: Term, annotation: UplcAnnotation = UplcAnnotation.empty) extends Term
    case Const(const: Constant, annotation: UplcAnnotation = UplcAnnotation.empty) extends Term
    case Builtin(bn: DefaultFun, annotation: UplcAnnotation = UplcAnnotation.empty) extends Term
    case Error(annotation: UplcAnnotation = UplcAnnotation.empty) extends Term
    case Constr(
        tag: Word64,
        args: immutable.List[Term],
        annotation: UplcAnnotation = UplcAnnotation.empty
    )
    case Case(
        arg: Term,
        cases: immutable.List[Term],
        annotation: UplcAnnotation = UplcAnnotation.empty
    )

    /** Backwards-compatible accessor for the source position. */
    final def sourcePos: ScalusSourcePos = annotation.pos

    /** Returns a copy of this term with the given annotation. */
    def withAnnotation(ann: UplcAnnotation): Term = this match
        case t: Var     => t.copy(annotation = ann)
        case t: LamAbs  => t.copy(annotation = ann)
        case t: Apply   => t.copy(annotation = ann)
        case t: Force   => t.copy(annotation = ann)
        case t: Delay   => t.copy(annotation = ann)
        case t: Const   => t.copy(annotation = ann)
        case t: Builtin => t.copy(annotation = ann)
        case t: Error   => t.copy(annotation = ann)
        case t: Constr  => t.copy(annotation = ann)
        case t: Case    => t.copy(annotation = ann)

    /** Returns a copy of this term with the given source position. */
    def withPos(pos: ScalusSourcePos): Term = withAnnotation(UplcAnnotation(pos))

    /** Sets the annotation on this term and recursively on subterms, but only where the position is
      * currently empty. Recursion stops at terms that already have a position.
      *
      * Keys on the position alone, and keeps a `functionName` the term already carries: lowering
      * stamps the enclosing function on terms that have no position of their own, and those still
      * need a position. Keying on whole-annotation emptiness would treat them as already annotated
      * and stop the recursion into their whole subtree.
      */
    def withAnnotationIfEmpty(ann: UplcAnnotation): Term =
        if !annotation.pos.isEmpty then this
        else
            val self =
                if annotation.functionName.isEmpty then ann
                else annotation.copy(pos = ann.pos)
            this match
                case t: Var => t.copy(annotation = self)
                case t: LamAbs =>
                    t.copy(term = t.term.withAnnotationIfEmpty(ann), annotation = self)
                case t: Apply =>
                    t.copy(
                      f = t.f.withAnnotationIfEmpty(ann),
                      arg = t.arg.withAnnotationIfEmpty(ann),
                      annotation = self
                    )
                case t: Force => t.copy(term = t.term.withAnnotationIfEmpty(ann), annotation = self)
                case t: Delay => t.copy(term = t.term.withAnnotationIfEmpty(ann), annotation = self)
                case t: Const => t.copy(annotation = self)
                case t: Builtin => t.copy(annotation = self)
                case t: Error   => t.copy(annotation = self)
                case t: Constr =>
                    t.copy(args = t.args.map(_.withAnnotationIfEmpty(ann)), annotation = self)
                case t: Case =>
                    t.copy(
                      arg = t.arg.withAnnotationIfEmpty(ann),
                      cases = t.cases.map(_.withAnnotationIfEmpty(ann)),
                      annotation = self
                    )

    /** Sets the source position on this term and recursively on subterms, but only where the
      * position is currently empty. Recursion stops at terms that already have a position.
      */
    def withPosIfEmpty(pos: ScalusSourcePos): Term = withAnnotationIfEmpty(UplcAnnotation(pos))

    /** Bottom-up pass: gives every un-annotated subterm the annotation of its nearest annotated
      * *descendant*, and returns that representative annotation for this subtree (its own if
      * annotated, else the first annotated child, preferring the function/scrutinee side).
      *
      * This is the main filler for lowered code: annotations sit on the leaves (the `Var`/`Const`/
      * `Builtin` a value references), while the `Apply`/`Case`/`Constr` spine that combines them is
      * built un-annotated. A spine node here inherits the location and enclosing function name of
      * what it operates on – e.g. an application inherits the annotation of the function being
      * applied – so its cost is attributed to that code rather than vanishing.
      *
      * Fields are filled independently and an existing one is never overwritten: a term that
      * lowering stamped with its enclosing function name (but no position) still gets a position,
      * and keeps its own name.
      */
    private[scalus] def fillEmptyAnnotationsBottomUp: (Term, UplcAnnotation) =
        // Resolve each candidate's effective position first (a synthetic compile-boundary root
        // becomes the real user call it was inlined from), then take the first candidate that
        // resolves to a real position – so provenance wins over the structural descendant/ancestor
        // fallback. The winner's *whole* annotation becomes the representative, so a filled node's
        // function name always describes the same code as its position.
        def firstNonEmpty(as: UplcAnnotation*): UplcAnnotation =
            as.iterator
                .map { a =>
                    val p = a.pos.effectivePos
                    if p eq a.pos then a else a.copy(pos = p)
                }
                .find(!_.pos.isEffectivelyEmpty)
                .getOrElse(UplcAnnotation.empty)
        this match
            case t: Var     => (t, t.annotation)
            case t: Const   => (t, t.annotation)
            case t: Builtin => (t, t.annotation)
            case t: Error   => (t, t.annotation)
            case t: LamAbs =>
                val (b, ba) = t.term.fillEmptyAnnotationsBottomUp
                val rep = firstNonEmpty(t.annotation, ba)
                val ann = Term.fillEmptyFields(t.annotation, rep)
                (
                  if (b eq t.term) && (ann eq t.annotation) then t
                  else t.copy(term = b, annotation = ann),
                  rep
                )
            case t: Force =>
                val (b, ba) = t.term.fillEmptyAnnotationsBottomUp
                val rep = firstNonEmpty(t.annotation, ba)
                val ann = Term.fillEmptyFields(t.annotation, rep)
                (
                  if (b eq t.term) && (ann eq t.annotation) then t
                  else t.copy(term = b, annotation = ann),
                  rep
                )
            case t: Delay =>
                val (b, ba) = t.term.fillEmptyAnnotationsBottomUp
                val rep = firstNonEmpty(t.annotation, ba)
                val ann = Term.fillEmptyFields(t.annotation, rep)
                (
                  if (b eq t.term) && (ann eq t.annotation) then t
                  else t.copy(term = b, annotation = ann),
                  rep
                )
            case t: Apply =>
                val (f, fa) = t.f.fillEmptyAnnotationsBottomUp
                val (arg, aa) = t.arg.fillEmptyAnnotationsBottomUp
                val rep = firstNonEmpty(t.annotation, fa, aa)
                val ann = Term.fillEmptyFields(t.annotation, rep)
                (
                  if (f eq t.f) && (arg eq t.arg) && (ann eq t.annotation) then t
                  else t.copy(f = f, arg = arg, annotation = ann),
                  rep
                )
            case t: Constr =>
                val processed = t.args.map(_.fillEmptyAnnotationsBottomUp)
                val rep = firstNonEmpty((t.annotation +: processed.map(_._2))*)
                val ann = Term.fillEmptyFields(t.annotation, rep)
                val args = processed.map(_._1)
                (
                  if args.corresponds(t.args)(_ eq _) && (ann eq t.annotation) then t
                  else t.copy(args = args, annotation = ann),
                  rep
                )
            case t: Case =>
                val (arg, aa) = t.arg.fillEmptyAnnotationsBottomUp
                val processed = t.cases.map(_.fillEmptyAnnotationsBottomUp)
                val rep = firstNonEmpty((t.annotation +: aa +: processed.map(_._2))*)
                val ann = Term.fillEmptyFields(t.annotation, rep)
                val cases = processed.map(_._1)
                (
                  if (arg eq t.arg) && cases.corresponds(t.cases)(_ eq _) && (ann eq t.annotation)
                  then t
                  else t.copy(arg = arg, cases = cases, annotation = ann),
                  rep
                )

    /** Top-down pass: stamps every un-annotated subterm with the annotation of its nearest
      * enclosing annotated ancestor (`inherited` at the root). Annotated subterms keep what they
      * have and become the inherited annotation for their descendants; as in the bottom-up pass,
      * position and function name are filled independently and never overwritten.
      *
      * This completes [[fillEmptyAnnotationsBottomUp]]: per-value stamping during lowering can only
      * place an annotation a lowered value actually knows, but many `Apply`/`Let` SIR nodes carry
      * no position at all (the plugin doesn't stamp them), so the spines they build stay
      * un-annotated. Here those nodes inherit the source location of the surrounding code – which
      * is exactly what profiling and source traces should attribute their cost to.
      */
    private[scalus] def fillEmptyAnnotationsTopDown(inherited: UplcAnnotation): Term =
        // What this term ends up with is also what its descendants inherit: its own fields where it
        // has them, the ancestor's where it does not.
        val selfAnn = Term.fillEmptyFields(annotation, inherited)
        this match
            case t: Var     => if selfAnn eq t.annotation then t else t.copy(annotation = selfAnn)
            case t: Const   => if selfAnn eq t.annotation then t else t.copy(annotation = selfAnn)
            case t: Builtin => if selfAnn eq t.annotation then t else t.copy(annotation = selfAnn)
            case t: Error   => if selfAnn eq t.annotation then t else t.copy(annotation = selfAnn)
            case t: LamAbs =>
                val b = t.term.fillEmptyAnnotationsTopDown(selfAnn)
                if (selfAnn eq t.annotation) && (b eq t.term) then t
                else t.copy(term = b, annotation = selfAnn)
            case t: Force =>
                val b = t.term.fillEmptyAnnotationsTopDown(selfAnn)
                if (selfAnn eq t.annotation) && (b eq t.term) then t
                else t.copy(term = b, annotation = selfAnn)
            case t: Delay =>
                val b = t.term.fillEmptyAnnotationsTopDown(selfAnn)
                if (selfAnn eq t.annotation) && (b eq t.term) then t
                else t.copy(term = b, annotation = selfAnn)
            case t: Apply =>
                val f = t.f.fillEmptyAnnotationsTopDown(selfAnn)
                val arg = t.arg.fillEmptyAnnotationsTopDown(selfAnn)
                if (selfAnn eq t.annotation) && (f eq t.f) && (arg eq t.arg) then t
                else t.copy(f = f, arg = arg, annotation = selfAnn)
            case t: Constr =>
                val args = t.args.map(_.fillEmptyAnnotationsTopDown(selfAnn))
                if (selfAnn eq t.annotation) && args.corresponds(t.args)(_ eq _) then t
                else t.copy(args = args, annotation = selfAnn)
            case t: Case =>
                val arg = t.arg.fillEmptyAnnotationsTopDown(selfAnn)
                val cases = t.cases.map(_.fillEmptyAnnotationsTopDown(selfAnn))
                if (selfAnn eq t.annotation) && (arg eq t.arg) && cases.corresponds(t.cases)(_ eq _)
                then t
                else t.copy(arg = arg, cases = cases, annotation = selfAnn)

    /** Bottom-up position fill: see [[fillEmptyAnnotationsBottomUp]], of which this is the
      * position-only view. Returns the representative position of this subtree.
      */
    def fillEmptyPosBottomUp: (Term, ScalusSourcePos) =
        val (t, rep) = fillEmptyAnnotationsBottomUp
        (t, rep.pos)

    /** Top-down position fill: see [[fillEmptyAnnotationsTopDown]], of which this is the
      * position-only view. The root inherits `inherited` and no function name.
      */
    def fillEmptyPosTopDown(inherited: ScalusSourcePos): Term =
        fillEmptyAnnotationsTopDown(UplcAnnotation(inherited))

    /** Applies the argument to the term. */
    infix def $(rhs: Term): Term = Term.Apply(this, rhs)

    /** Forces the term. */
    def unary_! : Term = Term.Force(this)

    /** Delays the term. */
    def unary_~ : Term = Term.Delay(this)

    /** Splits an application spine: `[[[f a] b] c]` gives `(f, List(a, b, c))`. Walks down the
      * spine and prepends each argument, so it is linear in the number of arguments and does not
      * recurse.
      */
    def applyToList: (Term, immutable.List[Term]) = {
        var head = this
        var args: immutable.List[Term] = Nil
        while head.isInstanceOf[Term.Apply] do
            val app = head.asInstanceOf[Term.Apply]
            args = app.arg :: args
            head = app.f
        (head, args)
    }

    /** True if this term contains a `constr` or `case` node anywhere, i.e. it needs UPLC 1.1.0. */
    def usesConstrOrCase: Boolean = this.exists {
        case _: Term.Constr | _: Term.Case => true
        case _                             => false
    }

    def collectBuiltins: Set[DefaultFun] = {
        val builtins = Set.newBuilder[DefaultFun]
        this.foreach {
            case Term.Builtin(bn, _) => builtins += bn
            case _                   => ()
        }
        builtins.result()
    }

    override def toString: String = this match
        case Var(name, _)          => s"Var(NamedDeBruijn(\"${name.name}\"))"
        case LamAbs(name, term, _) => s"LamAbs(\"$name\", $term)"
        case Apply(f, arg, _)      => s"Apply($f, $arg)"
        case Force(term, _)        => s"Force($term)"
        case Delay(term, _)        => s"Delay($term)"
        case Const(const, _)       => s"Const($const)"
        case Builtin(bn, _)        => s"Builtin($bn)"
        case Error(_)              => "Error"
        case Constr(tag, args, _)  => s"Constr($tag, ${args.mkString(", ")})"
        case Case(arg, cases, _)   => s"Case($arg, ${cases.mkString(", ")})"

    /** Alpha-equivalence check between two terms.
      *
      * @note
      *   This method assumes that the terms are debruijn-indexed properly. Call
      *   [[DeBruijn.deBruijnTerm]] before using this method to ensure correct indexing.
      */
    @targetName("alphaEq")
    infix def α_==(that: Term): Boolean = {
        def eqName(n1: NamedDeBruijn, n2: NamedDeBruijn): Boolean =
            assert(n1.index != 0)
            assert(n2.index != 0)
            n1.index == n2.index

        def equals(self: Term, other: Term): Boolean = (self, other) match
            case (Var(n1, _), Var(n2, _))               => eqName(n1, n2)
            case (LamAbs(n1, t1, _), LamAbs(n2, t2, _)) => equals(t1, t2)
            case (Apply(f1, a1, _), Apply(f2, a2, _))   => equals(f1, f2) && equals(a1, a2)
            case (Force(t1, _), Force(t2, _))           => equals(t1, t2)
            case (Delay(t1, _), Delay(t2, _))           => equals(t1, t2)
            case (Const(c1, _), Const(c2, _))           => c1 == c2
            case (Builtin(b1, _), Builtin(b2, _))       => b1 == b2
            case (Error(_), Error(_))                   => true
            case (Constr(tag1, args1, _), Constr(tag2, args2, _)) =>
                tag1 == tag2 && args1.size == args2.size && args1
                    .zip(args2)
                    .forall((t1, t2) => equals(t1, t2))
            case (Case(arg1, cases1, _), Case(arg2, cases2, _)) =>
                equals(arg1, arg2) && cases1.size == cases2.size && cases1
                    .zip(cases2)
                    .forall((t1, t2) => equals(t1, t2))
            case _ => false

        equals(this, that)
    }

    /** Position-ignoring structural equality. Like `α_==` but works on named terms too and ignores
      * annotation fields.
      */
    infix def ~=~(that: Term): Boolean = (this, that) match
        case (Var(n1, _), Var(n2, _))               => n1 == n2
        case (LamAbs(n1, t1, _), LamAbs(n2, t2, _)) => n1 == n2 && (t1 ~=~ t2)
        case (Apply(f1, a1, _), Apply(f2, a2, _))   => (f1 ~=~ f2) && (a1 ~=~ a2)
        case (Force(t1, _), Force(t2, _))           => t1 ~=~ t2
        case (Delay(t1, _), Delay(t2, _))           => t1 ~=~ t2
        case (Const(c1, _), Const(c2, _))           => c1 == c2
        case (Builtin(b1, _), Builtin(b2, _))       => b1 == b2
        case (Error(_), Error(_))                   => true
        case (Constr(t1, a1, _), Constr(t2, a2, _)) =>
            t1 == t2 && a1.size == a2.size && a1.zip(a2).forall(_ ~=~ _)
        case (Case(a1, c1, _), Case(a2, c2, _)) =>
            (a1 ~=~ a2) && c1.size == c2.size && c1.zip(c2).forall(_ ~=~ _)
        case _ => false

    /** Position-ignoring structural inequality. Negation of `~=~`. */
    infix def ~!=~(that: Term): Boolean = !(this ~=~ that)

    /** Pretty-print the term. */
    def pretty: Doc = Pretty[Term].pretty(this, Style.Normal)

    /** Pretty-print the term with XTerm syntax highlighting. */
    def prettyXTerm: Doc = Pretty[Term].pretty(this, Style.XTerm)

    /** Show the term as a string. */
    def show: String = pretty.render(TermPrinter.DefaultRenderWidth)

    /** Show the term as a string with XTerm syntax highlighting. */
    def showHighlighted: String = prettyXTerm.render(TermPrinter.DefaultRenderWidth)

    /** Show the term as a short string (truncated to 60 chars, first line only). */
    def showShort: String = Term.truncateForDisplay(pretty.render(100), 60)

    /** Evaluate the term using the given VM, as a term of a program of
      * [[PlutusCoreVersion.latest]].
      * @note
      *   This method just runs the CEK machine on the term. It does not follow Plutus specification
      *   like CIP-117
      *
      * @throws RuntimeException
      *   on evaluation error
      */
    def evaluate(using vm: PlutusVM): Term =
        vm.evaluateDeBruijnedTerm(DeBruijn.deBruijnTerm(this))

    /** Evaluate the term using the given VM, as a term of a program of
      * [[PlutusCoreVersion.latest]].
      * @note
      *   This method just runs the CEK machine on the term. It does not follow Plutus specification
      *   like CIP-117
      *
      * @return
      *   [[scalus.uplc.eval.Result]] with the evaluation result and the spent budget
      */
    def evaluateDebug(using vm: PlutusVM): Result =
        val spenderLogger = TallyingBudgetSpenderLogger(CountingBudgetSpender())
        try
            val result = vm.evaluateDeBruijnedTerm(
              DeBruijn.deBruijnTerm(this),
              spenderLogger,
              spenderLogger,
              tracing = true
            )
            Result.Success(
              result,
              spenderLogger.getSpentBudget,
              spenderLogger.costs.toMap,
              spenderLogger.getLogs.toSeq
            )
        catch
            case e: Exception =>
                Result.Failure(
                  e,
                  spenderLogger.getSpentBudget,
                  spenderLogger.costs.toMap,
                  spenderLogger.getLogs.toSeq
                )

    /** Evaluate the term with profiling enabled.
      *
      * Like [[evaluateDebug]] but also collects profiling data by source location and function.
      * Access profiling data via `result.profile`.
      *
      * @note
      *   This method just runs the CEK machine on the term. It does not follow Plutus specification
      *   like CIP-117
      *
      * @return
      *   [[scalus.uplc.eval.Result]] with `profile` set to `Some(profilingData)`
      */
    def evaluateProfile(using vm: PlutusVM): Result =
        vm.evaluateDeBruijnedTermProfile(DeBruijn.deBruijnTerm(this))

    /** Wrap the term in a Plutus V1 program at the lowest UPLC version that can carry it (1.1.0 if
      * it uses `constr`/`case`, else 1.0.0). See `Program.minVersionFor`. For a term compiled for
      * protocol version 12, use `Program.plutusV1(term, protocolVersion)`: a `case` on `Data` needs
      * 1.2.0.
      */
    def plutusV1: Program = Program.plutusV1(this)

    /** Wrap the term in a Plutus V2 program at the lowest UPLC version that can carry it (1.1.0 if
      * it uses `constr`/`case`, else 1.0.0). See `Program.minVersionFor`. For a term compiled for
      * protocol version 12, use `Program.plutusV2(term, protocolVersion)`: a `case` on `Data` needs
      * 1.2.0.
      */
    def plutusV2: Program = Program.plutusV2(this)

    /** Wrap the term in a Plutus V3 program of 1.1.0. For a term compiled for protocol version 12,
      * use `Program.plutusV3(term, protocolVersion)`: a `case` on `Data` needs 1.2.0.
      */
    def plutusV3: Program = Program.plutusV3(this)

object Term {

    /** Returns `own` with each of its empty fields filled from `rep`, leaving the fields it already
      * has untouched. Used by both annotation fill passes, so they never overwrite anything the
      * lowering knew: a term stamped with only its enclosing function name gains a position, and a
      * term that has a position of its own keeps it.
      *
      * Returns `own` itself (reference-equal) when there is nothing to fill, so callers can detect
      * that with `eq` and keep the node as is instead of rebuilding it.
      */
    private def fillEmptyFields(own: UplcAnnotation, rep: UplcAnnotation): UplcAnnotation =
        val fillPos = own.pos.isEffectivelyEmpty && !rep.pos.isEffectivelyEmpty
        val fillName = own.functionName.isEmpty && rep.functionName.nonEmpty
        if !fillPos && !fillName then own
        else
            UplcAnnotation(
              if fillPos then rep.pos else own.pos,
              if fillName then rep.functionName else own.functionName
            )

    /** Truncate a string to a maximum length, showing only first line if multiline */
    private[uplc] def truncateForDisplay(s: String, maxLength: Int = 60): String =
        val firstLine = s.linesIterator.nextOption().getOrElse("")
        if firstLine.length <= maxLength then firstLine
        else firstLine.take(maxLength) + "..."

    extension (sc: StringContext)
        /** Creates a variable term.
          * @param args
          *   the arguments
          * @example
          *   {{{
          *   val idx = 0
          *   vr"foo${idx}" == Var(NamedDeBruijn("foo0"))
          *   }}}
          */
        def vr(args: Any*): Term = Term.Var(NamedDeBruijn(sc.s(args*)))

    extension [A: Constant.LiftValue](a: A)
        def asTerm: Term = Term.Const(summon[Constant.LiftValue[A]].lift(a))

    def λ(name: String, names: String*)(term: Term): Term = lam(name, names*)(term)
    def lam(name: String, names: String*)(term: Term): Term =
        names.view.prepended(name).foldRight(term)(Term.LamAbs(_, _))

    /** A lambda over a computed list of names. An empty list gives `term` itself.
      * @example
      *   {{{lam(Seq("a", "b"))(body) == lam("a", "b")(body)}}}
      */
    def lam(names: Seq[String])(term: Term): Term = names.foldRight(term)(Term.LamAbs(_, _))

    /** Binds `value` to `name` in `body`: `[(lam name body) value]`. Refer to it with `vr(name)`.
      * @example
      *   {{{let("x", 1.asTerm)(AddInteger $ vr"x" $ vr"x")}}}
      */
    def let(name: String, value: Term)(body: Term): Term = Term.LamAbs(name, body) $ value

    /** Nested [[let]]s, in order: a value sees the names before it.
      * @example
      *   {{{lets("x" -> 1.asTerm, "y" -> vr"x")(body) == let("x", 1.asTerm)(let("y", vr"x")(body))}}}
      */
    def lets(bindings: (String, Term)*)(body: Term): Term =
        bindings.foldRight(body) { case ((name, value), rest) => let(name, value)(rest) }

    /** `(case scrutinee branch0 branch1 ...)`. On a `bool` the branches are `(False, True)`. */
    def caseOf(scrutinee: Term)(branches: Term*): Term = Term.Case(scrutinee, branches.toList)

    /** `(constr tag arg0 arg1 ...)`. The tag must not be negative. */
    def constr(tag: Int, args: Term*): Term = {
        require(tag >= 0, s"constr tag must not be negative: $tag")
        Term.Constr(Word64(tag.toLong), args.toList)
    }

    /** `(constr 0 arg0 arg1 ...)`: a product, or the arguments of a `case` call. */
    def constr0(args: Term*): Term = Term.Constr(Word64.Zero, args.toList)

    /** Converts a lambda value of type [[Term]] => [[Term]] into a UPLC [[LamAbs]] term expression.
      *
      * A lambda argument `x` becomes a `Term.Var(NamedDeBruijn("x"))`` variable in the UPLC term.
      *
      * @example
      *   {{{λ(x => x $ x)}}}
      */
    inline def λ(inline f: Term => Term): Term = ${ Macros.lamTermMacro('f) }
    def vr(name: String): Term = Term.Var(NamedDeBruijn(name))

    /** Parse UPLC term from string using the default version (1, 1, 0) */
    def parseUplc(s: String): Either[String, Term] = UplcParser().parseTerm(s)

    /** Parse UPLC term from string using a specific version */
    def parseUplc(s: String, version: (Int, Int, Int)): Either[String, Term] =
        UplcParser(version).parseTerm(s)

    given Flat[Term] with
        val termTagWidth = 4
        def bitSize(a: Term): Int = a match
            case Var(name, _) =>
                // in Plutus See Note [Index (Word64) (de)serialized through Natural]
                if name.index < 0 then
                    throw new IllegalArgumentException(
                      s"Cannot serialize UPLC Var with negative de Bruijn index. " +
                          s"Variable '${name.name}' has index ${name.index}, which indicates an unbound/free variable. " +
                          s"This usually means the variable is not properly bound in the scope."
                    )
                termTagWidth + summon[Flat[Word64]].bitSize(Word64(name.index))
            case Const(c, _)     => termTagWidth + flatConstant.bitSize(c)
            case Apply(f, x, _)  => termTagWidth + bitSize(f) + bitSize(x)
            case LamAbs(x, t, _) => termTagWidth + bitSize(t)
            case Force(term, _)  => termTagWidth + bitSize(term)
            case Delay(term, _)  => termTagWidth + bitSize(term)
            case Builtin(bn, _)  => termTagWidth + summon[Flat[DefaultFun]].bitSize(bn)
            case Error(_)        => termTagWidth
            case Constr(tag, args, _) =>
                termTagWidth + summon[Flat[Word64]].bitSize(tag) + summon[Flat[List[Term]]]
                    .bitSize(args)
            case Case(arg, cases, _) =>
                termTagWidth + bitSize(arg) + summon[Flat[List[Term]]].bitSize(cases)

        def encode(a: Term, enc: EncoderState): Unit =
            a match
                case Term.Var(name, _) =>
                    if name.index < 0 then
                        throw new IllegalArgumentException(
                          s"Cannot serialize UPLC Var with negative de Bruijn index. " +
                              s"Variable '${name.name}' has index ${name.index}, which indicates an unbound/free variable. " +
                              s"This usually means the variable is not properly bound in the scope."
                        )
                    enc.bits(termTagWidth, 0)
                    summon[Flat[Word64]].encode(Word64(name.index), enc)
                case Term.Delay(term, _) =>
                    enc.bits(termTagWidth, 1)
                    encode(term, enc)
                case Term.LamAbs(name, term, _) =>
                    enc.bits(termTagWidth, 2)
                    encode(term, enc)
                case Term.Apply(f, arg, _) =>
                    enc.bits(termTagWidth, 3)
                    encode(f, enc); encode(arg, enc)
                case Term.Const(const, _) =>
                    enc.bits(termTagWidth, 4)
                    flatConstant.encode(const, enc)
                case Term.Force(term, _) =>
                    enc.bits(termTagWidth, 5)
                    encode(term, enc)
                case Term.Error(_) =>
                    enc.bits(termTagWidth, 6)
                case Term.Builtin(bn, _) =>
                    enc.bits(termTagWidth, 7)
                    flat.encode(bn, enc)
                case Constr(tag, args, _) =>
                    enc.bits(termTagWidth, 8)
                    flat.encode(tag, enc)
                    flat.encode(args, enc)
                case Case(arg, cases, _) =>
                    enc.bits(termTagWidth, 9)
                    flat.encode(arg, enc)
                    flat.encode(cases, enc)

        def decode(decoder: DecoderState): Term =
            val tag = decoder.bits8(termTagWidth)
            tag match
                case 0 =>
                    // Plutus decodes any 64-bit index; one out of scope fails only at the scope
                    // check. An index above Int.MaxValue can never be in scope, so it becomes
                    // Int.MaxValue, which the scope check rejects too. Keeping the low 32 bits
                    // (`toInt`) turned 2^32 + 1 into 1, an index in scope under one binder.
                    val index64 = summon[Flat[Word64]].decode(decoder).value
                    val index =
                        if index64 < 0 || index64 > Int.MaxValue then Int.MaxValue
                        else index64.toInt
                    val name = s"i$index"
                    Term.Var(NamedDeBruijn(name, index))
                case 1 =>
                    val term = decode(decoder)
                    Term.Delay(term)
                case 2 =>
                    val term = decode(decoder)
                    // in plutus-core it's super-duper over complicated, but it all boils down to this
                    // https://github.com/input-output-hk/plutus/blob/a56c96598b4b25c9e28215214d25189331087244/plutus-core/plutus-core/src/PlutusCore/Flat.hs#L357
                    Term.LamAbs("i0", term)
                case 3 =>
                    val f = decode(decoder)
                    val arg = decode(decoder)
                    Term.Apply(f, arg)
                case 4 =>
                    Term.Const(flatConstant.decode(decoder))
                case 5 =>
                    val term = decode(decoder)
                    Term.Force(term)
                case 6 =>
                    Term.Error()
                case 7 =>
                    Term.Builtin(flat.decode(decoder))
                case 8 =>
                    Term.Constr(
                      tag = flat.decode(decoder),
                      args = flat.decode(decoder)
                    )
                case 9 =>
                    Term.Case(arg = decode(decoder), cases = flat.decode(decoder))
                case invalid =>
                    throw new FlatDecodingError(s"Invalid term tag: $invalid")

    /** Pretty[Term] instance with rainbow brackets based on nesting depth */
    given Pretty[Term] with
        def pretty(term: Term, style: Style): Doc =
            TermPrinter.prettySanitized(TermSanitizer.sanitizeNames(term), style, (_, d) => d)

}

/** Pretty-printer for [[Term]] with a per-node decorator hook.
  *
  * This is the implementation behind `given Pretty[Term]`, exposed so callers that need to attach
  * extra information to individual nodes (source positions, cost annotations, ...) can reuse the
  * exact same layout.
  */
private[scalus] object TermPrinter {
    import Term.*

    /** The width `Term.show` and `Program.show` render at. `UplcSourceMapRenderer` must use the
      * same width — its documented invariant is that the `.uplc.json` text equals `term.show` — so
      * it references this constant instead of repeating the literal.
      */
    val DefaultRenderWidth = 80

    /** Pretty-print an already-sanitized term, passing every printed node's Doc through `decorate`.
      *
      * `(term, doc) => doc` reproduces `Term.pretty` exactly. Inner `Apply` nodes of a flattened
      * application chain are not printed individually and are not decorated.
      *
      * @param term
      *   a term whose names are already sanitized (see [[TermSanitizer.sanitizeNames]]); this
      *   method does not sanitize
      * @param style
      *   plain or XTerm-highlighted output
      * @param decorate
      *   applied to the Doc of every printed node, together with that node
      */
    def prettySanitized(term: Term, style: Style, decorate: (Term, Doc) => Doc): Doc =
        prettyTermWithDepth(term, style, depth = 0, decorate)

    private def prettyTermWithDepth(
        term: Term,
        style: Style,
        depth: Int,
        decorate: (Term, Doc) => Doc
    ): Doc =
        import Pretty.{kw, rainbowChar}

        // Local extension that captures 'style' from enclosing scope
        extension (d: Doc)
            def styled(s: paiges.Style): Doc =
                if style == Style.XTerm then d.style(s) else d

        val doc = term match
            case Var(name, _) => text(name.name)

            case LamAbs(name, body, _) =>
                // (lam name body) with rainbow parens at current depth
                val openP = rainbowChar('(', depth, style)
                val closeP = rainbowChar(')', depth, style)
                val prefix = openP + kw("lam", style) & text(name)
                ((prefix / prettyTermWithDepth(body, style, depth + 1, decorate))
                    .nested(2)
                    .grouped + closeP).grouped

            case a @ Apply(_, _, _) =>
                // [f arg1 arg2 ...] with rainbow brackets
                val (t, args) = a.applyToList
                val openB = rainbowChar('[', depth, style)
                val closeB = rainbowChar(']', depth, style)
                val allTerms =
                    (t :: args).map(prettyTermWithDepth(_, style, depth + 1, decorate))
                val body = intercalate(lineOrSpace, allTerms)
                ((openB + body).nested(2).grouped + closeB).grouped

            case Force(t, _) =>
                // (force term)
                val openP = rainbowChar('(', depth, style)
                val closeP = rainbowChar(')', depth, style)
                (openP + kw("force", style) & prettyTermWithDepth(
                  t,
                  style,
                  depth + 1,
                  decorate
                )).grouped + closeP

            case Delay(t, _) =>
                // (delay term)
                val openP = rainbowChar('(', depth, style)
                val closeP = rainbowChar(')', depth, style)
                (openP + kw("delay", style) & prettyTermWithDepth(
                  t,
                  style,
                  depth + 1,
                  decorate
                )).grouped + closeP

            case Const(const, _) =>
                // (con type value) - no depth increase, leaf node
                val openP = rainbowChar('(', depth, style)
                val closeP = rainbowChar(')', depth, style)
                openP + kw("con", style) & const.pretty.styled(Fg.colorCode(64)) + closeP

            case Builtin(bn, _) =>
                val openP = rainbowChar('(', depth, style)
                val closeP = rainbowChar(')', depth, style)
                openP + kw("builtin", style) & PrettyPrinter
                    .pretty(bn)
                    .styled(Fg.colorCode(176)) + closeP

            case Error(_) =>
                kw("(error)", style)

            case Constr(tag, args, _) =>
                // (constr tag arg1 arg2 ...)
                val openP = rainbowChar('(', depth, style)
                val closeP = rainbowChar(')', depth, style)
                val argDocs = args.map(prettyTermWithDepth(_, style, depth + 1, decorate))
                // The Word64, not `tag.value`: the latter is the signed Long and printed a
                // negative tag for 2^63 and above, which no parser accepts.
                val body = kw("constr", style) & str(tag)
                if argDocs.isEmpty then openP + body + closeP
                else
                    ((openP + body & intercalate(lineOrSpace, argDocs))
                        .nested(2)
                        .grouped + closeP).grouped

            case Case(arg, cases, _) =>
                // (case scrutinee branch1 branch2 ...)
                val openP = rainbowChar('(', depth, style)
                val closeP = rainbowChar(')', depth, style)
                val argDoc = prettyTermWithDepth(arg, style, depth + 1, decorate)
                val caseDocs = cases.map(prettyTermWithDepth(_, style, depth + 1, decorate))
                val body = kw("case", style) & argDoc
                if caseDocs.isEmpty then openP + body + closeP
                else
                    ((openP + body & intercalate(lineOrSpace, caseDocs))
                        .nested(2)
                        .grouped + closeP).grouped

        decorate(term, doc)
}
