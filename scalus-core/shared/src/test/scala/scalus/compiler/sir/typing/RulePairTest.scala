package scalus.compiler.sir.typing

import org.scalatest.funsuite.AnyFunSuite
import scalus.compiler.sir.*
import scalus.compiler.sir.SIRType.{Annotated, CaseClass, FreeUnificator, SumCaseClass, TypeNonCaseModule, TypeNothing, TypeProxy, TypeVar}
import scalus.compiler.sir.typing.Fixtures.*
import scalus.uplc.{Constant, DefaultFun}

/** One accepted term and one reported term for each rule of section 8 of the design.
  *
  * spec [sir-types.test.rule-pair]
  *
  * An accepted term has no finding, or only the one implicit step that its row names. A reported
  * term has a finding of the rule. A rule that defines a type or a scope reports nothing itself:
  * its reported term is ill-typed only under that rule, and the row names the rule that reports it.
  *
  * The reported term of a rule that reads through a wrapper, `[sir-types.type.read-annotated]` and
  * `[sir-types.type.read-proxy]`, does not depend on that rule: a checker that does not read
  * through the wrapper reports it too. Only the accepted term tests such a rule.
  */
class RulePairTest extends AnyFunSuite {

    private val Data = SIRType.Data.tp

    private val letValue = "sir-types.term.let.value"
    private val varBound = "sir-types.type.var-bound"
    private val unique = "sir-types.decl.unique"
    private val listedOnly = "sir-types.cast.listed-only"
    private val externalType = "sir-types.term.external.type"

    /** `∀A. A → A` */
    private val identityType = forall(A, A ->: A)

    /** `λ[A](x: A). x` */
    private val identity = lam("x", A, v("x", A), A)

    private val someWithParent = (parent: SIRType) =>
        CaseClass(someConstr, List(Integer), Some(parent))

    private val twoFields = Fixtures.twoFields("test.TwoFields")

    /** A product declaration with no type parameter whose constructor has one. */
    private val unboxed: DataDecl = DataDecl(
      "test.Unboxed",
      List(ConstrDecl("test.Unboxed", List(field("x", A)), List(A), Nil, anns)),
      Nil,
      anns
    )

    /** A term that only declares `declarations`. */
    private def declaring(declarations: DataDecl*): SIR =
        declarations.foldRight(int(1): SIR)(SIR.Decl(_, _))

    private val library = module(
      "test.Lib$",
      Binding("test.Lib$.one", Integer, int(1)),
      Binding("test.Lib$.wide", FreeUnificator ->: Bool, SIR.Error("wide", anns))
    )

    private def external(name: String, tp: SIRType): SIR.ExternalVar =
        SIR.ExternalVar("test.Lib$", name, tp, anns)

    private def conversion(name: String, tp: SIRType): SIR.ExternalVar = {
        val module = "scalus.uplc.builtin.internal.UniversalDataConversion$"
        SIR.ExternalVar(module, s"$module.$name", tp, anns)
    }

    private def letRec(name: String, tp: SIRType, value: SIR, body: SIR): SIR =
        SIR.Let(List(Binding(name, tp, value)), body, SIR.LetFlags.Recursivity, anns)

    private def letSeq(first: Binding, second: Binding, body: SIR): SIR =
        SIR.Let(List(first, second), body, SIR.LetFlags.None, anns)

    /** `λ(t: List[Integer]). body`: a tail of the type `List[Integer]` with no upcast, which `nil`
      * of the type `Nil` needs.
      */
    private def withTail(body: SIR): SIR = lam("t", list(Integer), body)

    private val tail = v("t", list(Integer))

    /** `1 :: t` */
    private val cons = withTail(consInt(int(1), tail))

    private def select(field: String, tp: SIRType): SIR =
        withTail(SIR.Select(consInt(int(1), tail), field, tp, anns))

    private def ifThenElse(condition: AnnotatedSIR, whenTrue: AnnotatedSIR): SIR =
        SIR.IfThenElse(condition, whenTrue, int(2), Integer, anns)

    /** `λ(xs: List[Integer]). match xs { Cons[typeArgs](names) → body; Nil → 0 }` */
    private def matchList(names: List[String], typeArgs: List[SIRType], body: SIR): SIR = {
        val cons = SIR.Pattern.Constr(SIRType.List.Cons.constr, names, typeArgs)
        val nilPattern = SIR.Pattern.Constr(SIRType.List.NilConstr, Nil, Nil)
        val cases = List(SIR.Case(cons, body, anns), SIR.Case(nilPattern, int(0), anns))
        lam("xs", list(Integer), SIR.Match(v("xs", list(Integer)), cases, Integer, anns))
    }

    private val matchCons = matchList(List("h", "t"), List(Integer), int(1))

    /** `λ(n: Integer). match n { pattern → 1; _ → 0 }` */
    private def matchConst(pattern: SIR.Const): SIR = {
        val cases = List(
          SIR.Case(SIR.Pattern.Const(pattern), int(1), anns),
          SIR.Case(SIR.Pattern.Wildcard, int(0), anns)
        )
        lam("n", Integer, SIR.Match(v("n", Integer), cases, Integer, anns))
    }

    /** `λ[bound](x: source). x as target` */
    private def cast(source: SIRType, target: SIRType): SIR =
        lam("x", source, SIR.Cast(v("x", source), target, anns))

    private def checkModule(definition: Binding): Seq[Finding] =
        TypeChecker.checkModules(List(module("test.M$", definition)), Nil).findings

    private final case class Pair(
        rule: String,
        reportedBy: String,
        category: Option[Category],
        acceptedStep: Option[Category],
        accepted: () => Seq[Finding],
        reported: () => Seq[Finding]
    )

    /** @param reportedBy
      *   the rule of the finding of the reported term, when it is not `rule`
      * @param category
      *   the category of that finding, when it is an implicit step
      * @param accepted
      *   the category of the one implicit step of the accepted term, by the rule `reportedBy`, when
      *   the rule defines an upcast or an instantiation that SIR leaves implicit today
      */
    private def pair(
        rule: String,
        reportedBy: String = "",
        category: Option[Category] = None,
        accepted: Option[Category] = None
    )(acceptedTerm: => Seq[Finding])(reported: => Seq[Finding]): Pair = {
        val by = if reportedBy.isEmpty then rule else reportedBy
        Pair(
          rule,
          by,
          category,
          accepted,
          () => acceptedTerm,
          () => reported
        )
    }

    private val pairs: Seq[Pair] = Seq(
      // Section 8.1
      pair("sir-types.type.read-annotated", letValue)(
        check(flow(Annotated(Integer, anns), Integer))
      )(check(flow(Annotated(Str, anns), Integer))),
      pair("sir-types.type.read-proxy", letValue)(check(flow(proxyTo(Integer), Integer)))(
        check(flow(proxyTo(Str), Integer))
      ),
      pair("sir-types.type.proxy-filled")(check(carrying(proxyTo(Integer))))(
        check(carrying(new TypeProxy(null)))
      ),
      pair("sir-types.type.arity-datatype")(check(carrying(option(Integer))))(
        check(carrying(SumCaseClass(optionDecl, Nil)))
      ),
      pair("sir-types.type.arity-constructor")(check(carrying(some(Integer))))(
        check(carrying(CaseClass(someConstr, Nil, Some(optionDecl.tp))))
      ),
      pair("sir-types.type.var-bound")(check(carrying(A, A)))(check(carrying(A))),
      pair("sir-types.type.forall-in-arg")(check(carrying(list(Integer ->: Integer))))(
        check(carrying(list(identityType)))
      ),
      pair("sir-types.type.no-wildcard")(checkListed(typeProxy(int(1), Bool)))(
        check(carrying(FreeUnificator))
      ),
      pair("sir-types.type.no-module")(check(carrying(Integer)))(
        check(carrying(TypeNonCaseModule("test.Module")))
      ),
      pair("sir-types.type.parent-from-decl", letValue, accepted = Some(Category.Upcast))(
        check(flow(someWithParent(optionDecl.tp), option(Integer)))
      )(check(flow(someWithParent(option(Str)), option(Str)))),
      pair("sir-types.type.parent-form")(check(carrying(someWithParent(option(Integer)))))(
        check(carrying(someWithParent(option(Str))))
      ),
      pair("sir-types.type.parent-member")(check(carrying(some(Integer))))(
        check(carrying(CaseClass(declA.constructors.head, Nil, Some(declB.tp))))
      ),
      pair("sir-types.type.parent-present")(
        check(SIR.Decl(declP1, carrying(declP1.constrType("probe.P1"))))
      )(check(SIR.Decl(optionDecl, carrying(CaseClass(someConstr, List(Integer), None))))),
      // Section 8.2
      pair("sir-types.decl.each", "sir-types.decl.field-distinct")(
        check(carrying(option(Integer)))
      )(check(carrying(SumCaseClass(twoFields, Nil)))),
      pair("sir-types.decl.once", "sir-types.decl.field-distinct")(
        check(declaring(optionDecl, optionDecl))
      )(check(declaring(twoFields, twoFields))),
      pair("sir-types.decl.compare-unfolded", unique)(
        check(declaring(SIRType.List.dataDecl, listCopy(a => a)))
      )(
        check(
          declaring(
            product("test.Wrapper", Nil, field("x", Integer)),
            product("test.Wrapper", Nil, field("x", proxyTo(Str)))
          )
        )
      ),
      pair("sir-types.decl.compare-renamed", unique)(
        check(declaring(SIRType.List.dataDecl, listCopy(a => a)))
      )(
        check(
          declaring(
            product("test.Pair", List(A, B), field("a", A), field("b", B)),
            product("test.Pair", List(A, B), field("a", B), field("b", A))
          )
        )
      ),
      pair(unique)(
        check(
          declaring(
            optionDecl,
            DataDecl(optionDecl.name, optionDecl.constructors, optionDecl.typeParams, anns)
          )
        )
      )(
        check(
          declaring(
            product("test.Same", Nil, field("x", Integer)),
            product("test.Same", Nil, field("x", Str))
          )
        )
      ),
      pair("sir-types.decl.constr-unique")(
        check(SIR.Decl(declP1, carrying(declP1.constrType("probe.P1"))))
      )(
        check(
          SIR.Decl(declP1, carrying(CaseClass(constructor("probe.P1", field("a", Str)), Nil, None)))
        )
      ),
      pair("sir-types.decl.constr-owner")(
        check(
          declaring(sum("test.D1", constructor("test.B")), sum("test.D2", constructor("test.C")))
        )
      )(
        check(
          declaring(sum("test.D1", constructor("test.B")), sum("test.D2", constructor("test.B")))
        )
      ),
      pair("sir-types.decl.constr-distinct")(check(declaring(optionDecl)))(
        check(
          declaring(sum("test.Twice", constructor("test.Twice$.K"), constructor("test.Twice$.K")))
        )
      ),
      pair("sir-types.decl.field-distinct")(check(declaring(declP1)))(check(declaring(twoFields))),
      pair("sir-types.decl.field-closed")(
        check(declaring(product("test.Closed", List(A), field("x", A))))
      )(check(declaring(product("test.Open", Nil, field("x", A))))),
      pair("sir-types.decl.field-mono")(
        check(declaring(product("test.Mono", Nil, field("f", Integer ->: Integer))))
      )(check(declaring(product("test.Poly", Nil, field("f", identityType))))),
      pair("sir-types.decl.product-params")(
        check(declaring(product("test.Box", List(A), field("value", A))))
      )(check(declaring(SIRType.Varargs.dataDecl))),
      pair("sir-types.decl.tuple-product")(
        check(declaring(product("scala.Tuple2", List(A, B), field("_1", A), field("_2", B))))
      )(
        check(
          declaring(sum("test.Pairs", constructor("scala.Tuple2"), constructor("test.Pairs$.B")))
        )
      ),
      pair("sir-types.decl.parent-arity")(check(declaring(optionDecl)))(
        check(
          declaring(
            DataDecl(
              "test.Maybe",
              List(
                ConstrDecl("test.Maybe$.Some", List(field("value", A)), List(A), List(A, A), anns)
              ),
              List(B),
              anns
            )
          )
        )
      ),
      pair("sir-types.decl.parent-regular")(check(declaring(optionDecl)))(
        check(
          declaring(
            DataDecl(
              "test.Expr",
              List(ConstrDecl("test.Expr$.IntLit", Nil, Nil, List(Integer), anns)),
              List(A),
              anns
            )
          )
        )
      ),
      pair("sir-types.decl.no-existential")(check(declaring(optionDecl)))(
        check(
          declaring(
            sum(
              "test.Packed",
              ConstrDecl("test.Packed$.Pack", List(field("value", A)), List(A), Nil, anns)
            )
          )
        )
      ),
      // Section 8.3
      pair("sir-types.eq.structural", letValue)(
        check(flow(Integer ->: list(Str), Integer ->: list(Str)))
      )(check(flow(Integer ->: list(Str), Integer ->: list(Integer)))),
      pair("sir-types.eq.var", letValue)(check(flow(A, A, A)))(check(flow(A, B, A, B))),
      pair("sir-types.eq.datatype", letValue)(check(flow(list(Integer), list(Integer))))(
        check(flow(list(Integer), list(Str)))
      ),
      pair("sir-types.eq.constructor", letValue)(
        check(flow(someWithParent(optionDecl.tp), someWithParent(option(Integer))))
      )(check(flow(some(Integer), some(Str)))),
      pair("sir-types.eq.forall", letValue)(check(flow(identityType, forall(B, B ->: B))))(
        check(flow(identityType, forall(B, B ->: Integer)))
      ),
      pair("sir-types.eq.no-unifier", letValue, accepted = Some(Category.Instantiation))(
        check(flow(identityType, Integer ->: Integer))
      )(
        check(flow(identityType, Integer ->: Str))
      ),
      // Section 8.4
      pair("sir-types.upcast.nothing", letValue, accepted = Some(Category.Upcast))(
        check(flow(TypeNothing, Integer))
      )(
        check(flow(Integer, TypeNothing))
      ),
      pair("sir-types.upcast.parent", letValue, accepted = Some(Category.Upcast))(
        check(flow(some(Integer), option(Integer)))
      )(
        check(flow(some(Integer), option(Str)))
      ),
      pair("sir-types.upcast.nothing-arg", letValue, accepted = Some(Category.Upcast))(
        check(flow(SIRType.List.Nil, list(Integer)))
      )(check(flow(SIRType.List.Nil, option(Integer)))),
      // The reported term is a depth flow: the upcast relation does not accept it, so it gets the
      // category depth, not upcast.
      pair("sir-types.upcast.closed", letValue, Some(Category.Depth), Some(Category.Upcast))(
        check(flow(Fixtures.cons(Integer), list(Integer)))
      )(
        check(flow(list(some(Integer)), list(option(Integer))))
      ),
      // Section 8.5
      pair("sir-types.term.type-of", "sir-types.term.apply.argument")(
        check(
          SIR.IfThenElse(
            SIR.Not(SIR.And(bool(true), bool(false), anns), anns),
            let("x", Integer, int(1), v("x", Integer)),
            app(lam("y", Integer, v("y", Integer)), int(2), Integer),
            Integer,
            anns
          )
        )
      )(check(add(lam("x", Integer, v("x", Integer)), int(1)))),
      pair("sir-types.term.var.bound")(check(carrying(Integer)))(check(v("nowhere", Integer))),
      pair("sir-types.term.var.type")(check(carrying(Integer)))(
        check(lam("x", Str, v("x", Integer)))
      ),
      pair("sir-types.term.external.defined")(check(external("test.Lib$.one", Integer), library))(
        check(external("test.Lib$.none", Integer), library)
      ),
      pair(externalType)(check(external("test.Lib$.one", Integer), library))(
        check(external("test.Lib$.one", Str), library)
      ),
      pair("sir-types.term.external.binder-first", externalType)(
        check(let("test.Lib$.one", Str, str("a"), external("test.Lib$.one", Str)), library)
      )(check(let("test.Lib$.one", Str, str("a"), external("test.Lib$.one", Integer)), library)),
      pair("sir-types.term.const.type")(check(int(1)))(
        check(SIR.Const(Constant.String("a"), Integer, anns))
      ),
      pair("sir-types.term.builtin.type")(check(SIRBuiltins.addInteger))(
        check(SIR.Builtin(DefaultFun.AddInteger, Integer ->: Integer, anns))
      ),
      pair("sir-types.term.forall-fresh")(
        check(let("id", identityType, identity, v("id", identityType)))
      )(check(lam("x", A, lam("y", A, v("x", A), A), A))),
      pair("sir-types.term.lam.scope", varBound)(check(identity))(
        check(let("f", identityType, identity, carrying(A)))
      ),
      pair("sir-types.term.let.body", "sir-types.term.var.bound")(
        check(let("x", Integer, int(1), v("x", Integer)))
      )(check(add(let("x", Integer, int(1), v("x", Integer)), v("x", Integer)))),
      pair("sir-types.term.let.rec", "sir-types.term.var.type")(
        check(
          letRec(
            "f",
            Integer ->: Integer,
            lam("n", Integer, app(v("f", Integer ->: Integer), v("n", Integer), Integer)),
            int(1)
          )
        )
      )(check(letRec("f", Integer ->: Integer, lam("n", Integer, v("f", Integer)), int(1)))),
      pair("sir-types.term.let.seq", "sir-types.term.var.bound")(
        check(
          letSeq(Binding("a", Integer, int(1)), Binding("b", Integer, v("a", Integer)), int(1))
        )
      )(
        check(
          letSeq(Binding("a", Integer, v("b", Integer)), Binding("b", Integer, int(1)), int(1))
        )
      ),
      pair("sir-types.term.let.generalize", varBound)(
        check(let("id", identityType, lam("x", A, v("x", A)), int(1)))
      )(check(let("id", A ->: A, lam("x", A, v("x", A)), int(1)))),
      pair(letValue)(check(let("x", Integer, int(1), v("x", Integer))))(
        check(let("x", Integer, str("a"), v("x", Integer)))
      ),
      pair("sir-types.term.apply.function")(check(add(int(1), int(2))))(
        check(app(int(1), int(2), Integer))
      ),
      pair("sir-types.term.apply.argument")(check(add(int(1), int(2))))(
        check(add(str("a"), int(1)))
      ),
      pair("sir-types.term.apply.result")(check(add(int(1), int(2))))(
        check(app(app(SIRBuiltins.addInteger, int(1), Integer ->: Integer), int(2), Str))
      ),
      pair("sir-types.term.select.scrutinee")(check(select("head", Integer)))(
        check(SIR.Select(int(1), "head", Integer, anns))
      ),
      pair("sir-types.term.select.field")(check(select("head", Integer)))(
        check(select("nope", Integer))
      ),
      pair("sir-types.term.select.args")(check(select("head", Integer)))(
        check(
          lam(
            "m",
            SumCaseClass(unboxed, Nil),
            SIR.Select(v("m", SumCaseClass(unboxed, Nil)), "x", Integer, anns)
          )
        )
      ),
      pair("sir-types.term.select.type")(check(select("head", Integer)))(
        check(select("head", Str))
      ),
      pair("sir-types.term.bool-op.operand")(
        check(SIR.And(bool(true), SIR.Not(bool(false), anns), anns))
      )(check(SIR.Or(bool(true), int(1), anns))),
      pair("sir-types.term.if.condition")(check(ifThenElse(bool(true), int(1))))(
        check(ifThenElse(int(1), int(1)))
      ),
      pair("sir-types.term.if.branch")(check(ifThenElse(bool(true), int(1))))(
        check(ifThenElse(bool(true), str("a")))
      ),
      pair("sir-types.term.error.message")(check(SIR.Error(str("failed"), anns)))(
        check(SIR.Error(int(1), anns))
      ),
      pair("sir-types.term.constr.member")(check(nil))(
        check(SIR.Constr("test.Nope", SIRType.List.dataDecl, Nil, SIRType.List.Nil, anns))
      ),
      pair("sir-types.term.constr.arity")(check(cons))(check(consInt(int(1)))),
      pair("sir-types.term.constr.type")(check(cons))(
        check(
          SIR.Constr(
            SIRType.List.Cons.name,
            SIRType.List.dataDecl,
            List(int(1), nil),
            Integer,
            anns
          )
        )
      ),
      pair("sir-types.term.constr.argument")(check(cons))(
        check(consInt(str("a"), nil))
      ),
      pair("sir-types.term.match.member")(check(lam("b", declB.tp, matchB(v("b", declB.tp)))))(
        check(matchB(constr(declA, "probe.A$.Y")))
      ),
      pair("sir-types.term.match.pattern-arity")(check(matchCons))(
        check(matchList(List("h"), List(Integer), int(1)))
      ),
      pair("sir-types.term.match.pattern-args")(check(matchCons))(
        check(matchList(List("h", "t"), List(Str), int(1)))
      ),
      pair("sir-types.term.match.binding", "sir-types.term.var.type")(
        check(matchList(List("h", "t"), List(Integer), add(v("h", Integer), int(1))))
      )(check(matchList(List("h", "t"), List(Integer), add(v("h", Str), int(1))))),
      pair("sir-types.term.match.const")(check(matchConst(int(1))))(check(matchConst(str("a")))),
      pair("sir-types.term.match.branch")(check(matchCons))(
        check(matchList(List("h", "t"), List(Integer), str("a")))
      ),
      pair("sir-types.term.cast.upcast", listedOnly)(check(cast(some(Integer), option(Integer))))(
        check(cast(Integer, Bool))
      ),
      pair("sir-types.term.cast.abstraction", listedOnly)(
        check(SIR.Cast(nil, forall(A, list(A)), anns))
      )(check(SIR.Cast(int(1), forall(A, list(A)), anns))),
      pair("sir-types.term.cast.depth", category = Some(Category.Depth))(
        check(cast(some(Integer), option(Integer)))
      )(check(cast(list(TypeNothing), list(Integer)))),
      pair("sir-types.term.cast.unsafe", listedOnly)(checkListed(cast(Integer, Bool)))(
        check(cast(Integer, Bool))
      ),
      pair(listedOnly)(checkListed(cast(Integer, Bool)))(check(cast(Integer, Bool))),
      pair("sir-types.term.abstraction.scope", varBound)(
        check(SIR.Cast(SIR.Cast(nil, list(A), anns), forall(A, list(A)), anns))
      )(check(SIR.Cast(nil, list(A), anns))),
      // Section 8.6
      pair("sir-types.prim.cast-fn", listedOnly)(checkListed(typeProxy(int(1), Bool)))(
        check(typeProxy(int(1), Bool), intrinsicHelpers)
      ),
      pair("sir-types.prim.cast-fn-only", "sir-types.term.apply.argument")(
        checkListed(typeProxy(int(1), Bool))
      )(check(app(external("test.Lib$.wide", FreeUnificator ->: Bool), int(1), Bool), library)),
      pair("sir-types.prim.from-data", externalType)(
        check(lam("d", Data, app(conversion("fromData", Data ->: Integer), v("d", Data), Integer)))
      )(check(conversion("fromData", Integer ->: Integer))),
      pair("sir-types.prim.to-data", externalType)(
        check(app(conversion("toData", Integer ->: Data), int(1), Data))
      )(check(conversion("toData", Integer ->: Integer))),
      // Section 8.7
      pair("sir-types.module.definition")(
        checkModule(Binding("test.M$.f", Integer ->: Integer, lam("x", Integer, v("x", Integer))))
      )(checkModule(Binding("test.M$.f", Integer, str("a")))),
      pair("sir-types.module.generalize", varBound)(
        checkModule(Binding("test.M$.id", identityType, lam("x", A, v("x", A))))
      )(checkModule(Binding("test.M$.id", A ->: A, lam("x", A, v("x", A)))))
    )

    for row <- pairs do
        test(s"[${row.rule}] accepts a term") {
            // The verdict of an accepted term is ok, or the one implicit step that its row names.
            val expected =
                row.acceptedStep.map(c => (row.reportedBy, Verdict.ImplicitStep, Some(c)))
            val found = row.accepted().map(f => (f.rule, f.verdict, f.category))
            assert(found == expected.toList)
        }
        test(s"[${row.rule}] reports a term, by [${row.reportedBy}]") {
            val verdict = if row.category.isEmpty then Verdict.Violation else Verdict.ImplicitStep
            val expected = (row.reportedBy, verdict, row.category)
            val found = row.reported().map(f => (f.rule, f.verdict, f.category))
            assert(found.contains(expected))
        }

    test(
      "a parameter of the definition of a listed cast function can be FreeUnificator [sir-types.type.no-wildcard]"
    ) {
        val V = TypeVar("V", Some(3L))
        val value = lam("x", FreeUnificator, SIR.Error(str("typeProxy"), anns), V)
        def rules(name: String): Seq[String] = {
            val definition = Binding(name, forall(V, FreeUnificator ->: V), value)
            moduleViolations(List(module(intrinsicHelpers.name, definition)), Nil)
        }
        val wildcard = "sir-types.type.no-wildcard"
        assert(rules(typeProxyName) == Nil)
        assert(rules(s"${intrinsicHelpers.name}.other") == Seq(wildcard, wildcard))
    }

    test(
      "only the first parameter of a listed cast function can be FreeUnificator [sir-types.type.no-wildcard]"
    ) {
        // A review of 2026-12-09: the exception covered each parameter on the arrow spine.
        val V = TypeVar("V", Some(4L))
        val inner = lam("y", FreeUnificator, SIR.Error(str("typeProxy"), anns))
        val value = lam("x", FreeUnificator, inner, V)
        val tp = forall(V, FreeUnificator ->: FreeUnificator ->: V)
        val helpers = module(intrinsicHelpers.name, Binding(typeProxyName, tp, value))
        val wildcard = "sir-types.type.no-wildcard"
        assert(moduleViolations(List(helpers), Nil) == Seq(wildcard, wildcard))
    }

    test(
      "a variable with the name of a cast function is a cast function only when a listed module defines it [sir-types.type.no-wildcard]"
    ) {
        // λ(typeProxy: FreeUnificator → Integer). typeProxy, with no listed module: the parameter
        // and the variable each have a wildcard.
        val tp = FreeUnificator ->: Integer
        val term = lam(typeProxyName, tp, v(typeProxyName, tp))
        val wildcard = Seq("sir-types.type.no-wildcard", "sir-types.type.no-wildcard")
        assert(violations(term) == wildcard)
        // A listed module defines the name, but the variable names the parameter, not it.
        assert(violations(term, intrinsicHelpers) == wildcard)
    }

    /** `λ(x: Integer). x as Boolean`: an unsafe cast. */
    private val toBoolean = lam("x", Integer, SIR.Cast(v("x", Integer), Bool, anns))

    private val toBooleanName = "scalus.compiler.intrinsics.Test$.toBoolean"

    /** A listed module whose definition `toBooleanName` is `toBoolean`. */
    private val toBooleanModule = module(
      "scalus.compiler.intrinsics.Test$",
      Binding(toBooleanName, Integer ->: Bool, toBoolean)
    )

    test(
      "an unsafe cast in a linked definition of a listed module is no violation [sir-types.cast.listed-only]"
    ) {
        def rules(term: SIR): Seq[String] = violations(term, toBooleanModule)
        assert(rules(let(toBooleanName, Integer ->: Bool, toBoolean, int(1))) == Nil)
        assert(rules(let("local", Integer ->: Bool, toBoolean, int(1))) == Seq(listedOnly))
        // A review of 2026-12-09: the name of a listed module alone is no listed module.
        assert(
          violations(let(toBooleanName, Integer ->: Bool, toBoolean, int(1))) == Seq(listedOnly)
        )
        val other = "scalus.compiler.intrinsics.Test$.other"
        assert(rules(let(other, Integer ->: Bool, toBoolean, int(1))) == Seq(listedOnly))
        // A let with the name of a listed definition and another type is not that definition.
        val otherType = lam("x", Str, SIR.Cast(v("x", Str), Bool, anns))
        assert(rules(let(toBooleanName, Str ->: Bool, otherType, int(1))) == Seq(listedOnly))
    }

    test(
      "a definition of a module that is not listed is no listed definition, whatever its name [sir-types.cast.listed-only]"
    ) {
        // A review of 2026-12-12: a definition was listed when a listed module had its name.
        val other = module("test.Other$", Binding(toBooleanName, Integer ->: Bool, toBoolean))
        assert(moduleViolations(Seq(toBooleanModule), Nil) == Nil)
        assert(moduleViolations(Seq(other), Seq(toBooleanModule)) == Seq(listedOnly))
        assert(TypeChecker.checkModules(Seq(other), Seq(toBooleanModule)).trustedCasts == 0)
    }

    test("a tuple constructor in a sum declaration gives findings, not an exception") {
        // A review of 2026-12-12: `CaseClass` throws for a tuple name with a parent.
        val tuple = ConstrDecl("scala.Tuple2", Nil, Nil, Nil, anns)
        val pairs = sum("test.Pairs", tuple, constructor("test.Pairs$.Other"))
        val pairsType = SumCaseClass(pairs, Nil)
        val constructing = SIR.Decl(pairs, SIR.Constr(tuple.name, pairs, Nil, pairsType, anns))
        val matching = SIR.Decl(
          pairs,
          lam(
            "x",
            pairsType,
            SIR.Match(
              v("x", pairsType),
              List(SIR.Case(SIR.Pattern.Constr(tuple, Nil, Nil), int(1), anns)),
              Integer,
              anns
            )
          )
        )
        val tupleProduct = "sir-types.decl.tuple-product"
        assert(violations(constructing).contains(tupleProduct))
        assert(violations(matching).contains(tupleProduct))
    }

    test(
      "the findings of a declaration that a term names twice are reported once [sir-types.decl.once]"
    ) {
        val findings = check(declaring(twoFields, twoFields))
        assert(findings.map(_.rule) == Seq("sir-types.decl.field-distinct"))
    }
}
