package scalus.compiler.sir.typing

import scalus.compiler.sir.*
import scalus.compiler.sir.SIRType.{CaseClass, SumCaseClass, TypeLambda, TypeProxy, TypeVar}
import scalus.uplc.Constant

/** Hand-built declarations, types and terms for the tests of the SIR type checker. */
object Fixtures {

    val anns: AnnotationsDecl = AnnotationsDecl.empty

    val A: TypeVar = TypeVar("A", Some(1L))
    val B: TypeVar = TypeVar("B", Some(2L))
    val Integer = SIRType.Integer
    val Str = SIRType.String
    val Bool = SIRType.Boolean

    /** `∀variable. body` */
    def forall(variable: TypeVar, body: SIRType): TypeLambda = TypeLambda(List(variable), body)

    /** `Option[A]` with `Some[A](value: A)` and `None`, whose parent type argument is `Nothing`. */
    val optionDecl: DataDecl = {
        val a = TypeVar("A", Some(101L))
        val some =
            ConstrDecl("test.Option$.Some", List(TypeBinding("value", a)), List(a), List(a), anns)
        val none = ConstrDecl("test.Option$.None", Nil, Nil, List(SIRType.TypeNothing), anns)
        DataDecl("test.Option", List(some, none), List(TypeVar("A", Some(102L))), anns)
    }

    val someConstr: ConstrDecl = optionDecl.constructors.head

    def option(a: SIRType): SumCaseClass = SumCaseClass(optionDecl, List(a))

    /** `Some[a]` as the plugin stores it: the stored parent is the declaration form. */
    def some(a: SIRType): CaseClass = CaseClass(someConstr, List(a), Some(optionDecl.tp))

    def list(a: SIRType): SumCaseClass = SIRType.List(a)

    /** `Cons[a]`. Its stored parent is the parent type `List[a]`. */
    def cons(a: SIRType): CaseClass = SIRType.List.Cons(a)

    def field(name: String, tp: SIRType): TypeBinding = TypeBinding(name, tp)

    /** A product declaration: one constructor with the name of the declaration. */
    def product(name: String, typeParams: List[TypeVar], fields: TypeBinding*): DataDecl =
        DataDecl(
          name,
          List(ConstrDecl(name, fields.toList, typeParams, Nil, anns)),
          typeParams.map(param => TypeVar(param.name, param.optId.map(_ + 1000))),
          anns
        )

    /** A product declaration `name` with two fields `x`: a violation of
      * `[sir-types.decl.field-distinct]`.
      */
    def twoFields(name: String): DataDecl =
        product(name, Nil, field("x", SIRType.Integer), field("x", SIRType.Integer))

    /** A constructor with no type parameter. */
    def constructor(name: String, fields: TypeBinding*): ConstrDecl =
        ConstrDecl(name, fields.toList, Nil, Nil, anns)

    /** A declaration with no type parameter. */
    def sum(name: String, constructors: ConstrDecl*): DataDecl =
        DataDecl(name, constructors.toList, Nil, anns)

    /** A copy of `List` as the plugin makes one: other variable ids, and the tail of `Cons` is a
      * datatype type, where `SIRType.List.dataDecl` has a proxy.
      */
    def listCopy(head: TypeVar => SIRType): DataDecl = {
        val a = TypeVar("A", Some(77L))
        val fields = List(field("head", head(a)), field("tail", list(a)))
        val cons = ConstrDecl(SIRType.List.Cons.name, fields, List(a), List(a), anns)
        val name = SIRType.List.dataDecl.name
        DataDecl(name, List(SIRType.List.NilConstr, cons), List(TypeVar("A", Some(78L))), anns)
    }

    /** `Predicate[A](test: A -> Boolean)`: its parameter is not covariant. */
    val predicate: DataDecl = {
        val a = TypeVar("A", Some(111L))
        product("test.Predicate", List(a), field("test", a ->: SIRType.Boolean))
    }

    /** A product declaration `name` with one field. `fieldType` gets the type of the declaration
      * itself.
      */
    def recursive(name: String, fieldType: SIRType => SIRType): DataDecl = {
        val self = new TypeProxy(null)
        val decl = product(name, Nil, field("f", fieldType(self)))
        self.ref = SumCaseClass(decl, Nil)
        decl
    }

    // Terms

    /** `A` and `B` of the probes: declarations with different constructors. */
    val declA: DataDecl = sum("probe.A", constructor("probe.A$.X"), constructor("probe.A$.Y"))
    val declB: DataDecl = sum("probe.B", constructor("probe.B$.P"), constructor("probe.B$.Q"))

    /** `P1` and `Q1` of the probes: product declarations with the same two fields in a different
      * order.
      */
    val declP1: DataDecl =
        product("probe.P1", Nil, field("a", SIRType.Integer), field("b", SIRType.Integer))
    val declQ1: DataDecl =
        product("probe.Q1", Nil, field("b", SIRType.Integer), field("a", SIRType.Integer))

    def int(value: Int): SIR.Const = SIR.Const(Constant.Integer(value), SIRType.Integer, anns)
    def str(value: String): SIR.Const = SIR.Const(Constant.String(value), SIRType.String, anns)
    def bool(value: Boolean): SIR.Const = SIR.Const(Constant.Bool(value), SIRType.Boolean, anns)

    def v(name: String, tp: SIRType): SIR.Var = SIR.Var(name, tp, anns)

    def app(f: AnnotatedSIR, arg: AnnotatedSIR, tp: SIRType): SIR.Apply =
        SIR.Apply(f, arg, tp, anns)

    /** `λ[typeParams](name: tp). body` */
    def lam(name: String, tp: SIRType, body: SIR, typeParams: TypeVar*): SIR.LamAbs =
        SIR.LamAbs(v(name, tp), body, typeParams.toList, anns)

    def let(name: String, tp: SIRType, value: SIR, body: SIR): SIR.Let =
        SIR.Let(List(Binding(name, tp, value)), body, SIR.LetFlags.None, anns)

    /** `addInteger x y` */
    def add(x: AnnotatedSIR, y: AnnotatedSIR): SIR.Apply =
        app(app(SIRBuiltins.addInteger, x, SIRType.Integer ->: SIRType.Integer), y, SIRType.Integer)

    /** `appendString x y` */
    def appendStr(x: AnnotatedSIR, y: AnnotatedSIR): SIR.Apply =
        app(app(SIRBuiltins.appendString, x, SIRType.String ->: SIRType.String), y, SIRType.String)

    /** A constructor application of a declaration with no type parameter. */
    def constr(decl: DataDecl, name: String, args: SIR*): SIR.Constr =
        SIR.Constr(name, decl, args.toList, decl.constrType(name), anns)

    /** `Cons(args)` with the stored type `Cons[Integer]` */
    def consInt(args: SIR*): SIR.Constr = SIR.Constr(
      SIRType.List.Cons.name,
      SIRType.List.dataDecl,
      args.toList,
      cons(SIRType.Integer),
      anns
    )

    /** `Nil` with the stored type `Nil` */
    val nil: SIR.Constr =
        SIR.Constr(SIRType.List.NilConstr.name, SIRType.List.dataDecl, Nil, SIRType.List.Nil, anns)

    /** A match on `scrutinee` with one case for each constructor of `B`. */
    def matchB(scrutinee: AnnotatedSIR): SIR.Match = {
        val cases = declB.constructors.zip(List(100, 200)).map { (constructor, result) =>
            SIR.Case(SIR.Pattern.Constr(constructor, Nil, Nil), int(result), anns)
        }
        SIR.Match(scrutinee, cases, SIRType.Integer, anns)
    }

    /** `λ[bound](x: actual). let y: expected = x in y`: a value of the type `actual` where the type
      * `expected` is expected. `[sir-types.term.let.value]` compares the two types.
      */
    def flow(actual: SIRType, expected: SIRType, bound: TypeVar*): SIR =
        lam("x", actual, let("y", expected, v("x", actual), v("y", expected)), bound*)

    /** `λ[bound](x: tp). x`: a term that stores `tp` at a binder and at a variable. */
    def carrying(tp: SIRType, bound: TypeVar*): SIR = lam("x", tp, v("x", tp), bound*)

    /** A proxy that is filled with `tp`. */
    def proxyTo(tp: SIRType): TypeProxy = {
        val proxy = new TypeProxy(null)
        proxy.ref = tp
        proxy
    }

    def module(name: String, definitions: Binding*): Module =
        Module(SIRVersion, name, linked = false, requireBackend = None, defs = definitions.toList)

    val typeProxyName = "scalus.compiler.intrinsics.IntrinsicHelpers$.typeProxy"

    /** The module of the listed cast functions. Only the name and the type of `typeProxy` count.
      */
    val intrinsicHelpers: Module = {
        val target = TypeVar("V", Some(121L))
        val tp = SIRType.TypeLambda(List(target), SIRType.FreeUnificator ->: target)
        val name = "scalus.compiler.intrinsics.IntrinsicHelpers$"
        module(name, Binding(typeProxyName, tp, SIR.Error("typeProxy", anns)))
    }

    /** `typeProxy[target](argument)` as the plugin writes it. */
    def typeProxy(argument: AnnotatedSIR, target: SIRType): SIR.Apply = {
        val function = SIR.ExternalVar(
          intrinsicHelpers.name,
          typeProxyName,
          SIRType.FreeUnificator ->: target,
          anns
        )
        app(function, argument, target)
    }

    /** The name of a definition that is in no listed module. */
    val plainDefinition = "test.Main$.main"

    /** The name of a definition in a listed module. */
    val listedDefinition = "scalus.compiler.intrinsics.Test$.cast"

    /** The report of `term` as a part of a definition that is in no listed module. */
    def report(term: SIR, definitions: Module*): Report =
        TypeChecker.checkTerm(plainDefinition, term, definitions)

    /** The findings of `term` as a part of a definition that is in no listed module. */
    def check(term: SIR, definitions: Module*): Seq[Finding] = report(term, definitions*).findings

    /** The listed module of `listedDefinition`. The value of the definition does not count. */
    val listedTest: Module =
        module(
          "scalus.compiler.intrinsics.Test$",
          Binding(listedDefinition, SIRType.Integer, int(1))
        )

    /** The findings of `term` as a part of a definition in a listed module. */
    def checkListed(term: SIR): Seq[Finding] = {
        val helpers = List(intrinsicHelpers, listedTest)
        TypeChecker.checkTerm(listedDefinition, term, helpers, listed = true).findings
    }

    /** The rule of each violation of `term`, in the order of the walk. */
    def violations(term: SIR, definitions: Module*): Seq[String] =
        ruleOfEachViolation(check(term, definitions*))

    /** The rule of each violation of [[TypeChecker.checkModules]] of `modules`. */
    def moduleViolations(modules: Seq[Module], definitions: Seq[Module]): Seq[String] =
        ruleOfEachViolation(TypeChecker.checkModules(modules, definitions).findings)

    /** The rule of each violation of `findings`, in their order. */
    def ruleOfEachViolation(findings: Seq[Finding]): Seq[String] =
        findings.filter(_.verdict == Verdict.Violation).map(_.rule)

    /** The rule, the verdict and the category of each finding of `term`, in the order of the walk.
      */
    def outcome(term: SIR): Seq[(String, Verdict, Option[Category])] =
        check(term).map(finding => (finding.rule, finding.verdict, finding.category))
}
