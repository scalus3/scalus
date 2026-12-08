package scalus.compiler.sir.typing

import org.scalatest.funsuite.AnyFunSuite
import scalus.compiler.sir.*
import scalus.compiler.sir.SIRType.{Annotated, CaseClass, FreeUnificator, Fun, SumCaseClass, TypeLambda, TypeNonCaseModule, TypeNothing, TypeProxy, TypeVar}
import scalus.compiler.sir.typing.Fixtures.*

/** Sections 8.1, 8.3 and 8.4 of the design: the types, their equality and the upcast relation. */
class TypesTest extends AnyFunSuite {

    private val nilType = SIRType.List.Nil

    /** `D[D[D[…]]]`: a type that contains itself through a proxy. */
    private def selfContaining(): SIRType = {
        val proxy = new TypeProxy(null)
        val tp = list(proxy)
        proxy.ref = tp
        tp
    }

    private def rules(
        tp: SIRType,
        bound: Set[TypeVar] = Set.empty,
        sumConstructors: Set[String] = Set.empty,
        castFunction: Boolean = false
    ): List[String] = Types.defects(tp, bound, sumConstructors, castFunction).map(_.rule)

    // Section 8.3, the example table

    test("forall A. A -> A equals forall B. B -> B [sir-types.eq.forall]") {
        assert(Types.equal(forall(A, A ->: A), forall(B, B ->: B)))
    }

    test("a type variable does not equal Integer [sir-types.eq.var]") {
        assert(!Types.equal(A, Integer))
    }

    test("forall A. A -> A does not equal Integer -> String [sir-types.eq.no-unifier]") {
        assert(!Types.equal(forall(A, A ->: A), Integer ->: Str))
    }

    test("List[Integer] does not equal List[String] [sir-types.eq.datatype]") {
        assert(!Types.equal(list(Integer), list(Str)))
    }

    test(
      "List[Integer] in an Annotated wrapper equals List[Integer] [sir-types.type.read-annotated]"
    ) {
        assert(Types.equal(Annotated(list(Integer), anns), list(Integer)))
    }

    test("Some[Integer] does not equal Option[Integer] [sir-types.eq.structural]") {
        assert(!Types.equal(some(Integer), option(Integer)))
    }

    // Section 8.3, the other cases of each rule

    test("two types of one form with equal parts are equal [sir-types.eq.structural]") {
        assert(Types.equal(Integer ->: list(Str), Integer ->: list(Str)))
        assert(!Types.equal(Integer ->: list(Str), Integer ->: list(Integer)))
    }

    test("a type variable equals itself only [sir-types.eq.var]") {
        assert(Types.equal(A, TypeVar("A", Some(1L))))
        assert(!Types.equal(A, B))
        assert(!Types.equal(A, TypeVar("A", Some(99L))))
    }

    test("two copies of a declaration with one name give equal types [sir-types.eq.datatype]") {
        val copy = DataDecl(optionDecl.name, optionDecl.constructors, optionDecl.typeParams, anns)
        assert(Types.equal(SumCaseClass(copy, List(Integer)), option(Integer)))
    }

    test(
      "constructor types are equal by constructor name and arguments [sir-types.eq.constructor]"
    ) {
        val withParentType = CaseClass(someConstr, List(Integer), Some(option(Integer)))
        assert(Types.equal(some(Integer), withParentType))
        assert(!Types.equal(some(Integer), some(Str)))
        assert(!Types.equal(some(Integer), cons(Integer)))
    }

    test("a bound variable does not equal a free variable [sir-types.eq.forall]") {
        assert(!Types.equal(forall(A, A ->: B), forall(B, B ->: B)))
        assert(!Types.equal(forall(A, A ->: A), TypeLambda(List(A, B), A ->: A)))
    }

    test("a filled proxy is read through at each depth [sir-types.type.read-proxy]") {
        assert(Types.equal(proxyTo(list(Integer)), list(Integer)))
        assert(Types.equal(Integer ->: list(proxyTo(some(Str))), Integer ->: list(some(Str))))
        assert(!Types.equal(proxyTo(list(Integer)), list(Str)))
    }

    test("an Annotated wrapper is read through at each depth [sir-types.type.read-annotated]") {
        assert(Types.equal(list(Annotated(Integer, anns)) ->: Str, list(Integer) ->: Str))
        assert(!Types.equal(Annotated(Integer, anns), Str))
    }

    // Section 8.4, the example table

    test("Nothing has an upcast to Integer [sir-types.upcast.nothing]") {
        assert(Types.hasUpcast(TypeNothing, Integer))
    }

    test("Some[Integer] has an upcast to Option[Integer] [sir-types.upcast.parent]") {
        assert(Types.hasUpcast(some(Integer), option(Integer)))
    }

    test("Nil has an upcast to List[Integer] [sir-types.upcast.nothing-arg]") {
        assert(Types.hasUpcast(nilType, list(Integer)))
    }

    test("Option[Integer] has no upcast to Some[Integer] [sir-types.upcast.closed]") {
        assert(!Types.hasUpcast(option(Integer), some(Integer)))
    }

    test("List[Nothing] has no upcast to List[Integer] [sir-types.upcast.closed]") {
        assert(!Types.hasUpcast(list(TypeNothing), list(Integer)))
    }

    test("List[Some[Integer]] has no upcast to List[Option[Integer]] [sir-types.upcast.closed]") {
        assert(!Types.hasUpcast(list(some(Integer)), list(option(Integer))))
    }

    test("Cons[Nothing] has no upcast to List[Integer] [sir-types.upcast.closed]") {
        assert(!Types.hasUpcast(cons(TypeNothing), list(Integer)))
    }

    test("Integer -> Nothing has no upcast to Integer -> Integer [sir-types.upcast.closed]") {
        assert(!Types.hasUpcast(Integer ->: TypeNothing, Integer ->: Integer))
    }

    // Section 8.4, the other cases of each rule

    test("a constructor type has no upcast to another parent [sir-types.upcast.parent]") {
        assert(!Types.hasUpcast(some(Integer), option(Str)))
        assert(!Types.hasUpcast(some(Integer), list(Integer)))
    }

    test("a constructor type with no stored parent has no upcast [sir-types.upcast.parent]") {
        assert(!Types.hasUpcast(CaseClass(someConstr, List(Integer), None), option(Integer)))
    }

    test(
      "the parent type argument Nothing matches only at its own position [sir-types.upcast.nothing-arg]"
    ) {
        assert(!Types.hasUpcast(nilType, option(Integer)))
    }

    // Section 8.1

    test("the parent type comes from the parent type arguments [sir-types.type.parent-from-decl]") {
        val wrongStoredParent = CaseClass(someConstr, List(Integer), Some(option(Str)))
        assert(Types.parentType(some(Integer)).exists(Types.equal(_, option(Integer))))
        assert(Types.parentType(wrongStoredParent).exists(Types.equal(_, option(Integer))))
        assert(Types.parentType(CaseClass(someConstr, List(Integer), None)).isEmpty)
    }

    // spec [sir-types.type.arity-datatype] [sir-types.type.arity-constructor]
    // [sir-types.type.var-bound] [sir-types.type.parent-form]: the accepted side of each rule
    test("a well-formed type has no report") {
        assert(rules(forall(A, list(A) ->: some(A) ->: Integer)) == Nil)
    }

    test("an unfilled proxy is reported [sir-types.type.proxy-filled]") {
        assert(rules(list(new TypeProxy(null))) == List("sir-types.type.proxy-filled"))
        assert(rules(list(proxyTo(Integer))) == Nil)
    }

    test(
      "a datatype type with a wrong number of arguments is reported [sir-types.type.arity-datatype]"
    ) {
        assert(rules(SumCaseClass(optionDecl, Nil)) == List("sir-types.type.arity-datatype"))
        assert(rules(option(Integer)) == Nil)
    }

    test(
      "a constructor type with a wrong number of arguments is reported [sir-types.type.arity-constructor]"
    ) {
        val noArgument = CaseClass(someConstr, Nil, Some(optionDecl.tp))
        assert(rules(noArgument) == List("sir-types.type.arity-constructor"))
        assert(rules(some(Integer)) == Nil)
    }

    test("a type variable with no binder in scope is reported [sir-types.type.var-bound]") {
        assert(rules(list(A)) == List("sir-types.type.var-bound"))
        assert(rules(list(A), bound = Set(A)) == Nil)
        assert(rules(forall(A, list(A))) == Nil)
    }

    test("a forall inside a type argument is reported [sir-types.type.forall-in-arg]") {
        assert(rules(list(forall(A, A ->: A))) == List("sir-types.type.forall-in-arg"))
        assert(rules(list(Integer ->: forall(A, A))) == List("sir-types.type.forall-in-arg"))
        assert(rules(forall(A, A ->: A) ->: Integer) == Nil)
    }

    test("FreeUnificator is reported [sir-types.type.no-wildcard]") {
        assert(rules(FreeUnificator ->: Integer) == List("sir-types.type.no-wildcard"))
        assert(rules(list(FreeUnificator)) == List("sir-types.type.no-wildcard"))
    }

    test(
      "the parameter type of a listed cast function can be FreeUnificator [sir-types.type.no-wildcard]"
    ) {
        assert(rules(FreeUnificator ->: Integer, castFunction = true) == Nil)
        assert(rules(forall(A, FreeUnificator ->: A), castFunction = true) == Nil)
        assert(
          rules(Integer ->: FreeUnificator, castFunction = true) ==
              List("sir-types.type.no-wildcard")
        )
    }

    test("TypeNonCaseModule is reported [sir-types.type.no-module]") {
        assert(rules(TypeNonCaseModule("test.Module")) == List("sir-types.type.no-module"))
    }

    test(
      "the stored parent is the parent type or the declaration form [sir-types.type.parent-form]"
    ) {
        assert(rules(cons(Integer)) == Nil)
        assert(rules(nilType) == Nil)
        assert(rules(some(Integer)) == Nil)
        assert(
          rules(CaseClass(someConstr, List(Integer), Some(option(Str)))) ==
              List("sir-types.type.parent-form")
        )
        assert(
          rules(CaseClass(someConstr, List(Integer), Some(Integer))) ==
              List("sir-types.type.parent-form")
        )
    }

    test(
      "a constructor type of a sum with no stored parent is reported [sir-types.type.parent-present]"
    ) {
        val noParent = CaseClass(someConstr, List(Integer), None)
        assert(
          rules(noParent, sumConstructors = Set(someConstr.name)) ==
              List("sir-types.type.parent-present")
        )
        assert(rules(noParent) == Nil)
    }

    test("a type that contains itself gets a verdict [sir-types.check.terminates]") {
        assert(!Types.equal(selfContaining(), selfContaining()))
        assert(!Types.hasUpcast(selfContaining(), selfContaining()))
        assert(rules(selfContaining()) == List("sir-types.type.proxy-filled"))
    }

    test("a forall move of a cyclic proxy terminates [sir-types.check.terminates]") {
        // A review of 2026-12-11: prenex unfolded the proxy again at each arrow.
        val cyclic = new TypeProxy(null)
        cyclic.ref = SIRType.Integer ->: cyclic
        assert(!Types.isForallMove(cyclic, SIRType.Integer ->: SIRType.String))
    }

    test("the new variables of two bodies are the same in each run") {
        // A counter of the process gave each run other ids.
        val a = forall(A, A ->: Integer)
        val b = forall(B, B ->: Integer)
        assert(Types.bodies(a, b) == Types.bodies(a, b))
    }

    test("a new variable of two bodies is no new variable that the bodies have") {
        val inner = TypeVar("A", Some(3L))
        val tp = forall(A, forall(inner, A ->: inner))
        val (outer, _) = Types.bodies(tp, tp)
        val innerLambda = outer.asInstanceOf[TypeLambda]
        val (Fun(in, out), _) = Types.bodies(innerLambda, innerLambda): @unchecked
        assert(in != out)
    }
}
