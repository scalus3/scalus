package scalus.compiler.sir

import org.scalatest.funsuite.AnyFunSuite
import scalus.compiler.sir.SIRType.{resultType, Annotated, Fun, TypeLambda, TypeProxy}

class SIRTypeResultTypeTest extends AnyFunSuite {
    private val A = SIRType.TypeVar("A", Some(1L), SIRType.TypeVarKind.Fixed)
    private val int = SIRType.Integer
    private val bool = SIRType.Boolean
    private val anns = AnnotationsDecl.empty

    test("a function has a result for each number of arguments that it takes") {
        val tp = Fun(int, Fun(bool, A))
        assert(resultType(tp, 0) == Some(tp))
        assert(resultType(tp, 1) == Some(Fun(bool, A)))
        assert(resultType(tp, 2) == Some(A))
    }

    test("there is no result after more arguments than the function takes") {
        assert(resultType(int, 1) == None)
        assert(resultType(Fun(int, bool), 2) == None)
        assert(resultType(TypeLambda(List(A), A), 1) == None)
        assert(resultType(TypeProxy(null), 1) == None)
    }

    test("type parameters, annotations and proxies around a function are no arguments") {
        val inner = Fun(bool, A)
        for tp <- List(
              TypeLambda(List(A), Fun(int, inner)),
              Annotated(Fun(int, inner), anns),
              TypeProxy(Fun(int, inner)),
              Fun(int, TypeLambda(List(A), inner)),
              Fun(int, Annotated(inner, anns)),
              Fun(int, TypeProxy(inner))
            )
        do assert(resultType(tp, 2) == Some(A), tp.show)
    }

    test("type parameters after the last argument are not in the result") {
        val result = Annotated(SIRType.List(A), anns)
        for tp <- List(
              Fun(int, TypeLambda(List(A), result)),
              Fun(int, TypeLambda(List(A), TypeLambda(List(A), result)))
            )
        do assert(resultType(tp, 1).exists(_ eq result), tp.show)
        assert(resultType(TypeLambda(List(A), Fun(int, A)), 0) == Some(Fun(int, A)))
    }

    test("the annotation of the result type is kept") {
        val result = Annotated(SIRType.List(A), anns)
        assert(resultType(TypeLambda(List(A), Fun(A, result)), 1).exists(_ eq result))
    }
}
