package scalus.statemachine

import org.scalatest.funsuite.AnyFunSuite
import scalus.compiler.{compile, Compile, Options}
import scalus.cardano.onchain.plutus.prelude.*
import scalus.cardano.onchain.plutus.v1.PubKeyHash
import scalus.uplc.builtin.{ByteString, Data}
import scalus.uplc.builtin.Data.toData
import scalus.uplc.PlutusV3

/** Pairs of the same step, with specification clauses and without them. */
@Compile
object ClausesMachine {

    def observes(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            Spec.expects(observe(BigInt(0)).to[BigInt] > BigInt(0))
            Spec.ensures(observe(BigInt(1)).to[BigInt] > s.count)
            requireAuthorizedBy(s.owner)
            continue(s)
        }

    def observesPlain(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            requireAuthorizedBy(s.owner)
            continue(s)
        }

    /** The guarantee is of an expression with an operation in it, in the middle of the step. */
    def ensures(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            val fee = Spec.ensuring(
              if s.count > BigInt(0) then
                  requireAuthorizedBy(s.owner)
                  s.count
              else BigInt(1)
            )(fee => fee <= observe(BigInt(0)).to[BigInt])
            transfer(s.owner, fee)
            continue(s)
        }

    def ensuresPlain(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            val fee =
                if s.count > BigInt(0) then
                    requireAuthorizedBy(s.owner)
                    s.count
                else BigInt(1)
            transfer(s.owner, fee)
            continue(s)
        }

    def requires(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            Spec.expects {
                requireThat(s.count > BigInt(0))
                true
            }
            continue(s)
        }

    def total(values: List[BigInt]): BigInt = values.foldLeft(BigInt(0))(_ + _)

    def largest(values: List[BigInt]): BigInt =
        values.foldLeft(BigInt(0))((a, b) => if a > b then a else b)

    /** The clause meets the functions in another order than the code. */
    def parameter(limit: Data)(s: Data, env: Data, expected: Data): Unit = {
        Spec.expects(largest(List(limit.to[BigInt])) < total(List(limit.to[BigInt])) + BigInt(1))
        val values = List(limit.to[BigInt], BigInt(2))
        scalus.cardano.onchain.plutus.prelude.require(total(values) > BigInt(0))
        scalus.cardano.onchain.plutus.prelude.require(largest(values) > BigInt(0))
        observesIs(s, env, expected)
    }

    def parameterPlain(limit: Data)(s: Data, env: Data, expected: Data): Unit = {
        val values = List(limit.to[BigInt], BigInt(2))
        scalus.cardano.onchain.plutus.prelude.require(total(values) > BigInt(0))
        scalus.cardano.onchain.plutus.prelude.require(largest(values) > BigInt(0))
        observesPlainIs(s, env, expected)
    }

    def observesIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          observes(s.to[CounterState], env.to[Env]).toData == expected
        )

    def observesPlainIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          observesPlain(s.to[CounterState], env.to[Env]).toData == expected
        )

    def ensuresIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          ensures(s.to[CounterState], env.to[Env]).toData == expected
        )

    def ensuresPlainIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          ensuresPlain(s.to[CounterState], env.to[Env]).toData == expected
        )
}

class StepClausesSpec extends AnyFunSuite {

    given Options = Options.release.copy(sirPasses = Seq(ThreadStepContext))
    private given scalus.uplc.eval.PlutusVM = scalus.uplc.eval.PlutusVM.makePlutusV3VM()

    private val owner = PubKeyHash(ByteString.fromHex("aa" * 28))
    private val state = CounterState(owner, BigInt(4))

    private def bytes(compiled: PlutusV3[?]): String = compiled.program.cborByteString.toHex

    test("a read in a clause is no part of the script") {
        val compiled = PlutusV3.compile(ClausesMachine.observesIs)
        assert(bytes(compiled) == bytes(PlutusV3.compile(ClausesMachine.observesPlainIs)))
        // with no observations, which only the clauses read
        val env = Env(List.Nil)
        val expected = ClausesMachine.observesPlain(state, env).toData
        val result = (compiled.program $ state.toData $ env.toData $ expected).evaluateDebug
        assert(result.isSuccess, result)
    }

    test("a guarantee of an expression with an operation is no part of the script") {
        val env = Env(List(BigInt(9).toData))
        assert(
          ClausesMachine.ensures(state, env) == ClausesMachine.ensuresPlain(state, env)
        )
        assert(
          bytes(PlutusV3.compile(ClausesMachine.ensuresIs)) ==
              bytes(PlutusV3.compile(ClausesMachine.ensuresPlainIs))
        )
    }

    test("the pass keeps a clause that reads, for a verifier") {
        val sir = ThreadStepContext(compile(ClausesMachine.observes))
        assert(sir.toString.contains("Spec$.expects"))
        assert(!sir.toString.contains("StepContextOps"))
    }

    test("a requirement in a clause is refused") {
        val error = intercept[StepFormNotSupported](
          ThreadStepContext(compile(ClausesMachine.requires))
        )
        assert(error.getMessage.contains("clause"))
    }

    test("a script applied to its parameter has the same bytes with and without clauses") {
        // not optimized: the optimizer inlines the functions, and their order with them
        given Options =
            Options.release.copy(sirPasses = Seq(ThreadStepContext), optimizeUplc = false)
        val limit = BigInt(3).toData
        val withClauses = PlutusV3.compile(ClausesMachine.parameter(_: Data))
        val without = PlutusV3.compile(ClausesMachine.parameterPlain(_: Data))
        assert(bytes(withClauses) == bytes(without))
        assert(bytes(withClauses.apply(limit)) == bytes(without.apply(limit)))
    }
}
