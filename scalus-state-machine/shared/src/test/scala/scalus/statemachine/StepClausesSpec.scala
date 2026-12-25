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
            val price = observe(BigInt(0)).to[BigInt]
            Spec.expects(price > BigInt(0))
            Spec.ensures(price > s.count)
            requireAuthorizedBy(s.owner)
            continue(s)
        }

    def observesPlain(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            val price = observe(BigInt(0)).to[BigInt]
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
            )(fee => fee > BigInt(0))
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

    def expectsRead(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            Spec.expects(observe(BigInt(0)).to[BigInt] > BigInt(0))
            continue(s)
        }

    def ensuresRead(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            Spec.ensures(observe(BigInt(0)).to[BigInt] > BigInt(0))
            continue(s)
        }

    def ensuringRead(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            val fee = Spec.ensuring(s.count)(fee => fee <= observe(BigInt(0)).to[BigInt])
            transfer(s.owner, fee)
            continue(s)
        }

    /** The guarantee is of an operation, at the end of a branch and of a function. */
    def ofUnit(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            def pay(amount: BigInt): Unit =
                Spec.ensuring(transfer(s.owner, amount))(_ => amount > BigInt(0))
            if s.count > BigInt(3) then
                Spec.ensuring(requireAuthorizedBy(s.owner))(_ => s.count > BigInt(0))
            else pay(BigInt(1))
            pay(s.count)
            pay(BigInt(2))
            continue(s)
        }

    def ofUnitPlain(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            def pay(amount: BigInt): Unit = transfer(s.owner, amount)
            if s.count > BigInt(3) then requireAuthorizedBy(s.owner)
            else pay(BigInt(1))
            pay(s.count)
            pay(BigInt(2))
            continue(s)
        }

    /** The guarantee is of a variable and of a constant, after an operation. */
    def ofVariable(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            val amount = s.count + BigInt(1)
            transfer(
              s.owner,
              Spec.ensuring {
                  requireAuthorizedBy(s.owner)
                  amount
              }(a => a > BigInt(0))
            )
            transfer(
              s.owner,
              Spec.ensuring {
                  requireAuthorizedBy(s.owner)
                  BigInt(5)
              }(a => a > BigInt(0))
            )
            continue(s)
        }

    def ofVariablePlain(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            val amount = s.count + BigInt(1)
            transfer(
              s.owner, {
                  requireAuthorizedBy(s.owner)
                  amount
              }
            )
            transfer(
              s.owner, {
                  requireAuthorizedBy(s.owner)
                  BigInt(5)
              }
            )
            continue(s)
        }

    /** The guarantee is of what a branch is chosen by, a variable or a constant. */
    def ofChoice(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            val large = s.count > BigInt(3)
            val next = if large then Option.Some(s.count) else Option.None
            if Spec.ensuring {
                    requireAuthorizedBy(s.owner)
                    large
                }(l => l == s.count > BigInt(3))
            then transfer(s.owner, BigInt(1))
            else transfer(s.owner, BigInt(2))
            Spec.ensuring {
                requireAuthorizedBy(s.owner)
                next
            }(n => n.isDefined == large) match
                case Option.Some(count) => transfer(s.owner, count)
                case Option.None        => transfer(s.owner, BigInt(3))
            if Spec.ensuring {
                    requireAuthorizedBy(s.owner)
                    true
                }(t => t)
            then continue(s)
            else finish
        }

    def ofChoicePlain(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            val large = s.count > BigInt(3)
            val next = if large then Option.Some(s.count) else Option.None
            if {
                requireAuthorizedBy(s.owner)
                large
            }
            then transfer(s.owner, BigInt(1))
            else transfer(s.owner, BigInt(2))
            ({
                requireAuthorizedBy(s.owner)
                next
            }) match
                case Option.Some(count) => transfer(s.owner, count)
                case Option.None        => transfer(s.owner, BigInt(3))
            if {
                requireAuthorizedBy(s.owner)
                true
            }
            then continue(s)
            else finish
        }

    def sum(a: BigInt, b: BigInt): BigInt = a + b

    /** The guarantee is of an argument, and a later argument branches with an operation. */
    def ofArgument(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            val amount = s.count + BigInt(1)
            val fee = sum(
              Spec.ensuring {
                  requireAuthorizedBy(s.owner)
                  amount
              }(a => a > BigInt(0)),
              if s.count > BigInt(3) then
                  transfer(s.owner, BigInt(1))
                  s.count
              else BigInt(2)
            )
            transfer(s.owner, fee)
            continue(s)
        }

    def ofArgumentPlain(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            val amount = s.count + BigInt(1)
            val fee = sum(
              {
                  requireAuthorizedBy(s.owner)
                  amount
              },
              if s.count > BigInt(3) then
                  transfer(s.owner, BigInt(1))
                  s.count
              else BigInt(2)
            )
            transfer(s.owner, fee)
            continue(s)
        }

    /** A read that rejects nothing is a function of the `Env`, and no operation of the step. */
    def totalRead(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            Spec.expects(env.observations.get(BigInt(0)).isDefined)
            requireAuthorizedBy(s.owner)
            continue(s)
        }

    def totalReadPlain(s: CounterState, env: Env): Option[Step[CounterState]] =
        machine(env) {
            requireAuthorizedBy(s.owner)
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

    def ofUnitIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          ofUnit(s.to[CounterState], env.to[Env]).toData == expected
        )

    def ofUnitPlainIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          ofUnitPlain(s.to[CounterState], env.to[Env]).toData == expected
        )

    def ofVariableIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          ofVariable(s.to[CounterState], env.to[Env]).toData == expected
        )

    def ofVariablePlainIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          ofVariablePlain(s.to[CounterState], env.to[Env]).toData == expected
        )

    def ofChoiceIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          ofChoice(s.to[CounterState], env.to[Env]).toData == expected
        )

    def ofChoicePlainIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          ofChoicePlain(s.to[CounterState], env.to[Env]).toData == expected
        )

    def ofArgumentIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          ofArgument(s.to[CounterState], env.to[Env]).toData == expected
        )

    def ofArgumentPlainIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          ofArgumentPlain(s.to[CounterState], env.to[Env]).toData == expected
        )

    def totalReadIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          totalRead(s.to[CounterState], env.to[Env]).toData == expected
        )

    def totalReadPlainIs(s: Data, env: Data, expected: Data): Unit =
        scalus.cardano.onchain.plutus.prelude.require(
          totalReadPlain(s.to[CounterState], env.to[Env]).toData == expected
        )
}

class StepClausesSpec extends AnyFunSuite {

    given Options = Options.release.copy(sirPasses = Seq(ThreadStepContext))
    private given scalus.uplc.eval.PlutusVM = scalus.uplc.eval.PlutusVM.makePlutusV3VM()

    private val owner = PubKeyHash(ByteString.fromHex("aa" * 28))
    private val state = CounterState(owner, BigInt(4))

    private def bytes(compiled: PlutusV3[?]): String = compiled.program.cborByteString.toHex

    /** The script of a step with clauses is the one without them, and gives what the JVM gives, for
      * each of `envs`.
      */
    private def same(
        withClauses: Options => PlutusV3[(Data, Data, Data) => Unit],
        without: Options => PlutusV3[(Data, Data, Data) => Unit],
        step: (CounterState, Env) => Option[Step[CounterState]],
        plain: (CounterState, Env) => Option[Step[CounterState]],
        envs: Env*
    ): Unit =
        // the optimizer can hide a difference, so the scripts are compared without it too
        for optimize <- Seq(true, false) do
            val options = summon[Options].copy(optimizeUplc = optimize)
            val compiled = withClauses(options)
            assert(bytes(compiled) == bytes(without(options)), s"optimizeUplc = $optimize")
            for
                env <- envs
                count <- Seq(BigInt(1), BigInt(4))
            do
                val s = CounterState(owner, count)
                val onJvm = step(s, env)
                assert(onJvm == plain(s, env))
                val result =
                    (compiled.program $ s.toData $ env.toData $ onJvm.toData).evaluateDebug
                assert(result.isSuccess == onJvm.isDefined, result)

    private def refused(compiled: scalus.compiler.sir.SIR): Unit = {
        val error = intercept[StepFormNotSupported](ThreadStepContext(compiled))
        assert(error.getMessage.contains("clause"), error.getMessage)
    }

    private val read = Env(List(BigInt(9).toData))
    private val nothingRead = Env(List.Nil)

    test("a clause of a value read before it is no part of the script") {
        assert(ClausesMachine.observes(state, read).isDefined)
        // the read is part of the step: where it fails, both sides reject
        assert(ClausesMachine.observes(state, nothingRead).isEmpty)
        same(
          o => { given Options = o; PlutusV3.compile(ClausesMachine.observesIs) },
          o => { given Options = o; PlutusV3.compile(ClausesMachine.observesPlainIs) },
          ClausesMachine.observes,
          ClausesMachine.observesPlain,
          read,
          nothingRead
        )
    }

    test("a guarantee of an expression with an operation is no part of the script") {
        same(
          o => { given Options = o; PlutusV3.compile(ClausesMachine.ensuresIs) },
          o => { given Options = o; PlutusV3.compile(ClausesMachine.ensuresPlainIs) },
          ClausesMachine.ensures,
          ClausesMachine.ensuresPlain,
          read
        )
    }

    test("a guarantee of an operation is no part of the script") {
        same(
          o => { given Options = o; PlutusV3.compile(ClausesMachine.ofUnitIs) },
          o => { given Options = o; PlutusV3.compile(ClausesMachine.ofUnitPlainIs) },
          ClausesMachine.ofUnit,
          ClausesMachine.ofUnitPlain,
          read
        )
    }

    test("a guarantee of a variable or a constant is no part of the script") {
        same(
          o => { given Options = o; PlutusV3.compile(ClausesMachine.ofVariableIs) },
          o => { given Options = o; PlutusV3.compile(ClausesMachine.ofVariablePlainIs) },
          ClausesMachine.ofVariable,
          ClausesMachine.ofVariablePlain,
          read
        )
    }

    test("a guarantee of what a branch is chosen by is no part of the script") {
        same(
          o => { given Options = o; PlutusV3.compile(ClausesMachine.ofChoiceIs) },
          o => { given Options = o; PlutusV3.compile(ClausesMachine.ofChoicePlainIs) },
          ClausesMachine.ofChoice,
          ClausesMachine.ofChoicePlain,
          read
        )
    }

    test("a guarantee of an argument is no part of the script") {
        same(
          o => { given Options = o; PlutusV3.compile(ClausesMachine.ofArgumentIs) },
          o => { given Options = o; PlutusV3.compile(ClausesMachine.ofArgumentPlainIs) },
          ClausesMachine.ofArgument,
          ClausesMachine.ofArgumentPlain,
          read
        )
    }

    test("a clause can read with a function that rejects nothing") {
        same(
          o => { given Options = o; PlutusV3.compile(ClausesMachine.totalReadIs) },
          o => { given Options = o; PlutusV3.compile(ClausesMachine.totalReadPlainIs) },
          ClausesMachine.totalRead,
          ClausesMachine.totalReadPlain,
          read
        )
    }

    test("a guarantee stays where its value is computed, before the lines after a branch") {
        import scalus.compiler.sir.SIR
        val sir = ThreadStepContext(compile(ClausesMachine.ofArgument))
        def guarantees(in: SIR): Int = SIR.accumulate[Int](
          in,
          0,
          Set.empty,
          (node, _, found) =>
              node match
                  case SIR.ExternalVar(_, name, _, _) if name.endsWith("Spec$.ensuring") =>
                      found + 1
                  case _ => found
        )
        // the lines after a branch are a local function, which a verifier does not look into
        val joins = SIR.accumulate[Seq[SIR]](
          sir,
          Seq.empty,
          Set.empty,
          (node, _, found) =>
              node match
                  case SIR.Let(bindings, _, _, _) =>
                      found ++ bindings.filter(_.name.startsWith("after$")).map(_.value)
                  case _ => found
        )
        assert(guarantees(sir) == 1)
        assert(joins.nonEmpty)
        assert(joins.forall(guarantees(_) == 0))
    }

    test("the pass keeps the clauses, for a verifier") {
        def count(sir: scalus.compiler.sir.SIR, clause: String): Int =
            scalus.compiler.sir.SIR.accumulate[Int](
              sir,
              0,
              Set.empty,
              (node, _, found) =>
                  node match
                      case scalus.compiler.sir.SIR.ExternalVar(_, name, _, _)
                          if name.endsWith(s"Spec$$.$clause") =>
                          found + 1
                      case _ => found
            )
        val observes = ThreadStepContext(compile(ClausesMachine.observes))
        assert(count(observes, "expects") == 1)
        assert(count(observes, "holdsOnReturn") == 1)
        assert(count(ThreadStepContext(compile(ClausesMachine.ofUnit)), "ensuring") == 2)
        assert(count(ThreadStepContext(compile(ClausesMachine.ofChoice)), "ensuring") == 3)
        assert(count(ThreadStepContext(compile(ClausesMachine.ofVariable)), "ensuring") == 2)
    }

    test("an operation in a clause is refused, a read too") {
        refused(compile(ClausesMachine.requires))
        refused(compile(ClausesMachine.expectsRead))
        refused(compile(ClausesMachine.ensuresRead))
        refused(compile(ClausesMachine.ensuringRead))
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
