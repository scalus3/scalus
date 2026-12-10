package scalus.compiler

import org.scalatest.funsuite.AnyFunSuite
import scalus.uplc.builtin.ByteString.*
import scalus.cardano.ledger.MajorProtocolVersion
import scalus.compiler.sir.TargetLoweringBackend
import scalus.compiler.{compile, Options}
import scalus.cardano.onchain.plutus.v1.*
import scalus.uplc.*
import scalus.uplc.Term.{asTerm, caseOf, lam, vr}
import scalus.uplc.TermDSL.given Conversion[DefaultFun, Term]
import scalus.uplc.eval.PlutusVM
import scalus.toUplc

import scala.language.implicitConversions

class CompilePatternMatchingTest extends AnyFunSuite {

    private given PlutusVM = PlutusVM.makePlutusV2VM()

    given Options = Options(
      targetLoweringBackend = TargetLoweringBackend.SirToUplcV3Lowering,
      generateErrorTraces = true,
      optimizeUplc = true,
      debug = false
    )

    // Test nested pattern matching with enums
    test("nested pattern matching on List[Option[BigInt]]") {
        import scalus.cardano.onchain.plutus.prelude.*
        val compiled = compile { (x: List[Option[BigInt]]) =>
            x match
                case List.Cons(Option.Some(v), _) => v
                case List.Cons(Option.None, _)    => BigInt(0)
                case List.Nil                     => BigInt(-1)
        }

        val uplc = compiled.toUplc(generateErrorTraces = true)

        val arg1 = compile {
            List.Cons(Option.Some(BigInt(42)), List.Nil)
        }.toUplc()
        assert((uplc $ arg1).evaluate == 42.asTerm)

        val arg2 = compile {
            List.Cons(Option.None, List.Nil)
        }.toUplc()
        assert((uplc $ arg2).evaluate == 0.asTerm)

        val arg3 = compile {
            List.Nil: List[Option[BigInt]]
        }.toUplc()
        assert((uplc $ arg3).evaluate == (-1).asTerm)
    }

    // Test nested pattern matching with multiple levels
    test("deeply nested pattern matching on List[Option[These[BigInt, Boolean]]]") {
        import scalus.cardano.onchain.plutus.prelude.*
        val compiled = compile { (x: List[Option[These[BigInt, Boolean]]]) =>
            x match
                case List.Cons(Option.Some(These.This(n)), _) => n
                case List.Cons(Option.Some(These.That(b)), _) => if b then BigInt(1) else BigInt(0)
                case List.Cons(Option.Some(These.These(n, _)), _) => n + BigInt(100)
                case List.Cons(Option.None, _)                    => BigInt(-1)
                case List.Nil                                     => BigInt(-2)
        }

        val uplc = compiled.toUplc(generateErrorTraces = true)

        val arg1 = compile {
            List.Cons(Option.Some(These.This(BigInt(42))), List.Nil)
        }.toUplc()
        assert((uplc $ arg1).evaluate == 42.asTerm)

        val arg2 = compile {
            List.Cons(Option.Some(These.That(true)), List.Nil)
        }.toUplc()
        assert((uplc $ arg2).evaluate == 1.asTerm)

        val arg3 = compile {
            List.Cons(Option.Some(These.These(BigInt(5), false)), List.Nil)
        }.toUplc()
        assert((uplc $ arg3).evaluate == 105.asTerm)

        val arg4 = compile {
            List.Cons(Option.None: Option[These[BigInt, Boolean]], List.Nil)
        }.toUplc()
        assert((uplc $ arg4).evaluate == (-1).asTerm)

        val arg5 = compile {
            List.Nil: List[Option[These[BigInt, Boolean]]]
        }.toUplc()
        assert((uplc $ arg5).evaluate == (-2).asTerm)
    }

    // Test pattern matching with case classes
    test("pattern matching on case class PubKeyHash") {
        val compiled = compile { (pkh: PubKeyHash) =>
            pkh match
                case PubKeyHash(hash) => hash
        }

        val uplc = compiled.toUplc()
        val arg = compile { PubKeyHash(hex"deadbeef") }.toUplc()
        assert((uplc $ arg).evaluate == hex"deadbeef".asTerm)
    }

    // Test nested case class pattern matching
    test("nested pattern matching on case classes") {
        case class Inner(value: BigInt)
        case class Outer(inner: Inner, flag: Boolean)

        val compiled = compile { (x: Outer) =>
            x match
                case Outer(Inner(v), true)  => v
                case Outer(Inner(v), false) => v + BigInt(100)
        }

        val uplc = compiled.toUplc(generateErrorTraces = true)

        val arg1 = compile { Outer(Inner(BigInt(42)), true) }.toUplc()
        assert((uplc $ arg1).evaluate == 42.asTerm)

        val arg2 = compile { Outer(Inner(BigInt(42)), false) }.toUplc()
        assert((uplc $ arg2).evaluate == 142.asTerm)
    }

    // Test wildcard patterns
    test("pattern matching with wildcards") {
        import scalus.cardano.onchain.plutus.prelude.*
        val compiled = compile { (x: Option[BigInt]) =>
            x match
                case Option.Some(v) => v
                case _              => BigInt(0)
        }

        val uplc = compiled.toUplc()

        val arg1 = compile { Option.Some(BigInt(42)) }.toUplc()
        assert((uplc $ arg1).evaluate == 42.asTerm)

        val arg2 = compile { Option.None: Option[BigInt] }.toUplc()
        assert((uplc $ arg2).evaluate == 0.asTerm)
    }

    // Test wildcard in nested patterns
    test("pattern matching with wildcards in nested positions") {
        import scalus.cardano.onchain.plutus.prelude.*
        val compiled = compile { (x: List[Option[BigInt]]) =>
            x match
                case List.Cons(Option.Some(v), _) => v
                case List.Cons(_, tail)           => tail.length
                case List.Nil                     => BigInt(-1)
        }

        val uplc = compiled.toUplc(generateErrorTraces = true)

        val arg1 = compile {
            List.Cons(Option.Some(BigInt(42)), List.Nil)
        }.toUplc()
        assert((uplc $ arg1).evaluate == 42.asTerm)

        val arg2 = compile {
            List.Cons(Option.None: Option[BigInt], List.Cons(Option.Some(BigInt(1)), List.Nil))
        }.toUplc()
        assert((uplc $ arg2).evaluate == 1.asTerm)
    }

    // Test constant patterns with booleans
    test("pattern matching on boolean constants") {
        val compiled = compile { (x: Boolean) =>
            x match
                case true  => BigInt(1)
                case false => BigInt(0)
        }

        val uplc = compiled.toUplc()

        val argTrue = compile { true }.toUplc()
        assert((uplc $ argTrue).evaluate == 1.asTerm)

        val argFalse = compile { false }.toUplc()
        assert((uplc $ argFalse).evaluate == 0.asTerm)
    }

    // Test constant patterns with strings
    test("pattern matching on string constants") {
        val compiled = compile { (x: String) =>
            x match
                case "hello" => BigInt(1)
                case "world" => BigInt(2)
                case _       => BigInt(0)
        }

        val uplc = compiled.toUplc()

        val arg1 = compile { "hello" }.toUplc()
        assert((uplc $ arg1).evaluate == 1.asTerm)

        val arg2 = compile { "world" }.toUplc()
        assert((uplc $ arg2).evaluate == 2.asTerm)

        val arg3 = compile { "other" }.toUplc()
        assert((uplc $ arg3).evaluate == 0.asTerm)
    }

    // Integer literal patterns: `case 0 =>` for a BigInt scrutinee.
    // Each test pins the lowered term (no optimizer) and runs it.

    private val pv11 = MajorProtocolVersion.vanRossemPV
    private val pv11VM = PlutusVM.makePlutusV3VM(pv11)

    /** `case` on a constant depends on the protocol version, not on the Plutus language version. */
    private val pv11VMs = Seq(
      "PlutusV1" -> PlutusVM.makePlutusV1VM(pv11),
      "PlutusV2" -> PlutusVM.makePlutusV2VM(pv11),
      "PlutusV3" -> pv11VM
    )

    private val simpleBackends = Seq(
      TargetLoweringBackend.ScottEncodingLowering,
      TargetLoweringBackend.SumOfProductsLowering
    )

    private def assertSameTerm(actual: Term, expected: Term): Unit =
        assert(
          DeBruijn.deBruijnTerm(actual) α_== DeBruijn.deBruijnTerm(expected),
          s"\n${actual.show}\nis not\n${expected.show}"
        )

    private def eqInt(x: Term, n: Long): Term = DefaultFun.EqualsInteger $ x $ n.asTerm

    /** `if c then t else e`, as the Scott and sum-of-products backends write it. */
    private def ite(c: Term, t: Term, e: Term): Term = !(!DefaultFun.IfThenElse $ c $ ~t $ ~e)

    private val matchFailure: Term =
        !(!DefaultFun.Trace $ "Match failure".asTerm $ ~Term.Error())

    private val x = vr"x"

    private def denseMatch = compile { (x: BigInt) =>
        x match
            case 0 => "zero"
            case 1 => "one"
            case 2 => "two"
    }

    private def sparseMatch = compile { (x: BigInt) =>
        x match
            case 7           => "seven"
            case -1          => "minus one"
            case 5000000000L => "five billion"
            case _           => "other"
    }

    for backend <- TargetLoweringBackend.values do
        test(s"integer literals from 0, no error traces, $backend: one case on the integer") {
            val uplc = denseMatch.toUplc(
              generateErrorTraces = false,
              backend = backend,
              optimizeUplc = false
            )

            assertSameTerm(
              uplc,
              lam("x")(caseOf(x)("zero".asTerm, "one".asTerm, "two".asTerm))
            )

            for (language, vm) <- pv11VMs do
                def run(n: Int) = (uplc $ n.asTerm).evaluateDebug(using vm)
                withClue(language) {
                    assert(run(0).success.term == "zero".asTerm)
                    assert(run(1).success.term == "one".asTerm)
                    assert(run(2).success.term == "two".asTerm)
                    assert(run(3).isFailure)
                    assert(run(-1).isFailure)
                }
        }

    test("integer literals from 0, error traces, V3 lowering: comparisons and the message") {
        val uplc = denseMatch.toUplc(
          generateErrorTraces = true,
          backend = TargetLoweringBackend.SirToUplcV3Lowering,
          optimizeUplc = false
        )

        // `case` on a bool: the first branch is False
        assertSameTerm(
          uplc,
          lam("x")(
            caseOf(eqInt(x, 0))(
              caseOf(eqInt(x, 1))(
                caseOf(eqInt(x, 2))(matchFailure, "two".asTerm),
                "one".asTerm
              ),
              "zero".asTerm
            )
          )
        )

        def run(n: Int) = (uplc $ n.asTerm).evaluateDebug(using pv11VM)
        assert(run(0).success.term == "zero".asTerm)
        assert(run(1).success.term == "one".asTerm)
        assert(run(2).success.term == "two".asTerm)
        assert(run(3).isFailure)
        assert(run(3).logs == Seq("Match failure"))
    }

    for backend <- simpleBackends do
        test(s"integer literals from 0, error traces, $backend: comparisons and the message") {
            val uplc = denseMatch.toUplc(
              generateErrorTraces = true,
              backend = backend,
              optimizeUplc = false
            )

            assertSameTerm(
              uplc,
              lam("x")(
                ite(
                  eqInt(x, 0),
                  "zero".asTerm,
                  ite(eqInt(x, 1), "one".asTerm, ite(eqInt(x, 2), "two".asTerm, matchFailure))
                )
              )
            )

            def run(n: Int) = (uplc $ n.asTerm).evaluateDebug(using pv11VM)
            assert(run(0).success.term == "zero".asTerm)
            assert(run(1).success.term == "one".asTerm)
            assert(run(2).success.term == "two".asTerm)
            assert(run(3).isFailure)
            assert(run(3).logs == Seq("Match failure"))
        }

    test("integer literals with a wildcard, V3 lowering: comparisons") {
        val uplc = sparseMatch.toUplc(
          generateErrorTraces = false,
          backend = TargetLoweringBackend.SirToUplcV3Lowering,
          optimizeUplc = false
        )

        assertSameTerm(
          uplc,
          lam("x")(
            caseOf(eqInt(x, 7))(
              caseOf(eqInt(x, -1))(
                caseOf(eqInt(x, 5000000000L))("other".asTerm, "five billion".asTerm),
                "minus one".asTerm
              ),
              "seven".asTerm
            )
          )
        )

        def run(n: BigInt) = (uplc $ n.asTerm).evaluateDebug(using pv11VM).success.term
        assert(run(7) == "seven".asTerm)
        assert(run(-1) == "minus one".asTerm)
        assert(run(BigInt(5000000000L)) == "five billion".asTerm)
        assert(run(0) == "other".asTerm)
    }

    for backend <- simpleBackends do
        test(s"integer literals with a wildcard, $backend: comparisons") {
            val uplc = sparseMatch.toUplc(
              generateErrorTraces = false,
              backend = backend,
              optimizeUplc = false
            )

            assertSameTerm(
              uplc,
              lam("x")(
                ite(
                  eqInt(x, 7),
                  "seven".asTerm,
                  ite(
                    eqInt(x, -1),
                    "minus one".asTerm,
                    ite(eqInt(x, 5000000000L), "five billion".asTerm, "other".asTerm)
                  )
                )
              )
            )

            def run(n: BigInt) = (uplc $ n.asTerm).evaluateDebug(using pv11VM).success.term
            assert(run(7) == "seven".asTerm)
            assert(run(-1) == "minus one".asTerm)
            assert(run(BigInt(5000000000L)) == "five billion".asTerm)
            assert(run(0) == "other".asTerm)
        }

        test(s"string constants, $backend: a comparison that is not forced") {
            val uplc = compile { (x: String) =>
                x match
                    case "hello" => BigInt(1)
                    case _       => BigInt(0)
            }.toUplc(generateErrorTraces = false, backend = backend, optimizeUplc = false)

            assertSameTerm(
              uplc,
              lam("x")(
                ite(DefaultFun.EqualsString $ x $ "hello".asTerm, 1.asTerm, 0.asTerm)
              )
            )

            def run(v: String) = (uplc $ v.asTerm).evaluateDebug(using pv11VM).success.term
            assert(run("hello") == 1.asTerm)
            assert(run("other") == 0.asTerm)
        }

    test("an integer literal inside a constructor, V3 lowering") {
        import scalus.cardano.onchain.plutus.prelude.*
        val uplc = compile { (x: Option[BigInt]) =>
            x match
                case Option.Some(0) => "zero"
                case Option.Some(1) => "one"
                case Option.Some(_) => "some"
                case Option.None    => "none"
        }.toUplc(
          generateErrorTraces = false,
          backend = TargetLoweringBackend.SirToUplcV3Lowering,
          optimizeUplc = false
        )

        // An Option is Data: `unConstrData` gives the pair (tag, fields). Tag 0 is Some.
        val pair = vr"pair"
        val fields = vr"fields"
        val value = DefaultFun.UnIData $ (!DefaultFun.HeadList $ fields)
        assertSameTerm(
          uplc,
          lam("x")(
            Term.let("pair", DefaultFun.UnConstrData $ x)(
              caseOf(!(!DefaultFun.FstPair) $ pair)(
                Term.let("fields", !(!DefaultFun.SndPair) $ pair)(
                  caseOf(eqInt(value, 0))(
                    caseOf(eqInt(value, 1))("some".asTerm, "one".asTerm),
                    "zero".asTerm
                  )
                ),
                "none".asTerm
              )
            )
          )
        )

        def run(arg: Term) = (uplc $ arg).evaluateDebug(using pv11VM).success.term
        assert(run(compile { Option.Some(BigInt(0)) }.toUplc()) == "zero".asTerm)
        assert(run(compile { Option.Some(BigInt(1)) }.toUplc()) == "one".asTerm)
        assert(run(compile { Option.Some(BigInt(42)) }.toUplc()) == "some".asTerm)
        assert(run(compile { Option.None: Option[BigInt] }.toUplc()) == "none".asTerm)
    }

    private def v3(compiled: scalus.compiler.sir.SIR): Term = compiled.toUplc(
      generateErrorTraces = false,
      backend = TargetLoweringBackend.SirToUplcV3Lowering,
      optimizeUplc = false
    )

    private def sixConstants = compile { (x: BigInt) =>
        x match
            case 10 => "ten"
            case 3  => "three"
            case 8  => "eight"
            case 1  => "one"
            case 6  => "six"
            case 4  => "four"
            case _  => "other"
    }

    // Not in numeric order: the comparisons must follow the source.
    private val sixCases =
        Seq(10 -> "ten", 3 -> "three", 8 -> "eight", 1 -> "one", 6 -> "six", 4 -> "four")

    test("six integer literals with a wildcard, V3 lowering: comparisons in source order") {
        val uplc = v3(sixConstants)
        assertSameTerm(
          uplc,
          lam("x")(sixCases.foldRight("other".asTerm) { case ((n, s), rest) =>
              caseOf(eqInt(x, n))(rest, s.asTerm)
          })
        )
        def run(n: Int) = (uplc $ n.asTerm).evaluateDebug(using pv11VM).success.term
        assert(run(10) == "ten".asTerm)
        assert(run(4) == "four".asTerm)
        assert(run(5) == "other".asTerm)
    }

    for backend <- simpleBackends do
        test(s"six integer literals with a wildcard, $backend: comparisons in source order") {
            val uplc = sixConstants.toUplc(
              generateErrorTraces = false,
              backend = backend,
              optimizeUplc = false
            )
            assertSameTerm(
              uplc,
              lam("x")(sixCases.foldRight("other".asTerm) { case ((n, s), rest) =>
                  ite(eqInt(x, n), s.asTerm, rest)
              })
            )

            def run(n: Int) = (uplc $ n.asTerm).evaluateDebug(using pv11VM).success.term
            assert(run(10) == "ten".asTerm)
            assert(run(4) == "four".asTerm)
            assert(run(5) == "other".asTerm)
        }

    test("a bound integer literal, V3 lowering") {
        val uplc = v3(compile { (x: BigInt) =>
            x match
                case n @ 1 => n + 10
                case _     => x
        })
        assertSameTerm(
          uplc,
          lam("x")(caseOf(eqInt(x, 1))(x, DefaultFun.AddInteger $ x $ 10.asTerm))
        )
        def run(n: Int) = (uplc $ n.asTerm).evaluateDebug(using pv11VM).success.term
        assert(run(1) == 11.asTerm)
        assert(run(5) == 5.asTerm)
    }

    test("alternative integer literals, V3 lowering") {
        val uplc = v3(compile { (x: BigInt) =>
            x match
                case 0 | 1 => "low"
                case _     => "high"
        })
        assertSameTerm(
          uplc,
          lam("x")(
            caseOf(eqInt(x, 0))(
              caseOf(eqInt(x, 1))("high".asTerm, "low".asTerm),
              "low".asTerm
            )
          )
        )
        def run(n: Int) = (uplc $ n.asTerm).evaluateDebug(using pv11VM).success.term
        assert(run(0) == "low".asTerm)
        assert(run(1) == "low".asTerm)
        assert(run(2) == "high".asTerm)
    }

    test("an integer literal with a guard, V3 lowering") {
        val uplc = v3(compile { (x: BigInt, flag: Boolean) =>
            x match
                case 0 if flag => "zero, flag"
                case 0         => "zero"
                case _         => "other"
        })
        assertSameTerm(
          uplc,
          lam("x", "flag")(
            caseOf(eqInt(x, 0))(
              "other".asTerm,
              caseOf(vr"flag")("zero".asTerm, "zero, flag".asTerm)
            )
          )
        )
        def run(n: Int, flag: Boolean) =
            (uplc $ n.asTerm $ flag.asTerm).evaluateDebug(using pv11VM).success.term
        assert(run(0, true) == "zero, flag".asTerm)
        assert(run(0, false) == "zero".asTerm)
        assert(run(1, true) == "other".asTerm)
    }

    test("an integer literal as a list head, V3 lowering") {
        import scalus.cardano.onchain.plutus.prelude.*
        val uplc = v3(compile { (xs: List[BigInt]) =>
            xs match
                case List.Cons(0, _) => "zero"
                case _               => "other"
        })
        // `case` on a list: the first branch is Cons, with the head as Data
        assertSameTerm(
          uplc,
          lam("xs")(
            caseOf(vr"xs")(
              lam("head", "tail")(
                caseOf(eqInt(DefaultFun.UnIData $ vr"head", 0))("other".asTerm, "zero".asTerm)
              ),
              "other".asTerm
            )
          )
        )
        def run(arg: Term) = (uplc $ arg).evaluateDebug(using pv11VM).success.term
        assert(run(compile { List(BigInt(0), BigInt(1)) }.toUplc()) == "zero".asTerm)
        assert(run(compile { List(BigInt(3)) }.toUplc()) == "other".asTerm)
        assert(run(compile { List.empty[BigInt] }.toUplc()) == "other".asTerm)
    }

    // Test constant patterns with ByteString
    // TODO: Currently no onchain bytestring literals support in pattern matching
    /*
    test("pattern matching on ByteString constants") {
        val compiled = compile { (x: ByteString) =>
            x match
                case hex"dead" => BigInt(1)
                case hex"beef" => BigInt(2)
                case _         => BigInt(0)
        }

        val uplc = compiled.toUplc()

        val arg1 = compile { hex"dead" }.toUplc()
        assert((uplc $ arg1).evaluate == 1.asTerm)

        val arg2 = compile { hex"beef" }.toUplc()
        assert((uplc $ arg2).evaluate == 2.asTerm)

        val arg3 = compile { hex"cafe" }.toUplc()
        assert((uplc $ arg3).evaluate == 0.asTerm)
    }
     */

    // Test mixed patterns: constructors, constants, and wildcards
    // TODO: Add special handling for BigInt() constructor in PatternMatchingCompiler
    /*
    test("pattern matching with mixed patterns") {
        import scalus.cardano.onchain.plutus.prelude.*
        val compiled = compile { (x: Option[BigInt]) =>
            x match
                case Option.Some(BigInt(0)) => "zero"
                case Option.Some(BigInt(1)) => "one"
                case Option.Some(_)         => "some"
                case Option.None            => "none"
        }

        val uplc = compiled.toUplc(generateErrorTraces = true)

        val arg0 = compile { Option.Some(BigInt(0)) }.toUplc()
        assert((uplc $ arg0).evaluate == "zero".asTerm)

        val arg1 = compile { Option.Some(BigInt(1)) }.toUplc()
        assert((uplc $ arg1).evaluate == "one".asTerm)

        val arg42 = compile { Option.Some(BigInt(42)) }.toUplc()
        assert((uplc $ arg42).evaluate == "some".asTerm)

        val argNone = compile { Option.None: Option[BigInt] }.toUplc()
        assert((uplc $ argNone).evaluate == "none".asTerm)
    }
     */

    // Test guards with if expressions
    test("pattern matching with if guards") {
        import scalus.cardano.onchain.plutus.prelude.*
        val compiled = compile { (x: Option[BigInt]) =>
            x match
                case Option.Some(v) if v > BigInt(0) => "positive"
                case Option.Some(v) if v < BigInt(0) => "negative"
                case Option.Some(_)                  => "zero"
                case Option.None                     => "none"
        }

        val uplc = compiled.toUplc(generateErrorTraces = true)

        val argPos = compile { Option.Some(BigInt(42)) }.toUplc()
        assert((uplc $ argPos).evaluate == "positive".asTerm)

        val argNeg = compile { Option.Some(BigInt(-42)) }.toUplc()
        assert((uplc $ argNeg).evaluate == "negative".asTerm)

        val argZero = compile { Option.Some(BigInt(0)) }.toUplc()
        assert((uplc $ argZero).evaluate == "zero".asTerm)

        val argNone = compile { Option.None: Option[BigInt] }.toUplc()
        assert((uplc $ argNone).evaluate == "none".asTerm)
    }

    // Test guards with complex conditions
    test("pattern matching with complex guards") {
        import scalus.cardano.onchain.plutus.prelude.*
        val compiled = compile { (x: List[BigInt]) =>
            x match
                case List.Cons(h, t) if h > BigInt(0) && t.length > 0 => "positive head with tail"
                case List.Cons(h, _) if h > BigInt(0)                 => "positive head no tail"
                case List.Cons(_, t) if t.length > 0                  => "has tail"
                case _                                                => "other"
        }

        val uplc = compiled.toUplc(generateErrorTraces = true)

        val arg1 = compile {
            List.Cons(BigInt(1), List.Cons(BigInt(2), List.Nil))
        }.toUplc()
        assert((uplc $ arg1).evaluate == "positive head with tail".asTerm)

        val arg2 = compile {
            List.Cons(BigInt(1), List.Nil)
        }.toUplc()
        assert((uplc $ arg2).evaluate == "positive head no tail".asTerm)

        val arg3 = compile {
            List.Cons(BigInt(-1), List.Cons(BigInt(2), List.Nil))
        }.toUplc()
        assert((uplc $ arg3).evaluate == "has tail".asTerm)

        val arg4 = compile {
            List.Nil: List[BigInt]
        }.toUplc()
        assert((uplc $ arg4).evaluate == "other".asTerm)
    }

    // Test tuple pattern matching
    // TODO: Add special handling for BigInt() constructor in PatternMatchingCompiler
    /*
    test("pattern matching on tuples") {
        val compiled = compile { (x: (BigInt, Boolean, String)) =>
            x match
                case (BigInt(0), true, s) => s
                case (n, false, _)        => n.toString
                case (n, true, _)         => (n + BigInt(100)).toString
        }

        val uplc = compiled.toUplc(generateErrorTraces = true)

        val arg1 = compile { (BigInt(0), true, "zero") }.toUplc()
        assert((uplc $ arg1).evaluate == "zero".asTerm)

        val arg2 = compile { (BigInt(42), false, "ignored") }.toUplc()
        assert((uplc $ arg2).evaluate == "42".asTerm)

        val arg3 = compile { (BigInt(42), true, "ignored") }.toUplc()
        assert((uplc $ arg3).evaluate == "142".asTerm)
    }
     */

    // Test nested tuple pattern matching
    // TODO: Add special handling for BigInt() constructor in PatternMatchingCompiler
    /*
    test("pattern matching on nested tuples") {
        val compiled = compile { (x: ((BigInt, Boolean), String)) =>
            x match
                case ((BigInt(0), true), s) => s
                case ((n, false), _)        => n.toString
                case ((n, _), _)            => (n + BigInt(100)).toString
        }

        val uplc = compiled.toUplc(generateErrorTraces = true)

        val arg1 = compile { ((BigInt(0), true), "zero") }.toUplc()
        assert((uplc $ arg1).evaluate == "zero".asTerm)

        val arg2 = compile { ((BigInt(42), false), "ignored") }.toUplc()
        assert((uplc $ arg2).evaluate == "42".asTerm)

        val arg3 = compile { ((BigInt(42), true), "ignored") }.toUplc()
        assert((uplc $ arg3).evaluate == "142".asTerm)
    }
     */

    // Test pattern matching with variable binding at different levels
    test("pattern matching with variable bindings") {
        import scalus.cardano.onchain.plutus.prelude.*
        val compiled = compile { (x: List[Option[BigInt]]) =>
            x match
                case List.Cons(some @ Option.Some(v), _) if v > BigInt(0) => v
                case List.Cons(opt @ Option.None, tail)                   => tail.length
                case list @ List.Nil                                      => BigInt(-1)
                case _                                                    => BigInt(-2)
        }

        val uplc = compiled.toUplc(generateErrorTraces = true)

        val arg1 = compile {
            List.Cons(Option.Some(BigInt(42)), List.Nil)
        }.toUplc()
        assert((uplc $ arg1).evaluate == 42.asTerm)

        val arg2 = compile {
            List.Cons(Option.None: Option[BigInt], List.Cons(Option.Some(BigInt(1)), List.Nil))
        }.toUplc()
        assert((uplc $ arg2).evaluate == 1.asTerm)

        val arg3 = compile {
            List.Nil: List[Option[BigInt]]
        }.toUplc()
        assert((uplc $ arg3).evaluate == (-1).asTerm)
    }

    // Test exhaustiveness checking with @unchecked
    test("non-exhaustive pattern matching with @unchecked") {
        import scalus.cardano.onchain.plutus.prelude.*
        val compiled = compile { (x: Option[BigInt]) =>
            (x: @unchecked) match
                case Option.Some(v) => v
        }

        val uplc = compiled.toUplc(generateErrorTraces = true)

        val argSome = compile { Option.Some(BigInt(42)) }.toUplc()
        assert((uplc $ argSome).evaluate == 42.asTerm)

        // This should fail with an error
        val argNone = compile { Option.None: Option[BigInt] }.toUplc()
        val result = (uplc $ argNone).evaluateDebug
        assert(result.isFailure)
    }

    // Test pattern matching in nested contexts
    // TODO: Fix issue with sequential match expressions
    /*
    test("pattern matching within pattern matching") {
        import scalus.cardano.onchain.plutus.prelude.*
        val compiled = compile { (x: Option[List[BigInt]]) =>
            x match
                case Option.Some(list) =>
                    list match
                        case List.Cons(h, _) => h
                        case List.Nil        => BigInt(0)
                case Option.None => BigInt(-1)
        }

        val uplc = compiled.toUplc(generateErrorTraces = true)

        val arg1 = compile {
            Option.Some(List.Cons(BigInt(42), List.Nil))
        }.toUplc()
        assert((uplc $ arg1).evaluate == 42.asTerm)

        val arg2 = compile {
            Option.Some(List.Nil: List[BigInt])
        }.toUplc()
        assert((uplc $ arg2).evaluate == 0.asTerm)

        val arg3 = compile {
            Option.None: Option[List[BigInt]]
        }.toUplc()
        assert((uplc $ arg3).evaluate == (-1).asTerm)
    }
     */

    test("List in List pattern matching") {
        import scalus.cardano.onchain.plutus.prelude.*
        val compiled = compile { (l: List[List[BigInt]]) =>
            l match
                case List.Cons(headNode, List.Nil) => ()
                case _ => scalus.cardano.onchain.plutus.prelude.fail("123")
        }

        // println(compiled.pretty.render(100))

        val uplc = compiled.toUplc(generateErrorTraces = true)

        // Test case 1: List with exactly one inner list (should match first case and return Unit)
        val arg1 = compile {
            List.Cons(List.Cons(BigInt(1), List.Nil), List.Nil)
        }.toUplc()
        assert((uplc $ arg1).evaluate == ().asTerm)

        // Test case 2: Empty list (should match default case and fail)
        val arg2 = compile {
            List.Nil: List[List[BigInt]]
        }.toUplc()
        val result2 = (uplc $ arg2).evaluateDebug
        assert(result2.isFailure)

        // Test case 3: List with multiple inner lists (should match default case and fail)
        val arg3 = compile {
            List.Cons(
              List.Cons(BigInt(1), List.Nil),
              List.Cons(List.Cons(BigInt(2), List.Nil), List.Nil)
            )
        }.toUplc()
        val result3 = (uplc $ arg3).evaluateDebug
        assert(result3.isFailure)

    }

}
