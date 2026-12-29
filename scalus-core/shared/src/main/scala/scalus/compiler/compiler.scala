package scalus.compiler

import scalus.uplc.builtin.Data
import scalus.cardano.ledger.{Language, MajorProtocolVersion}
import scalus.compiler.sir.{Module, SIR, SIRDefaultOptions, SIRType, TargetLoweringBackend}
import scalus.uplc.BuiltinSemanticsVariant
import scalus.utils.Macros

case class Options(
    targetLoweringBackend: TargetLoweringBackend = SIRDefaultOptions.targetLoweringBackend,
    targetLanguage: Language = Language.PlutusV3,
    targetProtocolVersion: MajorProtocolVersion = MajorProtocolVersion.vanRossemPV,
    generateErrorTraces: Boolean = SIRDefaultOptions.generateErrorTraces,
    removeTraces: Boolean = SIRDefaultOptions.removeTraces,
    optimizeUplc: Boolean = SIRDefaultOptions.optimizeUplc,
    uplcOptimizers: Seq[scalus.uplc.transform.Optimizer] = Seq.empty,
    cseIterations: Int = 2,
    cceEnabled: Boolean = false,
    debugLevel: Int = SIRDefaultOptions.debugLevel,
    debug: Boolean = false,
    /** When true, marks the first `(error)` node of the compiled UPLC program as
      * `[(error) (con integer 3)]` so offchain tooling can identify the script as Scalus-generated.
      * The marker sits on an unreachable branch, so it costs no execution budget - only 3 bytes of
      * script size. A program with no `(error)` node is left untagged. Enabling or disabling this
      * changes the script hash, so do not toggle for an already-deployed contract. See
      * [[scalus.uplc.ScalusTag]].
      */
    addScalusTag: Boolean = false,
    /** When true, prints a warning (with source position) each time a whole-list representation
      * conversion is emitted between UplcConstr and SumBuiltinList. Useful for diagnosing
      * unexpected Data↔UplcConstr conversions during optimization work.
      */
    warnListConversions: Boolean = false,
    /** When true, suppresses all `LoweringContext.warn` output emitted during SIR lowering (e.g.
      * the "Unification failure" / "casting unrelated types" diagnostics). Use to keep test logs
      * clean when a warning is a known false positive.
      */
    noWarn: Boolean = false,
    /** When true (the default) and `targetProtocolVersion >= vanRossemPV`, `plutus.v1.Value`
      * operations (`quantityOf`, `+`, `-`, `*`, `negate`, `containsAtLeast`) lower to the CIP-153
      * builtins (`lookupCoin`, `unionValue`, `scaleValue`, `valueContains`). The builtins require
      * values in canonical form (strictly ascending keys, no zero amounts, no empty inner maps,
      * keys <= 32 bytes, amounts within the signed 128-bit range) and make the script fail
      * otherwise, and `unionValue`/`scaleValue` fail on 128-bit overflow - stricter than the
      * portable lowering, which tolerates malformed values. Set to false to keep the portable
      * lowering at any PV.
      */
    valueBuiltins: Boolean = true,
    /** When true, [[scalus.uplc.transform.LetChainRegroup]] re-associates chains of independent
      * lets into multi-argument applications, which `CaseConstrApply` then encodes as one
      * `case (constr 0 [...])` per run instead of one `Apply` + `LamAbs` per binding. Saves `N - 2`
      * machine steps per run of `N` at the cost of about one script byte, so only runs of 5+ are
      * grouped. Plutus V3 only; off by default.
      *
      * Declared last so adding it does not shift the positional accessors of the fields above.
      */
    letChainRegroup: Boolean = false,
    /** Passes over SIR that the compiler is given. `SIR.toUplc` and a `CompiledPlutus` run them on
      * the SIR they lower, in this order, before the compiler's own passes: a pass sees the
      * specification clauses and the traces of the code. Each changes the script, so the passes are
      * part of what a script hash is of. See [[scalus.compiler.sir.SirPass]], and [[withSirPasses]]
      * for the SIR that is lowered.
      *
      * Declared after `letChainRegroup`, for the same reason.
      */
    sirPasses: Seq[scalus.compiler.sir.SirPass] = Seq.empty
) {

    /** `sir` after the passes of [[sirPasses]], in their order: the SIR that is lowered, which a
      * tool that reads the SIR of a script must read too.
      */
    def withSirPasses(sir: SIR): SIR = sirPasses.foldLeft(sir)((term, pass) => pass(term))

    /** Returns a copy with `addScalusTag` set to `enable`. */
    def withScalusTag(enable: Boolean = true): Options =
        copy(addScalusTag = enable)

    /** The protocol version `SIR.toUplc` lowers for with these options: the one that introduces
      * PlutusV4 for a V4 [[targetLanguage]], else [[targetProtocolVersion]]. Wrap its term in a
      * program for it (`Program.plutusV3(term, protocolVersion)`). A `CompiledPlutus` lowers for
      * its own language and [[targetProtocolVersion]].
      */
    def loweringProtocolVersion: MajorProtocolVersion =
        if targetLanguage == Language.PlutusV4 then Language.PlutusV4.introducedInVersion
        else targetProtocolVersion

    /** The builtin semantics variants a [[targetLanguage]] script compiled for
      * [[loweringProtocolVersion]] can run under: that of the protocol version and of every later
      * one, as the ledger evaluates a script under the variant current at the time
      * (`BuiltinSemanticsVariant.fromProtocolAndPlutusVersionOn`). The optimizers count a builtin
      * as total only if it is total in each of them (`Optimizer.apply(term, options)`).
      */
    def builtinSemanticsVariants: Set[BuiltinSemanticsVariant] =
        BuiltinSemanticsVariant.fromProtocolAndPlutusVersionOn(
          loweringProtocolVersion,
          targetLanguage
        )
}

object Options {
    val default: Options = Options()

    val debug: Options = Options(
      targetLoweringBackend = TargetLoweringBackend.SirToUplcV3Lowering,
      generateErrorTraces = true,
      optimizeUplc = false,
      debug = false
    )

    val release: Options = Options(
      targetLoweringBackend = TargetLoweringBackend.SirToUplcV3Lowering,
      generateErrorTraces = false,
      removeTraces = true,
      optimizeUplc = true,
      debug = false,
      addScalusTag = true
    )

    /** Same as [[release]] but without the Scalus identification tag. Use this when byte-for-byte
      * output stability matters — e.g. pinned script hashes in tests, or existing deployed
      * contracts being recompiled for verification.
      */
    val releaseUntagged: Options = release.withScalusTag(false)

    /** Preset for van Rossem hard fork (protocol version 11) features. Enables case-on-builtins,
      * batch6 builtins, and dropList field access.
      *
      * Since the van Rossem hard fork (2026-07-18) this is the default, so this preset equals
      * [[default]]; it is kept for source compatibility.
      */
    val vanRossem: Options = Options(
      targetProtocolVersion = MajorProtocolVersion.vanRossemPV
    )

    /** Preset targeting protocol version 10 (Plomin hard fork). Use to reproduce pre-van-Rossem
      * output — e.g. to keep the script hash of a contract compiled before the PV11 default switch.
      * PV11-only lowering (case-on-builtins, batch6 builtins, dropList field access) is disabled.
      */
    val plomin: Options = Options(
      targetProtocolVersion = MajorProtocolVersion.plominPV
    )
}

def defaultOptions: Options = Options.default

inline def fieldAsData[A](inline expr: A => Any): Data => Data = ${
    Macros.fieldAsDataMacro('expr)
}

/** Returns the 0-based field index of a case-class field at compile time.
  *
  * Useful in assembler mode with `dropList` to avoid hardcoding field offsets:
  * {{{
  * dropList(offsetOf[TxInfo](_.signatories), txInfoFields)
  * // expands to: dropList(BigInt(8), txInfoFields)
  * }}}
  *
  * @tparam A
  *   the case class type
  * @param expr
  *   a single-level field selector, e.g. `_.signatories`
  * @return
  *   the field index as `BigInt`
  */
inline def offsetOf[A](inline expr: A => Any): BigInt = ${
    Macros.fieldOffsetMacro('expr)
}

/** Compiles the given expression to a [[scalus.compiler.sir.SIR]] at compile time using the Scalus
  * compiler plugin.
  *
  * @param e
  *   The expression to compile.
  * @return
  *   The compiled [[scalus.compiler.sir.SIR]].
  *
  * @example
  *   {{{
  *   val sir = scalus.compiler.compile(true) // Compiles the expression `true` to a SIR
  *   val uplc = sir.toUplc() // Converts the SIR to UPLC
  *   }}}
  */
def compile(e: Any): SIR = throwCompilerPluginMissingException()

/** Compiles the given expression to a [[scalus.compiler.sir.SIR]] at compile time using the Scalus
  * compiler plugin, with explicit compiler options.
  *
  * @param options
  *   The compiler options to use.
  * @param e
  *   The expression to compile.
  * @return
  *   The compiled [[scalus.compiler.sir.SIR]].
  */
def compileWithOptions(options: Options, e: Any): SIR = throwCompilerPluginMissingException()

/** Compiles the given expression to a [[scalus.compiler.sir.SIR]] at compile time using the Scalus
  * compiler plugin, producing debug output during the compilation.
  *
  * @param e
  *   The expression to compile.
  * @return
  *   The compiled [[scalus.compiler.sir.SIR]].
  */
def compileDebug(e: Any): SIR = throwCompilerPluginMissingException()

/** Compiles the given expression to a [[scalus.compiler.sir.SIR]] at compile time using the Scalus
  * compiler plugin, with explicit compiler options and debug output.
  *
  * @param options
  *   The compiler options to use.
  * @param e
  *   The expression to compile.
  * @return
  *   The compiled [[scalus.compiler.sir.SIR]].
  */
def compileDebugWithOptions(options: Options, e: Any): SIR =
    throwCompilerPluginMissingException()

/** Compiles the given expression to a [[scalus.compiler.sir.SIRType]] at compile time using the
  * Scalus compiler plugin.
  *
  * @tparam T
  *   The type to compile.
  * @return
  *   The compiled [[scalus.compiler.sir.SIRType]].
  *
  * @example
  *   {{{
  *   // Compiles the type `BigInt` to a SIRType.Integer
  *   val sirType = scalus.compiler.compileType[BigInt]
  *   }}}
  */
def compileType[T]: SIRType = throwCompilerPluginMissingException()

/** Collects SIR modules from the given `@Compile` objects at compile time.
  *
  * The Scalus compiler plugin intercepts this call and replaces it with a `Map[String, Module]`
  * containing the SIR modules of the referenced objects. Each argument must be a fully qualified
  * name of a `@Compile` object (e.g., `"scalus.compiler.intrinsics.BuiltinListOperations"`).
  *
  * @param moduleNames
  *   Fully qualified names of `@Compile` objects.
  * @return
  *   A map from module name (with `$` suffix) to [[scalus.compiler.sir.Module]].
  */
def compiledModules(moduleNames: String*): Map[String, Module] =
    throwCompilerPluginMissingException()

/** Generates a `scalus.compiler.compile(code)` call at compile time.
  *
  * When you want to use [[compile]] in an inline method you can't do it directly, because the
  * Scalus compiler plugin finds the call to `compile` and replaces it with the compiled code. Which
  * is not what you want in this case!
  *
  * For example this will not work:
  * {{{
  *   inline def myTest(inline code: Any): SIR = {
  *       scalus.compiler.compile(code).toUplc().evaluate
  *   }
  * }}}
  *
  * Instead, you should use this method:
  * {{{
  *  inline def myTest(inline code: Any): SIR = {
  *     scalus.compiler.compileInline(code).toUplc().evaluate
  *  }
  * }}}
  */
inline def compileInline(inline code: Any): SIR = ${
    CompiledProgramRoot.generateCompileCall('code)
}

inline def compileInlineWithOptions(inline options: Options, inline code: Any): SIR = ${
    CompiledProgramRoot.generateCompileCall('options, 'code)
}

private def throwCompilerPluginMissingException(): Nothing =
    throw new RuntimeException(
      "This method call is handled by the Scalus compiler plugin. " +
          "If you see this message at runtime, the compiler plugin is not enabled. " +
          "Try adding the compiler plugin to your build.sbt: " +
          "compilerPlugin(\"org.scalus\" % \"scalus-plugin\" % scalusPluginVersion cross CrossVersion.full)"
    )
