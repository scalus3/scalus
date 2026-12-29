package scalus.compiler.sir.lowering

import scalus.cardano.ledger.Language
import scalus.compiler.Options
import scalus.compiler.sir.lowering.simple.{ScottEncodingLowering, SumOfProductsLowering}
import scalus.compiler.sir.transform.{BooleanOptimizer, EraseSpecifications, StaticArgumentTransformation}
import scalus.compiler.sir.{MutualRecursionElimination, RemoveTraces, SIR, TargetLoweringBackend}
import scalus.uplc.{Constant, Term}
import scalus.uplc.transform.{Optimizer, V1V2Optimizer, V3Optimizer}

/** The single SIR -> UPLC pipeline, shared by [[scalus.uplc.CompiledPlutus]] and the `sir.toUplc`
  * extensions:
  *
  * options.sirPasses -> EraseSpecifications -> removeTraces? -> BooleanOptimizer? ->
  * MutualRecursionElimination -> StaticArgumentTransformation? -> lower(backend) -> optimize? ->
  * fill positions
  *
  * The passes of `options.sirPasses` are the caller's, and run first, on the SIR that `run` is
  * given ([[scalus.compiler.Options.withSirPasses]]). After them EraseSpecifications nests the
  * linked definitions again, with a clause in the code or without one, so that a specification does
  * not change the script. SIR with code still in it that a pass was to remove
  * ([[scalus.compiler.sir.RemovedByPass]]) is refused.
  *
  * BooleanOptimizer and StaticArgumentTransformation both run when `options.optimizeUplc` is set.
  * MutualRecursionElimination is unconditional (backends reject multi-binding recursive lets);
  * running StaticArgumentTransformation after it lifts the peers-as-params static arguments MRE
  * introduces. The backends keep their own MRE calls as safety nets for direct construction - MRE
  * is idempotent, so the second call is a no-op walk.
  *
  * ScalusTag is NOT applied here - it is a program-level concern
  * ([[scalus.uplc.CompiledPlutus.program]]).
  */
object UplcPipeline {

    /** Runs the full SIR -> UPLC pipeline.
      *
      * @param sir
      *   the SIR to lower
      * @param options
      *   drives every step (traces, optimization, backend, protocol version)
      * @param language
      *   the backend's target language, also selecting the default optimizer
      * @param optimizer
      *   what runs when `options.optimizeUplc` is set and `options.uplcOptimizers` is empty
      *   (`uplcOptimizers`, when non-empty, replaces it)
      */
    def run(sir: SIR, options: Options, language: Language, optimizer: Optimizer): Term =
        run(sir, options, language, optimizer, optimizeBooleans = options.optimizeUplc)

    /** The SIR passes of [[run]] in their order, each with its name. A pass that `options` or
      * `optimizeBooleans` turns off is left out. The tests of the SIR type checker run this list,
      * so a pass added here is checked too.
      */
    private[scalus] def sirPasses(
        options: Options,
        optimizeBooleans: Boolean
    ): List[(String, SIR => SIR)] =
        options.sirPasses.toList.map(pass => pass.name -> (pass(_))) ++ List(
          Some(
            "EraseSpecifications" -> (
              if options.sirPasses.isEmpty then EraseSpecifications(_)
              else EraseSpecifications.afterPasses(_)
            )
          ),
          Option.when(options.removeTraces)("RemoveTraces" -> (RemoveTraces.transform(_))),
          Option.when(optimizeBooleans)("BooleanOptimizer" -> (BooleanOptimizer.optimize(_))),
          Some("MutualRecursionElimination" -> (MutualRecursionElimination(_))),
          Option.when(options.optimizeUplc)(
            "StaticArgumentTransformation" -> (StaticArgumentTransformation(_))
          )
        ).flatten

    /** [[run]] with the boolean pass forced on or off, so a measurement can compare the two
      * pipelines exactly. Production callers use the four-argument overload, where the pass follows
      * `options.optimizeUplc`.
      */
    private[scalus] def run(
        sir: SIR,
        options: Options,
        language: Language,
        optimizer: Optimizer,
        optimizeBooleans: Boolean
    ): Term = {
        val sirToLower = sirPasses(options, optimizeBooleans).foldLeft(sir) {
            case (term, (_, pass)) => pass(term)
        }
        refuseUnremoved(sirToLower)
        val uplc = options.targetLoweringBackend match
            case TargetLoweringBackend.ScottEncodingLowering =>
                ScottEncodingLowering(
                  sir = sirToLower,
                  generateErrorTraces = options.generateErrorTraces,
                  targetLanguage = language,
                  targetProtocolVersion = options.targetProtocolVersion
                ).lower()
            case TargetLoweringBackend.SumOfProductsLowering =>
                SumOfProductsLowering(
                  sir = sirToLower,
                  generateErrorTraces = options.generateErrorTraces,
                  targetLanguage = language,
                  targetProtocolVersion = options.targetProtocolVersion
                ).lower()
            case TargetLoweringBackend.SirToUplcV3Lowering =>
                SirToUplcV3Lowering(
                  sir = sirToLower,
                  generateErrorTraces = options.generateErrorTraces,
                  debug = options.debug,
                  warnListConversions = options.warnListConversions,
                  noWarn = options.noWarn,
                  targetLanguage = language,
                  targetProtocolVersion = options.targetProtocolVersion,
                  intrinsicModules = IntrinsicResolver.intrinsicModulesFor(options.valueBuiltins),
                  supportModules = IntrinsicResolver.defaultSupportModules
                ).lower()
        // the options of the script being lowered: `language` may differ from
        // `options.targetLanguage` (a PlutusV1 script compiled with the default options), and the
        // optimizers take the language and protocol version from them
        val target = options.copy(targetLanguage = language)
        val optimized =
            if options.uplcOptimizers.nonEmpty then
                options.uplcOptimizers.foldLeft(uplc)((term, opt) => opt(term, target))
            else if options.optimizeUplc then optimizer(uplc, target)
            else uplc
        // Give every still-position-less node a source location, so profiling and source-traces can
        // attribute the cost of generated/optimized spines (the UPLC optimizer rebuilds Apply/Case/
        // Constr nodes without positions). Run on the FINAL term, after optimization: bottom-up so a
        // spine node inherits the location of the leaf it operates on (where positions actually sit),
        // then top-down to fill any node with no positioned descendant from its nearest positioned
        // ancestor. Positions never affect flat encoding, budget, or evaluation — only diagnostics.
        optimized.fillEmptyPosBottomUp._1.fillEmptyPosTopDown(scalus.utils.ScalusSourcePos.empty)
    }

    /** The name in SIR of [[scalus.compiler.sir.RemovedByPass.removedBy]]. */
    private val RemovedBy = "scalus.compiler.sir.RemovedByPass$.removedBy"

    /** Refuses SIR with code in it that a pass was to remove: the caller did not give the pass in
      * `options.sirPasses`. It is looked for after the passes, once the definitions that nothing
      * uses are left out.
      */
    private def refuseUnremoved(sir: SIR): Unit =
        SIR.accumulate[Unit](
          sir,
          (),
          Set.empty,
          (node, _, _) =>
              node match
                  case SIR.Apply(
                        SIR.ExternalVar(_, RemovedBy, _, _),
                        SIR.Const(Constant.String(pass), _, _),
                        _,
                        anns
                      ) =>
                      throw LoweringException(
                        s"the program has code that the SIR pass $pass removes, and was compiled without the pass: add $pass to Options.sirPasses",
                        anns.pos
                      )
                  case _ => ()
        )

    /** The optimizer `run` should use when the caller has no version-specific one: V1/V2 ->
      * [[scalus.uplc.transform.V1V2Optimizer]] (V3Optimizer's CaseConstrApply emits Case/Constr
      * terms that are illegal before Plutus V3); otherwise [[scalus.uplc.transform.V3Optimizer]]
      * configured from the options.
      */
    def defaultOptimizer(language: Language, options: Options): Optimizer =
        language match
            case Language.PlutusV1 | Language.PlutusV2 => new V1V2Optimizer()
            case _ =>
                new V3Optimizer(
                  options.cseIterations,
                  options.cceEnabled,
                  options.letChainRegroup
                )
}
