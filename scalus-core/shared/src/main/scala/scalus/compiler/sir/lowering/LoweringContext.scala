package scalus.compiler.sir.lowering

import scalus.cardano.ledger.{Language, MajorProtocolVersion}
import scalus.compiler.sir.*
import scalus.uplc.UplcAnnotation

import scala.collection.mutable.Map as MutableMap

class LoweringContext(
    val decls: MutableMap[String, DataDecl] = MutableMap.empty,
    var varIdSeq: Int = 0,
    var scope: LocalScope = LocalScope.empty,
    val targetLanguage: Language = Language.PlutusV3,
    val targetProtocolVersion: MajorProtocolVersion = MajorProtocolVersion.vanRossemPV,
    val generateErrorTraces: Boolean = false,
    val warnListConversions: Boolean = false,
    val noWarn: Boolean = false,
    /** When true, unannotated `List[_]` / `Option[_]` types dispatch to `SumCaseUplcConstrEmitter`
      * (native-Constr form) instead of the default `SumBuiltinList` / `DataConstr` generator. Set
      * by `IntrinsicResolver` for the duration of lowering a dispatcher/support-op body that
      * operates on native-Constr lists/options. Saved and restored around each swap, mirroring
      * `typeUnifyEnv` / `typeVarReprEnv`.
      */
    var inUplcConstrListScope: Boolean = false,
    var typeUnifyEnv: SIRUnify.Env = SIRUnify.Env.empty,
    /** Parallel to `typeUnifyEnv.filledTypes`, but tracks the concrete UPLC representation for each
      * abstract TypeVar at its call site. Populated from actual argument representations at
      * intrinsic resolution time (see `IntrinsicResolver.bindElementTypeVars`). Queried by
      * `TypeVarSirTypeGenerator.toRepresentation` and `makeResolvedProxy` so conversions of
      * TypeVar-typed values use the caller's real representation instead of the abstract default.
      * Same save/restore discipline as `typeUnifyEnv`.
      */
    var typeVarReprEnv: Map[SIRType.TypeVar, LoweredValueRepresentation] = Map.empty,
    var debug: Boolean = false,
    var debugLevel: Int = 0,
    var nestingLevel: Int = 0,
    var enclosingLambdaParams: List[IdentifiableLoweredValue] = List.empty,
    val intrinsicModules: Map[String, Module] = Map.empty,
    val supportModules: Map[String, Module] = Map.empty,
) {

    /** Simple name of the innermost enclosing user function being lowered, or `""` outside any
      * named binding. Stamped into [[scalus.uplc.UplcAnnotation.functionName]] so tooling (the VS
      * Code UPLC source view) can group compiled UPLC by the source function it came from. It is
      * pure metadata: it never influences the generated code.
      *
      * Backed by a thread-local in the companion rather than by a plain field, because every
      * [[LoweredValue]] captures it at construction time (see [[LoweredValue.functionName]]) and
      * lowered values are built deep inside helpers that do not all carry a `LoweringContext`.
      * Several lowerings can run at once in one JVM (parallel sbt subprojects, parallel test
      * suites), so the state has to be per-thread. Always change it through [[withFunction]].
      */
    def currentFunction: String = LoweringContext.currentFunctionName

    private def currentFunction_=(name: String): Unit =
        LoweringContext.currentFunctionName = name

    /** Annotation for a term built at lowering time: position plus the enclosing function name. */
    def ann(pos: SIRPosition): UplcAnnotation = UplcAnnotation(pos, currentFunction)

    /** Run `body` with [[currentFunction]] set to `name`, restoring the previous value after. */
    def withFunction[A](name: String)(body: => A): A = {
        val saved = currentFunction
        currentFunction = name
        try body
        finally currentFunction = saved
    }

    private val bindingCache = MutableMap.empty[(String, String), Option[Binding]]

    /** Annotation-keyed cache of pre-lowered values. Indexed by Int.
      *
      * Used by intrinsic resolution as an alternative to identity-based `precomputedValues`: the
      * resolver substitutes references to lambda parameters with `SIR.Var(name, type, anns +
      * "argCache" → Const(Integer(idx)))`. `lowerSIR` checks the annotation and returns
      * `argCache(idx)` directly. Survives `substituteVarAndTypes` walking that creates fresh
      * SIR.Var instances (annotations are preserved in the copy).
      */
    val argCache: MutableMap[Int, LoweredValue] = MutableMap.empty
    private var argCacheNextId: Int = 0
    def newArgCacheKey(): Int = {
        val id = argCacheNextId
        argCacheNextId += 1
        id
    }

    /** The support bindings lowered at their first use, see [[ScalusRuntime.onDemandBinding]]. */
    private[lowering] val onDemandBindings: MutableMap[String, IdentifiableLoweredValue] =
        MutableMap.empty

    /** The type parameters of generic functions that can't be a type with no `Data` form, by name
      * and id: the function converts a value that depends on it to `Data`. See
      * [[typegens.UplcConstrOnTypeVarRepr.requireDataForm]].
      */
    private[lowering] val dataTypeParameters
        : MutableMap[(String, Long), typegens.UplcConstrOnTypeVarRepr.DataConversion] =
        MutableMap.empty

    /** The scope with the runtime functions only, as [[ScalusRuntime.initContext]] leaves it. */
    private[lowering] var topLevelScope: LocalScope = scope

    /** Runs `body` in the state that the context has at the start of the program, for a value that
      * is shared by all of it.
      */
    private[lowering] def atTopLevel[A](body: => A): A = {
        val saved = (scope, typeUnifyEnv, typeVarReprEnv, inUplcConstrListScope)
        scope = topLevelScope
        typeUnifyEnv = SIRUnify.Env.empty
        typeVarReprEnv = Map.empty
        inUplcConstrListScope = false
        try body
        finally
            scope = saved._1
            typeUnifyEnv = saved._2
            typeVarReprEnv = saved._3
            inUplcConstrListScope = saved._4
    }

    /** Cache for top-level recursive helpers (e.g. per-type `sumEq` functions emitted by
      * [[LoweringEq.generateSumUplcConstrEquals]]). Keyed by a stable type-fingerprint string. Each
      * entry is the recursive `IdentifiableLoweredValue` that subsequent uses can reference; the
      * corresponding rhs is registered in [[pendingTopLevelLetRecs]] and emitted as a let-rec
      * wrapping the lowered SIR root.
      */
    val cachedTopLevelHelpers
        : scala.collection.mutable.LinkedHashMap[String, IdentifiableLoweredValue] =
        scala.collection.mutable.LinkedHashMap.empty

    /** Diagnostic toggle: when true, [[lookupCachedHelper]] always returns `None`, forcing every
      * call site to materialize a fresh helper RHS instead of reusing a cached one. Used to bisect
      * Heisenbug failures whose root cause is a stale `cachedTopLevelHelpers` entry shared across
      * dispatches with subtly-different lowering env. Set via `-Dscalus.disable.helper.cache=1`.
      */
    private val disableHelperCache: Boolean =
        System.getProperty("scalus.disable.helper.cache") != null

    /** Cache lookup with a diagnostic disable knob. Call sites should use this instead of
      * `cachedTopLevelHelpers.get(...)` directly so the disable flag covers them uniformly.
      */
    def lookupCachedHelper(key: String): Option[IdentifiableLoweredValue] =
        if disableHelperCache then None
        else cachedTopLevelHelpers.get(key)

    /** Pending top-level let-rec bindings collected during lowering. After [[Lowering.lowerSIR]]
      * returns the lowered SIR root, the lowering driver wraps it with a chain of let-recs for each
      * entry. Entries are appended by innermost-completing helpers first (helper `+=`s AFTER any
      * transitively-triggered sub-helpers have completed their own `+=`), so with `foldRight`
      * wrapping, the first entry becomes outermost — inner helpers can see their outer
      * dependencies. NOT sound for mutually recursive sums; detect and reject those at
      * helper-construction time.
      */
    val pendingTopLevelLetRecs: scala.collection.mutable.ArrayBuffer[
      (IdentifiableLoweredValue, LoweredValue)
    ] = scala.collection.mutable.ArrayBuffer.empty

    /** Define a top-level recursive helper or reuse a previously-cached one for the same key.
      *
      * The recipe — shared by `ScalusRuntime.builtinListToUplcConstr`,
      * `ScalusRuntime.uplcConstrToBuiltinList`, and `LoweringEq.createSumEqHelper` — is:
      *
      *   1. Look up `cacheKey` in [[cachedTopLevelHelpers]]. On hit, return the cached var.
      *   2. On miss, allocate a fresh `VariableLoweredValue` from `funType`/`funRepr`.
      *   3. Register it in the cache BEFORE building the rhs so the rhs (built by `buildRhs`) can
      *      refer to the var for self-recursion.
      *   4. Build the rhs by calling `buildRhs(v)`.
      *   5. Append `(v, rhs)` to [[pendingTopLevelLetRecs]] so the lowering driver emits the
      *      let-rec wrapping the lowered SIR root.
      *
      * `label` is the short site name passed to [[LoweringContext.traceLetRec]] — used when
      * filtering `SCALUS_TRACE_LETREC` output — and the [[currentFunction]] the helper body is
      * built under, so the UPLC source view attributes the shared helper to a stable name.
      */
    def defineCachedTopLevelHelper(
        cacheKey: String,
        namePrefix: String,
        funType: SIRType,
        funRepr: LoweredValueRepresentation,
        label: String,
        pos: SIRPosition
    )(buildRhs: IdentifiableLoweredValue => LoweredValue): IdentifiableLoweredValue =
        lookupCachedHelper(cacheKey) match
            case Some(v) =>
                LoweringContext.traceLetRec("HIT", label, cacheKey)
                v
            case None =>
                // The helper is cached and shared by every later call site, so neither its body
                // nor the helper variable itself (whose functionName every reference re-emits, see
                // VariableLoweredValue.termInternal) may inherit the functionName of whichever
                // user function happened to trigger generation first: that would attribute the
                // helper's code to an unrelated function, encounter-order-dependently so. Build
                // everything under the stable site label instead.
                withFunction(label) {
                    val id = uniqueVarName(namePrefix)
                    val v = new VariableLoweredValue(
                      id = id,
                      name = id,
                      sir = SIR.Var(id, funType, AnnotationsDecl(pos)),
                      representation = funRepr
                    )
                    cachedTopLevelHelpers(cacheKey) = v
                    val rhs = buildRhs(v)
                    pendingTopLevelLetRecs += ((v, rhs))
                    LoweringContext.traceLetRec("ADD", label, cacheKey)
                    v
                }

    /** Find a binding in a provider module by module name and method name. */
    def findProviderBinding(providerModuleName: String, methodName: String): Option[Binding] = {
        val fullBindingName = s"$providerModuleName.$methodName"
        bindingCache.getOrElseUpdate(
          (providerModuleName, methodName),
          intrinsicModules
              .get(providerModuleName)
              .flatMap(
                _.defs.find(_.name == fullBindingName)
              )
        )
    }

    def uniqueVarName(prefix: String = "_v"): String = {
        varIdSeq += 1
        // The apostrophe separator keeps (prefix, seq) -> name injective (audit L5: "t1" + 2 and
        // "t" + 12 both concatenated to "t12", conflating ids) and cannot appear in a Scala
        // identifier, so generated names can never capture user variables. `'` is legal in
        // UPLC/Plutus textual names.
        s"$prefix'$varIdSeq"
    }

    def lower(sir: SIR, optTargetType: Option[SIRType] = None): LoweredValue = {
        Lowering.lowerSIR(sir, optTargetType)(using this)
    }

    /** If this is typevariable, try get the value from context, else leave it as is.
      * @param tp
      * @return
      */
    def resolveTypeVarIfNeeded(tp: SIRType): SIRType = {
        tp match {
            case tv: SIRType.TypeVar =>
                typeUnifyEnv.filledTypes.get(tv) match
                    case Some(resolvedType) => resolvedType
                    case None               => tp // leave as is
            case _ =>
                tp // leave as is
        }
    }

    def tryResolveTypeVar(tp: SIRType.TypeVar): Option[SIRType] = {
        typeUnifyEnv.filledTypes.get(tp)
    }

    /** Produce a stable fingerprint of the parts of the enclosing call-site state that a cached
      * helper's RHS captures from `lctx`, restricted to TypeVars occurring in `tps`.
      *
      * Helpers in `cachedTopLevelHelpers` are built once per cache key and reused on subsequent
      * hits — but their RHS bodies often consult `typeVarReprEnv` and the `inUplcConstrListScope`
      * flag during construction (e.g. element-repr resolution inside an `lvMatchList` body). If the
      * cache key omits this state, the FIRST caller's env wins, and later callers under a different
      * env get a helper RHS that doesn't match their context. This is the alone-vs-combined
      * Heisenbug pattern documented in sessions 11-15: the same `(type, fromRepr, toRepr)` cache
      * key produces functionally-different helpers depending on first-miss timing.
      *
      * Including this fingerprint in the cache key forces helpers with different captured env state
      * to live as separate entries.
      */
    def captureFingerprint(tps: SIRType*): String = {
        val freeTvs = OuterTypeLambdaWrappedLoweredValue.collectFreeTypeVars(tps)
        def tvId(tv: SIRType.TypeVar): String =
            s"${tv.name}#${tv.optId.getOrElse(0L)}"
        // For each free TypeVar in `tps`, capture two pieces of state:
        //   - resolution: `typeUnifyEnv.filledTypes.get(tv)` rendered with `showDebug` so
        //     resolved TypeVars include their IDs (avoids name collisions across distinct
        //     same-named TypeVars). The caller-provided `tps.show` does NOT capture this:
        //     `List[B]` rendering is the same whether B is resolved or not, so callers with
        //     `listType=List[B]` but different B-resolutions would otherwise share a helper.
        //   - abstract repr: `typeVarReprEnv.get(tv)` for unresolved TypeVars whose abstract
        //     representation affects helper RHS construction.
        // Plus `inUplcConstrListScope` (binary flag).
        //
        // Restricted to free TypeVars in `tps` to avoid over-specializing on irrelevant
        // env bindings — including the entire `filledTypes` over-keyed and broke valid
        // helper sharing across structurally-equivalent calls.
        val bindings = freeTvs.flatMap { tv =>
            val resolved = typeUnifyEnv.filledTypes.get(tv).map(_.showDebug)
            val repr =
                if resolved.isEmpty then typeVarReprEnv.get(tv).map(_.stableKey) else None
            if resolved.isEmpty && repr.isEmpty then None
            else
                Some(
                  s"${tvId(tv)}=${resolved.map("u:" + _).getOrElse("")}${repr.map("r:" + _).getOrElse("")}"
                )
        }
        s"scope=$inUplcConstrListScope|env=[${bindings.mkString(",")}]"
    }

    def log(msg: String): Unit = {
        val nestingPrefix = "  " * nestingLevel
        val msgLines = msg.split("\n")
        for line <- msgLines do {
            println(s"${nestingPrefix}${line}")
        }
    }

    /** Whether the target can carry UPLC 1.1.0 terms (`constr`/`case` over Constr values).
      *
      * Always on PlutusV3 and later; on PlutusV1/V2 only from the van Rossem hard fork, which
      * introduced UPLC 1.1.0 for those languages (`plcVersionsIntroducedIn` in plutus-ledger-api).
      * Plutus rejects `constr`/`case` in a 1.0.0 program at deserialization, so below this bound a
      * V1/V2 target must not emit them. This is distinct from case-on-builtins, which is a
      * protocol-version-11 feature for every language and is gated separately.
      */
    def uplc110Available: Boolean = targetLanguage match
        case Language.PlutusV1 | Language.PlutusV2 =>
            targetProtocolVersion >= MajorProtocolVersion.vanRossemPV
        case _ => true

    /** Fails lowering when `tp` can only be encoded with `constr`/`case` and the target has no UPLC
      * 1.1.0. Used where a type has no Data form, so there is nothing to fall back to.
      */
    def requireUplc110(tp: SIRType, why: String): Unit =
        if !uplc110Available then
            throw LoweringException(
              s"${tp.show} $why and needs UPLC 1.1.0 (constr/case), which $targetLanguage at " +
                  s"protocol version $targetProtocolVersion does not support: PlutusV1/V2 only " +
                  "carry it from protocol version 11 (van Rossem). Target protocol version 11 " +
                  "or PlutusV3.",
              SIRPosition.empty
            )

    def warn(msg: String, pos: SIRPosition): Unit = {
        if !noWarn then println(s"warning: ${msg} at ${pos.show}")
    }

    def info(msg: String, pos: SIRPosition): Unit = {
        println(s"info: ${msg} at ${pos.show}")
    }
}

object LoweringContext {

    /** Enclosing function name for the lowering running on the current thread. See
      * [[LoweringContext.currentFunction]] for why this is thread-local state instead of a field.
      */
    private val currentFunctionTL: ThreadLocal[String] = new ThreadLocal[String] {
        override def initialValue(): String = ""
    }

    def currentFunctionName: String = currentFunctionTL.get()

    private def currentFunctionName_=(name: String): Unit = currentFunctionTL.set(name)

    /** Process-wide trace facility for `pendingTopLevelLetRecs` add/hit events. Gated by
      * `SCALUS_TRACE_LETREC` env var (or `-Dscalus.trace.letrec=true` JVM prop). Emits a monotonic
      * counter so events across multiple `compile { }` calls in the same JVM can be interleaved and
      * diffed (run-alone vs. run-combined).
      *
      * Intended usage sites: `ScalusRuntime.builtinListToUplcConstr`,
      * `ScalusRuntime.uplcConstrToBuiltinList`, `LoweringEq.createSumEqHelper`.
      */
    private val letRecTraceEnabled: Boolean =
        sys.env.contains("SCALUS_TRACE_LETREC") ||
            sys.props.get("scalus.trace.letrec").exists(_ != "false")
    private val letRecCounter: java.util.concurrent.atomic.AtomicInteger =
        new java.util.concurrent.atomic.AtomicInteger(0)

    def traceLetRec(event: String, site: String, key: String): Unit =
        if letRecTraceEnabled then
            val n = letRecCounter.incrementAndGet()
            System.err.println(s"LETREC_$event #$n [$site] key=$key")

    def traceLetRecBoundary(tag: String): Unit =
        if letRecTraceEnabled then
            val n = letRecCounter.incrementAndGet()
            System.err.println(s"LETREC_BOUND #$n $tag")
}
