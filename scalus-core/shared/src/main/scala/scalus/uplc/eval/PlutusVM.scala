package scalus.uplc.eval

import scalus.uplc.builtin.{platform, PlatformSpecific, given}
import scalus.cardano.ledger.{CardanoInfo, ExUnits, Language, MajorProtocolVersion}
import scalus.uplc.*

/** A script declares a Plutus Core version that its language may not declare at the protocol
  * version (see [[PlutusCoreVersion.availableIn]]). Plutus checks it before it runs the script and
  * fails with `PlutusCoreLanguageNotAvailableError`, a phase 2 failure: a script failure, so a
  * [[MachineError]].
  */
class PlutusCoreVersionNotAvailable(
    val version: (Int, Int, Int),
    val language: Language,
    val protocolVersion: MajorProtocolVersion
) extends MachineError(
      PlutusCoreVersionNotAvailable.message(version, language, protocolVersion)
    )

object PlutusCoreVersionNotAvailable {
    private def message(
        version: (Int, Int, Int),
        language: Language,
        protocolVersion: MajorProtocolVersion
    ): String = {
        def show(v: (Int, Int, Int)) = s"${v._1}.${v._2}.${v._3}"
        val available = PlutusCoreVersion.availableIn(language, protocolVersion).toSeq.sorted
        val declared = s"A $language script cannot declare Plutus Core ${show(version)} " +
            s"at protocol version ${protocolVersion.version}"
        if available.isEmpty then s"$declared: $language is not available there"
        else s"$declared; it may declare ${available.map(show).mkString(", ")}"
    }
}

/** Plutus VM facade.
  *
  *   - Term is a representation of a UPLC term.
  *   - Term can be named, debruijned, or both.
  *   - Term can be evaluated by [[CekMachine]]
  *   - Program is a versioned UPLC term. The version, a [[PlutusCoreVersion]], decides whether it
  *     may hold `constr`/`case` (1.1.0) and whether `case` on Data evaluates (1.2.0, from protocol
  *     version 12). An evaluation of a term without its program assumes
  *     [[PlutusCoreVersion.latest]].
  *   - Plutus Script is a UPLC Program that should be evaluated according to the Plutus
  *     specification. This includes CIP-117.
  *
  * @param language
  *   The Plutus version
  * @param machineParams
  *   The machine parameters
  * @param semanticVariant
  *   The builtin semantics variant
  * @param platformSpecific
  *   The platform specific implementation of certain functions used by VM builtins
  */
class PlutusVM(
    val language: Language,
    val machineParams: MachineParams,
    val semanticVariant: BuiltinSemanticsVariant,
    platformSpecific: PlatformSpecific,
    val protocolVersion: MajorProtocolVersion = MajorProtocolVersion.vanRossemPV
) {
    private val builtins = new CardanoBuiltins(
      machineParams.builtinCostModel,
      platformSpecific,
      semanticVariant
    )

    // The gates of Plutus `defaultCaserBuiltinFor` (PlutusLedgerApi/Common/Eval.hs). Case on a
    // builtin value needs van Rossem (PV11). Casing on Data (Data.Constr only, branch selected by
    // the constructor tag) also needs Dijkstra (PV12) and a program of Plutus Core 1.2.0, so it
    // is decided for each evaluation, from the version of the program.
    private val caseOnBuiltinsEnabled: Boolean =
        protocolVersion >= MajorProtocolVersion.vanRossemPV

    private def caseOnDataEnabled(plutusCoreVersion: (Int, Int, Int)): Boolean =
        PlutusCoreVersion.casesOnData(plutusCoreVersion, protocolVersion)

    /** Throws [[PlutusCoreVersionNotAvailable]] unless a script of this VM's language may declare
      * `version` at its protocol version, as Plutus checks before it runs a script
      * (`mkTermToEvaluate`): a phase 2 failure.
      */
    def requireVersionAvailable(version: (Int, Int, Int)): Unit = {
        if !PlutusCoreVersion.availableIn(language, protocolVersion).contains(version) then
            throw new PlutusCoreVersionNotAvailable(version, language, protocolVersion)
    }

    /** Evaluates a Plutus script according to the Plutus specification.
      *
      * This includes CIP-117.
      *
      * @param program
      *   The Plutus script
      * @param budgetSpender
      *   The budget spender
      * @param logger
      *   The logger
      * @return
      *   The result of the evaluation. Must be `Unit` for Plutus V3.
      * @throws PlutusCoreVersionNotAvailable
      *   if the language may not declare the program's version at this protocol version
      * @throws RuntimeException
      *   if the result is not valid
      */
    def evaluateScript(
        program: DeBruijnedProgram,
        budgetSpender: BudgetSpender,
        logger: Logger
    ): Term = {
        requireVersionAvailable(program.version)
        val result = evaluateDeBruijnedTerm(program.term, program.version, budgetSpender, logger)
        if isResultValid(result) then result
        else throw new InvalidReturnValue(result)
    }

    /** Evaluates a Plutus script according to the Plutus specification.
      *
      * This includes CIP-117.
      *
      * @param program
      *   The Plutus script
      * @return
      *   The result of the evaluation
      */
    def evaluateScriptDebug(program: DeBruijnedProgram): Result =
        runScriptWithBudgetTracking(program, profiling = false)

    /** Evaluates a Plutus script with profiling enabled.
      *
      * Like [[evaluateScriptDebug]] but also collects profiling data by source location and
      * function. Access profiling data via `result.profile`.
      *
      * @param program
      *   The Plutus script
      * @return
      *   Result with `profile` set
      */
    def evaluateScriptProfile(program: DeBruijnedProgram): Result =
        runScriptWithBudgetTracking(program, profiling = true)

    private def runScriptWithBudgetTracking(
        program: DeBruijnedProgram,
        profiling: Boolean
    ): Result = {
        if !PlutusCoreVersion.availableIn(language, protocolVersion).contains(program.version) then
            val e = new PlutusCoreVersionNotAvailable(program.version, language, protocolVersion)
            Result.Failure(e, ExUnits.zero, Map.empty, Seq.empty)
        else
            runWithBudgetTracking(
              program.term,
              program.version,
              CountingBudgetSpender(),
              profiling = profiling,
              tracing = true,
              validateResult = true
            )
    }

    /** Evaluates a debruijned term using the CEK machine, as a term of a program of
      * [[PlutusCoreVersion.latest]]. This method does not follow CIP-117.
      *
      * @param debruijnedTerm
      *   The debruijned term
      * @param budgetSpender
      *   The budget spender
      * @param logger
      *   The logger
      * @return
      *   The evaluated term
      * @throws RuntimeException
      */
    def evaluateDeBruijnedTerm(
        debruijnedTerm: Term,
        budgetSpender: BudgetSpender = NoBudgetSpender,
        logger: Logger = NoLogger,
        tracing: Boolean = false
    ): Term =
        DeBruijn.fromDeBruijnTerm(
          cekMachine(PlutusCoreVersion.latest, budgetSpender, logger, tracing)
              .evaluateTerm(debruijnedTerm)
        )

    /** Evaluates a debruijned term of a program of `plutusCoreVersion` using the CEK machine. This
      * method does not follow CIP-117, and does not check that the language may declare the version
      * ([[requireVersionAvailable]]).
      *
      * @param debruijnedTerm
      *   The debruijned term
      * @param plutusCoreVersion
      *   The version of the program the term is from, see [[PlutusCoreVersion]]
      * @param budgetSpender
      *   The budget spender
      * @param logger
      *   The logger
      * @return
      *   The evaluated term
      * @throws RuntimeException
      */
    def evaluateDeBruijnedTerm(
        debruijnedTerm: Term,
        plutusCoreVersion: (Int, Int, Int),
        budgetSpender: BudgetSpender,
        logger: Logger
    ): Term =
        DeBruijn.fromDeBruijnTerm(
          cekMachine(plutusCoreVersion, budgetSpender, logger, tracing = false)
              .evaluateTerm(debruijnedTerm)
        )

    /** [[evaluateDeBruijnedTerm]] for its budget and logs only: the result stays a De Bruijn term
      * and is dropped, so nothing converts it. For the JIT's `UplcEvaluator.run` (its spec
      * [EV-16]).
      */
    private[scalus] def runDeBruijnedTerm(
        debruijnedTerm: Term,
        budgetSpender: BudgetSpender,
        logger: Logger
    ): Unit =
        runDeBruijnedTerm(debruijnedTerm, PlutusCoreVersion.latest, budgetSpender, logger)

    /** [[runDeBruijnedTerm]] for a term of a program of `plutusCoreVersion` */
    private[scalus] def runDeBruijnedTerm(
        debruijnedTerm: Term,
        plutusCoreVersion: (Int, Int, Int),
        budgetSpender: BudgetSpender,
        logger: Logger
    ): Unit =
        cekMachine(plutusCoreVersion, budgetSpender, logger, tracing = false)
            .evaluateTerm(debruijnedTerm): Unit

    private def cekMachine(
        plutusCoreVersion: (Int, Int, Int),
        budgetSpender: BudgetSpender,
        logger: Logger,
        tracing: Boolean
    ): CekMachine =
        new CekMachine(
          machineParams,
          budgetSpender,
          logger,
          builtins.getBuiltinRuntime,
          caseOnBuiltinsEnabled,
          tracing = tracing,
          caseOnDataEnabled = caseOnDataEnabled(plutusCoreVersion)
        )

    /** Evaluates a debruijned term with profiling enabled. Does not follow CIP-117.
      *
      * Like [[evaluateDeBruijnedTerm]] but also collects profiling data. Access profiling data via
      * `result.profile`.
      *
      * @param debruijnedTerm
      *   The debruijned term
      * @return
      *   Result with `profile` set
      */
    def evaluateDeBruijnedTermProfile(debruijnedTerm: Term): Result =
        runWithBudgetTracking(
          debruijnedTerm,
          PlutusCoreVersion.latest,
          CountingBudgetSpender(),
          profiling = true,
          tracing = false,
          validateResult = false
        )

    /** Shared tracked execution with an explicit budget spender, for a term of a program of
      * [[PlutusCoreVersion.latest]].
      */
    private[eval] def runWithBudgetTracking(
        debruijnedTerm: Term,
        budgetSpender: BudgetSpender,
        profiling: Boolean,
        tracing: Boolean,
        validateResult: Boolean
    ): Result =
        runWithBudgetTracking(
          debruijnedTerm,
          PlutusCoreVersion.latest,
          budgetSpender,
          profiling,
          tracing,
          validateResult
        )

    /** Shared tracked execution with an explicit budget spender, for a term of a program of
      * `plutusCoreVersion`.
      */
    private[eval] def runWithBudgetTracking(
        debruijnedTerm: Term,
        plutusCoreVersion: (Int, Int, Int),
        budgetSpender: BudgetSpender,
        profiling: Boolean,
        tracing: Boolean,
        validateResult: Boolean
    ): Result = {
        val spenderLogger = TallyingBudgetSpenderLogger(budgetSpender)
        val cek = new CekMachine(
          machineParams,
          spenderLogger,
          spenderLogger,
          builtins.getBuiltinRuntime,
          caseOnBuiltinsEnabled,
          profiling = profiling,
          tracing = tracing,
          caseOnDataEnabled = caseOnDataEnabled(plutusCoreVersion)
        )
        try
            val term = DeBruijn.fromDeBruijnTerm(cek.evaluateTerm(debruijnedTerm))
            if validateResult && !isResultValid(term) then throw new InvalidReturnValue(term)
            Result.Success(
              term,
              spenderLogger.getSpentBudget,
              spenderLogger.costs.toMap,
              spenderLogger.getLogs.toSeq,
              profile = cek.getProfile.map(_.copy(traces = spenderLogger.traces))
            )
        catch
            // Every exception becomes a failed result: the machine's own errors are script
            // failures, anything else is a defect in Scalus. A fault inside a builtin arrives
            // wrapped in `BuiltinError`, whose `cause` is the original exception.
            case e: Exception =>
                Result.Failure(
                  e,
                  spenderLogger.getSpentBudget,
                  spenderLogger.costs.toMap,
                  spenderLogger.getLogs.toSeq,
                  profile = cek.getProfile.map(_.copy(traces = spenderLogger.traces))
                )
    }

    /** Plutus V3 and V4 require the result to be `Unit` to be considered valid.
      * @param res
      *   The result term
      * @return
      *   `true` if the result is valid, `false` otherwise
      *
      * @see
      *   [CIP-117](https://cips.cardano.org/cip/CIP-0117/)
      */
    private[uplc] def isResultValid(res: Term): Boolean = (language, res) match
        case (Language.PlutusV1 | Language.PlutusV2, _)                            => true
        case (Language.PlutusV3 | Language.PlutusV4, Term.Const(Constant.Unit, _)) => true
        case _                                                                     => false
}

/** Companion object for PlutusVM that provides factory methods for creating VM instances for
  * different Plutus versions (V1, V2, V3, V4).
  */
object PlutusVM {

    /** Creates a Plutus V1 VM with custom parameters.
      *
      * @param params
      *   Custom machine parameters to use for the VM
      * @return
      *   A configured Plutus V1 VM instance
      */
    def makePlutusV1VM(params: MachineParams): PlutusVM =
        makePlutusV1VM(params, CardanoInfo.mainnet.majorProtocolVersion)

    /** Creates a Plutus V1 VM with default parameters.
      *
      * @return
      *   A Plutus V1 VM instance with default post-Conway parameters
      */
    def makePlutusV1VM(): PlutusVM = {
        val params = MachineParams.fromProtocolParams(
          CardanoInfo.mainnet.protocolParams,
          Language.PlutusV1
        )
        makePlutusV1VM(params)
    }

    /** Creates a Plutus V1 VM with custom parameters and a specific protocol version.
      *
      * Use `MajorProtocolVersion.vanRossemPV` to enable protocol version 11 features
      * (case-on-builtins, batch6 builtins like ExpModInteger), and
      * `MajorProtocolVersion.dijkstraPV` to also enable case on `Data.Constr` in a program of
      * Plutus Core 1.2.0.
      *
      * @param params
      *   Custom machine parameters to use for the VM
      * @param protocolVersion
      *   The target protocol version
      * @return
      *   A configured Plutus V1 VM instance
      */
    def makePlutusV1VM(params: MachineParams, protocolVersion: MajorProtocolVersion): PlutusVM = {
        val semanticVariant = BuiltinSemanticsVariant.fromProtocolAndPlutusVersion(
          protocolVersion,
          Language.PlutusV1
        )
        new PlutusVM(
          Language.PlutusV1,
          params,
          semanticVariant,
          platform,
          protocolVersion
        )
    }

    /** Creates a Plutus V1 VM with default parameters and a specific protocol version.
      *
      * Use `MajorProtocolVersion.vanRossemPV` to enable protocol version 11 features
      * (case-on-builtins, batch6 builtins like ExpModInteger), and
      * `MajorProtocolVersion.dijkstraPV` to also enable case on `Data.Constr` in a program of
      * Plutus Core 1.2.0.
      *
      * @param protocolVersion
      *   The target protocol version
      * @return
      *   A Plutus V1 VM instance with default parameters
      */
    def makePlutusV1VM(protocolVersion: MajorProtocolVersion): PlutusVM = {
        val params = MachineParams.defaultParamsFor(Language.PlutusV1, protocolVersion)
        makePlutusV1VM(params, protocolVersion)
    }

    /** Creates a Plutus V2 VM with custom parameters.
      *
      * @param params
      *   Custom machine parameters to use for the VM
      * @return
      *   A configured Plutus V2 VM instance
      */
    def makePlutusV2VM(params: MachineParams): PlutusVM =
        makePlutusV2VM(params, CardanoInfo.mainnet.majorProtocolVersion)

    /** Creates a Plutus V2 VM with default parameters.
      *
      * @return
      *   A Plutus V2 VM instance with default post-Conway parameters
      */
    def makePlutusV2VM(): PlutusVM = {
        val params = MachineParams.fromProtocolParams(
          CardanoInfo.mainnet.protocolParams,
          Language.PlutusV2
        )
        makePlutusV2VM(params)
    }

    /** Creates a Plutus V2 VM with custom parameters and a specific protocol version.
      *
      * Use `MajorProtocolVersion.vanRossemPV` to enable protocol version 11 features
      * (case-on-builtins, batch6 builtins like ExpModInteger), and
      * `MajorProtocolVersion.dijkstraPV` to also enable case on `Data.Constr` in a program of
      * Plutus Core 1.2.0.
      *
      * @param params
      *   Custom machine parameters to use for the VM
      * @param protocolVersion
      *   The target protocol version
      * @return
      *   A configured Plutus V2 VM instance
      */
    def makePlutusV2VM(params: MachineParams, protocolVersion: MajorProtocolVersion): PlutusVM = {
        val semanticVariant = BuiltinSemanticsVariant.fromProtocolAndPlutusVersion(
          protocolVersion,
          Language.PlutusV2
        )
        new PlutusVM(
          Language.PlutusV2,
          params,
          semanticVariant,
          platform,
          protocolVersion
        )
    }

    /** Creates a Plutus V2 VM with default parameters and a specific protocol version.
      *
      * Use `MajorProtocolVersion.vanRossemPV` to enable protocol version 11 features
      * (case-on-builtins, batch6 builtins like ExpModInteger), and
      * `MajorProtocolVersion.dijkstraPV` to also enable case on `Data.Constr` in a program of
      * Plutus Core 1.2.0.
      *
      * @param protocolVersion
      *   The target protocol version
      * @return
      *   A Plutus V2 VM instance with default parameters
      */
    def makePlutusV2VM(protocolVersion: MajorProtocolVersion): PlutusVM = {
        val params = MachineParams.defaultParamsFor(Language.PlutusV2, protocolVersion)
        makePlutusV2VM(params, protocolVersion)
    }

    /** Creates a Plutus V3 VM with custom parameters.
      *
      * @param params
      *   Custom machine parameters to use for the VM
      * @return
      *   A configured Plutus V3 VM instance
      */
    def makePlutusV3VM(params: MachineParams): PlutusVM =
        makePlutusV3VM(params, CardanoInfo.mainnet.majorProtocolVersion)

    /** Creates a Plutus V3 VM with default parameters.
      *
      * @return
      *   A Plutus V3 VM instance with default parameters
      */
    def makePlutusV3VM(): PlutusVM = {
        val params = MachineParams.fromProtocolParams(
          CardanoInfo.mainnet.protocolParams,
          Language.PlutusV3
        )
        makePlutusV3VM(params)
    }

    /** Creates a Plutus V3 VM with a specific protocol version.
      *
      * Use `MajorProtocolVersion.vanRossemPV` to enable protocol version 11 features
      * (case-on-builtins, batch6 builtins like ExpModInteger), and
      * `MajorProtocolVersion.dijkstraPV` to also enable case on `Data.Constr` in a program of
      * Plutus Core 1.2.0.
      *
      * @param params
      *   Custom machine parameters to use for the VM
      * @param protocolVersion
      *   The target protocol version
      * @return
      *   A configured Plutus V3 VM instance
      */
    def makePlutusV3VM(params: MachineParams, protocolVersion: MajorProtocolVersion): PlutusVM = {
        val semanticVariant = BuiltinSemanticsVariant.fromProtocolAndPlutusVersion(
          protocolVersion,
          Language.PlutusV3
        )
        new PlutusVM(
          Language.PlutusV3,
          params,
          semanticVariant,
          platform,
          protocolVersion
        )
    }

    /** Creates a Plutus V3 VM with default parameters and a specific protocol version.
      *
      * Use `MajorProtocolVersion.vanRossemPV` to enable protocol version 11 features
      * (case-on-builtins, batch6 builtins like ExpModInteger), and
      * `MajorProtocolVersion.dijkstraPV` to also enable case on `Data.Constr` in a program of
      * Plutus Core 1.2.0.
      *
      * The default parameters are mainnet's cost models, which do not have the 19 parameters of the
      * batch 7 builtins (`multiIndexArray`, `policies`, `assetCount`, `keepPolicies`,
      * `dropPolicies`) until the chain enacts them: until then they cost more than any budget here.
      * To run them, pass machine parameters whose cost model has them.
      *
      * @param protocolVersion
      *   The target protocol version
      * @return
      *   A Plutus V3 VM instance with default parameters
      */
    def makePlutusV3VM(protocolVersion: MajorProtocolVersion): PlutusVM = {
        val params = MachineParams.defaultParamsFor(Language.PlutusV3, protocolVersion)
        makePlutusV3VM(params, protocolVersion)
    }
}
