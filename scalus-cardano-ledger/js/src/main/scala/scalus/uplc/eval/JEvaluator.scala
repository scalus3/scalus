package scalus.uplc.eval

import scalus.serialization.cbor.Cbor
import scalus.cardano.ledger.*
import scalus.interop.{TsName, TsType}
import scalus.utils.scalajs.internal.*

import scala.scalajs.js
import scala.scalajs.js.JSConverters.*
import scala.scalajs.js.annotation.{JSExport, JSExportTopLevel}
import scala.scalajs.js.typedarray.Uint8Array

/** Synchronous evaluation of one script, or of every script of a transaction. */
@JSExportTopLevel("evaluator")
object JEvaluator {
    bindExports(this)

    /** Applies the arguments to the script, runs it, and reports what it cost.
      *
      * A script that fails comes back as a result with `isSuccess: false` and an `error` saying
      * why, together with the budget it spent and the traces it emitted. A Plutus V3 script must
      * return unit (CIP-117); V1 and V2 may return anything, as in the ledger.
      *
      * Before the script runs, it is checked as the ledger checks it: the language you name must
      * allow the Plutus Core version the script declares at the protocol version you name.
      * Otherwise the result is a `SCRIPT_FAILURE` that spent nothing. Nothing else is checked: a
      * builtin that protocol never had still runs. Whether a chain would accept the script is
      * `Script.isWellFormed`'s question.
      *
      * It builds the machine from `options` on every call. To evaluate many scripts with the same
      * options, build a `PlutusVM` once and call its `evaluateScript`.
      *
      * @param script
      *   the script, as hex or bytes of raw flat, single CBOR or double CBOR, or a `Program`
      * @param args
      *   the arguments, each a CBOR-encoded `Data`, applied left to right
      * @param options
      *   the language, protocol version and cost model, and optionally a `maxBudget`
      * @throws TypeError
      *   if the script, an argument or the options cannot be read
      */
    @JSExport
    def evaluateScript(
        @TsType("string | Uint8Array | Program") script: js.Any,
        @TsType("readonly (string | Uint8Array)[]") args: js.Any,
        options: JEvaluationOptions
    ): JEvaluationResult =
        new JPlutusVM(options).evaluateScript(script, args)

    /** Evaluates every Plutus script of a transaction and reports what each redeemer cost.
      *
      * The resolved inputs arrive as CBOR `[input, output]` pairs, `transaction_unspent_output` in
      * the ledger CDDL: CML's `TransactionUnspentOutput.to_cbor_bytes()`, CST's
      * `TransactionUnspentOutput.toCbor()`, a CIP-30 wallet's `getUtxos()` and `Utxo.toCbor()` all
      * produce it. A `Utxo` itself is taken too, with no encoding step. A later entry with the same
      * input replaces an earlier one.
      *
      * @param tx
      *   the transaction, as hex or bytes
      * @param utxos
      *   the resolved inputs and reference inputs, each a `Utxo` or an `[input, output]` pair as
      *   hex or bytes
      * @param slotConfig
      *   the chain's slot arithmetic: a `SlotConfig`, or any object with the same three fields
      * @param costModels
      *   cost parameters per language, keyed by name: a `CostModels`, or any object with some of
      *   its fields
      * @param protocolMajorVersion
      *   picks the builtin semantics and the costing rules
      * @return
      *   one entry per redeemer, carrying the units that redeemer's script spent
      * @throws PlutusScriptEvaluationError
      *   if a script fails; it names the redeemer and carries the arguments the script saw
      * @throws TypeError
      *   if an input cannot be read as described
      * @throws Error
      *   if the transaction evaluator stops for any other reason: an input no pair resolves, a
      *   script the transaction does not carry, a missing datum
      */
    @JSExport
    def evaluateTx(
        @TsType("string | Uint8Array") tx: js.Any,
        @TsType("readonly (string | Uint8Array | Utxo)[]") utxos: js.Any,
        slotConfig: JSlotConfigLike,
        costModels: JCostModelsLike,
        protocolMajorVersion: Double
    ): js.Array[JRedeemerBudget] =
        evaluateTxWithin(tx, utxos, slotConfig, costModels, protocolMajorVersion, js.undefined)

    /** As above, with the scripts of the whole transaction limited to `maxBudget` together, as the
      * ledger limits them to the protocol's maximum transaction execution units. A script that
      * would exceed what the scripts before it left fails with `OUT_OF_BUDGET`.
      *
      * @param maxBudget
      *   the execution units all the transaction's scripts may spend together
      */
    @JSExport
    def evaluateTx(
        @TsType("string | Uint8Array") tx: js.Any,
        @TsType("readonly (string | Uint8Array | Utxo)[]") utxos: js.Any,
        slotConfig: JSlotConfigLike,
        costModels: JCostModelsLike,
        protocolMajorVersion: Double,
        maxBudget: JExUnitsLike
    ): js.Array[JRedeemerBudget] =
        evaluateTxWithin(tx, utxos, slotConfig, costModels, protocolMajorVersion, maxBudget)

    private def evaluateTxWithin(
        tx: js.Any,
        utxos: js.Any,
        slotConfig: JSlotConfigLike,
        costModels: JCostModelsLike,
        protocolMajorVersion: Double,
        maxBudget: js.Any
    ): js.Array[JRedeemerBudget] = surfacingErrors {
        val evaluator = evaluatorOf(slotConfig, costModels, protocolMajorVersion, maxBudget, null)
        val transaction =
            transactionOf(tx, intOf(protocolMajorVersion, "protocolMajorVersion"))
        run(evaluator, transaction, utxoMapOf(utxos)).toJSArray
    }

    /** The transaction in `tx`, as hex or bytes, decoded as a node of protocol version
      * `protocolMajorVersion` decodes it: a V4 script, for example, decodes only from 12. Throws a
      * `TypeError` if it does not decode.
      */
    private[scalus] def transactionOf(tx: js.Any, protocolMajorVersion: Int): Transaction = {
        if protocolMajorVersion < 1 then
            typeError(s"protocolMajorVersion must be positive, got $protocolMajorVersion")
        given ProtocolVersion = ProtocolVersion(protocolMajorVersion, 0)
        decodeOf(tx, "tx")(Transaction.fromCbor(_))
    }

    /** The transaction evaluator the JavaScript arguments describe. Throws a `TypeError` for an
      * argument it cannot read.
      */
    private[eval] def evaluatorOf(
        slotConfig: js.Any,
        costModels: js.Any,
        protocolMajorVersion: js.Any,
        maxBudget: js.Any,
        scriptCache: ScriptCache | Null
    ): PlutusScriptEvaluator = {
        val slots = slotConfig.asInstanceOf[js.Dynamic]
        val slotsConfig = SlotConfig(
          zeroTime = longOf(slots.zeroTime, "slotConfig.zeroTime"),
          zeroSlot = longOf(slots.zeroSlot, "slotConfig.zeroSlot"),
          slotLength = intOf(slots.slotLength, "slotConfig.slotLength")
        )
        val models = costModels.asInstanceOf[js.Dynamic]
        val byLanguage = for
            language <- Seq(Language.PlutusV1, Language.PlutusV2, Language.PlutusV3)
            model = models.selectDynamic(language.toString)
            if !js.isUndefined(model) && model != null
        yield language.ordinal -> arrayOf(model, language.toString).map(longOf)
        evaluatorFor(
          slotsConfig,
          CostModels(byLanguage.toMap),
          intOf(protocolMajorVersion, "protocolMajorVersion"),
          JExUnits.exUnitsOf(maxBudget, "maxBudget"),
          scriptCache
        )
    }

    /** The UTxO map the evaluator wants, from `Utxo`s and `[input, output]` pairs. A later entry
      * wins.
      */
    private[scalus] def utxoMapOf(
        utxos: js.Any,
        arrayName: String = "utxos"
    ): Map[TransactionInput, TransactionOutput] =
        arrayOf(utxos, arrayName).map { (value, name) =>
            if value.isInstanceOf[JsUtxo] then
                val utxo = value.asInstanceOf[JsUtxo]
                (utxo.input, utxo.output)
            else if js.typeOf(value) == "string" || value.isInstanceOf[Uint8Array] then
                decodeOf(value, name)(
                  Cbor.decode[Utxo](_)(using Utxo.decoder(using JsUtxo.utxoProtocolVersion)).toTuple
                )
            else typeError(s"$name must be a hexadecimal string, a Uint8Array or a Utxo")
        }.toMap

    /** The evaluation every transaction-level entry point runs, and the one place a failing script
      * becomes a `PlutusScriptEvaluationError`.
      */
    private[scalus] def evaluate(
        tx: Transaction,
        utxo: Map[TransactionInput, TransactionOutput],
        slotConfig: SlotConfig,
        costModels: CostModels,
        protocolMajorVersion: Int,
        maxBudget: Option[ExUnits] = None
    ): Seq[JRedeemerBudget] =
        run(evaluatorFor(slotConfig, costModels, protocolMajorVersion, maxBudget, null), tx, utxo)

    private def evaluatorFor(
        slotConfig: SlotConfig,
        costModels: CostModels,
        protocolMajorVersion: Int,
        maxBudget: Option[ExUnits],
        scriptCache: ScriptCache | Null
    ): PlutusScriptEvaluator =
        PlutusScriptEvaluator.withScriptCache(
          slotConfig,
          maxBudget.getOrElse(ExUnits.enormous),
          MajorProtocolVersion(protocolMajorVersion),
          costModels,
          EvaluatorMode.EvaluateAndComputeCost,
          scriptCache
        )

    private[eval] def run(
        evaluator: PlutusScriptEvaluator,
        tx: Transaction,
        utxo: Map[TransactionInput, TransactionOutput]
    ): Seq[JRedeemerBudget] = surfacingErrors {
        try
            for r <- evaluator.evalPlutusScripts(tx, utxo)
            yield new JRedeemerBudget(r.tag.toString, r.index, JExUnits(r.exUnits))
        catch
            case e: PlutusScriptEvaluationException =>
                throw js.JavaScriptException(JPlutusScriptEvaluationError.fromException(e))
    }
}

/** The slot arithmetic `evaluator.evaluateTx` reads. A `SlotConfig` has it, and so does a plain
  * object from any SDK; other fields are ignored.
  *
  * @param zeroTime
  *   POSIX time in milliseconds at which slot `zeroSlot` starts.
  * @param zeroSlot
  *   The slot the configuration is anchored at.
  * @param slotLength
  *   Slot length in milliseconds.
  */
@TsName("SlotConfigLike")
trait JSlotConfigLike extends js.Object {
    @TsType("number | bigint") val zeroTime: js.Any
    @TsType("number | bigint") val zeroSlot: js.Any
    val slotLength: Double
}

/** Cost parameters per Plutus language, each in protocol-parameter order and each a safe-integer
  * `number` or a `bigint`. A `CostModels` has them, and so does a plain object from any SDK; a
  * language the transaction does not use may be absent, and other fields are ignored.
  */
@TsName("CostModelsLike")
trait JCostModelsLike extends js.Object {
    @TsType("readonly (number | bigint)[]") val PlutusV1: js.UndefOr[js.Any] = js.undefined
    @TsType("readonly (number | bigint)[]") val PlutusV2: js.UndefOr[js.Any] = js.undefined
    @TsType("readonly (number | bigint)[]") val PlutusV3: js.UndefOr[js.Any] = js.undefined
}
