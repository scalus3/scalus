package scalus.cardano.ledger

import io.bullet.borer.*
import org.typelevel.paiges.Doc
import org.typelevel.paiges.Doc.*
import scalus.uplc.builtin.Data
import scalus.utils.Pretty.ctr
import scalus.utils.{Pretty, Style}

/** Represents the witness set for a transaction in Cardano
  *
  * The V4 scripts come last, after the fields of Scalus 1.5, whose constructor, `apply` and `copy`
  * stay as deprecated overloads for compiled code.
  */
case class TransactionWitnessSet(
    /** VKey witnesses */
    vkeyWitnesses: TaggedSortedSet[VKeyWitness] = TaggedSortedSet.empty,

    /** Native scripts */
    nativeScripts: TaggedSortedMap[ScriptHash, Script.Native] = TaggedSortedMap.empty,

    /** Bootstrap witnesses (for Byron addresses) */
    bootstrapWitnesses: TaggedSortedSet[BootstrapWitness] = TaggedSortedSet.empty,

    /** Plutus V1 scripts */
    plutusV1Scripts: TaggedSortedStrictMap[ScriptHash, Script.PlutusV1] =
        TaggedSortedStrictMap.empty,

    /** Plutus data values
      *
      * @note
      *   We need raw CBOR bytes of all `plutusData` for [[ScriptDataHash]] calculation. Also, we
      *   need raw bytes for each datum for [[DataHash]] calculation.
      */
    plutusData: KeepRaw[TaggedSortedMap[DataHash, KeepRaw[Data]]] = KeepRaw(TaggedSortedMap.empty),

    /** Redeemers */
    // TODO Map ...
    redeemers: Option[KeepRaw[Redeemers]] = None,

    /** Plutus V2 scripts */
    plutusV2Scripts: TaggedSortedStrictMap[ScriptHash, Script.PlutusV2] =
        TaggedSortedStrictMap.empty,

    /** Plutus V3 scripts */
    plutusV3Scripts: TaggedSortedStrictMap[ScriptHash, Script.PlutusV3] =
        TaggedSortedStrictMap.empty,

    /** Plutus V4 scripts, key 8 of the witness set from protocol version 12 */
    plutusV4Scripts: TaggedSortedStrictMap[ScriptHash, Script.PlutusV4] =
        TaggedSortedStrictMap.empty
):
    /** A witness set without V4 scripts: the constructor of Scalus 1.5, kept for compiled code */
    @deprecated("use the constructor with plutusV4Scripts", "1.5.0")
    def this(
        vkeyWitnesses: TaggedSortedSet[VKeyWitness],
        nativeScripts: TaggedSortedMap[ScriptHash, Script.Native],
        bootstrapWitnesses: TaggedSortedSet[BootstrapWitness],
        plutusV1Scripts: TaggedSortedStrictMap[ScriptHash, Script.PlutusV1],
        plutusData: KeepRaw[TaggedSortedMap[DataHash, KeepRaw[Data]]],
        redeemers: Option[KeepRaw[Redeemers]],
        plutusV2Scripts: TaggedSortedStrictMap[ScriptHash, Script.PlutusV2],
        plutusV3Scripts: TaggedSortedStrictMap[ScriptHash, Script.PlutusV3]
    ) = this(
      vkeyWitnesses,
      nativeScripts,
      bootstrapWitnesses,
      plutusV1Scripts,
      plutusData,
      redeemers,
      plutusV2Scripts,
      plutusV3Scripts,
      TaggedSortedStrictMap.empty
    )

    /** The `copy` of Scalus 1.5, kept for compiled code: it keeps the V4 scripts of this witness
      * set
      */
    @deprecated("use copy with named arguments", "1.5.0")
    def copy(
        vkeyWitnesses: TaggedSortedSet[VKeyWitness],
        nativeScripts: TaggedSortedMap[ScriptHash, Script.Native],
        bootstrapWitnesses: TaggedSortedSet[BootstrapWitness],
        plutusV1Scripts: TaggedSortedStrictMap[ScriptHash, Script.PlutusV1],
        plutusData: KeepRaw[TaggedSortedMap[DataHash, KeepRaw[Data]]],
        redeemers: Option[KeepRaw[Redeemers]],
        plutusV2Scripts: TaggedSortedStrictMap[ScriptHash, Script.PlutusV2],
        plutusV3Scripts: TaggedSortedStrictMap[ScriptHash, Script.PlutusV3]
    ): TransactionWitnessSet = TransactionWitnessSet(
      vkeyWitnesses,
      nativeScripts,
      bootstrapWitnesses,
      plutusV1Scripts,
      plutusData,
      redeemers,
      plutusV2Scripts,
      plutusV3Scripts,
      plutusV4Scripts
    )

    /** The Plutus scripts of every version, by hash */
    def plutusScriptsByHash: Map[ScriptHash, PlutusScript] =
        plutusV1Scripts.toMap ++ plutusV2Scripts.toMap ++ plutusV3Scripts.toMap ++
            plutusV4Scripts.toMap

    /** Every script of the witness set, native and Plutus of every version, by hash */
    def scriptsByHash: Map[ScriptHash, Script] = nativeScripts.toMap ++ plutusScriptsByHash

    /** Check if the witness set is empty */
    def isEmpty: Boolean =
        vkeyWitnesses.toSet.isEmpty &&
            nativeScripts.toMap.isEmpty &&
            bootstrapWitnesses.toSet.isEmpty &&
            plutusV1Scripts.toMap.isEmpty &&
            plutusData.value.toMap.isEmpty &&
            redeemers.isEmpty &&
            plutusV2Scripts.toMap.isEmpty &&
            plutusV3Scripts.toMap.isEmpty &&
            plutusV4Scripts.toMap.isEmpty

object TransactionWitnessSet:
    /** Empty witness set */
    val empty: TransactionWitnessSet = TransactionWitnessSet()

    /** A witness set without V4 scripts: the `apply` of Scalus 1.5, kept for compiled code */
    @deprecated("use apply with plutusV4Scripts", "1.5.0")
    def apply(
        vkeyWitnesses: TaggedSortedSet[VKeyWitness],
        nativeScripts: TaggedSortedMap[ScriptHash, Script.Native],
        bootstrapWitnesses: TaggedSortedSet[BootstrapWitness],
        plutusV1Scripts: TaggedSortedStrictMap[ScriptHash, Script.PlutusV1],
        plutusData: KeepRaw[TaggedSortedMap[DataHash, KeepRaw[Data]]],
        redeemers: Option[KeepRaw[Redeemers]],
        plutusV2Scripts: TaggedSortedStrictMap[ScriptHash, Script.PlutusV2],
        plutusV3Scripts: TaggedSortedStrictMap[ScriptHash, Script.PlutusV3]
    ): TransactionWitnessSet = TransactionWitnessSet(
      vkeyWitnesses,
      nativeScripts,
      bootstrapWitnesses,
      plutusV1Scripts,
      plutusData,
      redeemers,
      plutusV2Scripts,
      plutusV3Scripts,
      TaggedSortedStrictMap.empty
    )

    /** Builds a witness set from its 9 fields, or from the 8 of Scalus 1.5, without V4 scripts:
      * code compiled against Scalus 1.5 gives 8.
      */
    def fromProduct(p: Product): TransactionWitnessSet = {
        def field[A](i: Int): A = p.productElement(i).asInstanceOf[A]
        TransactionWitnessSet(
          field(0),
          field(1),
          field(2),
          field(3),
          field(4),
          field(5),
          field(6),
          field(7),
          if p.productArity == 8 then TaggedSortedStrictMap.empty else field(8)
        )
    }

    /** Create a witness set from a set of scripts and redeemers, and optional VKey witnesses */
    def apply(
        scripts: Seq[Script],
        redeemers: Option[Redeemers],
        vkeyWitnesses: Set[VKeyWitness],
        plutusData: Seq[Data]
    ): TransactionWitnessSet = {
        val nativeScripts = TaggedSortedMap.from[ScriptHash, Script.Native](scripts.collect {
            case s: Script.Native => s
        })
        val plutusV1Scripts =
            TaggedSortedStrictMap.from[ScriptHash, Script.PlutusV1](scripts.collect {
                case s: Script.PlutusV1 => s
            })
        val plutusV2Scripts =
            TaggedSortedStrictMap.from[ScriptHash, Script.PlutusV2](scripts.collect {
                case s: Script.PlutusV2 => s
            })
        val plutusV3Scripts =
            TaggedSortedStrictMap.from[ScriptHash, Script.PlutusV3](scripts.collect {
                case s: Script.PlutusV3 => s
            })
        val plutusV4Scripts =
            TaggedSortedStrictMap.from[ScriptHash, Script.PlutusV4](scripts.collect {
                case s: Script.PlutusV4 => s
            })

        TransactionWitnessSet(
          vkeyWitnesses = TaggedSortedSet.from(vkeyWitnesses),
          nativeScripts = nativeScripts,
          plutusV1Scripts = plutusV1Scripts,
          plutusV2Scripts = plutusV2Scripts,
          plutusV3Scripts = plutusV3Scripts,
          plutusV4Scripts = plutusV4Scripts,
          plutusData =
              KeepRaw(TaggedSortedMap[DataHash, KeepRaw[Data]](plutusData.map(KeepRaw(_))*)),
          redeemers = redeemers.map { KeepRaw(_) }
        )
    }

    /** CBOR encoder for TransactionWitnessSet */
    given Encoder[TransactionWitnessSet] with
        def write(w: Writer, value: TransactionWitnessSet): Writer = {
            // Count the number of fields to write
            var mapSize = 0

            if value.vkeyWitnesses.toSet.nonEmpty then mapSize += 1
            if value.nativeScripts.toMap.nonEmpty then mapSize += 1
            if value.bootstrapWitnesses.toSet.nonEmpty then mapSize += 1
            if value.plutusV1Scripts.toMap.nonEmpty then mapSize += 1
            if value.plutusData.value.toMap.nonEmpty then mapSize += 1
            if value.redeemers.isDefined then mapSize += 1
            if value.plutusV2Scripts.toMap.nonEmpty then mapSize += 1
            if value.plutusV3Scripts.toMap.nonEmpty then mapSize += 1
            if value.plutusV4Scripts.toMap.nonEmpty then mapSize += 1

            w.writeMapHeader(mapSize)

            // VKey witnesses (key 0)
            if value.vkeyWitnesses.toSet.nonEmpty then
                w.writeInt(0)
                w.write(value.vkeyWitnesses)

            // Native scripts (key 1)
            if value.nativeScripts.toMap.nonEmpty then
                w.writeInt(1)
                w.write(value.nativeScripts)

            // Bootstrap witnesses (key 2)
            if value.bootstrapWitnesses.toSet.nonEmpty then
                w.writeInt(2)
                w.write(value.bootstrapWitnesses)

            // Plutus V1 scripts (key 3)
            if value.plutusV1Scripts.toMap.nonEmpty then
                w.writeInt(3)
                w.write(value.plutusV1Scripts)

            // Plutus data (key 4)
            if value.plutusData.value.toMap.nonEmpty then
                w.writeInt(4)
                // TODO: handle KeepRaw properly when this is implemented: https://github.com/sirthias/borer/issues/764
                w.write(value.plutusData)

            // Redeemers (key 5)
            value.redeemers.foreach { redeemers =>
                w.writeInt(5)
                w.write(redeemers)
            }

            // Plutus V2 scripts (key 6)
            if value.plutusV2Scripts.toMap.nonEmpty then
                w.writeInt(6)
                w.write(value.plutusV2Scripts)

            // Plutus V3 scripts (key 7)
            if value.plutusV3Scripts.toMap.nonEmpty then
                w.writeInt(7)
                w.write(value.plutusV3Scripts)

            // Plutus V4 scripts (key 8)
            if value.plutusV4Scripts.toMap.nonEmpty then
                w.writeInt(8)
                w.write(value.plutusV4Scripts)

            w
        }

    /** CBOR decoder for TransactionWitnessSet, as the ledger decodes a witness set at the protocol
      * version (`AlonzoTxWitsRaw` in Alonzo/TxWits.hs):
      *
      *   - the map may have a definite or an indefinite length; a repeated key and an unknown key
      *     fail. Key 8, the V4 scripts, is known from protocol version 12;
      *   - the Plutus scripts of a language fail below the protocol version that introduced it, as
      *     `mkPlutusScript` fails for a language the era does not have: V2 (key 6) below 7, V3 (key
      *     7) below 9;
      *   - from protocol version 9 an empty field fails;
      *   - from protocol version 12 a repeated element fails in every field, and redeemers decode
      *     only in the map form. Below 12, key and bootstrap witnesses, native scripts, Plutus data
      *     and redeemers keep one of the repeated elements, and Plutus scripts fail on a repeated
      *     one from protocol version 9.
      */
    given decoder(using OriginalCborByteArray, ProtocolVersion): Decoder[TransactionWitnessSet] with
        def read(r: Reader): TransactionWitnessSet = {
            val pv = summon[ProtocolVersion]
            val distinct = pv >= ProtocolVersion.dijkstraPV

            /** Fails unless the protocol version has `language` */
            def checkLanguage(language: Language): Unit =
                if pv.toMajor < language.introducedInVersion then
                    r.validationFailure(
                      s"$language is not supported until protocol version " +
                          s"${language.introducedInVersion.version}"
                    )

            var vkeyWitnesses = TaggedSortedSet.empty[VKeyWitness]
            var nativeScripts = TaggedSortedMap.empty[ScriptHash, Script.Native]
            var bootstrapWitnesses = TaggedSortedSet.empty[BootstrapWitness]
            var plutusV1Scripts = TaggedSortedStrictMap.empty[ScriptHash, Script.PlutusV1]
            var plutusData = KeepRaw(TaggedSortedMap.empty[DataHash, KeepRaw[Data]])
            var redeemers: Option[KeepRaw[Redeemers]] = None
            var plutusV2Scripts = TaggedSortedStrictMap.empty[ScriptHash, Script.PlutusV2]
            var plutusV3Scripts = TaggedSortedStrictMap.empty[ScriptHash, Script.PlutusV3]
            var plutusV4Scripts = TaggedSortedStrictMap.empty[ScriptHash, Script.PlutusV4]

            LedgerMap.readFields(r, "TransactionWitnessSet") {
                case 0 =>
                    vkeyWitnesses = LedgerStrings.definite(r) {
                        if distinct then TaggedSortedSet.readDistinct(r) else r.read()
                    }
                    true
                case 1 =>
                    nativeScripts = if distinct then TaggedSortedMap.readDistinct(r) else r.read()
                    true
                case 2 =>
                    bootstrapWitnesses = LedgerStrings.definite(r) {
                        if distinct then TaggedSortedSet.readDistinct(r) else r.read()
                    }
                    true
                case 3 =>
                    checkLanguage(Language.PlutusV1)
                    plutusV1Scripts = LedgerStrings.definite(r)(r.read())
                    true
                case 4 =>
                    plutusData = if distinct then
                        given Decoder[TaggedSortedMap[DataHash, KeepRaw[Data]]] =
                            TaggedSortedMap.readDistinct(_)
                        r.read[KeepRaw[TaggedSortedMap[DataHash, KeepRaw[Data]]]]()
                    else r.read[KeepRaw[TaggedSortedMap[DataHash, KeepRaw[Data]]]]()
                    true
                case 5 =>
                    redeemers = Some(r.read[KeepRaw[Redeemers]]())
                    true
                case 6 =>
                    checkLanguage(Language.PlutusV2)
                    plutusV2Scripts = LedgerStrings.definite(r)(r.read())
                    true
                case 7 =>
                    checkLanguage(Language.PlutusV3)
                    plutusV3Scripts = LedgerStrings.definite(r)(r.read())
                    true
                case 8 if distinct =>
                    plutusV4Scripts = r.read()
                    true
                case _ => false
            }

            TransactionWitnessSet(
              vkeyWitnesses = vkeyWitnesses,
              nativeScripts = nativeScripts,
              bootstrapWitnesses = bootstrapWitnesses,
              plutusV1Scripts = plutusV1Scripts,
              plutusData = plutusData,
              redeemers = redeemers,
              plutusV2Scripts = plutusV2Scripts,
              plutusV3Scripts = plutusV3Scripts,
              plutusV4Scripts = plutusV4Scripts
            )
        }

    given TaggedSortedMap.KeyOf[DataHash, KeepRaw[Data]] = _.dataHash
    given TaggedSortedMap.KeyOf[ScriptHash, Script.Native] = _.scriptHash
    given TaggedSortedStrictMap.KeyOf[ScriptHash, Script.PlutusV1] = _.scriptHash
    given TaggedSortedStrictMap.KeyOf[ScriptHash, Script.PlutusV2] = _.scriptHash
    given TaggedSortedStrictMap.KeyOf[ScriptHash, Script.PlutusV3] = _.scriptHash
    given TaggedSortedStrictMap.KeyOf[ScriptHash, Script.PlutusV4] = _.scriptHash

    /** Pretty prints TransactionWitnessSet showing non-empty fields */
    given Pretty[TransactionWitnessSet] with
        def pretty(a: TransactionWitnessSet, style: Style): Doc =
            val fields = List.newBuilder[Doc]

            if a.vkeyWitnesses.toSet.nonEmpty then
                fields += text("vkeyWitnesses:") &
                    Pretty[TaggedSortedSet[VKeyWitness]].pretty(a.vkeyWitnesses, style)
            if a.nativeScripts.toMap.nonEmpty then
                fields += text("nativeScripts:") &
                    Pretty[TaggedSortedMap[ScriptHash, Script.Native]]
                        .pretty(a.nativeScripts, style)
            if a.bootstrapWitnesses.toSet.nonEmpty then
                fields += text("bootstrapWitnesses:") &
                    Pretty[TaggedSortedSet[BootstrapWitness]].pretty(a.bootstrapWitnesses, style)
            if a.plutusV1Scripts.toMap.nonEmpty then
                fields += text("plutusV1Scripts:") &
                    Pretty[TaggedSortedStrictMap[ScriptHash, Script.PlutusV1]]
                        .pretty(a.plutusV1Scripts, style)
            if a.plutusData.value.toMap.nonEmpty then
                fields += text("plutusData:") &
                    Pretty[KeepRaw[TaggedSortedMap[DataHash, KeepRaw[Data]]]]
                        .pretty(a.plutusData, style)
            a.redeemers.foreach { r =>
                fields += text("redeemers:") & Pretty[KeepRaw[Redeemers]].pretty(r, style)
            }
            if a.plutusV2Scripts.toMap.nonEmpty then
                fields += text("plutusV2Scripts:") &
                    Pretty[TaggedSortedStrictMap[ScriptHash, Script.PlutusV2]]
                        .pretty(a.plutusV2Scripts, style)
            if a.plutusV3Scripts.toMap.nonEmpty then
                fields += text("plutusV3Scripts:") &
                    Pretty[TaggedSortedStrictMap[ScriptHash, Script.PlutusV3]]
                        .pretty(a.plutusV3Scripts, style)
            if a.plutusV4Scripts.toMap.nonEmpty then
                fields += text("plutusV4Scripts:") &
                    Pretty[TaggedSortedStrictMap[ScriptHash, Script.PlutusV4]]
                        .pretty(a.plutusV4Scripts, style)

            val fieldList = fields.result()
            if fieldList.isEmpty then ctr("TransactionWitnessSet", style) + text("()")
            else
                (ctr("TransactionWitnessSet", style) + char('(') + line +
                    stack(fieldList).indent(2) + line + char(')')).grouped
