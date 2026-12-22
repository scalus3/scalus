# Guard scripts (Plutus V4, Dijkstra)

This note lists what Scalus needs before a contract author can build, evaluate and submit a
transaction with guards: key-hash and native-script guards first, then Plutus guard scripts. Two
companion notes cover the two largest prerequisites:

- [01-ledger-model.md](01-ledger-model.md): the off-chain transaction model and the Dijkstra body
  changes. All guard kinds need it.
- [02-list-encoded-case-classes.md](02-list-encoded-case-classes.md): the Data encoding that the
  Plutus V4 script context uses. Only Plutus guards need it.

The file prefixes give the order of implementation: the ledger model, then list encoding, then the
guard work in this note. [plan.md](plan.md) breaks that into steps and two milestones.

## Baseline

| Source | Revision |
|---|---|
| cardano-ledger | `1d78754a70`, 2026-11-13, `eras/dijkstra` |
| plutus | `86ff345133`, 2026-10-14, `plutus-ledger-api` 1.71.0.0 |

Dijkstra is protocol version 12 (`ProtocolVersion.dijkstraPV`). Both projects still change the V4
and Dijkstra APIs, so check this note against newer revisions before implementing a step.

## What a guard is

Guards are part of the Dijkstra era and come with nested transactions (CIP-118). A top-level guard
script sees the whole batch: the top-level transaction and all its sub-transactions.

### Transaction body

- **Key 14 is `guards`, replacing `required_signers`.** CDDL:
  `guards = nonempty_set<addr_keyhash> / nonempty_oset<credential>`. The decoder looks at the first
  element to choose the form (`decodeGuards` in `Dijkstra/TxBody.hs`), and the encoder always writes
  credentials. The set keeps insertion order and rejects duplicates (`Data.OSet.Strict`).
- **Key 24 is `required_top_level_guards: {+ credential => plutus_data / nil}`.** A sub-transaction,
  or the top-level transaction, uses it to demand a guard on the top-level transaction.

### Guard kinds

A guard is a credential, so it is a key hash or a script hash, and the script can be native or
Plutus:

| Kind | What the ledger checks | Redeemer | Datum in `required_top_level_guards` |
|---|---|---|---|
| key hash | a vkey witness, as for a required signer (`reqSignerHashesTxBodyG` is the key-hash guards) | none | must be absent |
| native script | the script is provided (witness set or reference input) and evaluates to true | none | must be absent |
| Plutus script | the script is provided and runs; Plutus V4 only | `Guarding`, tag 6 | must be present |

Key-hash and native-script guards need no Plutus V4 support at all: only the ledger model, the
native-script evaluator and the witness rules. A missing native guard script fails with
`MissingScriptWitnessesUTXOW`, and a false one with `ScriptWitnessNotValidatingUTXOW`
(cardano-ledger `Imp/UtxowSpec.hs`, "RequireGuard native scripts").

### Purpose and redeemer

- The new purpose is `Guarding`, and its redeemer tag is 6. Only Plutus guards take a redeemer.
- The redeemer index is the position of the credential in the whole `guards` set. Key-hash and
  native-script entries count toward that position (`getDijkstraScriptsNeeded` in
  `Dijkstra/UTxO.hs` zips indexes over the full set and keeps the script hashes).

### Ledger rules

| Failure | Rule | Condition |
|---|---|---|
| `MissingRequiredGuards` | UTXOW | a credential in `required_top_level_guards` of the top-level tx or of any sub-tx is not in the top-level `guards` |
| `MalformedGuardDatums` | UTXOW, SUBUTXOW | a Plutus-script credential in `required_top_level_guards` has no datum, or a key-hash or native-script credential has one |

### Native scripts

Native scripts get a seventh constructor, `script_require_guard = (6, credential)`. It is true when
the credential is in the `guards` of the transaction being checked; a sub-transaction uses its own
`guards` (`validateDijkstraNativeScript` in `Dijkstra/Tx.hs`).

This is separate from native-script guards, and the two combine. A native script that locks an
input, a certificate or a policy can say `RequireGuard(cred)`. When `cred` is the hash of another
native script, the transaction must list it in `guards` and provide it, and it must evaluate to
true ("Nested RequiredGuard scripts" in `Imp/UtxowSpec.hs`).

### Script context: Plutus V4 only

A Plutus guard script must be V4. In a Dijkstra transaction, building a V1–V3 context fails when
the transaction uses Dijkstra features (`guardDijkstraFeaturesForPlutusV1toV3` in
`Dijkstra/TxInfo.hs`):

| Failure | Condition |
|---|---|
| `GuardScriptHashesNotSupported` | `guards` contains a script hash, native or Plutus |
| `RequiredTopLevelGuardsNotSupported` | `required_top_level_guards` is not empty |
| `DirectDepositsNotSupported` | key 25 is not empty |
| `AccountBalanceIntervalsNotSupported` | key 26 is not empty |
| `StartingAccountBalanceIntervalsNotSupported` | key 27 is not empty (upstream since 2026-12-18) |
| `UnsupportedScriptInSubTx` | a V1–V3 script runs in a sub-transaction |

The V4 `ScriptInfo` for a guard is `GuardingScript ix (Maybe TopTxInfo)`:

- At the top level it is always `Just`, even when there are no sub-transactions.
- In a sub-transaction it is always `Nothing`.

`TopTxInfo` has four fields:

| Field | Content |
|---|---|
| `topTxInfoSubTransactions` | the `TxInfo` of each sub-transaction; the top-level `TxInfo` is not in this list |
| `topTxInfoDatums` | `Map TxId Datum`: the datum each transaction gave this guard in `required_top_level_guards` |
| `topTxInfoStartingAccountBalanceIntervals` | key 27 of the top-level body |
| `topTxInfoSimplified` | `TopTxInfoSimplified`, the whole batch merged into one record |

`TopTxInfoSimplified` merges sub-transactions first, then the top-level transaction
(`transGuardingTopTxInfo`):

| Field | Merge rule |
|---|---|
| `ttisIds` | all `TxId`s; the top-level one is last |
| `ttisInputs`, `ttisReferenceInputs`, `ttisOutputs`, `ttisTxCerts`, `ttisProposalProcedures`, `ttisGuards` | concatenated |
| `ttisMints`, `ttisBurns` | positive and negative mint amounts, kept apart |
| `ttisWithdrawals`, `ttisDirectDeposits` | union, summing amounts for the same credential |
| `ttisValidRange` | intersection of all validity intervals |
| `ttisRequiredTopLevelGuards` | the set of credentials; datums are dropped |
| `ttisRedeemerHashes` | the set of script hashes of all redeemers |
| `ttisData` | union of witness datums |
| `ttisVotes` | union; a later transaction's vote replaces an earlier one |
| `ttisCurrentTreasuryAmount` | the first one present |
| `ttisTreasuryDonations` | sum |

Plutus also gives on-chain helpers: `txGuardedBy`, `isTopLevelTx`, `guardingTopTxInfo`. In V4
`txSignedBy txInfo pkh` is `txGuardedBy txInfo (PubKeyCredential pkh)`.

### Other V4 context changes a guard script sees

These are not guard features, but the `v4` on-chain types must have them.

- `ScriptContext` has a fourth field, `scriptContextScriptHash`.
- `TxInfo` has 19 fields, in this order (the order matters, because the record is list-encoded):

  | # | Field | Type |
  |---|---|---|
  | 0 | `txInfoId` | `TxId` |
  | 1 | `txInfoSubTxIx` | `Maybe Integer` (`Nothing` at the top level) |
  | 2 | `txInfoInputs` | `[TxInInfo]` |
  | 3 | `txInfoReferenceInputs` | `[TxInInfo]` |
  | 4 | `txInfoOutputs` | `[TxOut]` |
  | 5 | `txInfoMint` | `MintValue` |
  | 6 | `txInfoTxCerts` | `[TxCert]` |
  | 7 | `txInfoWithdrawals` | `Map Credential Lovelace` |
  | 8 | `txInfoDirectDeposits` | `Map Credential Lovelace` |
  | 9 | `txInfoAccountBalanceIntervals` | `Map AccountId AccountBalanceInterval` |
  | 10 | `txInfoValidRange` | `POSIXTimeRange` |
  | 11 | `txInfoGuards` | `[Credential]`, in the order of key 14 |
  | 12 | `txInfoRequiredTopLevelGuards` | `Map Credential (Maybe Datum)` |
  | 13 | `txInfoRedeemers` | `Map ScriptPurpose Redeemer` |
  | 14 | `txInfoData` | `Map DatumHash Datum` |
  | 15 | `txInfoVotes` | `Map Voter (Map GovernanceActionId Vote)` |
  | 16 | `txInfoProposalProcedures` | `[ProposalProcedure]` |
  | 17 | `txInfoCurrentTreasuryAmount` | `Maybe Lovelace` |
  | 18 | `txInfoTreasuryDonation` | `Lovelace` (V3: `Maybe Lovelace`) |

  Compared with V3 there is no `txInfoFee` and no `txInfoSignatories`; key-hash guards take the
  place of signatories.
- Every `ScriptPurpose` constructor starts with the `ScriptHash` of the script, and `Rewarding` is
  now `Withdrawing`. Constructor indexes: Minting 0, Spending 1, Withdrawing 2, Certifying 3,
  Voting 4, Proposing 5, Guarding 6. `ScriptInfo` uses the same indexes.
- `ScriptInfo.WithdrawingScript` takes an `AccountId` (a newtype over `Credential`).
- `TxCert` constructors are renamed from `Staking` to `Account`, take an `AccountId`, and their
  deposits are `Lovelace` instead of `Maybe Lovelace`.
- `Address` is a payment credential plus `Maybe AccountId`; stake pointers are gone.
- `POSIXTimeRange` is `{fromInclusive: Maybe POSIXTime, untilExclusive: Maybe POSIXTime}` instead
  of an `Interval` with bound types.
- Several records are list-encoded; see
  [02-list-encoded-case-classes.md](02-list-encoded-case-classes.md#which-v4-types-use-it).

## What Scalus has today

| Item | Status | Where |
|---|---|---|
| `Language.PlutusV4`, introduced at PV 12 | done | `cardano/ledger/Types.scala` |
| `Script.PlutusV4` (script CBOR tag 4) | done | `cardano/ledger/Script.scala` |
| V4 builtins to batch 6, case on builtins | done | `uplc/`, `compiler/sir/lowering/`, JIT |
| Plutus 1.71–1.73 at PV 12: scope check, semantics variants F and G, batch 7 builtins | missing ([plan, step 0c](plan.md#0c-plutus-evaluator-at-protocol-version-12)) | `uplc/`, `cardano/ledger/Builtins.scala` |
| Case on Data at PV 12 | done: needs a program of Plutus Core 1.2.0, which the compiler declares for PV 12 ([plan, step 0b](plan.md#0b-plutus-core-120)) | `uplc/PlutusCoreVersion.scala`, `uplc/eval/PlutusVM.scala`, `Compiled.scala`, JIT |
| Lowering for a PlutusV4 target | done | `SirToUplcV3Lowering`, `BaseSimpleLowering` |
| V4 result check (unit, as in V3) | done | `PlutusVM.scala` |
| V4 cost model | placeholder: `type PlutusV4Params = PlutusV3Params` | `uplc/PlutusParams.scala` |
| Text envelope type for V4 | done: `"PlutusScriptV4"`, as in cardano-api | `utils/Utils.scala`, `programToPlutusFileContent` |
| Dijkstra body (key 14 as credentials, keys 23–27) | missing | [01-ledger-model.md](01-ledger-model.md) |
| Witness set key 8 (V4 scripts) | missing, and silently skipped | [01-ledger-model.md](01-ledger-model.md) |
| Auxiliary data key 5 (V4 scripts) | missing, and silently skipped | `cardano/ledger/AuxiliaryData.scala` |
| V4 reference scripts from Blockfrost | rejected: "Unsupported Blockfrost script type" | `BlockfrostProvider.buildPlutusScript` |
| Missing datum for a V4 spending script | rejected: only V3 may omit it | `rules/MissingRequiredDatumsValidator.scala` |
| `"v4"` in blueprints | written, but not read back | `cardano/blueprint/Blueprint.scala`, `JsonValueCodec[Language]` |
| Deploying a V4 blueprint | rejected: "Unsupported language" | `cardano/deploy/Deployer.scala` (JVM) |
| V4 debug scripts in the JS emulator | built as `Script.PlutusV3` | `JEmulator.scala` (JS) |
| `RedeemerTag.Guarding` | missing | `cardano/ledger/Redeemer.scala` |
| `Timelock.RequireGuard` | missing | `cardano/ledger/Timelock.scala` |
| List-encoded case classes | missing | [02-list-encoded-case-classes.md](02-list-encoded-case-classes.md) |
| `scalus.cardano.onchain.plutus.v4` | missing | |
| V4 `TxInfo` / `ScriptContext` translation | missing (V1–V3 only) | `LedgerToPlutusTranslation.scala` |
| V4 evaluation in the ledger | rejected (`unsupportedV4`) | `PlutusScriptEvaluator.scala` |
| Guard rules in the emulator | missing | `cardano/ledger/rules/`, `ledger/utils/` |
| TxBuilder guard steps | missing | `cardano/txbuilder/` |
| Blueprint purpose for guards | missing | `cardano/blueprint/Blueprint.scala`, `Purpose` |

## What is missing, by layer

Each layer below says which parts serve milestone 1 (key-hash and native-script guards) and which
serve milestone 2 (Plutus guards).

### 1. Ledger model (milestone 1)

Key 14 as an ordered set of credentials, keys 24–27, witness set key 8, auxiliary data key 5,
`RedeemerTag.Guarding`, `Timelock.RequireGuard`, the Dijkstra transaction envelope and
certificates. Details in [01-ledger-model.md](01-ledger-model.md).

### 2. Compiler: list-encoded case classes (milestone 2)

V4 encodes `ScriptContext`, `TxInfo`, `TxOut`, `Address` and other records as Data lists. The
lowering encodes every record as `Constr`. Details in
[02-list-encoded-case-classes.md](02-list-encoded-case-classes.md).

### 3. On-chain types: `scalus.cardano.onchain.plutus.v4`

Milestone 2. V4 gets its own standard library, not the V1–V3 one with new records.

- `ScriptContext`, `TxInfo`, `TxInInfo`, `TxOut`, `TxOutRef`, `Address`, `AccountId`,
  `POSIXTimeRange`, `ScriptPurpose`, `ScriptInfo`, `TxCert`, `AccountBalanceInterval`,
  `TopTxInfo`, `TopTxInfoSimplified`.
- The governance types that V4 redefines because they are now list-encoded: `ProposalProcedure`,
  `GovernanceAction`, `GovernanceActionId`, `ProtocolVersion`, `Constitution`, `Committee`, and
  `Rational`.
- Reuse the V1–V3 types whose Data form and Scala form both stay the same, for example
  `Credential`, `OutputDatum`, `TxId` and `ScriptHash`. Check each import of `PlutusLedgerApi.V4`
  before reusing a type. `Value` and `MintValue` are not on this list; see the next item.
- **`Value` and `MintValue`.** There are two questions here, which earlier versions of this note
  ran together.
  - **The Data form in the context does not change.** It is a map from policy to a map from token
    name to quantity, as in V1–V3: `V4/Tx.hs` imports `PlutusLedgerApi.V1.Value`, and
    `txInfoMint` is a `V3.MintValue`. The encoding tests of step 8 check this form.
    - `valueData` and `unValueData` use the same form: `Map ByteString (Map ByteString Integer)`
      (`BuiltinValueApi.toData`).
    - So the Data of a plain `Value` is the Data of a `BuiltinValue`. `ValueIntrinsicsV11`
      already relies on this: it passes a V1 `Value` to `unValueData` through a zero-cost
      `typeProxy[Data]`.
  - **The Scala type is free.** In the V4 library, `Value` is `BuiltinValue`, or a one-field
    wrapper with the same representation (pure syntax).
    - Its operations go straight to the CIP-153 builtins: `lookupCoin`, `insertCoin`,
      `unionValue`, `valueContains` and `scaleValue`.
    - Proposed: `MintValue` uses the same type, because a `BuiltinValue` holds negative
      quantities.
  - **Why the type changes.**
    - In V1–V3, from protocol version 11, `ValueIntrinsicsV11`
      (`compiler/intrinsics/ValueIntrinsics.scala`; design in
      `docs/superpowers/specs/2026-08-18-t7-value-builtins-lowering-design.md`) lowers each
      `Value` operation in three parts: `unValueData` of every argument, the builtin, then
      `valueData` of the result.
    - So each operation pays for the conversion, which is costed by the node count of the Data.
    - With `BuiltinValue` as the type, a script converts a value once.
    - For the same reason, measure the cost with the V4 library, not through the V3
      `ScriptContext`.
  - **To decide** ([plan, open questions](plan.md#open-questions)):
    - **Where the context's Data becomes a `BuiltinValue`:** in the `FromData` of the field, at
      each read of the field, or once when the record is decoded. A field of a list-encoded record
      stays Data until it is read ([02](02-list-encoded-case-classes.md)).
    - **The API of the V4 `Value`.** What V1–V3 offers through a traversal (`toSortedMap`,
      `flatten`, iteration over policies) goes either through `valueData` and the map, or through
      batch 7 (`policies`, `assetCount`, `keepPolicies`, `dropPolicies`). plutus 1.73 enables
      batch 7 at protocol version 12, but still calls it "not yet approved for release".
    - **The canonical form.** `unValueData` fails on a map that is not canonical:
      - keys not strictly ascending;
      - a zero quantity, or an empty inner map;
      - a key longer than 32 bytes;
      - a quantity outside Int128.

      Check that every value the V4 translation emits is canonical, in Haskell and in
      `getTxInfoV4` (step 9). In V1 and V2, `txInfoMint` had a zero-ada entry.
    - **The off-chain side.**
      - The emulator and the tests run V4 code on the JVM, with `scalus.uplc.builtin.BuiltinValue`,
        whose quantities are `BigInt`.
      - The translation turns the ledger's `Value` into that type.
      - The ledger's own amount type is chosen in
        [#566](https://github.com/scalus3/scalus/issues/566). A type that can hold Int128 lets the
        ledger and this library share code.
- Helpers matching Plutus: `txGuardedBy`, `txSignedBy`, `isTopLevelTx`, `guardingTopTxInfo`,
  `findOwnInput`.
- A `v4.Validator` trait like the V3 one (`onchain/plutus/v3/Validator.scala`), with a `guard`
  entry point:

  ```scala
  inline def guard(
      redeemer: Data,
      index: BigInt,
      topTxInfo: Option[TopTxInfo],
      tx: TxInfo
  ): Unit
  ```

  `validate` dispatches on the `ScriptInfo` constructor, with `GuardingScript` at index 6.

### 4. Translation and evaluation

Milestone 1, in the existing V1–V3 translation:

- The Dijkstra checks on V1–V3 contexts from the failure table above. Without them the emulator
  would accept a V3 script in a transaction with a native-script guard, which the ledger rejects.
- In a Dijkstra transaction a V3 `txInfoSignatories` comes from the key-hash guards, sorted
  (`keyHashGuards`, [01, Key 14](01-ledger-model.md#key-14-guards)). `txInfoGuards` is not
  sorted.

Milestone 2:

- `LedgerToPlutusTranslation`: `getTxInfoV4`, `getScriptPurposeV4`, `getScriptInfoV4`,
  `getScriptContextV4`. The redeemer index of a guard maps to a script hash through
  `guards`, the full key-14 set in wire order. `txInfoGuards` lists `guards` in the same order.
- `PointerPresentInOutput` when an input, reference input or output has a stake pointer
  address: V4 addresses have no pointer form. This check belongs to the V4 translation only.
- The `TopTxInfo` merge from the table above. Without sub-transactions it is built from the
  top-level transaction alone: `topTxInfoSubTransactions` is empty and the merge runs over one
  transaction.
- `PlutusScriptEvaluator`: evaluate V4 scripts instead of failing with `unsupportedV4`.
- The rules that test the language accept V4 where they accept V3. `MissingRequiredDatumsValidator`
  allows a spending input without a datum only for `Language.PlutusV3`, so a V4-locked UTxO
  without a datum would fail before its script runs.
- `PlutusV4Params`: the real parameter list from plutus `V4/ParamName.hs`. The script data hash
  needs it too, in the V4 language view.

### 5. Ledger rules and emulator

Milestone 1:

- Add script-hash guards to the scripts needed (`AllNeededScriptHashes`), so that the missing-script
  and native-script checks (`MissingOrExtraScriptHashesValidator`, `NativeScriptsValidator`) cover
  them.
- Add key-hash guards to the needed vkey witnesses (`AllNeededKeyHashes`,
  `MissingKeyHashesValidator`).
- Native-script evaluation with `RequireGuard`, against the transaction's `guards`.
- New validators for `MissingRequiredGuards` and `MalformedGuardDatums`. The second one tells
  native from Plutus scripts by the scripts the transaction provides.
- From protocol version 12, the scripts provided also include the reference scripts of the
  outputs the transaction creates, the collateral return output included (CIP-0172;
  `getDijkstraScriptsProvided` and `getRefScriptsFromCreatedTxOuts` in `Dijkstra/UTxO.hs`). This
  applies to every script kind, so a native guard script can come from an output of the same
  transaction. In Scalus it changes `AllProvidedReferenceScripts` and the validators that use it.
- A Plutus-script guard fails with an explicit "not supported by the emulator" failure until
  milestone 2. Without it the emulator would accept the transaction and never run the script:
  `ExactSetOfRedeemersValidator` lists the needed redeemers by purpose, so it needs no `Guarding`
  redeemer, and nothing is evaluated. The ledger rejects such a transaction.
- Keys 25–27, and a pool registration with a BLS key: the emulator rejects them with an explicit
  failure until their rules land ([01, Keys 23–27](01-ledger-model.md#keys-2327),
  [01, Certificates](01-ledger-model.md#certificates-and-pool-bls-keys)).

Milestone 2:

- `Guarding` redeemers in `ExactSetOfRedeemersValidator`, and the evaluation of Plutus guard
  scripts. This replaces the milestone 1 failure for Plutus-script guards.

### 6. TxBuilder

Milestone 1:

- Key-hash guards need no new step. The existing required-signer steps add them to `guards` at
  every protocol version, and they encode as required signers do today
  ([01, Key 14](01-ledger-model.md#key-14-guards)). Requiring a key that is already a guard
  changes nothing, as today.
- A step that adds a native-script guard, with the script attached or by reference.
- A step that adds a required top-level guard without a datum.
- When the protocol version is below 12, the native-script and top-level guard steps fail with a
  clear error.

Milestone 2:

- A step that adds a Plutus guard with its redeemer and witness (attached or by reference).
- A required top-level guard with a datum, for a Plutus guard.
- Guard redeemer indexes are positions in the final `guards` order, key-hash and native entries
  included, so the builder computes them after all steps have run, as it does for other redeemers.

### 7. Blueprint

Milestone 2. `Purpose` (`Blueprint.scala`) has no value for guards. CIP-57 does not define one
yet; check the CIP and Aiken before choosing a name.

A V4 blueprint also needs two changes that are not about guards. `JsonValueCodec[Language]`
writes `"v4"` but reads only `v1` to `v3`, so a V4 blueprint cannot be read back. The blueprint
factories take only `PlutusV3` compiled programs; they need `PlutusV4` overloads.

## Order of work

The steps, their dependencies and their completion criteria are in [plan.md](plan.md).

## Test sources

| What | Where |
|---|---|
| Dijkstra CBOR | cardano-ledger `eras/dijkstra/impl/testlib/.../Binary/Golden.hs`, `Examples.hs`, `cddl/data/dijkstra.cddl` |
| V4 context translation | cardano-ledger `.../Dijkstra/TxInfoSpec.hs` |
| Guard rules | cardano-ledger `.../Dijkstra/Imp/UtxowSpec.hs`, `Imp/SubUtxowSpec.hs`, `Imp/UtxosSpec.hs` |
| V4 Data shapes | plutus `plutus-ledger-api/test/Spec/V4/Encoding.hs`, `plutus-tx-plugin/test-ledger-api/Spec/V4/Encoding.hs` |
| V4 contexts | plutus `plutus-ledger-api/test/Spec/V4/Contexts.hs` |

## Open questions

- Ship guards without sub-transactions first? A top-level guard is still useful alone, but its
  main use is checking a whole batch.
- The final V4 cost model parameters, and when the V4 API stops changing.
- The blueprint purpose name for guards.
- The TxBuilder API for guard order. The order is part of the transaction and fixes the redeemer
  indexes, so the builder must decide it, or let the author fix it.
