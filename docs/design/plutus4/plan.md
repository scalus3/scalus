# Plutus V4 and guard scripts: implementation plan

The order of work for guards in Scalus. Each step is one PR, stacked on the steps it depends on.
The design notes:

- [01-ledger-model.md](01-ledger-model.md): the off-chain transaction model and Dijkstra CBOR.
- [02-list-encoded-case-classes.md](02-list-encoded-case-classes.md): the V4 Data encoding.
- [03-guard-scripts.md](03-guard-scripts.md): guards, the V4 context, and the remaining layers.

The notes are based on cardano-ledger `1d78754a70` (2026-11-13) and plutus `86ff345133`
(2026-10-14). Both still change their V4 and Dijkstra APIs: check the upstream code again at the
start of each step.

## Milestones

A guard is a key hash, a native script or a Plutus script
([03, Guard kinds](03-guard-scripts.md#guard-kinds)). Only the Plutus kind needs Plutus V4, so the
work splits into two milestones:

- **Milestone 1, key-hash and native-script guards (steps 1–5):** the ledger model, the emulator
  rules and the TxBuilder. No compiler or Plutus V4 work.
- **Milestone 2, Plutus guards (steps 6–12):** list encoding, the V4 on-chain types, the V4
  context and evaluation, and the Plutus parts of the rules and the TxBuilder. Steps 6–8 change
  only the compiler and on-chain code, so they can run in parallel with milestone 1.

Sub-transactions (step 13) come after both.

```
0   (independent)

M1         1 ──► 2 ──► 3 ──────► 4 ──────► 5
                       │         │         │
                       ▼         ▼         ▼
M2   6 ──► 7 ──► 8 ──► 9 ──────► 10 ─────► 11 ──► 13  (sub-transactions)
                 │
                 └───► 12  (blueprint)
```

## Step 0. V4 text envelope type

- **Scope:** `programToPlutusFileContent` (`utils/Utils.scala`) writes V4 scripts as
  `"PlutusScriptV3"`. Use the V4 envelope type name from cardano-api, and accept it when reading.
- **Depends on:** nothing.
- **Done when:** a V4 script round-trips through a text envelope with the V4 type name.

## Milestone 1: key-hash and native-script guards

### 1. Witness set key 8

- **Scope:** decode V4 scripts from witness-set key 8; fail on unknown witness-set keys instead of
  skipping them.
- **Design:** [01, Witness set and redeemers](01-ledger-model.md#witness-set-and-redeemers).
- **Depends on:** nothing.
- **Done when:** a Dijkstra witness set with V4 scripts decodes with the scripts, and an unknown key
  fails.

### 2. Redeemer tag and native script

- **Scope:** `Timelock.RequireGuard(credential)` (tag 6) and `RedeemerTag.Guarding` (ordinal 6),
  both rejected below protocol version 12; reject `Redeemers.Array` from version 12.
  `RedeemerTag.Guarding` is not used until milestone 2, but it belongs with the other CBOR changes.
- **Design:** [01, Native scripts and redeemer tags](01-ledger-model.md#native-scripts-and-redeemer-tags).
- **Depends on:** nothing; placed after 1 to keep the ledger PRs stacked.
- **Done when:** golden CBOR from cardano-ledger decodes and re-encodes, and the version gates
  reject Dijkstra-only values at version 11.

### 3. Dijkstra body fields

One release, so `TransactionBody` breaks MiMa once. Two PRs if that is easier to review.

- **Scope, key 14:** `guards: TaggedOrderedStrictSet[Credential]`; `requiredSigners` as a derived
  accessor; a decoder that accepts both forms from version 12; an encoder that writes the key-hash
  form when every guard is a key hash.
- **Scope, keys 24–27:** optional fields, rejected below version 12; an explicit "sub-transactions
  are not supported" failure for key 23.
- **Design:** [01, Key 14](01-ledger-model.md#key-14-guards) and
  [Keys 23–27](01-ledger-model.md#keys-2327).
- **Depends on:** 2.
- **Done when:** Dijkstra golden bodies round-trip, Conway bodies keep their bytes and behaviour,
  and the MiMa break is recorded under Upgrading in the changelog.

### 4. Rules and emulator for key-hash and native guards

- **Scope:**
  - script-hash guards in the scripts needed, so the missing-script and native-script checks cover
    them;
  - key-hash guards in the needed vkey witnesses;
  - native-script evaluation with `RequireGuard`, against the transaction's `guards`;
  - `MissingRequiredGuards` and `MalformedGuardDatums`;
  - the Dijkstra checks on V1–V3 contexts (`GuardScriptHashesNotSupported` and the others), and
    V3 `txInfoSignatories` from key-hash guards.
- **Design:** [03, Translation and evaluation](03-guard-scripts.md#4-translation-and-evaluation)
  and [Ledger rules and emulator](03-guard-scripts.md#5-ledger-rules-and-emulator), milestone 1
  parts.
- **Depends on:** 3.
- **Done when:** the emulator gives the same results as the key-hash and native-script cases in
  cardano-ledger `Imp/UtxowSpec.hs` ("RequireGuard native scripts", `MissingRequiredGuards`,
  `MalformedGuardDatums`), and a V3 script in a transaction with a native-script guard fails.

### 5. TxBuilder for key-hash and native guards

- **Scope:** a key-hash guard step, with the required-signer steps producing key-hash guards from
  version 12; a native-script guard step (attached or by reference); a required top-level guard
  step without a datum; a clear failure for these steps below version 12.
- **Design:** [03, TxBuilder](03-guard-scripts.md#6-txbuilder), milestone 1 part, and
  [01, TxBuilder](01-ledger-model.md#txbuilder).
- **Depends on:** 4.
- **Done when:** end-to-end tests build and submit to the emulator a transaction that spends an
  input locked by `RequireGuard` with a key-hash guard, and one with a native-script guard.

**Milestone 1 result:** contract authors can build and validate transactions with key-hash and
native-script guards on a Dijkstra emulator.

## Milestone 2: Plutus guards

### 6. List encoding: marker and derivation

- **Scope:** the list-encoding annotation, its storage in the SIR declaration by the plugin, the
  compile-time checks (single-constructor case classes only, no other `@UplcRepr` yet), and the list
  form in `ToData.derived`, `FromData.derived` and `PlutusDataSchema.derived`.
- **Design:** [02, Design](02-list-encoded-case-classes.md#design).
- **Depends on:** nothing; can start during milestone 1.
- **Done when:** round trips and wrong-arity failures pass for marked types, and the schema is a
  `list` with `items`.

### 7. List encoding: lowering

- **Scope:** `PackedDataList` as the Data and type-variable representation of marked types; an
  audit of the code that assumes a product held as `Data` is a `Constr`.
- **Design:** [02, Lowering](02-list-encoded-case-classes.md#lowering).
- **Depends on:** 6.
- **Done when:** on-chain field access, construction, matching and equality work for marked types,
  nested and inside `List`, `Option`, `Map` and type variables, for V3 and V4 targets; a budget
  comparison with the `Constr` form is recorded.

### 8. `v4` on-chain types

- **Scope:** the package `scalus.cardano.onchain.plutus.v4`: the context types, the redefined
  governance types, the helpers (`txGuardedBy`, `txSignedBy`, `isTopLevelTx`,
  `guardingTopTxInfo`, `findOwnInput`) and `v4.Validator` with `guard`.
- **Design:** [03, On-chain types](03-guard-scripts.md#3-on-chain-types-scaluscardanoonchainplutusv4).
- **Depends on:** 7.
- **Done when:** the Data form of every V4 type matches the plutus V4 encoding tests, and a guard
  validator compiles to PlutusV4.

### 9. V4 translation and evaluation

- **Scope:** `getTxInfoV4`, `getScriptPurposeV4`, `getScriptInfoV4`, `getScriptContextV4`;
  `TopTxInfo` built from the top-level transaction alone; V4 evaluation in
  `PlutusScriptEvaluator`; the real `PlutusV4Params` and the V4 language view.
- **Design:** [03, Translation and evaluation](03-guard-scripts.md#4-translation-and-evaluation),
  milestone 2 part.
- **Depends on:** 3, 8.
- **Done when:** contexts match the cardano-ledger `TxInfoSpec` cases that have no
  sub-transactions, and a V4 script evaluates on a Dijkstra transaction.

### 10. Plutus guards in rules and emulator

- **Scope:** `Guarding` redeemers in `ExactSetOfRedeemersValidator`; evaluation of Plutus guard
  scripts with the V4 context.
- **Design:** [03, Ledger rules and emulator](03-guard-scripts.md#5-ledger-rules-and-emulator),
  milestone 2 part.
- **Depends on:** 4, 9.
- **Done when:** the emulator runs a Plutus guard, rejects a failing one, and rejects a missing or
  extra `Guarding` redeemer.

### 11. TxBuilder for Plutus guards

- **Scope:** a Plutus guard step with its redeemer and witness; a required top-level guard with a
  datum; redeemer indexes from the final guard order, counting key-hash and native entries.
- **Design:** [03, TxBuilder](03-guard-scripts.md#6-txbuilder), milestone 2 part.
- **Depends on:** 5, 10.
- **Done when:** an end-to-end test builds and submits to the emulator a transaction whose guard is
  a Scalus-compiled V4 script, mixed with key-hash and native guards.

### 12. Blueprint purpose

- **Scope:** a guard value in `Purpose`.
- **Depends on:** 8, and on choosing a name: CIP-57 has none yet.
- **Done when:** a guard validator's blueprint round-trips.

**Milestone 2 result:** contract authors can write a guard script in Scala, and build, evaluate and
submit transactions that use it.

## Later: sub-transactions

### 13. Sub-transactions

- **Scope:** key 23 and `SubTransactionBody`; the SUBUTXOW rules; `UnsupportedScriptInSubTx`;
  the full batch `TopTxInfo`; TxBuilder support for sub-transactions.
- **Design:** [01, Keys 23–27](01-ledger-model.md#keys-2327) and
  [03, Script context](03-guard-scripts.md#script-context-plutus-v4-only); needs its own design note
  before it starts.
- **Depends on:** 5 for sub-transactions without Plutus scripts; 11 for the full `TopTxInfo`.

## Open questions

Collected from the notes; each blocks the step in brackets.

- When to take the `TransactionBody` MiMa break, and whether to deprecate the old constructor
  first [3].
- Annotation name and form for list encoding [6].
- The final V4 cost model parameters [9].
- The TxBuilder API for guard order [11].
- The blueprint purpose name [12].
- Whether to release guards before sub-transactions [13].
