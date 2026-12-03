# The off-chain ledger model and Dijkstra

Scalus has one off-chain `Transaction` model, in the Conway shape, for all Plutus versions. This
note records how that model works today, what the Dijkstra era (protocol version 12) changes in the
transaction CBOR, and how to extend the model for guard scripts ([03-guard-scripts.md](03-guard-scripts.md))
and, later, sub-transactions.

Baseline: cardano-ledger `1d78754a70` (2026-11-13), `eras/dijkstra/impl/cddl/data/dijkstra.cddl`.

## Today: one model, Conway shape

- **One body shape.** The `TransactionBody` decoder accepts exactly the Conway keys: 0–5, 7–9, 11,
  13–22. Any other key fails with `Unknown key $key in TransactionBody`. So Babbage's key 6
  (protocol update) and the Dijkstra keys 23–27 are both rejected.
- **The protocol version doesn't change the fields.** The decoders take a `ProtocolVersion`, but
  only the collection decoders use it (`TaggedSortedSet`, `TaggedOrderedStrictSet`,
  `TaggedSortedMap`, `TaggedSortedStrictMap`, `LedgerMap`): at version 9 and later they reject
  duplicates and empty sets where the CDDL says so. The `TransactionBody` encoder takes no protocol
  version.
- **Original bytes are kept.** `Transaction.body` is a `KeepRaw[TransactionBody]`, so a decoded
  transaction keeps its body bytes and its id. Re-encoding matters only for transactions that Scalus
  builds.
- **The era enum is barely used.** `Era` has only `Babbage` and `Conway` (`Types.scala`), and
  `CardanoInfo.era` always returns `Conway`.
- **The witness set skips unknown keys.** `TransactionWitnessSet` decodes keys 0–7 and calls
  `skipDataItem()` for any other key. A Dijkstra witness set with V4 scripts under key 8 decodes
  without error and loses those scripts.
- **The Plutus version only matters at translation.** `LedgerToPlutusTranslation` builds
  `getTxInfoV1/V2/V3` from the same `Transaction`, and rejects Conway-only features for V1/V2 with
  `guardConwayFeaturesForPlutusV1V2`. The Dijkstra ledger works the same way, with
  `guardDijkstraFeaturesForPlutusV1toV3`.

## What Dijkstra changes

### Transaction body

| Key | Conway | Dijkstra |
|---|---|---|
| 14 | `required_signers = nonempty_set<addr_keyhash>` | `guards = nonempty_set<addr_keyhash> / nonempty_oset<credential>` |
| 23 | — | `sub_transactions = nonempty_oset<sub_transaction>` |
| 24 | — | `required_top_level_guards = {+ credential => plutus_data / nil}` |
| 25 | — | `direct_deposits = {+ reward_account => coin}` |
| 26 | — | `account_balance_intervals = {+ reward_account => account_balance_interval}` |
| 27 | — | `starting_account_balance_intervals` (top-level transaction only) |

The other keys keep their Conway meaning.

Details of key 14:

- The decoder (`decodeGuards` in `Dijkstra/TxBody.hs`) peeks at the first element. An array means
  the credential form; anything else means the old key-hash form. All elements must use the form of
  the first one.
- The encoder always writes the credential form, with tag 258.
- `nonempty_oset` keeps insertion order and rejects duplicates (`decodeOSet` uses
  `decodeSetLikeEnforceNoDuplicates`). The order matters, because guard redeemer indexes are
  positions in it.
- `reqSignerHashesTxBodyG` takes the key-hash credentials of `guards`. That is what a V1–V3 script
  sees as `txInfoSignatories` in a Dijkstra transaction.

`account_balance_interval` is `[lower: coin, upper: coin / nil] / [lower: coin / nil, upper: coin] / coin`.

### Sub-transactions

```
sub_transaction = [sub_transaction_body, transaction_witness_set, auxiliary_data / nil]
```

`sub_transaction_body` has the keys of the top-level body except 2 (fee), 13, 16 and 17
(collateral), 23 (sub-transactions) and 27 (starting intervals).

### Witness set, redeemers, scripts

| Item | Change |
|---|---|
| witness set key 8 | `nonempty_set<plutus_v4_script>` |
| `redeemers` | map format only; the array format is removed |
| `redeemer_tag` | new value 6, `guarding` |
| `native_script` | new constructor `script_require_guard = (6, credential)` |
| `script` | tag 4 is `plutus_v4_script`; Scalus already has `Script.PlutusV4` |

## Recommendation: extend the single model

Keep one model and let protocol version 12 unlock the Dijkstra parts. The model follows the ledger
era, not the Plutus version, and the Plutus version keeps selecting the translation, as today.
Era-specific body types would ripple through the TxBuilder, the emulator rules and the interop
surface for little gain: Dijkstra mostly adds keys.

### Key 14: guards

Replace `requiredSigners: TaggedSortedSet[AddrKeyHash]` with
`guards: TaggedOrderedStrictSet[Credential]`, which is insertion-ordered and rejects duplicates.

- Keep `requiredSigners` as a derived accessor that returns the key-hash entries, so reading code
  keeps compiling. Construction and `copy(requiredSigners = …)` change.
- Two fields for one key (`requiredSigners` plus a separate script-guard field) would not work:
  redeemer indexes count key hashes and script hashes in one order, and two fields could both be
  set.
- Adding keys 24–27 already changes the case class's constructor, `apply` and `copy`, so any
  Dijkstra support breaks MiMa for `TransactionBody`. Changing key 14 in the same release keeps it
  to one break.

Decoding:

- Below protocol version 12: key-hash form only, as today.
- From version 12: both forms, chosen by the first element, as in the ledger.

Encoding needs no protocol version:

- When every guard is a key hash, write the key-hash form. Both Conway and Dijkstra accept it.
- When any guard is a script hash, write the credential form. Only Dijkstra accepts it, and such a
  transaction is Dijkstra-only anyway.

### Keys 23–27

- Add keys 24–27 as optional fields. Their decoders reject them below protocol version 12, with the
  current `Unknown key` failure.
- Key 23 belongs to the sub-transaction track. Until then the decoder rejects it with an explicit
  "sub-transactions are not supported" failure, not as an unknown key.
- For sub-transactions, add a `SubTransactionBody` type rather than reusing `TransactionBody`.
  A sub-transaction body has no fee, collateral, sub-transactions or starting intervals, and a
  separate type makes those states unrepresentable.

### Witness set and redeemers

- Decode key 8 into V4 scripts.
- Stop skipping unknown witness-set keys. A key that a later era adds must fail decoding, not
  disappear, because the scripts it holds are needed for validation.
- From protocol version 12, reject `Redeemers.Array`. The TxBuilder already builds the map format.

### Native scripts and redeemer tags

- `Timelock.RequireGuard(credential: Credential)`, CBOR tag 6, accepted from protocol version 12.
  Its evaluation needs the transaction's guards.
- `RedeemerTag.Guarding`. The CBOR encoder writes the enum ordinal, so the new case must be the
  seventh (ordinal 6). The decoder rejects tag 6 below protocol version 12. Review the existing
  matches on `RedeemerTag` for exhaustiveness.

### Where the Plutus version still matters

- V1–V3 contexts in a Dijkstra transaction: `txInfoSignatories` from key-hash guards, and the
  Dijkstra feature checks listed in
  [03-guard-scripts.md](03-guard-scripts.md#script-context-plutus-v4-only), plus `PointerPresentInOutput`
  (a script runs while an output has a stake pointer).
- V4 contexts: a new translation, described in [03-guard-scripts.md](03-guard-scripts.md).

### TxBuilder

The model has no era flag, so the builder decides what to produce from the protocol parameters it
already has. When the protocol version is below 12, a step that adds a Dijkstra-only item (a script
guard, a required top-level guard, a direct deposit, an account balance interval) fails with a clear
error.

## Order of work

The ledger work is steps 1 to 3 of [plan.md](plan.md), and step 13 for sub-transactions. Step 1,
witness-set key 8, comes first because it fixes the silent loss of V4 scripts.

Golden CBOR for each step: cardano-ledger
`eras/dijkstra/impl/testlib/Test/Cardano/Ledger/Dijkstra/Binary/Golden.hs` and `Examples.hs`.

## Open questions

- When to take the MiMa break on `TransactionBody`, and whether to deprecate the old constructor
  first.
- Whether `Transaction` should carry an explicit era once Dijkstra-only content exists, or whether
  the protocol version in the decoder and the protocol parameters in the builder are enough.
