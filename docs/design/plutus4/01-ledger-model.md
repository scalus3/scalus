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
- **The protocol version doesn't change the fields.** The decoders take a `ProtocolVersion` and
  use it for value checks, never to choose the keys:
  - From version 9 most collection decoders reject empty sets where the CDDL says non-empty. Three
    do not, and the ledger rejects all three when empty:
    - the `TaggedSortedStrictMap` given decoder, used for the Plutus V1–V3 witness scripts,
      checks only duplicates ("Empty list of scripts is not allowed");
    - `TaggedOrderedSet`, used for the proposal procedures of key 20, checks nothing
      ("ProposalProcedures must be non-empty");
    - the `Redeemers` decoder checks nothing ("Expected redeemers map to be non-empty").

    Steps 1 and 3 of the plan add these checks.
  - Duplicates are not handled the same way everywhere:
    - The given decoders of `TaggedSortedSet` and `TaggedSortedMap` drop repeated elements.
    - `TaggedSortedSet.readDistinct`, `TaggedOrderedStrictSet` and `TaggedSortedStrictMap`
      reject them from version 9.
    - Among plain maps, `LedgerMap.read` (withdrawals) rejects a repeated key from version 9,
      and `LedgerMap.readDistinct` (votes and the governance maps) always rejects one. borer's
      own `Map` decoder keeps the last value.

    Choose the decoder by the CDDL, not by the type name. A new Dijkstra map, such as key 25,
    uses `LedgerMap`.
  - Outputs and the collateral return are read with `TransactionOutput.read` at the decoder's
    version, which decides how a pointer address is read.

  The `TransactionBody` encoder takes no protocol version.
- **Original bytes are kept.** `Transaction.body` is a `KeepRaw[TransactionBody]`, so a decoded
  transaction keeps its body bytes and its id. Re-encoding matters only for transactions that Scalus
  builds.
- **The era enum is barely used.** `Era` has only `Babbage` and `Conway` (`Types.scala`), and
  `CardanoInfo.era` always returns `Conway`.
- **The witness set and the auxiliary data skip unknown keys.** `TransactionWitnessSet` decodes
  keys 0–7 and calls `skipDataItem()` for any other key. A Dijkstra witness set with V4 scripts
  under key 8 decodes without error and loses those scripts. The `AuxiliaryData` decoder does the
  same with key 5, which holds V4 scripts in Dijkstra.
- **Field maps accept only definite length, and a repeated key wins.** The `TransactionBody`,
  `TransactionWitnessSet` and `AuxiliaryData` decoders read the map with `readMapHeader`, so an
  indefinite-length map fails. When a key repeats, the later value overwrites the earlier one.
  The ledger does the opposite on both counts: its keyed decoder accepts both lengths
  (`decodeMapLenOrIndef`) and fails on a repeated key (`duplicateKey` in `Coders.hs`). A witness
  set `{0: [w1], 0: [w2]}` decodes in Scalus with `w1` lost, and the ledger rejects it. Steps 1
  and 3 fix both.
- **Some decoders take no protocol version.** `Certificate`, `AuxiliaryData`, `Timelock`,
  `RedeemerTag` and `Redeemers` have plain given decoders, and the `Script` decoder takes only the
  original bytes. So they cannot reject what an era removes or accept what it adds. Step 2 needs
  the version in all of them.
- **The Plutus version only matters at translation.** `LedgerToPlutusTranslation` builds
  `getTxInfoV1/V2/V3` from the same `Transaction`, and rejects Conway-only features for V1/V2 with
  `guardConwayFeaturesForPlutusV1V2`. The Dijkstra ledger works the same way, with
  `guardDijkstraFeaturesForPlutusV1toV3`.

## What Dijkstra changes

### Transaction envelope

| Form | Conway | Dijkstra |
|---|---|---|
| submitted (mempool) | `[body, wits, is_valid, aux / nil]`, or without the flag | `[body, wits, aux / nil]`, or `[body, wits, true, aux / nil]` |
| in a block | separate arrays of bodies, witness sets and auxiliary data, and the indexes of invalid transactions | `block_transaction = [body, wits, aux / nil, bool]`, the flag last |

- A submitted transaction may carry the flag only as `true`. The ledger fails to decode `false`
  ("Value `false` not allowed for `isPhase2Valid`", `Binary/Golden.hs`). The CDDL says the era
  after Dijkstra rejects the flag in submitted transactions.
- In a block the flag moves after the auxiliary data, and the ledger rejects it in the old
  position. The block body is `[transactions, leios_certificate / nil, peras_certificate / nil]`.

### Transaction body

| Key | Conway | Dijkstra |
|---|---|---|
| 14 | `required_signers = nonempty_set<addr_keyhash>` | `guards = nonempty_set<addr_keyhash> / nonempty_oset<credential>` |
| 23 | — | `sub_transactions = nonempty_oset<sub_transaction>` |
| 24 | — | `required_top_level_guards = {+ credential => plutus_data / nil}` |
| 25 | — | `direct_deposits = {+ reward_account => coin}` |
| 26 | — | `account_balance_intervals = {+ reward_account => account_balance_interval}` |
| 27 | — | `starting_account_balance_intervals` (top-level transaction only) |

The other keys keep their Conway meaning, but the certificates of key 4 change
([Certificates](#certificates)).

Details of key 14:

- The decoder (`decodeGuards` in `Dijkstra/TxBody.hs`) peeks at the first element. An array means
  the credential form; anything else means the old key-hash form. All elements must use the form of
  the first one.
- The encoder always writes the credential form, with tag 258.
- `nonempty_oset` keeps insertion order and rejects duplicates (`decodeOSet` uses
  `decodeSetLikeEnforceNoDuplicates`). Both forms go through `decodeOSet`, so the key-hash form
  keeps its wire order too. The order matters: guard redeemer indexes are positions in it, and a
  V4 script sees it as `txInfoGuards` (`transTxBodyGuards` in `Dijkstra/TxInfo.hs` lists the OSet
  in order).
- `reqSignerHashesTxBodyG` takes the key-hash credentials of `guards` into a `Set`. That is what a
  V1–V3 script sees as `txInfoSignatories` in a Dijkstra transaction, so that list is sorted.

`account_balance_interval` is `[lower: coin, upper: coin / nil] / [lower: coin / nil, upper: coin] / coin`.

### Sub-transactions

```
sub_transaction = [sub_transaction_body, transaction_witness_set, auxiliary_data / nil]
```

`sub_transaction_body` has the keys of the top-level body except 2 (fee), 13, 16 and 17
(collateral), 23 (sub-transactions) and 27 (starting intervals).

### Certificates

| Item | Change |
|---|---|
| `account_registration_cert` (0), `account_unregistration_cert` (1) | removed; registration and unregistration use 7 and 8, which carry the deposit |
| `pool_params` | new optional `bls_key = [bls_pubkey : bytes .size 192, bls_possession_proof : bytes .size 96]`, or `nil`, after `vrf_keyhash` (uncompressed points since cardano-ledger `318b9baddc`, 2026-12-12; the baseline had 96 and 48) |

The Dijkstra POOL rule checks the BLS key: `BlsKeyInvalidProofOfPossession` and
`BlsKeyAlreadyRegistered` (`Dijkstra/Rules/Pool.hs`). Decoding already fails on a point that is
not on its curve or is the point at infinity (`rawDecodeFixedSized` in cardano-base).

### Witness set, auxiliary data, redeemers, scripts

| Item | Change |
|---|---|
| witness set key 8 | `nonempty_set<plutus_v4_script>` |
| witness set duplicates | rejected in the fields that Conway leaves lenient: vkey witnesses, bootstrap witnesses, native scripts, Plutus data, redeemers (`Binary/Golden.hs`). Duplicate Plutus scripts already fail from version 9. |
| auxiliary data key 5 | `[* plutus_v4_script]` |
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

Change it in two releases. The Dijkstra release adds a new field, `guards`, and deprecates
`requiredSigners`; it keeps binary compatibility and the behaviour of code that uses
`requiredSigners`. A later release removes `requiredSigners`; that release breaks MiMa.

#### Fields

- **`guards: TaggedOrderedStrictSet[Credential]`**, new, appended after `donation`: key 14 in wire
  order. It holds key hashes and script hashes in one order, because guard redeemer indexes count
  both ([03, Purpose and redeemer](03-guard-scripts.md#purpose-and-redeemer)) and a V4 script sees
  that order in `txInfoGuards`.
- **`requiredSigners`**, kept at its position with `@deprecated("use guards", …)`. It is always the
  set of key-hash entries of `guards`: a sorted mirror, never a second source. Reading it gives the
  same answer as before.
- **`keyHashGuards: TaggedSortedSet[AddrKeyHash]`**, new, derived: the same set as
  `requiredSigners`, under a name that stays after the removal. It is the ledger's
  `reqSignerHashesTxBodyG`. It gives the vkey witnesses needed, V1–V3 `txInfoSignatories` and the
  balancer's signature count. Readers in Scalus move to it.

`TaggedOrderedStrictSet.from` and `apply` check at their default protocol version, Conway: they
fail on an empty collection and on a repeated element. Both cases occur in code that builds
`guards`:

- `guards` is empty in a body without key 14. Code that builds it uses
  `TaggedOrderedStrictSet.empty` for the empty case, or a constructor that does not check.
- Adding a credential that is already in `guards` changes nothing; it is not appended again.
  Today a required signer is added idempotently (`TaggedSortedSet(s.toSet + hash)`), so two
  steps that require the same key build a transaction, and they must go on doing so.

The decoder still checks a key 14 that is present: non-empty, no duplicates.

#### The mirror invariant

On every body, `requiredSigners` equals the key-hash entries of `guards`. Every way to create a
body either establishes this or fails:

- The primary constructor checks the invariant and fails if it does not hold. This check is the
  last line: the constructor is public in JVM bytecode, so Java code and a reflective call can
  reach it.
- In Scala source the constructor is `private[ledger]`. Code outside `scalus.cardano.ledger`
  creates a body only through `apply`, `copy` and `fromProduct`, which establish the invariant, so
  they never trip the check.
- `apply`, `copy` and the companion's `fromProduct` are written by hand. A case class that defines
  them gets no synthesized ones. All three set `requiredSigners` from the resulting `guards`.
- `fromProduct` is what `Mirror.ProductOf[TransactionBody]` calls. It goes through `apply` and
  accepts a product of the old arity as well as the new one. A Mirror-based derivation compiled
  against the previous release passes the old 20 elements. The synthesized `fromProduct` reads
  element 21 from it and throws `IndexOutOfBoundsException`.

How `apply`, `copy` and `fromProduct` treat the two fields follows one rule: `guards` decides; a
`requiredSigners` given alone is a legacy write; when both are given they must agree. No path
takes the union of the two.

`apply`, and `fromProduct` of the new arity, have no previous body:

- When `requiredSigners` is empty, `guards` decides.
- When `guards` is empty, `requiredSigners` decides, sorted. This is the legacy call: old source
  such as `TransactionBody(…, requiredSigners = s)`, or a product that has no guards.
- When both are set, `requiredSigners` must equal the key hashes of `guards`, and then `guards`
  decides. Otherwise the call fails with "`requiredSigners` and `guards` disagree: set only
  `guards`". So a call that passes a body's old `requiredSigners` with edited `guards` fails; it
  does not bring back the signer that was removed.
- One call cannot be told apart from the legacy call: the old, non-empty `requiredSigners` with an
  empty `guards`. Its result requires the old signers. Java and Kotlin code, which must pass every
  argument of `apply`, changes guards with `withGuards` instead ([Binary and source
  compatibility](#binary-and-source-compatibility)), which has no such case.

`copy` compares each of the two arguments with the current value:

- `requiredSigners` unchanged: `guards` decides, whether or not it was passed. Java code that
  passes `body.requiredSigners()` back with new guards is in this case.
- Only `requiredSigners` changed: it is the new key-hash set, as the old field was.
  - When `guards` has no script guard, the result is the new set, sorted. That is exactly what the
    old field encoded, so a legacy edit of a Conway body gives today's bytes. A legacy write on a
    Dijkstra body whose key hashes are not sorted sorts them. Code that cares about guard order
    writes `guards`.
  - When `guards` has a script guard, which only Dijkstra allows, the script guards and the
    remaining key hashes keep their order, and the new key hashes are appended, sorted.
- Both changed: they must agree, as in `apply`, and `guards` decides with the order the caller
  gave. Otherwise the call fails.

The 20-parameter `apply` and a 20-element `fromProduct` are legacy calls: `requiredSigners`
decides, sorted.

| Body `guards` | Call | Result `guards` | `requiredSigners` |
|---|---|---|---|
| `[B]` (Conway) | `copy(requiredSigners = Set(A, B))` | `[A, B]` | `{A, B}` |
| `[B, A]` | `copy(fee = …)` | `[B, A]` | `{A, B}` |
| `[B, A]` | `copy(requiredSigners = Set(C))` | `[C]` | `{C}` |
| `[B, A]` | `copy(requiredSigners = Set.empty)` | `[]` | `{}` |
| `[B, A]` | `copy(requiredSigners = requiredSigners + C)` | `[A, B, C]` | `{A, B, C}` |
| `[B, A]` | `copy(guards = [B, S, A])` | `[B, S, A]` | `{A, B}` |
| `[B, A]` | `copy(guards = [])` | `[]` | `{}` |
| `[B, S, A]` | `copy(requiredSigners = Set(A, C))` | `[S, A, C]` | `{A, C}` |
| `[A]` | `copy(guards = [B, A], requiredSigners = Set(A, B))` | `[B, A]` | `{A, B}` |
| `[A]` | `copy(guards = [B], requiredSigners = Set(A, C))` | fails | |
| — | `apply(…, requiredSigners = Set(B, A))` | `[A, B]` | `{A, B}` |
| — | `apply(…, guards = [B, S, A])` | `[B, S, A]` | `{A, B}` |
| — | `apply(…, requiredSigners = Set(A, B), guards = [B, A])` | `[B, A]` | `{A, B}` |
| — | `apply(…, requiredSigners = Set(A), guards = [S])` | fails | |
| — | `apply(…, requiredSigners = Set(A), guards = [])` | `[A]` | `{A}` |

The first row is today's encoding: the old field sorted `{A, B}` to `[A, B]`. The last row is the
call that cannot be told apart from a legacy one.

These rules were run on a small case class with Scala 3.3.9, and they gave the rows above. The
same test covered these cases too:

- `fromProduct` of the new arity follows the `apply` rules; a product whose two fields disagree
  fails.
- A reflective call of the bytecode constructor fails the check.
- A client compiled separately against the old class gives the same results on the new class
  through `fromProduct`, `copy` and `apply`. With the synthesized `fromProduct` that client
  throws `IndexOutOfBoundsException`.

Rejected alternatives:

- Two independent fields, with key 14 as their union. A decoded body would keep its signers in
  `guards` only. An old `copy(requiredSigners = Set(B))` would then add `B` instead of replacing
  the signers, and clearing `requiredSigners` would remove nothing.
- A union in `apply` and `fromProduct`, in an earlier version of this note. A call that passes a
  body's old `requiredSigners` with `guards` from which a signer was removed would bring the
  signer back, without an error.

#### Who writes `guards`

- The decoder fills `guards` in wire order and creates the body through `apply`.
- The TxBuilder's required-signer steps add key-hash credentials to `guards`, and keep the key
  hashes sorted, so built Conway bodies keep today's bytes. A key hash that is already a guard is
  not added again. They do so at version 12 too: the steps processor has no protocol version, and
  `requireSignatures` takes a `Set`, so there is no order of the user's to keep yet. The order at
  version 12 is the TxBuilder question in [plan.md](plan.md#open-questions).
- The required-signer step in `TransactionStepsProcessor` was a read-modify-write of
  `requiredSigners`: `.refocus(_.requiredSigners).modify(…)`. It now writes `guards`. It cannot
  focus on `keyHashGuards`, which is derived, not a field.

#### Decoding and encoding

Decoding and encoding never reorder guards. Only two things sort: a legacy write through
`requiredSigners` (above), and the V1–V3 `txInfoSignatories` projection.

Decoding:

- Below protocol version 12: key-hash form only, as today.
- From version 12: both forms, chosen by the first element, as in the ledger.
- Both forms keep wire order, as `decodeOSet` does. Today's decoder sorts the key-hash form, so a
  decoded and re-encoded Conway body can change its bytes. With the new decoder it keeps them.

Encoding needs no protocol version:

- When every guard is a key hash, write the key-hash form, with tag 258, in `guards` order. Conway
  reads it as a set. Dijkstra reads it in order, as it reads the credential form.
- Otherwise write the credential form, with tag 258, in `guards` order. Only Dijkstra accepts it,
  and a transaction with a script guard is Dijkstra-only anyway.

Example: a Dijkstra body with the key-hash guards `[B, A]` encodes as `[B, A]`. A V4 script sees
`txInfoGuards = [B, A]`, and a V3 script sees `txInfoSignatories = [A, B]`.

Re-encoding writes one canonical form: tag 258, a definite-length array, and the key-hash form
whenever every guard is a key hash. The ledger accepts more forms: no tag, an indefinite-length
array, and the credential form with only key hashes, which is what the ledger's own encoder
writes. A body decoded from one of those forms keeps its order and meaning when re-encoded, but
not its bytes.

#### What "Conway bodies keep their bytes" means

- An untouched decoded transaction replays its input bytes exactly, through `KeepRaw`, whatever
  form its key 14 uses.
- A body that Scalus creates encodes key 14 exactly as today: tag 258, sorted key hashes. That
  covers `apply` and `copy` through `requiredSigners`, the deprecated overloads, and the
  required-signer steps below version 12. The first row of the table above is the test case.
- A decoded body that is edited without touching its signers keeps the key-14 order it was
  decoded with. Today Scalus re-sorts it. The ledger's Conway encoder writes the set sorted, so
  for real transactions the bytes are the same. They differ only for a hand-made unsorted key 14,
  and both orders mean the same set in Conway.

#### Golden tests

Each test states which of four things it checks:

- **Raw replay, exact bytes.** Every upstream top-level fixture that upstream expects to decode,
  and every accepted form, decodes at version 12 and replays its bytes through `KeepRaw`. The
  accepted forms are tagged or untagged, definite or indefinite length, and key hashes or
  credentials.
- **Rejections.** The fixtures that upstream expects to fail, "Explicitly empty guards are
  rejected" and "Duplicate guards are rejected", fail in Scalus too.
- **Canonical output, exact bytes.** A body that Scalus builds or re-encodes matches the canonical
  form above byte for byte.
- **Other accepted forms, meaning only.** For each non-canonical form, the decoded `guards` have
  the expected order and kinds. The test does not compare re-encoded bytes, because re-encoding
  normalises the form.

The upstream guard fixture (`Binary/Golden.hs`, "Omitted guards retain the empty default" and the
forms after it) has an empty input set. Scalus rejects an empty key 0 when decoding from version
9, through `TaggedSortedSet.readDistinct`, so it fails before it reaches key 14. The CDDL says
`0 : set<transaction_input>` in Conway and Dijkstra, and the ledger decodes key 0 with plain
`decCBOR`. It rejects an empty input set only in the UTXO rule, which Scalus has as
`EmptyInputsValidator`. Step 3 aligns the decoder: an empty key 0 decodes, and duplicates are
still rejected.

`goldenGuards` runs each guard fixture twice, as a top-level body (`TopTx`) and as a
sub-transaction body (`SubTx`). A sub-transaction body has no fee, key 2, and today's decoder
reads the fee with `fee.get`, which throws `NoSuchElementException` instead of failing to decode.
Step 3 replays only the `TopTx` fixtures, and makes a missing required key a decoding failure.
The `SubTx` fixtures wait for `SubTransactionBody` (step 13).

#### Binary and source compatibility

The new fields go after the existing 20, so positions 1–20 keep their names and types. Their
accessors, `_1` to `_20` and their default getters stay. In Scala 3, `unapply` returns the body
itself, so it does not change either. The 20-parameter constructor, `apply` and `copy` stay as
deprecated overloads, and they keep the invariant:

- The old constructor and `apply` turn `requiredSigners` into key-hash guards, sorted.
- The old `copy` keeps the new fields of `this` and follows the `copy` rule above.
- `fromProduct` accepts the old 20-element product as well as the new one, as described above.
- Only one overload may have default arguments. The full `apply` and `copy` have them; the
  20-parameter ones do not.
- The defaults are an exception to the AGENTS.md interop rule "no default parameters on public
  APIs". `apply` and `copy` replace synthesized members that already have defaults, and removing
  them would break every Scala caller. Java and Kotlin get `withGuards(guards)`, like
  `Transaction.withBody` and `withWitness`. It is `copy(guards = …)`, so a Java caller changes
  guards without passing `requiredSigners`.
- The hand-written `apply` has default getters, `apply$default$N`, that 1.5.0 did not have: its
  synthesized `apply` used the constructor's, which stay. The companion of 1.5.0 had no
  `toString` of its own, so there is none to add back.
- The primary constructor is `private[ledger]`, not `private`. With `private`, its default getters
  (`$lessinit$greater$default$N`) become private in bytecode, and old binaries that call
  `new TransactionBody(…)` with defaults need them. With `private[ledger]` they stay public, and
  so does the constructor itself; its invariant check covers that.

A `javap` comparison on a small case class with Scala 3.3 showed that every method of the old
class stays public. MiMa should report no problem for `TransactionBody`, but MiMa checks
signatures, not behaviour. The `fromProduct` failure above passes MiMa. Step 3 of the plan
therefore also runs a client compiled against the previous release. Keys 24–27
([below](#keys-2327)) are appended the same way, in the same release.

At the source level:

- Reads of `requiredSigners` warn and still give the right set.
- `requiredSigners = …` in `apply` or `copy` compiles without a warning, because Scala 3.3 does
  not warn on a named argument for a deprecated field. It works as in the table above.
- Calls with named arguments, and positional calls with fewer than 20 arguments, compile
  unchanged. A positional call with all 20 arguments selects the deprecated overload and warns.
  Both overloads fit such a call, so its arguments get no expected type, and one such as
  `TaggedSortedSet.empty`, which needs an `Ordering`, needs its type argument.
- `new TransactionBody(…)` outside `scalus.cardano.ledger` no longer compiles; use
  `TransactionBody(…)`. The repository has no such call.
- A pattern with 20 binders no longer compiles and needs the new binders. This is rare.

Inside Scalus the build stays at 0 warnings (AGENTS.md):

- The code that must read the deprecated field carries `@nowarn("msg=…requiredSigners…")` at the
  use site, with a comment: the `copy` default `= this.requiredSigners`, the constructor check,
  the deprecated overloads, `fromProduct` and the encoder's comparison.
- Every other reader moves to `keyHashGuards`, and every writer to `guards`. The required-signer
  step in `TransactionStepsProcessor` is a writer ([Who writes `guards`](#who-writes-guards)).
- The public lens `txRequiredSignersL` (`TransactionBuilder.scala`) is deprecated in favour of a
  new `txGuardsL`. It keeps working: its getter reads `keyHashGuards`, and its setter writes
  through `copy(requiredSigners = …)`, so it follows the legacy-write rule.
- Step 3 checks this with `sbt "clean; Test/compile"`.

#### Removal

In a later release that may break MiMa:

- Remove `requiredSigners`, the 20-parameter overloads and `txRequiredSignersL`. The changelog
  lists this under Upgrading.
- With one field there is no invariant left. The constructor can be public again, without its
  check, and `apply`, `copy` and `fromProduct` synthesized.
- `keyHashGuards` stays.

### Keys 23–27

- Add keys 24–27 as optional fields, appended after `guards` as described in
  [Binary and source compatibility](#binary-and-source-compatibility). Their decoders reject them
  below protocol version 12, with the current `Unknown key` failure.
- They are sorted maps: `requiredTopLevelGuards: SortedMap[Credential, Option[Data]]`,
  `directDeposits: SortedMap[RewardAccount, Coin]`, and `accountBalanceIntervals` and
  `startingAccountBalanceIntervals: SortedMap[RewardAccount, AccountBalanceInterval]`. An empty
  map is an absent key, as the ledger's encoder omits an empty one and its decoder fails on one, so
  no `Option` wraps them, unlike `withdrawals`. They encode in the order of their keys, the
  ledger's `Ord Credential` and `Ord AccountAddress`; a decoded body keeps its bytes, whatever the
  order on the wire. `AccountBalanceInterval` is an enum of the four forms of the CDDL.
- Keys 25–27 change ledger state, and the model only carries them. Direct deposits are produced
  value (`localProducedValue` in `Dijkstra/UTxO.hs`) and credit accounts. Balance intervals are
  checked against account balances (`Rules/Entities.hs`: `DirectDepositAccountsMissing`,
  `BalancesOutsideAccountBalanceIntervals` and the others). Until the emulator implements these
  rules (plan step 15), it rejects a transaction that has any of these keys with an explicit
  "not supported by the emulator" failure. It must not accept one with the wrong balance.
- Key 23 belongs to the sub-transaction track. Until then the decoder rejects it with an explicit
  "sub-transactions are not supported" failure, not as an unknown key.
- For sub-transactions, add a `SubTransactionBody` type rather than reusing `TransactionBody`.
  A sub-transaction body has no fee, collateral, sub-transactions or starting intervals, and a
  separate type makes those states unrepresentable.

### Witness set and redeemers

- Add `plutusV4Scripts: TaggedSortedStrictMap[ScriptHash, Script.PlutusV4]` to
  `TransactionWitnessSet`, appended after `plutusV3Scripts`. It uses the overloads from
  [Binary and source compatibility](#binary-and-source-compatibility): the old 8-parameter
  constructor, `apply` and `copy`, and a `fromProduct` for both arities. The witness set needs no
  invariant. MiMa checks `TransactionWitnessSet` as well as `TransactionBody`.
- Decode key 8 into V4 scripts from protocol version 12, and reject it below 12, as Conway does.
  The decoder already takes the protocol version.
- Stop skipping unknown witness-set keys. A key that a later era adds must fail decoding, not
  disappear, because the scripts it holds are needed for validation.
- Fail on a repeated witness-set key, and accept an indefinite-length map, as the ledger does
  ([Today](#today-one-model-conway-shape)). This applies at every version.
- From protocol version 9, reject an empty Plutus-script map and an empty redeemers map, as the
  ledger does. Today both decode.
- From protocol version 12, reject duplicates in the fields that are lenient today: vkey and
  bootstrap witnesses, which the `TaggedSortedSet` given decoder drops, native scripts and Plutus
  data, which the `TaggedSortedMap` one drops, and redeemers. Below 12 these fields stay
  lenient, as in the ledger; the `TaggedSortedSet` comment already says so. Plutus scripts are
  different: duplicates already fail from version 9, in the ledger (`scriptDecoderV9`) and in
  Scalus (`TaggedSortedStrictMap`).
- From protocol version 12, reject `Redeemers.Array`. The TxBuilder already builds the map format.

Decoding is not enough, because each of these places lists the script versions separately, and a
missing V4 case drops the script without an error:

- the `TransactionWitnessSet.apply(scripts, …)` factory, which collects each version (today it
  drops V4 scripts);
- the encoder, for both the map size and the entries;
- `isEmpty`;
- the witness lookup in `AllWitnessesScripts` (`allWitnessesScriptsMap` and
  `allWitnessesPlutusScriptsMap`);
- `Pretty[TransactionWitnessSet]` in `TransactionWitnessSet.scala`, and the `Pretty` instance in
  `Transaction.scala`;
- the TxBuilder's script attachment in `TransactionStepsProcessor`;
- `BlockfrostProvider.buildPlutusScript`, which accepts only `plutusV1` to `plutusV3` and fails
  with "Unsupported Blockfrost script type" for a V4 reference script;
- the JS emulator's debug scripts (`JEmulator.scala`), which build a V4 debug script as
  `Script.PlutusV3`, so its hash differs and it is never matched;
- the auxiliary data ([below](#auxiliary-data)).

Two more places belong to later steps: `Deployer` (JVM) fails with "Unsupported language" for a
V4 blueprint (step 12), and `PlutusScriptEvaluator` evaluates by version (steps 9 and 10).

The list comes from a search for `PlutusV3`, `plutusV3Scripts` and `"plutusV3"` in the main
sources of every platform at the baseline. Run the search again when step 1 starts.

Add one accessor on the witness set that returns every script by hash, and use it in the lookup
and in both `Pretty` instances. Then a later script version has fewer places to miss.

### Auxiliary data

- Add `plutusV4Scripts` to `AuxiliaryData.AlonzoFormat`, appended, with the default empty.
  `AlonzoFormat` is a case of the `AuxiliaryData` enum, and an enum case has no body, so it
  cannot keep an old-arity constructor, `apply` or `copy`. This is a MiMa break; see
  [MiMa in the Dijkstra release](#mima-in-the-dijkstra-release).
- Decode key 5 from protocol version 12 and reject it below 12. Stop skipping unknown keys, fail
  on a repeated key and accept an indefinite-length map, as in the witness set. The decoder needs
  the protocol version, which it does not take today.
- The encoder writes key 5 and counts it in the map size.
- Add V4 to the getters that list the scripts of the auxiliary data, and to
  `MetadataValidator.isValidAuxiliaryPlutusScripts`, which checks each script is well formed for
  its language.
- A decoded transaction keeps its auxiliary data bytes through `KeepRaw`, so its auxiliary data
  hash does not change. A value that Scalus builds or rebuilds must write the V4 scripts, or the
  hash differs from the one the user meant.

### Transaction envelope and the `isValid` flag

- From protocol version 12, the `Transaction` decoder fails when the flag in the third position is
  `false`, as the ledger does. A flag of `true` and a transaction without the flag decode as
  today.
- From protocol version 12, the emulator rejects a submitted transaction whose `isValid` is
  `false`: the ledger would fail to decode it.
- The encoder does not change. It writes `[body, wits, isValid, aux]`, and Dijkstra accepts that
  form with `true`. When the era after Dijkstra forbids the flag, the encoder writes three
  elements. The fee does not change, because `toCborForFeeCalculation` already omits the flag.
- The block form, `[body, wits, aux, bool]`, needs its own decoding entry point, for a transaction
  taken from a Dijkstra block. Such a transaction encodes in the mempool form, never in the block
  form. Today `toCbor` replays the bytes of a decoded transaction, so the block entry point must
  not keep the block bytes as the transaction's bytes: it keeps the body, the witness set and the
  auxiliary data as `KeepRaw`, and the envelope is written again. A transaction taken from a
  block can then be submitted, or decoded again with `Transaction.fromCbor`.
- The Dijkstra block body (`Block.scala` reads the Conway one) is not needed to build or validate
  transactions and is out of scope here.

### Certificates and pool BLS keys

- The `Certificate` decoder takes the protocol version, which it does not take today.
- From version 12, tags 0 and 1 fail decoding. Scalus reads them as `RegCert(cred, None)` and
  `UnregCert(cred, None)`. The TxBuilder at version 12 writes the deposit forms, tags 7 and 8,
  and the emulator rejects a `RegCert` or `UnregCert` without a deposit. So every registration in
  a Dijkstra transaction has a deposit, which the V4 `TxCertRegAccount` and
  `TxCertUnRegAccount` need.
- `Certificate.PoolRegistration` gets an appended `blsKey: Option[BlsKey]` field, with the default
  `None`. Like `AlonzoFormat` it is an enum case, so this is a MiMa break; see
  [MiMa in the Dijkstra release](#mima-in-the-dijkstra-release). The key is decoded from version
  12 and rejected below. Absent and `nil` both decode as `None`, and the encoder writes nothing
  for `None`, as the ledger does (`withStakePoolParamsFlatEncoding`).
- Until the emulator implements `BlsKeyInvalidProofOfPossession` and `BlsKeyAlreadyRegistered`
  (plan step 15), it rejects a pool registration with a BLS key with an explicit "not supported
  by the emulator" failure.

### MiMa in the Dijkstra release

| Type | Change | MiMa |
|---|---|---|
| `TransactionBody` | fields appended; old constructor, `apply` and `copy` kept as deprecated overloads | no break |
| `TransactionWitnessSet` | `plutusV4Scripts` appended, the same way | no break |
| `Certificate.PoolRegistration` | `blsKey` appended | break |
| `AuxiliaryData.AlonzoFormat` | `plutusV4Scripts` appended | break |
| the decoders of `Certificate`, `AuxiliaryData`, `Timelock`, `RedeemerTag`, `Redeemers` and `Script` | take the protocol version | check each |

The two enum cases cannot avoid the break: an enum case has no body, so it cannot carry the
old-arity overloads. A new case beside each old one was rejected: every match in Scalus and in
user code would need two cases for one certificate or one auxiliary data format.

What the break affects:

- Compiled code that builds or copies `PoolRegistration` or `AlonzoFormat` fails with
  `NoSuchMethodError` until it is recompiled.
- Reading the fields and matching on the case keep working, because in Scala 3 `unapply` returns
  the case itself.
- At the source level, calls compile unchanged thanks to the default, but a pattern that binds
  every field needs the new binder.

The changelog lists both under Upgrading. The new defaults are the same exception to the
AGENTS.md interop rule as the defaults of `TransactionBody` ([Binary and source
compatibility](#binary-and-source-compatibility)).

For each decoder that gains the protocol version, run MiMa. If changing its given breaks MiMa,
keep the old given under its name, as a deprecated entry that reads at the Conway version.

### Native scripts and redeemer tags

- `Timelock.RequireGuard(credential: Credential)`, CBOR tag 6, accepted from protocol version 12.
  Its evaluation needs the transaction's guards.
- `RedeemerTag.Guarding`. The CBOR encoder writes the enum ordinal, so the new case must be the
  seventh (ordinal 6). The decoder rejects tag 6 below protocol version 12. Review the existing
  matches on `RedeemerTag` for exhaustiveness.

### Where the Plutus version still matters

- V1–V3 contexts in a Dijkstra transaction: `txInfoSignatories` from `keyHashGuards`, sorted (in
  a Conway transaction these are the required signers, so one accessor serves both eras), and the
  Dijkstra feature checks listed in
  [03-guard-scripts.md](03-guard-scripts.md#script-context-plutus-v4-only).
- V4 contexts: a new translation, described in [03-guard-scripts.md](03-guard-scripts.md).
  `txInfoGuards` lists `guards` in their order, not sorted. The V4 translation, and only it,
  fails with `PointerPresentInOutput` when an input, reference input or output has a stake
  pointer address. V4 has no pointer form of an address (`transTxOutV4` in `Dijkstra/TxInfo.hs`).

### TxBuilder

The model has no era flag, so the builder decides what to produce from the protocol parameters it
already has. When the protocol version is below 12, a step that adds a Dijkstra-only item (a script
guard, a required top-level guard, a direct deposit, an account balance interval) fails with a clear
error.

Key-hash guards are not Dijkstra-only. The required-signer steps add them to `guards` at every
protocol version, and they encode in the key-hash form ([Key 14](#key-14-guards)).

## Order of work

The ledger work is steps 1 to 3 of [plan.md](plan.md), step 13 for sub-transactions, step 14
for the removal of `requiredSigners`, and step 15 for the rules of keys 25–27 and of pool BLS
keys. Step 1, witness-set key 8 and auxiliary data key 5, comes first because it fixes the silent
loss of V4 scripts.

Golden CBOR for each step: cardano-ledger
`eras/dijkstra/impl/testlib/Test/Cardano/Ledger/Dijkstra/Binary/Golden.hs` and `Examples.hs`.

## Open questions

- Which release removes `requiredSigners` and the 20-parameter overloads, the one MiMa break on
  `TransactionBody`.
- Whether `Transaction` should carry an explicit era once Dijkstra-only content exists, or whether
  the protocol version in the decoder and the protocol parameters in the builder are enough.
