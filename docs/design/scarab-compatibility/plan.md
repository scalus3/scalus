# Scarab compatibility: plan

[Scarab](https://github.com/KD5UJC-XYZ/scarab) is a Cardano node written in Scala. Since
[scarab#1859](https://github.com/KD5UJC-XYZ/scarab/pull/1859) it can run unmodified Scalus as its
Plutus VM (`--plutus-vm scalus`). It also checks `scalus-cardano-ledger` against its own ledger
rules. GitHub user `ottobot-ai` compared Scalus, Scarab and the Haskell `plutus` and
`cardano-ledger` on Scalus 1.5.0 and on the snapshot `1.5.0+339-86b3bfa6`. They filed the
differences as issues on their fork:

- [ottobot-ai/scalus#1](https://github.com/ottobot-ai/scalus/issues/1): costing (non-BMP strings,
  `insertCoin`, extreme cost models);
- [#2](https://github.com/ottobot-ai/scalus/issues/2): Flat admission and `UplcParser` string
  escapes;
- [#3](https://github.com/ottobot-ai/scalus/issues/3): a cancellation hook and allocation in the
  CEK machine;
- [#4](https://github.com/ottobot-ai/scalus/issues/4): ledger CBOR decoders and
  `stakeDistribution`;
- [#5](https://github.com/ottobot-ai/scalus/issues/5): an RFC on splitting
  `scalus-cardano-ledger`.

Scarab's node uses only the Scalus VM. `scalus-cardano-ledger` stays in a test-only module, where
Scarab checks it against cardano-ledger
([Scarab ADR 0027](https://github.com/KD5UJC-XYZ/scarab/blob/main/docs/adr/0027-own-uplc-evaluator-as-a-correctness-backend.md),
amendment of 2026-12-14).

Before a node may forge with `--plutus-vm scalus`, a Maven Central release of Scalus has to pass
two kinds of check: Scarab's three-way gates, and its replays of Preview and preprod from genesis
([scarab#1879](https://github.com/KD5UJC-XYZ/scarab/issues/1879)). Only the VM steps (1 and 3)
count for that. The ledger steps make `scalus-cardano-ledger` agree with cardano-ledger, for
Scarab's cross-checks and for Scalus's own emulator.

The findings were checked by reading the code against these versions:

- Scalus master `7d420e89a` (2026-12-21);
- plutus 1.73.0.0 (`plutus-next`);
- cardano-ledger-conway 1.23.0.0.

None was reproduced by running it, so each step starts with a failing test.

## Tracking

- The umbrella issue [#565](https://github.com/scalus3/scalus/issues/565) has one checklist line
  for each step.
- Steps 1 to 6 are small defects, each with its own issue (#558 to #563). Each is one PR that
  closes its issue.
- Step 7 has an issue for its design choice,
  [#566](https://github.com/scalus3/scalus/issues/566). The items of step 9 get their own issues
  when they are discussed with ottobot-ai. Step 8 waits for their data.
- Steps 1 to 6 are independent. Steps 1 to 4 come first, because they change a verdict, a budget,
  or whether a valid transaction decodes. Of these, Scarab's gates need only steps 1 and 3.

## Findings

| Finding | From | On master | Step |
|---|---|---|---|
| Flat drops leftover constant type tags | #2 | Scalus accepts a script the node rejects | 1 |
| `MultiAsset` zero amounts, empty asset maps, duplicate keys | found while checking #4 | Scalus accepts a transaction the node rejects | 2 |
| Non-BMP strings counted by UTF-16 units in variants A–C | #1 | budget differs | 3 |
| Indefinite-length CBOR in `TransactionOutput` and other decoders | #4 | Scalus cannot decode a valid transaction | 4 |
| `State.stakeDistribution` never written | #4 | rules correct, `Emulator.ledgerState` stale | 5 |
| `UplcParser` string escapes | #2 | differs, off the ledger path | 6 |
| Output asset quantity ≥ 2^63; sums past `Long` | #4 | Scalus cannot decode or balance a valid transaction | 7 |
| `Coin` ≥ 2^63 in a pool pledge or a proposal; header `minor` ≥ 2^31 | #4 and found while checking it | Scalus cannot decode a valid transaction or block | 7 |
| `Coin` ≥ 2^63 elsewhere | #4 | fails at decode, Haskell fails in a rule | 7 |
| Extreme cost-model arithmetic (506 of 5,661 cases) | #1 | unknown, needs their cases | 8 |
| 410–780 KB allocated per evaluation | #3 | unknown, needs a profile | 8 |
| Cancellation hook `Stop[S]` | #3 | request | 9 |
| Separate pure-STS module, public epoch API, UTxO lookup | #5 | RFC | 9 |
| `insertCoin` budgets (31 cases) | #1 | not a defect | — |
| Program version component wider than an `Int` | #2 | fixed by #511, in their snapshot | — |
| Empty input set fails at decode | #4 | fixed by `04bf138a9`, unreleased | — |
| Failure names differ from Haskell | #4 | not a defect | — |

## Not defects

- **`insertCoin` budgets.** The costing function and the argument sizes match. The 31 budgets
  differ only in the parameters:
  - Their harness gave Scalus the mainnet cost model (`blockfrost-params-epoch-645.json`: cpu
    356924 + 18413·u, memory 45 + 21·u).
  - The 1.71 and 1.72 corpora expect the reference cost model of that plutus (390841 + 30257·u,
    47 + 27·u).
  - `PlutusConformanceNextJvmTest` runs the 1.73 corpus with its reference cost models, and passes.
  - A harness has to build the `PlutusVM` from the corpus's cost model.
- **Program version.** #419 was fixed by #511, and #425 by the version check at setup. A
  component too wide for an `Int` becomes `Int.MaxValue`, so it can never wrap to a known version.
  The check at setup then rejects it, as `mkTermToEvaluate` does. Their snapshot already has this.
  The finding was about 1.5.0.
- **Empty input set.** Since `04bf138a9` (2026-12-16) the body decoder reads key 0 as a set that
  may be empty, so `EmptyInputsValidator` reports `InputSetEmptyUTxO`. The CDDL has
  `0 : set<transaction_input>`, not `nonempty_set`. Not released yet.
- **Failure names.** Scalus emits the constructor names of cardano-ledger-conway 1.23
  (`ledgerNames` in `ledger/Entities.scala`): `MissingVKeyWitnessesUTXOW`, `WrongNetwork`,
  `ZeroTreasuryWithdrawals`, `VotersDoNotExist` and `UnelectedCommitteeVoters`.
  - `MissingVerificationKeyWitnessesUTXOW`, `WrongNetworkInTxOutput` and
    `TreasuryWithdrawalsAllZeros` are not Haskell names.
  - On `00171` both voter checks fail, and the two sides list them in a different order. Haskell
    applies a transaction through MEMPOOL, which seems to reverse the failures of LEDGER. This
    comes from reading the source, not from a run.

## Relation to plutus4

The [plutus4 plan](../plutus4/plan.md) prepares protocol version 12 (Dijkstra, Plutus V4). This
plan aligns Scalus with the node on what is already on the chain. The two plans share code and
one release.

- **Scarab's gates and plutus4 0b, 0c.** Scarab's eligibility includes plutus 1.73 at protocol
  version 12 for Leios, which is plutus4 0b and 0c. The snapshot that ottobot-ai tested already had
  them:
  - their 273 of 273 Leios chain scripts;
  - the `writeBits` bound;
  - the program version checks (#419, #425).

  Scarab's gates need a release with 0b, 0c and steps 1 and 3 of this plan.
- **VM.**
  - Step 3 is the history side of the variant table of 0c: variants A to C here, F and G there.
  - Step 1 sits beside 0c's checks of a deserialised script (`PlutusScript.isWellFormed`).
  - `insertCoin` is not a defect for the reason 0c records. The Value cost changes of plutus 1.71
    to 1.73 are numbers only, and Scalus takes the numbers from the chain.
- **Ledger decoders.**
  - [01, Today](../plutus4/01-ledger-model.md#today-one-model-conway-shape) lists the pattern:
    - maps of definite length only;
    - duplicates handled differently from type to type;
    - borer's own `Map` decoder keeps the last value;
    - "choose the decoder by the CDDL".
  - plutus4 steps 1 to 3 fixed this in the body, the witness set, the auxiliary data, the
    certificates and the redeemers. ottobot-ai's empty-inputs finding was fixed by step 3
    (`04bf138a9`).
  - Steps 2 and 4 here finish that audit for the types plutus4 did not touch. They use its helpers:
    `LedgerMap`, decoders that take the protocol version, and version gates.
  - Step 2 also has a rule of version 12: an empty outer map fails (`decodeDijkstra`).
- **The breaking release.**
  - plutus4 step 14 removes `requiredSigners` in a release that may break MiMa. Which release that
    is remains an open question there.
  - The Dijkstra release records breaks in `PoolRegistration` and `AlonzoFormat`.
  - Step 7 goes into the same release, with one Upgrading section. `PoolRegistration` changes in
    both plans: `blsKey`, and `pledge` and `cost`.
- **Amounts.**
  - V4 will have its own standard library. Its `Value` is `BuiltinValue` itself, or a one-field
    wrapper with the same representation, whose quantities are Int128. Section 3 of
    `03-guard-scripts.md` still says to reuse the V1–V3 `Value`.
  - The amount type of step 7 should be one that the ledger and that library can share. Its CEK
    side is measured with the V4 library, not through today's V3 `ScriptContext`.
- **Ledger state.** plutus4 step 15 needs a note on how the emulator keeps account balances
  (direct deposits, balance intervals). Step 5 asks whether the instant stake changes with each
  transaction. That is the same bookkeeping, so decide step 5 in that note.
- **Shared vectors.** The RFC (#5) offers three-way vectors for guards, the V4 script context and
  the rules of version 12. They can serve as evidence for plutus4 steps 4, 9, 10 and 15.

## Steps

### 1. Flat: leftover constant type tags

- **Issue:** [#558](https://github.com/scalus3/scalus/issues/558).
- **Scope:**
  - The constant decoder in `Constant.scala` reads the list of type tags. It then keeps only the
    type: `val (tpe, _) = decodeUni(tags)`. Tags left over are dropped.
  - Haskell fails when any tag is left over: `decodeKindedUni` in `Universe/Core.hs` matches
    `(x, [])`, and the Flat instance turns the failure into "Failed to decode a universe".
  - Throw `FlatDecodingError` when tags remain. Check that the JIT and every other reader of Flat
    constants go through the same code.
- **Example:** `01 00 00 48 40 01` is `(program 1.0.0 (con integer 0))` with the tags `[0, 0]`.
  The canonical form is `01 00 00 48 00 01`. `[7, 5, 0, 0]` likewise reads as `list(integer)`
  with one tag left over.
- **Impact:** phase 1. The node rejects a witness or reference script with such bytes
  (`MalformedScriptWitnesses`, `MalformedReferenceScripts`). `ScriptsWellFormedValidator`
  accepts it, and the evaluator runs it.
- **Depends on:** nothing.
- **Done when:**
  - the example fails to decode, and the canonical form decodes;
  - a ledger test rejects a transaction that carries the example as a witness script.

### 2. Ledger: `MultiAsset` from protocol version 9

- **Issue:** [#559](https://github.com/scalus3/scalus/issues/559).
- **Scope:**
  - The `MultiAsset` decoder in `Types.scala` reads the maps with `Decoder.forTreeMap`, then calls
    `MultiAsset.apply`. That drops zero amounts and empty policy maps, and a repeated key keeps its
    last value.
  - From protocol version 9, Haskell fails on each of these (`decodeMultiAsset` in
    `Mary/Value.hs`). The messages are "MultiAsset cannot contain zeros" and "Empty Assets are not
    allowed". `decodeMap` fails on a duplicate key (`Binary/Decoding/Decoder.hs`).
  - Haskell also fails a `MultiAsset` too big to compact (`isMultiAssetSmallEnough`). From
    protocol version 12 the outer map must not be empty either.
  - Output values and `mint` both use this decoder. Below protocol version 9, keep today's pruning.
  - Check that the other map decoders of the ledger types fail on duplicate keys from protocol
    version 9.
- **Impact:** phase 1. Scalus accepts a transaction with a zero quantity in an output or in
  `mint`, which the node rejects.
- **Not in scope:** Scalus decodes a negative output quantity, then rejects it in
  `OutputsHaveNotEnoughCoinsValidator`. Haskell rejects it at decode. The verdict is the same.
  Step 7 may change it with the type.
- **Depends on:** nothing. It continues the decoder work of plutus4 (see
  [Relation to plutus4](#relation-to-plutus4)).
- **Done when:**
  - at protocol version 9 and later, an output value or a `mint` with a zero amount, an empty
    policy map or a repeated key fails to decode;
  - below version 9 these decode as today.

### 3. Costing: strings by code points in variants A–C

- **Issue:** [#560](https://github.com/scalus3/scalus/issues/560).
- **Scope:**
  - `MemoryUsage.memoryUsageString` is `s.length`, which counts UTF-16 units.
  - Haskell's `ExMemoryUsage T.Text` is `T.length` (`ExMemoryUsage.hs`), which counts code
    points.
  - Variants D to G cost the string builtins by UTF-8 bytes / 4 (`StringByByteLengthCostingFun`).
    That matches Haskell already.
  - Use `s.codePointCount(0, s.length)`. Check that the JIT sizes strings the same way, and that
    Scala.js and Native implement `codePointCount`.
- **Impact:** phase 2 budget.
  - A to C apply to V1, V2 and V3 below protocol version 11 (`MachineParameters.hs`,
    `V1/EvaluationContext.hs`).
  - So a replay of chain history meets this in any script that passes a builtin a string with a
    character above U+FFFF.
- **Example:** `appendString` of two copies of `"😀😀😀😀"`. Scalus sizes each argument as 8,
  Haskell as 4. With mainnet parameters it costs 8 × (59957 cpu, 1 memory) more.
- **Depends on:** nothing.
- **Done when:** the example has the Haskell budget in variants A, B and C, and D and E are
  unchanged.

### 4. Ledger: indefinite-length CBOR

- **Issue:** [#561](https://github.com/scalus3/scalus/issues/561).
- **Scope:**
  - `TransactionOutput.read` checks `hasArrayHeader` and `hasMapHeader`. These see definite-length
    headers only, so an output encoded with `0x9f` or `0xbf` fails with "Expected Array or Map for
    TransactionOutput".
  - Haskell accepts both forms (`Babbage/TxOut.hs`; `decodeMap` from protocol version 2).
  - Other decoders read definite-length headers only with `readArrayHeader` or `readMapHeader`:
    `Value`, `DatumOption`, `GovAction`, `DRep`, `Relay`, `VotingThresholds`,
    `NonNegativeInterval`, `UnitInterval`, `ProtocolParamUpdate`, `AuxiliaryData`, `Certificate`
    and `Block`.
  - `LedgerMap.readFields`, `Timelock`, `Transaction` and `TransactionBody` accept both forms.
    Move the others onto the same readers.
  - On the way:
    - the Babbage output map skips unknown keys, where Haskell fails;
    - `GovAction`, `DRep` and `Relay` ignore the length they read.
- **Impact:** Scalus cannot decode a valid transaction or UTxO entry. This blocked 118 of the 368
  Amaru fixtures that ottobot-ai ran.
- **Depends on:** nothing.
- **Done when:** each of these types decodes its indefinite-length form, and the ledger test
  generators produce such forms.

### 5. `stakeDistribution` in the ledger state

- **Issue:** [#562](https://github.com/scalus3/scalus/issues/562).
- **Scope:**
  - Nothing writes `rules.State.stakeDistribution`. The rules recompute the stake with
    `EpochTransition.instantStake(utxos)`: in SNAP, in ratification, and in
    `Emulator.stakeDistribution`. So verdicts are right.
  - The one reader is `LedgerSnapshot`. It copies the stale field into `Emulator.ledgerState`.
  - Haskell updates the instant stake with each transaction (`updateUTxOAndInstantStake` in
    `Shelley/Rules/Utxo.hs`).
- **Decide:** either keep the field up to date with each transaction, from the consumed and
  produced outputs, or fill it in the snapshot from `instantStake`. Removing the field breaks
  MiMa. Decide it in the note on account balances of plutus4 step 15.
- **Depends on:** nothing.
- **Done when:** after ottobot-ai's `test_1`, the field holds Haskell's instant stake.

### 6. `UplcParser` string escapes

- **Issue:** [#563](https://github.com/scalus3/scalus/issues/563).
- **Scope:** `escape` and `codePoint` in `UplcParser.scala` against megaparsec's `charLiteral`,
  which `PlutusCore/Parser/Builtin.hs` uses:

  | Input | Haskell | Scalus |
  |---|---|---|
  | `\u{1F600}`, `\uXXXX` | parse error | accepted |
  | `\55296`, `\xD800` (a surrogate) | U+FFFD (`T.pack`) | a lone surrogate |
  | `\55357\56832` | two U+FFFD | one U+1F600 |
  | `\o0101` | `A` (all octal digits) | `\b` then `1` (at most 3 digits) |
  | `\0000000000065` | `\NUL` then digits (a 10-char window) | `A` |

- **Impact:** none on the ledger. Scripts arrive as Flat, and the Flat string decoder rejects
  invalid UTF-8. It affects textual conformance tests and the CLI. A lone surrogate also changes
  `encodeUtf8`: Scalus gives `#3f`, Haskell `#efbfbd`.
- **Decide:** whether to drop `\u`. Removing it breaks hand-written `\u` literals; the printer
  never writes them.
- **Depends on:** nothing.
- **Done when:** the cases above parse as in Haskell.

### 7. Amounts wider than `Long` (breaking)

- **Issue:** [#566](https://github.com/scalus3/scalus/issues/566), where the representation is
  chosen.
- **Haskell** (cardano-ledger-conway 1.23):

  | Value | On the wire | In memory |
  |---|---|---|
  | `Coin` | `Word64` (`decodeWord64`, `Coin.hs`) | `Integer`; `Word64` in compact form |
  | output asset quantity | `Word64`, not zero from version 9 (`Mary/Value.hs`) | `Integer` |
  | `mint` quantity | `Int64` (`decodeIntegerBounded64`) | `Integer` |
  | `ProtVer.pvMinor` | `Word32` (`BaseTypes.hs`; CDDL `uint .size 4`) | `Word32` |

  Arithmetic is on `Integer`, so no sum overflows.
- **Scalus:**
  - `Coin(value: Long)` and asset quantities (`SortedMap[AssetName, Long]`) are both read with
    `readLong`, which fails from 2^63.
  - Their arithmetic uses `Math.addExact` and throws on overflow.
  - `ProtocolParams` holds the deposits and `minPoolCost` as `Long`.
  - `ProtocolVersion` is `(major: Int, minor: Int)`.
- **Valid data that Scalus cannot handle:**
  1. An output quantity from 2^63 to 2^64 − 1. One mint is at most 2^63 − 1, but the outputs of
     two mints can be merged into one.
  2. Sums past `Long`, even with today's decoding. Spending two UTxOs that each hold 2^63 − 1 of
     one token throws in the conservation check. Haskell's `Integer` does not overflow.
  3. A pool pledge of 2^63 or more. The POOL rule bounds the cost from below
     (`StakePoolCostTooLowPOOL`) and never bounds the pledge.
  4. Proposals:
     - A treasury withdrawal is checked for registered accounts, the network, the guardrails
       policy hash and a positive sum, but never against the treasury.
     - A parameter change is checked only for the values that must not be zero
       (`ppuWellFormed`).
     - A guardrails script may reject such values; a network without one accepts them.
       ottobot-ai's Dugite `test_5223` to `test_5225` are such proposals.
     - If a parameter change with such a value were enacted, `ProtocolParams` could not hold it.
  5. A block header whose protocol minor version is 2^31 or more. The header check bounds only the
     major version.
- **The same verdict, a different failure:**
  - A fee, output lovelace, a paid deposit, a withdrawal, a donation, the total collateral or the
    treasury value of 2^63 or more exceeds the supply (about 4.5 × 10^16). The node rejects such a
    transaction in a rule, and Scalus at decode.
  - A hard-fork proposal with such a minor version fails `ProposalCantFollow`.
- **Not affected:**
  - on-chain code, because the on-chain `Value` holds `BigInt`;
  - the script context, which translates to `BigInt`;
  - Scarab's node, which uses only the VM.
- **Unknown:** whether cases 1 to 5 exist on mainnet, preview or preprod. A db-sync query would
  tell: `ma_tx_out.quantity`, `pool_update.pledge`, `treasury_withdrawal.amount`,
  `param_proposal`.
- **Options:**
  - **A. `BigInt` inside, as in Haskell.** `Coin(value: BigInt)` and `BigInt` quantities, with
    the codecs checking the `Word64` and `Int64` ranges.
    - Arithmetic is exact everywhere, and it matches the on-chain `Value`.
    - The cost is one object per amount. The standard `BigInt` keeps a value that fits in a `long`
      field, and creates a `BigInteger` only beyond it (`_long` in scala-library 2.13.16).
    - The break hits every reader of `coin.value`. `Long` overloads (`Coin(2_000_000L)`,
      `Value.lovelace(Long)`, `Value.asset(…, Long)`) and an exact `toLong` keep most user code
      compiling.
  - **B. `Long` read as unsigned.** The signatures stay, so MiMa may pass.
    - Every comparison, print and check must know that the value is unsigned.
    - `MultiAsset` holds signed `mint` and unsigned outputs in one type, so `negativeAssets` would
      flag a valid output above 2^63.
    - Mistakes give wrong answers, not compile errors.
  - **C. Wide types only where needed.** Quantities become wide; `Coin` stays `Long` except in
    pledge, cost, proposals and parameters. That makes two kinds of `Coin`, and it still breaks
    `PoolRegistration` and `ProtocolParams`.
  - **D. `scalus.cardano.ledger.Word64` as the stored type.** `Word64` already exists, for
    metadata labels, `constr` tags and pointers. Its encoder writes a value from 2^63 as an
    8-byte unsigned integer, as `decodeWord64` expects. `Coin` and output quantities would be
    `Word64`, `mint` would stay `Long`, and arithmetic would happen in a wider type, as in
    Haskell's split between compact form and `Integer`.
    - The types state the CDDL ranges and the sign.
    - `Value` and `Coin` are signed arithmetic types today (differences, balancing,
      `negativeAssets`). With `Word64` amounts they need a second, signed type for that
      arithmetic, which reaches the TxBuilder.
    - `Word64` is the `constr` tag type in the CEK's hot path. So under D it may only gain
      things: checked versions of `+`, `-` and `*` for amounts, beside the wrapping ones that the
      CEK keeps. Its operators and representation stay as they are.
    - It can only be the ledger's type: a `BuiltinValue` quantity is Int128.
  - **E. A hybrid number inside `Coin`, and a `Quantity` type.** `Coin` keeps a `long` field,
    and adds a `BigInteger` field that is `null` while the value fits in a `long`.
    - Arithmetic is `Math.addExact` and one branch. It stays one object per `Coin`, as today.
    - Values may be negative and unbounded, so differences, balancing and Plutus amounts fit.
    - `Coin(1000L)` and `coin.value` (a `Long` that throws past the range) keep compiling. The
      change from a case class to a plain class still breaks MiMa.
- **Performance:**
  - A, C and E leave the CEK alone: the interpreter, the builtins, the costing and the JIT do not
    use `Coin`, `MultiAsset` or the ledger `Value`. The Value builtins work on `BuiltinValue`,
    whose quantities are `BigInt`.
  - A doubles the allocation of off-chain `Coin` arithmetic: a `BigInt` and a `Coin` per result.
    E avoids that. Asset quantities cost about the same under A as today, because map values are
    boxed either way.
  - Measure only off-chain code (the TxBuilder's balancing, `Value` sums, the emulator) to choose
    between A and E.
  - Measuring `BuiltinValue` through today's V3 `ScriptContext` would not show how it will
    perform. V4 will have its own standard library. Its `Value` is `BuiltinValue` itself, or a
    one-field wrapper with the same representation. Measure the CEK side with that library.
- **The size of a `Coin`:**
  - A single ledger `Coin` is at most 2^64 − 1, on the wire and in compact form.
  - Sums pass that, and differences go negative, as Haskell's `Integer` does in memory.
  - Wrapping arithmetic would be unsound: outputs that sum to 2^64 + x would wrap to x.
  - A `BuiltinValue` quantity, lovelace included, is Int128. So a type shared by the ledger and
    `BuiltinValue` must be A or E.
- **Found on the way:** the `Word64` decoder reads a negative CBOR integer as a large unsigned
  value, which `decodeWord64` rejects. `Metadata` keys are `Word64`, so a transaction with a
  negative metadata label decodes in Scalus, and the node rejects it. This needs a fix whatever
  the option.
- **Proposed:**
  - **7a, now, with no type change:** compute conservation and balancing in `BigInt` internally.
    This fixes case 2.
  - **7b: one wide amount type in memory, E, or A if measurements show no difference.**
    - The codecs check the ledger's ranges through `Word64`.
    - `ProtocolVersion.minor` becomes a `Long`.
    - It goes in the MiMa-breaking release of plutus4 step 14 (see
      [Relation to plutus4](#relation-to-plutus4)).
  - D remains an option for storage only.
- **Decide,** in #566: the option and the release.
- **Depends on:** 7a on nothing; 7b on a release that may break MiMa.
- **Done when:**
  - These decode, round-trip and get the node's verdict, each with an amount of 2^64 − 1:
    - a UTxO with that output quantity;
    - a pool registration with that pledge;
    - a treasury withdrawal proposal with that amount.
  - A transaction that spends two UTxOs of 2^63 − 1 each balances.

### 8. Waiting on data

- **Extreme cost models (#1):** 506 of 5,661 synthetic cases differ (391 `success -> budget`,
  115 `evaluation -> budget`). Scalus saturates its cost arithmetic already (`satPlus`, `satMul`,
  `CostingInteger.fromBigInt`). Ask for the cases, then find the formula or the rounding that
  differs. Scarab's ADR 0027 calls them non-blocking: parameters such as all-`Int64.MinValue`,
  which no public network uses.
- **Allocation per evaluation (#3):**
  - ottobot-ai measured 410–780 KB per run of a small program. They found five tiny-budget
    programs in the NDC `uplc-turbo` corpus that miss its memory limit.
  - Ask how they build the `PlutusVM`. A new one per program builds every builtin runtime again.
  - Then profile `CekMachine` construction and setup.
- **Done when:** each case is either a defect with a step of its own, or explained here.

### 9. Requests

Each item gets its own issue on `scalus3/scalus` for the discussion.

- **Cancellation (#3):**
  - A node cancels a script that runs past a wall-clock limit. Today a `BudgetSpender` that throws
    is the only hook.
  - The proposal: a `Stop[S]` that the CEK loop polls every 1024 steps, and a non-throwing
    `PlutusVM.evaluateScriptUntil`.
  - The other way: ship a ready deadline `BudgetSpender` in Scalus, with no change to the machine.
- **Large multiplication (#3):**
  - One mainnet program spends 333 ms and 1.6 GB in JDK `BigInteger.multiply` on products of
    about 3.6M bits. That is half of the corpus's time, and the JDK has no FFT multiply.
  - This is not a consensus issue. Variant A (V1 and V2 below protocol version 9) costs
    `multiplyInteger` by added sizes, so such programs are cheap in budget there.
  - It is a question of the worst-case wall time per transaction.
- **Modular ledger (#5):**
  - `scalus-cardano-ledger` has compile-scope dependencies on cardano-client-lib, sttp client4 and
    scribe.
  - `EpochTransition` is public, but it lives in `epoch.internal`, which MiMa does not check.
  - `rules.State` holds the whole UTxO set as a `Map`.
  - `rules.Context` has a `var fee` that nothing reads.
  - The RFC asks for:
    - a dependency-light module with the types, codecs and rules;
    - a stable `NEWEPOCH` entry point;
    - a UTxO lookup interface;
    - shared Dijkstra vectors.
  - This is a roadmap question.
