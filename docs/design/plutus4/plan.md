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

Sub-transactions (step 13) come after both. The removal of `requiredSigners` (step 14) and the
rules for direct deposits, balance intervals and pool BLS keys (step 15) are separate later
steps.

```
0, 0b, 0c  (independent; 0b and 0c before 9)

M1         1 ──► 2 ──► 3 ──────► 4 ──────► 5
                       │         │         │
                       ▼         ▼         ▼
M2   6 ──► 7 ──► 8 ──► 9 ──────► 10 ─────► 11 ──► 13  (sub-transactions)
                 │
                 └───► 12  (blueprint)

14  (after 3, in a release that may break MiMa)
15  (after 4: direct deposits, balance intervals, BLS keys)
```

## Independent steps

### 0. V4 text envelope type

- **Scope:** `programToPlutusFileContent` (`utils/Utils.scala`) writes V4 scripts as
  `"PlutusScriptV3"`. Use the V4 envelope type name from cardano-api, and accept it when reading.
- **Depends on:** nothing.
- **Done when:** a V4 script round-trips through a text envelope with the V4 type name.

### 0b. Plutus Core 1.2.0

Plutus added Plutus Core 1.2.0 in `82db897376` (2026-09-29, released in 1.71.0.0; the cardano-node
11.2 pre-releases use it). From protocol version 12 it is available in V1 to V4, and casing on a
`Data.Constr` needs both protocol version 12 and a 1.2.0 program (`defaultCaserBuiltinFor` in
`PlutusLedgerApi/Common/Eval.hs`). Scalus checks only the protocol version, so at version 12 it
runs a 1.1.0 program that cases on Data, which the node rejects. It also declares 1.1.0 on the
programs whose lowering emits a case on Data, and reads only 1.0.0 and 1.1.0.

- **Scope:**
  - 1.2.0 as a known version: the flat codec, the UPLC parser and `readPlutusFileContent`;
  - the flat decoder keeps a version component too large for an `Int` instead of wrapping it
    ([#419](https://github.com/scalus3/scalus/issues/419)): it reads `.toInt` of each `Natural`, so
    `1.2^32.0` becomes `1.0.0`, and a program with `constr` behind it fails at deserialisation,
    where Plutus accepts it. The issue links a fix with tests;
  - the Plutus Core versions available for each language and protocol version
    (`plcVersionsIntroducedIn` in `PlutusLedgerApi/Common/Versions.hs`), checked before evaluation,
    as in `mkTermToEvaluate`, a phase 2 failure
    ([#425](https://github.com/scalus3/scalus/issues/425)). Scalus does not check them today, so it
    also runs a 1.1.0 V1 script below protocol version 11;
  - case on Data gated on the protocol version and the program version, in `PlutusVM`
    (`caseOnDataEnabled`) and the JIT;
  - the compiler declares 1.2.0 for programs compiled for protocol version 12, as the Plutus
    compiler (Plinth) does by default: `Program.versionFor`, `Program.plutusV1/V2/V3(term, pv)`,
    `CompiledPlutus`, and the V4 programs of step 8;
  - tests: the conformance corpus is pinned to plutus 1.70.0.0, the version of the production node,
    and its case-on-Data cases (`term/constant-case/data/`) declare 1.1.0 and expect success. Plutus
    1.71 changed them to 1.2.0. Run the 1.2.0 cases from 1.71 or later, and mark the pinned ones as
    superseded; the pin itself follows the production node.
- **Decided:** the program-level evaluation (`evaluateScript` and the ledger) uses the version of
  the program. The term-level APIs, such as `PlutusVM.evaluateDeBruijnedTerm`, have overloads
  that take a version, and without one assume the latest, as the standalone Plutus tools do. The
  JIT takes the version when it compiles. A program compiled for protocol version 12 declares
  1.2.0 whatever it holds, as Plinth does: a `case` does not show whether it is on `Data`.
- **Depends on:** nothing. It changes what the evaluator accepts at protocol version 12, so do it
  before V4 scripts are evaluated (step 9).
- **Done when:**
  - at protocol version 12, a 1.2.0 program cases on Data, and a 1.1.0 program that does fails, in
    the CEK machine and the JIT;
  - a 1.2.0 program fails below protocol version 12, as do a 1.1.0 V1 or V2 program below 11 and a
    program with an unknown version, such as `1.2^32.0`, which deserialises;
  - a program that Scalus compiles for protocol version 12 declares 1.2.0, and round-trips through
    flat and a text envelope.

### 0c. Plutus evaluator at protocol version 12

Besides 0b, plutus 1.71 to 1.73 change evaluation at protocol version 12 in ways Scalus does not
follow yet.

- **Scope:**
  - the scope check before evaluation looks inside `constr` and `case` from protocol version 12
    ([plutus #7968](https://github.com/IntersectMBO/plutus/pull/7968), 1.72). Done:
    `DeBruijn.checkScope(term, protocolVersion)`, which the ledger evaluator calls; before
    protocol version 12 it still skips them, after [plutus
    #7965](https://github.com/IntersectMBO/plutus/issues/7965). The conformance cases of #7968
    (`term/free-vars`) are about decoding, not this check: they come with the 1.73 corpus;
  - builtin semantics variants F (V1, V2) and G (V3, V4) from protocol version 12 (plutus
    `cd50b6dff1`, 1.71), where Scalus used D and E. Done, as in plutus 1.73: F and G are D and E
    without the integer bounds (`ensurableInteger`, D and E only). They keep the bytestring bounds
    and the other forms that D and E introduced (`ensurableByteString`, D to G), and they cost as
    D and E. The JIT runs G at protocol version 12. Plutus master after 1.73 (`b0393e61e0`,
    [plutus #8059](https://github.com/IntersectMBO/plutus/pull/8059)) does not drop the bytestring
    bounds: it removes the `ensurableByteString` switch, so every variant, A to G, bounds
    bytestring arguments and takes those forms. It is unreleased and has no changelog entry;
    Scalus follows 1.73 until a release does. Found on the way: from D on, `writeBits` fails on an
    input of more than 4096 bytes, which Scalus did not check at protocol version 11; fixed on its
    own first;
  - the index type of `constrData` in each variant: an `Integer` in A to C, a `Word64` in D to G (in
    1.73; plutus master after 1.73 uses `Word64` in every variant, with no changelog yet).
    [#421](https://github.com/scalus3/scalus/issues/421) fixed A to E; F and G came with the
    variants;
  - batch 7 builtins, available in V1 to V4 from protocol version 12: `multiIndexArray`, `policies`,
    `assetCount`, `keepPolicies` and `dropPolicies` (CIP-168), with their cost model parameters. The
    plutus source still calls batch 7 "not yet approved for release". Done, at protocol version 12
    as plutus 1.73 has it: flat tags 101 to 105, 19 cost model parameters after `scaleValue`, the
    `BuiltinCostModel` fields a recorded MiMa break. If the hard fork leaves batch 7 out, move it
    in `Builtins.builtinsIntroducedIn`;
  - the cost models of the Value builtins that 1.71 to 1.73 changed (`insertCoin`, `unionValue`,
    `scaleValue`, `unValueData`): find which protocol versions they apply to. Checked: 1.73
    recalibrated their numbers only; the costing functions are those of 1.70, which
    `BuiltinCostModel.fromPlutusParams` builds. Scalus takes the numbers from the cost models the
    chain enacts, so those of protocol version 12 come with its parameter update, and the 1.73
    corpus passes with them;
  - the bounds on the size of a constant's type (32) and on the fields of a `constr` (1024), which
    plutus checks at deserialisation from protocol version 11 in 1.70, and at every protocol
    version since 1.72 (#7973). Done: `PlutusScript.isWellFormed` checks them at every protocol
    version.
- **Depends on:** nothing; it shares the newer test corpus with 0b. Do it before V4 scripts are
  evaluated (step 9).
- **Done when:** the conformance cases for these items, from plutus 1.73 or the version the Dijkstra
  node uses, pass at protocol version 12, and the pinned corpus still passes at protocol version 11.
  The corpus of plutus 1.73 is in: the `plutus-next` flake input, which
  `PlutusConformanceNextJvmTest` runs at protocol version 12 with its reference cost models. Every
  case passes, those of batch 7 included, and `JitConformanceNextTest` runs the batch 7 cases on
  the JIT. Done: every item of the scope is in.

## Milestone 1: key-hash and native-script guards

### 1. Witness set key 8

- **Scope:**
  - a `plutusV4Scripts` field in `TransactionWitnessSet`, appended, with the old-arity
    overloads and `fromProduct`;
  - key 8 decoded from protocol version 12 and rejected below it;
  - unknown witness-set keys fail instead of being skipped; a repeated key fails; an
    indefinite-length map decodes;
  - from version 9, an empty Plutus-script map and an empty redeemers map fail;
  - from version 12, duplicates fail in the fields that are lenient today: vkey and bootstrap
    witnesses, native scripts, Plutus data and redeemers;
  - V4 in every place that lists the script versions: the `apply(scripts, …)` factory, the
    encoder, `isEmpty`, `AllWitnessesScripts`, both `Pretty` instances, the TxBuilder's script
    attachment, `BlockfrostProvider.buildPlutusScript` and the JS emulator's debug scripts;
  - one accessor for all scripts by hash, used by the lookup;
  - auxiliary data key 5: a `plutusV4Scripts` field appended to `AlonzoFormat`, a recorded MiMa
    break; a decoder that takes the protocol version, accepts key 5 from 12, fails on unknown
    and repeated keys and accepts an indefinite-length map; key 5 in the encoder; V4 in the
    auxiliary data getters and in `MetadataValidator`.
- **Design:** [01, Witness set and redeemers](01-ledger-model.md#witness-set-and-redeemers) and
  [Auxiliary data](01-ledger-model.md#auxiliary-data).
- **Depends on:** nothing.
- **Done when:**
  - A V4-only witness set passes a full round trip. It is built with the factory, encoded,
    decoded at version 12 and encoded again with the same bytes. Its script is found by hash
    through `AllWitnessesScripts`.
  - Key 8 fails at version 11.
  - An unknown key fails.
  - Of the upstream duplicate fixtures in `Binary/Golden.hs`, `goldenDuplicateVKeyWitsDisallowed`,
    `goldenBootstrapDuplicateWitsDisallowed`, `goldenDuplicateNativeScriptsDisallowed`,
    `goldenDuplicatePlutusDataDisallowed` and `goldenDuplicateRedeemersDisallowed` fail at
    version 12, and the same witness sets decode at version 11.
    `goldenDuplicatePlutusScriptsDisallowed` fails at both versions for V1–V3; its V4 case fails
    at 12, and at 11 key 8 itself fails.
  - A witness set with a repeated key fails, and one encoded as an indefinite-length map decodes.
    An empty Plutus-script map and an empty redeemers map fail at version 9.
  - Auxiliary data with a V4 script round-trips at version 12 with the same bytes, key 5 fails
    at version 11, and a malformed V4 script in it fails `MetadataValidator`.
  - Blockfrost's `plutusV4` script type builds a `Script.PlutusV4`, and the JS emulator keeps a
    V4 debug script as `Script.PlutusV4`.
  - MiMa reports no problem for `TransactionWitnessSet`. Its only problems for `AuxiliaryData`
    are those of `AlonzoFormat`, which are filtered and listed under Upgrading in the changelog
    ([01, MiMa in the Dijkstra release](01-ledger-model.md#mima-in-the-dijkstra-release)).
- **Done.** Upstream had not changed `TxWits.hs`, `TxAuxData.hs` or `Binary/Golden.hs` since the
  baseline. What differs from the design:
  - `LedgerMap.readFields` reads both keyed maps, and step 3 can read the body with it.
  - An empty redeemers map already failed, through the check of `Redeemers.Map`. `Redeemers.Array`
    fails from protocol version 12 too, in this step rather than step 2.
  - Repeated key and bootstrap witnesses are found by their ordering, as the ledger finds them by
    `Ord`: two bootstrap witnesses of one key repeat, whatever they sign.
  - Every Plutus key fails below the protocol version of its language, not only the V4 keys: in
    the auxiliary data as the ledger's `guardPlutus` makes it, in the witness set as
    `mkPlutusScript` does. A repeated metadata label fails from protocol version 9, as
    `decodeMap` makes it.
  - The JavaScript API and the bloxbean evaluator decode a transaction at the protocol version
    they are given, not at 9, so a transaction with V4 scripts reaches them at 12.
  - The accessors are `scriptsByHash` and `plutusScriptsByHash`. `AllWitnessesScripts` uses them;
    the two `Pretty` instances still list the scripts by version, to keep their order.
  - The old given of `AuxiliaryData` stays as the deprecated `given_Decoder_AuxiliaryData`, which
    reads at protocol version 9. `StepError.UnsupportedPlutusVersion` is no longer emitted and
    stays for binary compatibility.

### 2. Redeemer tag, native script, envelope and certificates

- **Scope:**
  - `Timelock.RequireGuard(credential)` (tag 6) and `RedeemerTag.Guarding` (ordinal 6), both
    rejected below protocol version 12; reject `Redeemers.Array` from version 12.
    `RedeemerTag.Guarding` is not used until milestone 2, but it belongs with the other CBOR
    changes. The `Timelock`, `RedeemerTag`, `Redeemers` and `Script` decoders take the protocol
    version for these gates; they do not today;
  - the transaction envelope: from version 12, `false` in the flag position fails decoding; an
    entry point for the block form `[body, wits, aux, bool]`, whose transactions encode in the
    mempool form;
  - certificates: a `Certificate` decoder that takes the protocol version; tags 0 and 1 fail
    from version 12; the TxBuilder writes the deposit forms from version 12; a `blsKey` field
    appended to `PoolRegistration`, a recorded MiMa break, decoded from version 12.
- **Design:** [01, Native scripts and redeemer tags](01-ledger-model.md#native-scripts-and-redeemer-tags),
  [Transaction envelope](01-ledger-model.md#transaction-envelope-and-the-isvalid-flag),
  [Certificates](01-ledger-model.md#certificates-and-pool-bls-keys) and
  [MiMa in the Dijkstra release](01-ledger-model.md#mima-in-the-dijkstra-release).
- **Depends on:** nothing; placed after 1 to keep the ledger PRs stacked.
- **Done when:**
  - Golden CBOR from cardano-ledger decodes and re-encodes, and the version gates reject
    Dijkstra-only values at version 11.
  - The upstream envelope fixtures behave as in `Binary/Golden.hs`: a mempool transaction
    without the flag and with `true` decodes, one with `false` fails, and a block transaction
    decodes through the block-form entry point.
  - A transaction decoded from the block form encodes in the mempool form, and that encoding
    decodes again with `Transaction.fromCbor`.
  - Tags 0 and 1 decode at version 11 and fail at 12. A pool registration with a BLS key
    round-trips at 12 with the same bytes and fails at 11.
  - MiMa reports no problem except the recorded `PoolRegistration` break. For each decoder that
    gains the protocol version, MiMa passes, with the old given kept if needed.
- **Delivered as three PRs**, each from master: (a) native scripts, the redeemer tag and the
  decoders of scripts and outputs; (b) the transaction envelope; (c) certificates and the BLS key.
- **(a) Done.** Upstream had not changed `DijkstraNativeScriptRaw` or `DijkstraPlutusPurpose` since
  the baseline. What differs from the design:
  - A reference script decodes in an output, so `Script`, `ScriptRef`, `TransactionOutput` and
    `Utxo` take the protocol version too, under the AGENTS.md rule; their 1.5.0 givens, and the
    `Utxos` decoders, stay deprecated and read at 9. A reference script of a language fails below
    the protocol version that introduced it, as `AlonzoScript` does.
  - What reads the chain's own state, the Kupo and Ogmios readers, the bloxbean interop and the
    UTxOs of the JavaScript API, reads at 12: the node accepted every script the chain holds.
  - `Timelock.evaluate` took no guards: a `RequireGuard` did not hold, as in a transaction
    without guards, until step 4 evaluated it against `guards`.
  - A standalone `Redeemer`, an element of the array form, reads its tag as at 9: the array form
    decodes only below 12.
- **(b) Done.** Upstream had not changed `decodeDijkstraTopTxInMempool` or
  `decodeDijkstraTopTxInBlock` since the baseline. The entry point of the block form is
  `Transaction.fromBlockCbor(bytes, protocolVersion)`, which fails below 12. The tests take the
  envelopes of `goldenIsPhase2ValidFlag` and `goldenBlockTransaction`, with one input in the body:
  an empty input set decodes from step 3, whose tests can then take upstream's bytes as they are.
  The emulator's rejection of `isValid = false` stays in step 4.
- **(c) Decided:** since cardano-ledger `318b9baddc` (2026-12-12) the BLS key is uncompressed,
  `[bls_pubkey : bytes .size 192, bls_possession_proof : bytes .size 96]`, and cardano-base fails
  to decode a point that is not on the curve or is the point at infinity. The decoder checks the
  sizes only; the point checks come in step 15, with the proof of possession, because Scalus has
  no decoding of uncompressed points on its three platforms, and the emulator rejects a key until
  then.

- **(c) Done.** Upstream had not changed `DijkstraTxCert`'s decoder since the baseline; the BLS
  key is decoded as decided above. What differs from the design:
  - The decoder checks the length of every certificate's array, as `decodeRecordSum` does, and
    accepts an indefinite one: a BLS key, or `null` in its place, is one more element.
  - `TxBuilder.deregisterStake` with no refund states the deposit of the protocol parameters from
    12. With a deposit, `registerStake` needs the stake key's signature, as the ledger does.
  - The emulator's rejection of a registration without a deposit and of a BLS key stays in step 4.

### 3. Dijkstra body fields

No MiMa break: the new fields are appended, and the old 20-parameter constructor, `apply` and
`copy` stay as deprecated overloads. Two PRs if that is easier to review.

- **Scope, key 14:**
  - a new `guards: TaggedOrderedStrictSet[Credential]` field;
  - `requiredSigners` deprecated and kept as a sorted mirror of the key-hash guards. The primary
    constructor checks the mirror and is `private[ledger]`. A hand-written `apply`, `copy` and
    `fromProduct` keep the mirror, and `fromProduct` takes both arities. When both fields are
    given they must agree; no path takes their union;
  - an empty `guards` built without the non-empty check of `TaggedOrderedStrictSet.from`, and
    an append that skips a credential already in `guards`;
  - `withGuards(guards)` for Java and Kotlin callers;
  - a derived `keyHashGuards`;
  - a decoder that keeps wire order in both forms and accepts the credential form from version 12;
  - an encoder that writes `guards` in order, in the key-hash form when every guard is a key hash.

  Scalus's own readers of `requiredSigners` move to `keyHashGuards`, and the reads that must stay
  carry `@nowarn`. `txRequiredSignersL` is deprecated in favour of a new `txGuardsL`. The
  TxBuilder's required-signer steps write to `guards`, sorted below version 12; the
  `refocus(_.requiredSigners)` step in `TransactionStepsProcessor` is rewritten to do so.
- **Scope, key 0:** an empty input set decodes, as in the ledger. `EmptyInputsValidator` still
  rejects it, and duplicates are still rejected when decoding.
- **Scope, the body map:** a body without key 0, 1 or 2 fails decoding with a decoding error;
  today a missing fee throws `NoSuchElementException` from `fee.get`. A repeated key fails, and an
  indefinite-length map decodes. From version 9 an empty key 20 fails.
- **Scope, keys 24–27:** optional fields, appended after `guards` and rejected below version 12;
  an explicit "sub-transactions are not supported" failure for key 23.
- **Design:** [01, Key 14](01-ledger-model.md#key-14-guards) and
  [Keys 23–27](01-ledger-model.md#keys-2327).
- **Depends on:** 2.
- **Done when:**
  - Golden tests follow [01, Golden tests](01-ledger-model.md#golden-tests):
    - raw replay of the upstream top-level (`TopTx`) fixtures that upstream expects to decode,
      and of every accepted form of key 14, exact bytes; the `SubTx` fixtures wait for step 13;
    - the `TopTx` fixtures that upstream expects to fail, empty guards and duplicate guards,
      fail;
    - canonical re-encoding, exact bytes;
    - order and kinds of `guards` for the non-canonical forms.
  - A Dijkstra body with the key-hash guards `[B, A]` re-encodes as `[B, A]`.
  - Conway byte compatibility holds as defined in
    [01](01-ledger-model.md#what-conway-bodies-keep-their-bytes-means). That includes a Conway
    body requiring `B`, where `copy(requiredSigners = Set(A, B))` encodes key 14 as `[A, B]`, as
    today.
  - The mirror holds on every path: `apply`, `copy`, `fromProduct`, and a direct call of the
    bytecode constructor, which fails the check.
  - Every row of the table in [01, The mirror invariant](01-ledger-model.md#the-mirror-invariant)
    is a test, the failing rows included. A body without guards builds through `apply` and
    through `copy(requiredSigners = Set.empty)`. Two steps that require the same key build a
    transaction with that key once. `withGuards` is called from a Java test.
  - A body with a repeated key fails, a body encoded as an indefinite-length map decodes, and an
    empty key 20 fails at version 9.
  - MiMa reports no problem for `TransactionBody`.
  - `sbt "clean; Test/compile"` reports no warning from the deprecation.
  - A compatibility test plays an old caller on a decoded Conway body that requires `A`:
    - `requiredSigners` reads `{A}`;
    - `copy(requiredSigners = Set(B))` requires only `B`;
    - `copy(requiredSigners = Set.empty)` requires nothing;
    - `copy(requiredSigners = requiredSigners + B)` requires `A` and `B`;
    - the deprecated 20-parameter `apply` and `copy` give the same results.
  - The client of that test is compiled separately, against the previous release's
    `scalus-core`, and runs against the new classes. It includes a `Mirror.ProductOf`
    `fromProduct` call on a 20-element product.

- **Delivered as three PRs**, each from master: (a) the body map and keys 0, 20 and 23; (b) key 14;
  (c) keys 24–27, appended after `guards`.
- **(a) Done.** Upstream had not changed `DijkstraTxBodyRaw`'s decoder or `Binary/Golden.hs` since
  the baseline (checked at cardano-ledger `b6e86de5a7`, 2026-12-15). The body reads its map with
  `LedgerMap.readFields`, as the witness set does. The envelope tests of step 2 (b) now take
  upstream's body, which has no inputs.
- **(b) Done.** Upstream had not changed `decodeGuards` or `goldenGuards` since the baseline
  (checked at cardano-ledger `b6e86de5a7`). As delivered:
  - the TxBuilder's required-signer steps keep the key-hash guards sorted at version 12 too: the
    steps processor has no protocol version, and `requireSignatures` takes a `Set`. Step 11
    decides the order;
  - the client compiled against the previous release is in its own pull request, while it is
    decided whether to keep it;
  - the fixtures of `goldenGuards` take another key hash than upstream's `mkKeyHash 0`;
  - a body can hold a script-hash guard below version 12, which the ledger cannot decode. As for
    the forms of step 2 that fail at 12, step 4 makes the emulator reject it.
- **(c) Done.** Upstream had not changed `DijkstraTxBodyRaw`'s decoder, nor the codecs of
  `AccountBalanceInterval` and `DirectDeposits`, since the baseline (checked at cardano-ledger
  `df89a0763f`, 2026-12-17). As delivered:
  - the four keys are sorted maps, empty when absent, as the ledger omits an empty one and fails
    to decode it; the datum of a required top-level guard is a `Data`, not its bytes, since nothing
    hashes it alone;
  - upstream has no golden fixtures for these keys, so the tests write the CBOR by hand, from the
    CDDL and the decoders;
  - `fromProduct` takes 20 or 25 fields: no release had 21;
  - until step 4 the emulator ignores the four keys, the evaluator builds a V1–V3 script context
    for a transaction that has them, and a body can hold them below version 12, as it can a
    script-hash guard; step 4 rejects all three.

### 4. Rules and emulator for key-hash and native guards

- **Scope:**
  - script-hash guards in the scripts needed, so the missing-script and native-script checks cover
    them;
  - key-hash guards in the needed vkey witnesses;
  - native-script evaluation with `RequireGuard`, against the transaction's `guards`;
  - `MissingRequiredGuards` and `MalformedGuardDatums`;
  - the Dijkstra checks on V1–V3 contexts (`guardDijkstraFeaturesForPlutusV1toV3` in
    `Dijkstra/TxInfo.hs`): `DirectDepositsNotSupported`, `AccountBalanceIntervalsNotSupported`,
    `StartingAccountBalanceIntervalsNotSupported`, `RequiredTopLevelGuardsNotSupported` and
    `GuardScriptHashesNotSupported`, for keys 25, 26, 27, 24 and script-hash guards. Also V3
    `txInfoSignatories` from `keyHashGuards`, sorted;
  - from version 12, the reference scripts of the outputs the transaction creates, the
    collateral return included, among the scripts provided (CIP-0172);
  - explicit "not supported by the emulator" failures, so the emulator never accepts what the
    ledger rejects:
    - a Plutus-script guard, until step 10. Without it the emulator would accept the
      transaction without running the script: `ExactSetOfRedeemersValidator` lists the needed
      redeemers by purpose, and no `Guarding` redeemer would be needed;
    - keys 25–27 and a pool registration with a BLS key, until step 15;
  - from version 12, a transaction with `isValid = false` and a `RegCert` or `UnregCert` without
    a deposit are rejected, as the ledger fails to decode them. So is, below version 12, a
    transaction with a script-hash guard or with any of keys 24–27: the model holds them at any
    version (step 3).
- **Design:** [03, Translation and evaluation](03-guard-scripts.md#4-translation-and-evaluation)
  and [Ledger rules and emulator](03-guard-scripts.md#5-ledger-rules-and-emulator), milestone 1
  parts.
- **Depends on:** 3.
- **Done when:** the emulator gives the same results as the key-hash and native-script cases in
  cardano-ledger `Imp/UtxowSpec.hs` ("RequireGuard native scripts", `MissingRequiredGuards`,
  `MalformedGuardDatums`), and a V3 script in a transaction with a native-script guard fails.
  These cases pass too:
  - a native guard script whose only copy is the reference script of an output of the same
    transaction, once in a regular output and once in the collateral return;
  - a transaction with a Plutus-script guard, one with a direct deposit and one with a pool
    registration that has a BLS key, which all fail with the explicit "not supported" failure;
  - at version 12, a transaction with `isValid = false` and one with a `RegCert` without a
    deposit, which both fail;
  - at version 11, a transaction with a script-hash guard and one with a required top-level guard,
    which both fail;
  - at version 12, a V3 script in a transaction with a direct deposit, and one in a transaction
    with an account balance interval, which both fail.

- **Delivered as three PRs**, each from master: (a) the rejections; (b) the guard rules: script-hash
  guards in the scripts needed, `RequireGuard` against `guards`, `MissingRequiredGuards` and
  `MalformedGuardDatums`; (c) the reference scripts of the outputs the transaction creates.
- **(a) Done.** Checked at cardano-ledger `03f4706cd8` (2026-12-19). Since the baseline upstream
  rejects key 27 in a V1–V3 context too (`6026688579`, 2026-12-18). As delivered:
  - `DecodableTransactionValidator` rejects what the ledger cannot decode at the protocol version,
    with `UndecodableTransactionException`: the certificates without a deposit from 12, and a
    script-hash guard, keys 24–27, a pool BLS key and a native script with `RequireGuard` (in the
    witnesses, a reference script of an output or the auxiliary data, at any depth) below 12;
  - `isValid = false` is rejected when a transaction enters the emulator's mempool, on submission
    or after a rollback, not by a validator: a transaction of a block can have the flag at 12, and
    the validators check those too;
  - `UnsupportedFeaturesValidator` rejects keys 25–27 and a pool BLS key at 12, with
    `UnsupportedFeaturesException`. Until (b) it also rejects every script-hash guard and key 24,
    which the emulator would otherwise accept unchecked; (b) leaves only the Plutus-script guards;
  - `txInfoSignatories` already came from `keyHashGuards`, sorted, since step 3;
  - below version 12 a transaction can still use a `RequireGuard` script by reference, from an
    output of the initial state. It does not hold there, and (b) keeps it so.
- **(b) Done.** Checked at cardano-ledger `1f5b5e7bf9` (2026-12-22). As delivered:
  - script-hash guards are in the scripts needed, so the missing-script, native-script and
    redeemer checks cover them; `MissingOrExtraScriptHashesException` has a ninth field for them;
  - `Timelock.evaluate` has an overload with the guards, and `NativeScriptsValidator` gives it the
    `guards` of the body from version 12, and none below;
  - `MissingRequiredGuardsValidator` and `MalformedGuardDatumsValidator`, the second for all three
    guard kinds;
  - a Plutus-script guard needs a `Guarding` redeemer, at its position among all guards, and still
    fails as not supported until step 10;
  - `DijkstraGuardRulesTest` has the cases of `Imp/UtxowSpec.hs` that need no sub-transactions.
- **(c) Done.** Checked at cardano-ledger `b39e535718`. As delivered:
  - `AllProvidedReferenceScripts` and `AllResolvedScripts` have overloads with the protocol version,
    which from 12 return the reference scripts of the created outputs too, the collateral return
    included. The validators, the script data hash and the evaluator use them. The functions without
    a version are unchanged;
  - as in the ledger, the min fee and the limit on the size of reference scripts do not count these
    scripts;
  - `DijkstraOutputReferenceScriptsTest` has the cases of "Reference scripts in outputs (CIP-0172)"
    that need no sub-transactions;
  - the transaction builder's check that an attached script exists still ignores the outputs of
    the transaction: see step 5.

### 5. TxBuilder for key-hash and native guards

- **Scope:** a native-script guard step (attached or by reference); a required top-level guard
  step without a datum; a clear failure for these steps below version 12. Key-hash guards need no
  new step: from step 3 the required-signer steps add them, at every version. Also, from version
  12, a script "attached" to a step can be the reference script of an output of the same
  transaction (`assertAttachedScriptExists` in `TransactionStepsProcessor`).
  And from version 12 a script given by value that an output of the transaction, the collateral
  return included, also carries must not go in the witnesses, whichever step comes first: the ledger
  rejects it (`ExtraneousScriptWitnessesUTXOW`), and today the builder adds it with no error. The
  steps need the protocol version for both.
- **Design:** [03, TxBuilder](03-guard-scripts.md#6-txbuilder), milestone 1 part, and
  [01, TxBuilder](01-ledger-model.md#txbuilder).
- **Depends on:** 4.
- **Done when:** end-to-end tests build and submit to the emulator a transaction that spends an
  input locked by `RequireGuard` with a key-hash guard, and one with a native-script guard;
  and, at version 12, one that mints with a policy given by value and publishes it as the reference
  script of an output.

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

- **Scope:** the package `scalus.cardano.onchain.plutus.v4`, V4's own standard library:
  - the context types;
  - the redefined governance types;
  - `Value` and `MintValue` on `BuiltinValue`;
  - the helpers (`txGuardedBy`, `txSignedBy`, `isTopLevelTx`, `guardingTopTxInfo`,
    `findOwnInput`);
  - `v4.Validator` with `guard`.
- **Design:** [03, On-chain types](03-guard-scripts.md#3-on-chain-types-scaluscardanoonchainplutusv4).
- **Depends on:** 7, and the decision on `BuiltinValue` and `Value` (open questions).
- **Done when:** the Data form of every V4 type matches the plutus V4 encoding tests, and a guard
  validator compiles to PlutusV4.

### 9. V4 translation and evaluation

- **Scope:** `getTxInfoV4`, `getScriptPurposeV4`, `getScriptInfoV4`, `getScriptContextV4`, with
  `PointerPresentInOutput` for a stake pointer address in an input, reference input or output;
  `TopTxInfo` built from the top-level transaction alone; V4 evaluation in
  `PlutusScriptEvaluator`; the real `PlutusV4Params` and the V4 language view. V4 in the rules
  that test the language: `MissingRequiredDatumsValidator` allows a missing datum for V3 and later
  (today `== Language.PlutusV3`); search `rules/` and `ledger/utils/` for other comparisons with
  `PlutusV3`.
- **Design:** [03, Translation and evaluation](03-guard-scripts.md#4-translation-and-evaluation),
  milestone 2 part.
- **Depends on:** 3, 8, 0b, 0c.
- **Done when:** contexts match the cardano-ledger `TxInfoSpec` cases that have no
  sub-transactions, `txInfoGuards` keeps the order of `guards` (`[B, A]` stays `[B, A]`), and a V4
  script evaluates on a Dijkstra transaction. A V4 script spends a UTxO that has no datum.

### 10. Plutus guards in rules and emulator

- **Scope:** `Guarding` redeemers in `ExactSetOfRedeemersValidator`; evaluation of Plutus guard
  scripts with the V4 context; removal of the step 4 failure for Plutus-script guards.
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

- **Scope:**
  - a guard value in `Purpose`;
  - `"v4"` in the blueprint's `JsonValueCodec[Language]`: it writes `"v4"` today but reads only
    `v1` to `v3`, and fails with "Expected one of [v1, v2, v3]";
  - overloads of the blueprint factories that take `PlutusV4` compiled programs; today they take
    only `PlutusV3`;
  - V4 in `Deployer` (JVM), which fails with "Unsupported language" for a V4 blueprint.
- **Depends on:** 8, and on choosing a name: CIP-57 has none yet.
- **Done when:** a guard validator's blueprint, built from a V4 compiled program, is written and
  read back with `plutusVersion` `"v4"`, and `Deployer` deploys it.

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

## Later: removal of `requiredSigners`

### 14. Remove the deprecated `requiredSigners`

- **Scope:** remove the `requiredSigners` field and the 20-parameter constructor, `apply` and
  `copy` of `TransactionBody`. With one field left, the constructor can be public again, without
  its check, and `apply`, `copy` and `fromProduct` synthesized.
- **Design:** [01, Removal](01-ledger-model.md#removal).
- **Depends on:** 3, and on a release that may break MiMa, at least one release after 3.
- **Done when:** the MiMa break is recorded under Upgrading in the changelog.

## Later: direct deposits and balance intervals

### 15. Rules for keys 25–27 and pool BLS keys

- **Scope:**
  - direct deposits as produced value, credited to their accounts;
  - `DirectDepositAccountsMissing` and `DirectDepositAddressesWithWrongNetwork`;
  - the account-balance and starting-account-balance interval checks, with their missing-account
    and wrong-network failures (`Rules/Entities.hs`);
  - the BLS key of a pool registration: `BlsKeyInvalidProofOfPossession` and
    `BlsKeyAlreadyRegistered` (`Rules/Pool.hs`), with the key kept in the emulator's pool state,
    and the point checks of decoding (on the curve, not at infinity), which step 2 left out;
  - from version 12, the owners of a pool need not sign its re-registration when it changes nothing
    but the BLS key, or when the transaction is phase-2 invalid (`poolOwnersWitnessRequired` in
    `Dijkstra/UTxO.hs`, `validateDijkstraNeededWitnesses` in `Dijkstra/Rules/Utxow.hs`). Until then
    the emulator asks for their signatures, which is stricter than the ledger;
  - removal of the step 4 "not supported" failures for these items.
- **Design:** [01, Keys 23–27](01-ledger-model.md#keys-2327) and
  [Certificates](01-ledger-model.md#certificates-and-pool-bls-keys); needs its own short design
  note on how the emulator keeps account balances and BLS keys.
- **Depends on:** 4.
- **Done when:** the emulator gives the same results as the cardano-ledger cases for these
  failures, and a transaction with a direct deposit balances only when the deposit is counted as
  produced.

## Open questions

Collected from the notes; each blocks the step in brackets.

- Whether the hard fork of protocol version 12 approves batch 7, which plutus 1.73 enables there
  but still calls "not yet approved for release"; if not, move it in
  `Builtins.builtinsIntroducedIn` [0c].
- Which release removes `requiredSigners` [14].
- Annotation name and form for list encoding [6].
- `BuiltinValue` and `Value` in the V4 library [8, 9]. Decided: `Value` is `BuiltinValue`, or a
  one-field wrapper with the same representation. Proposed: `MintValue` uses the same type. Still
  to decide
  ([03, On-chain types](03-guard-scripts.md#3-on-chain-types-scaluscardanoonchainplutusv4)):
  - where the context's Data becomes a `BuiltinValue`;
  - the API of `Value` with batch 7, and without it;
  - that the translation emits only canonical maps, which `unValueData` requires;
  - the ledger's amount type, which [#566](https://github.com/scalus3/scalus/issues/566) chooses.
- The final V4 cost model parameters [9].
- The TxBuilder API for guard order [11].
- The blueprint purpose name [12].
- Whether to release guards before sub-transactions [13].
