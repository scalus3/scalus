# Changelog

## Unreleased

### Added

- `UplcRepresentation.UplcConstrOnTypeVarRepr`: a native `constr` whose fields have forms that do
  not depend on the type arguments, for a generic type that both generic and concrete code build and
  read. A field of a type parameter's type holds `Data`, or a function. With `UplcConstr` such a value
  is rebuilt where the two meet.

## 1.6.0 (2026-12-31)

### Highlights

- **Use your own Cardano node as the provider.** `KupmiosProvider` serves UTxO queries, protocol
  parameters and submission from Ogmios and Kupo, with no hosted API key. For a hosted API,
  `BlockfrostProvider` now also connects to Demeter, which Blockfrost names as its replacement.
- **Test for protocol version 12 before mainnet has it.** The Emulator decodes and checks
  transactions with Plutus V4 scripts, guards and the new certificates by the rules of version 12,
  and scripts can use the batch 7 builtins. Sub-transactions and Plutus-script guards are not
  supported yet.
- **Catch before submission what the node refuses.** Scripts and transactions that passed in Scalus
  and failed on chain, such as an integer or a bytestring over the bounds of a builtin, now fail in
  Scalus too. The evaluator is tested on the Plutus 1.71 conformance corpus, the version of
  cardano-node 11.2.4.
- **See each change of a script's cost in the diff.** `scalus-testkit` pins the memory, steps, size
  and fee of a test in a generated table. A test fails when one of them changes, and one run updates
  the table.
- **Prove a contract from sbt (experimental).** `sbt verify` runs the Lean proofs of a contract, and
  a new documentation chapter takes you from the setup to the first proof.

### Upgrading

- Recompile and test a contract that calls a local `def` with no parameter list, such as
  `def check: Unit = require(...)`. Used as a statement, it was never called, so the script accepted
  what the check refuses. It is called now, so the script gets a new hash and address.
- Recompile and test a contract that builds an empty map from the literal `Data.Map(List.Nil)` and
  is compiled without the UPLC optimizer, as with `Options.default` or `Options.debug`. Its script
  failed on chain where it built the map, and passed in Scalus. It gets a new hash and address. With
  `Options.release` the script was right.
- The decoders of `MultiAsset`, `Mint` and `Value` need a `ProtocolVersion` in scope, for example
  `given ProtocolVersion = ProtocolVersion.conwayPV`. Compiled code keeps working and reads at
  protocol version 9.
- `BuiltinCostModel` has five more costing functions, for the batch 7 builtins: its constructor,
  `apply` and `copy` take five more arguments (a recorded MiMa break). Recompile code that builds or
  copies a model by its parameters; reading one from JSON or protocol parameters is unchanged.
- `PlutusParams` and `PlutusV1Params`, `PlutusV2Params`, `PlutusV3Params` have 19 more parameters,
  after `scaleValue`'s: `numberOfParams` and `toSeq` count them. Update code or tests that expect
  the lengths mainnet enacts (332, 350); a model of those lengths prices batch 7 out.
- `BuiltinCostModel.fromPlutusParams` and `CekMachineCosts.fromPlutusParams` accept only
  `PlutusV1Params`, `PlutusV2Params` and `PlutusV3Params`, and throw for another implementation of
  `PlutusParams`. Use `MachineParams.fromCostModels`.
- `DefaultFun` has five more cases, the batch 7 builtins: add them to a `match` that lists every
  case.
- `scalus-plugin` is no longer published for Scala 3.3.8 and 3.8.4. Use Scala 3.3.9, 3.9.0 or
  3.10.1.
- CSE now shares several candidates per pass, so its output can differ from 1.5.0: two `let`
  bindings can nest in the other order, and a tie between candidates can keep another set of
  bindings. A compiled script can get new bytes, so a new script hash and address. Of the 89 Plutus
  use-case scripts, 57 get new bytes, and so do 2 of the 23 example contracts (crowdfunding and
  the price bet oracle), all with the same size and execution budget. Update any script hash or
  address that a test pins.
- On-chain `MerkleTree.verifyMembership` and `IncrementalMerkleTree.verifyMembership` and `append`
  now refuse the value behind an unused leaf: the empty byte string in a static tree, 32 zero bytes
  in an incremental tree. Roots and proofs do not change, but a tree that already holds one of
  those values can no longer prove it. A validator that calls them gets new bytes, so a new script
  hash and address, and one more byte-string comparison per call. The off-chain builders
  (`MerkleTree.fromElements`, `IncrementalMerkleTree.append` and `fromKeys`,
  `FrontierMerkleTree.append`) throw `IllegalArgumentException` for those values.
- Static `MerkleTree`: move to `verifyMembershipAtDepth(root, element, depth, proof)` and fix the
  depth in a script parameter or a datum. The deprecated `verifyMembership(root, element, proof)`
  reads the depth from the proof, so it accepts the 64-byte preimage of an internal node as an
  element.
- `scalus-verification` (experimental): `p ==> q` is now `p ==>: q`, and `p implies q` is now
  `p implies_: q`. Both new operators are right-associative, and `implies_:` binds loosest, so
  `p && q implies_: r` needs no parentheses.
- `scalus-verification` (experimental): `LeanProofs.check` is `verify`, which returns the result
  and asserts nothing: assert `result.meets(statement)`, with `result.show` for the
  message. `checkByHand` is `verifyByHand`; `inconclusive` and `failure` of a statement are
  `verifyWithoutKeeping`.
- `Data.Constr` accepts a negative index, as Plutus does, and no longer throws `AssertionError`
  for one. Ledger data allows only 0 to 2^64 - 1: decoding CBOR or JSON rejects other indices, so
  code that builds a datum or redeemer from an untrusted index must check it.
- `PlutusVM.evaluateScript`, `evaluateScriptDebug` and `evaluateScriptProfile`, and the ledger's
  script evaluation, fail before they run a script whose Plutus Core version its language may not
  declare at the protocol version, as Plutus does: a PlutusV1 or V2 script of 1.1.0 fails below
  protocol version 11, and one of 1.2.0 below 12. To run such a term anyway, use
  `evaluateDeBruijnedTerm`. In JavaScript, `evaluator.evaluateScript` and
  `PlutusVM.evaluateScript` report such a script as a `SCRIPT_FAILURE` that spent nothing, and the
  deprecated `evaluateScript` and `evaluateScriptProfile` (also on `Scalus`) as a failure that
  spent nothing, with the message in `logs[0]`. To evaluate a script compiled for protocol
  version 12, pass `protocolMajorVersion: 12` to `evaluator.evaluateScript`; the deprecated ones
  run at protocol version 11.
- A script compiled for protocol version 12 or later declares Plutus Core 1.2.0, as the Plutus
  compiler does, so it gets a new script hash and address, and runs only from protocol version 12.
  Update pinned hashes of such scripts, and evaluate them on a VM of 12, for example by overriding
  `plutusVM` in `ScalusTest`. Scripts compiled for earlier protocol versions do not change.
- The UPLC optimizer keeps an unused call of a builtin that a variant the script can run under
  bounds, such as `addInteger` (D, E), where it removed it. The ledger runs a script under the
  variant of the current protocol version, so this covers scripts compiled for earlier protocol
  versions too. A compiled script can get new bytes, so a new script hash and address, and can
  spend more: an unused `x + 1` in `List.foreach` is now evaluated. Update the hashes and budgets
  that tests pin. The one-argument `apply` of the optimizers, `Inliner` and `EtaReduce` count a
  builtin total only if it is total in every variant; `apply(term, options)` uses the script's.
  `DefaultFun.isTotal` now means total in every variant; `BuiltinSemanticsVariant.isTotal` gives
  the totality in one.
- `BuiltinSemanticsVariant` has two new cases, F and G, so a `match` on it that lists every case
  needs them. `fromProtocolAndPlutusVersion` gives F for PlutusV1 and V2 and G for V3 and V4 from
  protocol version 12, where it gave D and E. The JIT's `CekBridge.builtinsFor` takes the variant.
- `AuxiliaryData.AlonzoFormat` has a sixth field, `plutusV4Scripts`, empty by default. Code
  compiled against 1.5.0 that builds or copies an `AlonzoFormat` fails with `NoSuchMethodError`
  until it is recompiled, a codec or generator derived through its `Mirror` fails with
  `IndexOutOfBoundsException`, and a pattern that binds all five fields needs a sixth binder.
- Witness sets and auxiliary data decode as the ledger decodes them, so bytes that decoded before
  can fail: an unknown key, which was skipped, a repeated key, the Plutus scripts of a language
  below the protocol version that introduced it (V2 below 7, V3 below 9), and from protocol
  version 9 an empty Plutus-script map and a repeated metadata label. From protocol version 12 a
  repeated key witness, bootstrap witness, native script, datum or redeemer fails, and so do
  redeemers in the array form. Below protocol version 9 redeemers in the map form fail.
- Transaction bodies decode as the ledger decodes them, so bytes that decoded before can fail: a
  repeated key, of which the last value won, and from protocol version 9 empty proposal procedures
  (key 20). From protocol version 12 a body with sub-transactions (key 23) fails: Scalus does not
  support them yet.
- `TransactionBody` has five more fields, of protocol version 12: `guards` and keys 24 to 27.
  `requiredSigners` is deprecated: it mirrors the key-hash guards, sorted. Code compiled against
  1.5.0 keeps working, a codec derived through the `Mirror` too. In source,
  `new TransactionBody(…)` outside `scalus.cardano.ledger` no longer compiles (use
  `TransactionBody(…)`), a pattern that binds all 20 fields needs the five new binders, and a
  positional call with all 20 arguments selects the deprecated overload, where an argument such
  as `TaggedSortedSet.empty` needs its type argument. `apply` and `copy` fail when given both
  `requiredSigners` and `guards` that disagree.
- The given decoders of `AuxiliaryData` and `Redeemers` are `AuxiliaryData.decoder` and
  `Redeemers.decoder`, which take the protocol version with no default: decoding one of them on its
  own needs a `given ProtocolVersion`. Code compiled against 1.5.0 keeps decoding at version 9.
- The given decoders of `TransactionOutput`, `ScriptRef`, `Script`, `Script.Native`, `Timelock`,
  `RedeemerTag` and `Utxo` take the protocol version with no default, and `Utxos.mapDecoder`,
  `pairsDecoder` and `mapOrPairsDecoder` take it as an argument: decoding one of them on its own
  needs a `given ProtocolVersion`. Code compiled against 1.5.0 keeps decoding at version 9, where
  an output with a Plutus V4 reference script, which decoded before, now fails.
- A reference script fails below the protocol version that introduced its language (V2 below 7, V3
  below 9, V4 below 12); it decoded at every version.
- `Timelock` has a seventh case, `RequireGuard`, and `RedeemerTag` a seventh, `Guarding`: add them
  to a `match` that lists every case. `Timelock.blockfrostReadWriter` throws for `RequireGuard`,
  which Blockfrost's JSON has no form for.
- `TransactionException.MissingOrExtraScriptHashesException` has a ninth field,
  `missingGuardsScriptHashes`: a pattern that binds all eight fields needs a ninth binder. Code
  compiled against 1.5.0 that builds or copies one keeps working.
- From protocol version 12 a submitted transaction whose `isValid` flag is `false` fails to decode,
  as in the ledger: only the block producer marks a transaction invalid.
- From protocol version 12 the emulator rejects a submitted transaction with `isValid = false`, and
  drops one that a rollback would return to the mempool. The ledger rules reject a stake
  registration or deregistration without a deposit, as the ledger fails to decode them. State
  the deposit in `Certificate.RegCert` and `UnregCert`.
- `Certificate.PoolRegistration` has a tenth field, `blsKey`, empty by default. Code compiled
  against 1.5.0 that builds or copies a `PoolRegistration` fails with `NoSuchMethodError` until it
  is recompiled, and a pattern that binds all nine fields needs a tenth binder.
- The given decoder of `Certificate` is `Certificate.decoder`, which takes the protocol version
  with no default: decoding a certificate on its own needs a `given ProtocolVersion`. From protocol
  version 12 a stake registration or deregistration without a deposit (tags 0 and 1) fails.
- From protocol version 12 `TxBuilder.registerStake(stakeAddress)` states the deposit (tag 7), so
  the stake key must sign the transaction, and a script stake address fails to build with
  `WrongCredentialType`: register it with the overload that takes a witness. `deregisterStake`
  with no refund states the deposit of the protocol parameters (tag 8).
- `TransactionWitnessSet` has a ninth field, `plutusV4Scripts`, so a pattern that binds all eight
  fields of 1.5.0 needs a ninth binder. Its `apply` and `copy` are overloaded, so an argument whose
  type came from the parameter, such as `TaggedSortedMap(datums*)`, may need its type arguments.
- `Block.decoder` takes the protocol version of the block's era, so decoding a `Block` on its own
  needs a `given ProtocolVersion`; `BlockFile` gives it from its era tag and fails on a Byron or an
  unknown tag. Code compiled against 1.5.0 keeps decoding at the version in the header.
- `Data.hashCode` returns other values. Code or tests that depend on the iteration order of a hash
  set or map of `Data`, or of terms that hold `Data` constants, can see another order.
- `CardanoInfo.preview` is at protocol version 12 (Dijkstra), as the live network is, where it was at
  11. The Emulator refuses there what the node refuses, for example a certificate without a deposit,
  or redeemers encoded as a list, as Lucid Evolution writes them. For the rules of mainnet, use
  `CardanoInfo.preprod` or `mainnet`.
- The Plutus memory limits and `minPoolCost` of `CardanoInfo.preprod` and `preview` are those of
  mainnet again: 16,500,000 per transaction, 72,000,000 per block, 170 ada. For a test that needs
  more memory, raise `maxTxExecutionUnits` in a copy of the protocol parameters.
- `TransactionException.ledgerNames`, and so `Emulator.ledgerFailures` in JavaScript and
  `getLedgerFailureNames` in Java, give `AccountAlreadyRegistered` for `StakeKeyRegisteredDELEG`, as
  cardano-node 11.2.4 renamed it. Update a test that compares the old name.
- Below protocol version 12 a byte or text string of an indefinite length fails to decode in a
  transaction, output, script, auxiliary data or block header, as in the ledger. It decodes from 12,
  and at every version in metadata and Plutus data. Write such strings with a definite length.

- `TransactionBody` rejects a donation of zero, as it rejects a negative one. Use `None` for no
  donation.
- API that 1.5.0 and earlier releases deprecated is removed. See Removed.
- `Options` has a new field, `sirPasses`. Code compiled against 1.5.0 that builds or copies an
  `Options` fails with `NoSuchMethodError` until it is recompiled.
- `scalus-verification` (experimental): `==>` and `implies` are `==>:` and `implies_:`, which group
  to the right.

### Added

- Demeter as a provider: `BlockfrostProvider.demeterMainnet`, `demeterPreprod` and `demeterPreview`.
  The sbt `deploy` task takes the base URL of a Blockfrost-compatible API from `--blockfrost-url` or
  `BLOCKFROST_URL`, and then needs an explicit network.
- `OgmiosProvider`: a `BlockchainProvider` over Ogmios alone. It serves protocol parameters, the tip,
  submission and UTxO queries by address and by input.
- `KupoClient`: a client of the Kupo HTTP API with `matches`, `datum`, `script` and `health`.
- `KupmiosProvider`: a `BlockchainProvider` over Ogmios and Kupo, for a self-hosted node. The node
  is the source of every UTxO that a query returns, and Kupo is the lookup index.
- `ProtocolParams.fromOgmiosJson`: reads the protocol parameters from the JSON of Ogmios.
- `Timelock.fromOgmiosJson`: reads a native script from the JSON of Ogmios.
- `ProtocolParams.toCardanoCliJson`, and `CostModels.fromCardanoCliJson` and `toCardanoCliJson`: the
  JSON of cardano-cli.
- `scalus.json.Json` (experimental): a mutable JSON tree on jsoniter-scala with exact numbers, in the
  style of `ujson.Value`.
- Budget pins in `scalus-testkit`: mix `BudgetPinsSuite` into a suite and set `budgetTable`. Then
  `assertSuccess(result, program)` pins an evaluation and `submitOk(tx)` a transaction. Run the suite
  with `-Dscalus.budgets.update=true` to write the table.
- `ScalusTest`: `assertSuccess`, `assertFailure`, `assertOutcome` and `buildFails`, and on an emulator
  `submitOk`, `submitSetup` and `submitFails`. A failed assertion points at the line of the test.
- `Options.sirPasses`: passes over SIR, each a `SirPass`, that the compiler runs before its own. A
  library can remove a form that its scripts must not have.
- Term DSL: `let`, `lets`, `caseOf`, `constr` and `constr0`, and `lam` over a list of names.
- The batch 7 builtins of CIP-168 from protocol version 12, as plutus 1.73: `multiIndexArray`,
  `policies`, `assetCount`, `keepPolicies` and `dropPolicies`, in the CEK machine, `Builtins` and the JIT.
- Plutus V4 scripts in transactions, from protocol version 12:
  `TransactionWitnessSet.plutusV4Scripts` (key 8) and `AuxiliaryData.AlonzoFormat.plutusV4Scripts`
  (key 5), with `getPlutusV4Scripts`. The TxBuilder attaches V4 scripts, `BlockfrostProvider` reads
  `plutusV4` scripts, and `MetadataValidator` checks the V4 scripts of auxiliary data.
- `TransactionWitnessSet.scriptsByHash` and `plutusScriptsByHash`: the scripts of every version
  by hash.
- Guard scripts in native scripts and redeemers, from protocol version 12:
  `Timelock.RequireGuard(credential)`, tag 6, and `RedeemerTag.Guarding`, tag 6. A
  `RequireGuard` holds when its credential is in the guards given to `Timelock.evaluate`; without
  them it does not hold.
- The ledger rules of key-hash and native-script guards in the emulator, from protocol version 12:
  a guard script must be provided and hold, a `RequireGuard` is checked against the guards, and a
  required top-level guard must be a guard (`MissingRequiredGuards`), with a datum only for a Plutus
  script (`MalformedGuardDatums`).
- Reference scripts of a transaction's own outputs (CIP-0172), from protocol version 12: the
  emulator and the script evaluator let a transaction use the reference script of an output it
  creates, the collateral return included. A copy of such a script in the witnesses is extraneous.
  `AllProvidedReferenceScripts` and `AllResolvedScripts` have overloads with the protocol version.
- `Script.fromCbor`, `Script.Native.fromCbor` and `Timelock.fromCbor` take the protocol version to
  decode at.
- `Transaction.fromBlockCbor(bytes, protocolVersion)`: a transaction of a block body from protocol
  version 12, `[body, witnesses, auxiliary data, isValid]`. It encodes as a submitted transaction.
- `TransactionBody.guards`: key 14 in order, key hashes and from protocol version 12 script hashes,
  which decodes in both forms of protocol version 12. `keyHashGuards` gives the key hashes, sorted,
  `withGuards` sets the guards from Java and Kotlin, and `txGuardsL` is their lens.
- Keys 24 to 27 of a transaction body, from protocol version 12: `requiredTopLevelGuards`,
  `directDeposits`, `accountBalanceIntervals` and `startingAccountBalanceIntervals`, with
  `AccountBalanceInterval`. The emulator does not have the ledger rules
  of keys 25 to 27 and of Plutus-script guards yet: it rejects a transaction with one of them as
  `UnsupportedFeatures`. A V1, V2 or V3 script context fails for keys 24 to 27 and for a script
  guard, as in the ledger.
- `BlsKey` and `Certificate.PoolRegistration.blsKey`: a pool's BLS key, from protocol version 12,
  `[public key, proof of possession]` of 192 and 96 bytes. Decoding checks the sizes only.
- `Optimizer.apply(term, options)`: an optimizer gets the options of the script, and
  `Options.builtinSemanticsVariants` the variants it can run under. `V3Optimizer` takes its CSE,
  CCE and regrouping settings from them too, so `PlutusV3.withOptions` changes them.
- `BuiltinSemanticsVariant.isTotal(fun)` and `TermAnalysis.isPure(variant)`: totality and purity
  in one builtin semantics variant.
- Plutus Core 1.2.0 (plutus 1.71): a `case` on `Data` evaluates only in a program of 1.2.0 at
  protocol version 12. `PlutusCoreVersion` names the versions, the versions each language may
  declare at a protocol version (`availableIn`), and the rule for `case` on `Data`. The flat
  codec, the UPLC parser and `Utils.readPlutusFileContent` read 1.2.0 programs.
- `PlutusVM.evaluateDeBruijnedTerm` and `UplcCompiler.compile` (JIT) take the Plutus Core version
  of the program a term is from. Without one, a term is evaluated as one of the latest version.
  `UplcCompiler.compile(program)` compiles a program with its version, and its `evaluateScript`
  checks the version first, as `PlutusVM.evaluateScript` does.
- `Program.versionFor` and `Program.plutusV1`, `plutusV2` and `plutusV3` overloads: the version
  of a program of a term compiled for a protocol version.
- `Options.loweringProtocolVersion`: the protocol version `SIR.toUplc` lowers for. The testkit's
  `runScript` and `scriptV3` declare the program's version for it.
- On-chain `MerkleTree.verifyMembershipAtDepth(root, element, depth, proof)`: static membership
  with a depth that the validator fixes, and `MerkleTree.EmptyLeafHash`.
- `scalus-plugin` is published for Scala 3.10.1. Scala 3.10.0 is not supported: its compiler
  crashes on some Scalus code (scala/scala3#27039).
- `PositionalMerkleTree`: fixed-depth commitments by position with SSZ multiproofs, and on-chain
  `verifyMembership`, `delete` and `deleteMany`.
- sbt plugin: `verify` builds the Lean workspace, runs the suites of proofs with Lean required, and
  checks the proofs written by hand. `leanExport` writes the proved statements as Lean modules, and
  `ualExport` as Universal Annotation Language documents.
- `scalus-verification` (experimental): `Props.isValid(ctx)` limits a statement to script contexts
  the ledger can give a script. `premise ==>?: claim` checks the rejecting form.
  `Verifier.specifications` lists every `Spec.ensures`, `ensuring` and `Spec.expects` with its
  status. The AMM example has proofs written by hand, checked by the `lean-manual` tactic.
- `scalus-verification` (experimental): `leanExport` writes a proof with calls as unknowns as its
  check, `<module>.Checked`, and a Lean theorem from it, its citations and an axiom `tie`.
- Integer literal patterns on a `BigInt`: `case 0 => ...`, also nested, bound, with a guard and in
  an alternative. A match on `0` to `n - 1` with no other case compiles to one `case` on the
  integer (protocol version 11, error traces off).
- `costModels.PlutusV4` of the JavaScript `ProtocolParams`, present when the parameters have a V4 cost
  model, as those of preview do.

- `scalus-verification` (experimental): statements over functions, `forAll[A => B]`, guarantees over
  the parameters of `spend` with `Props.spending`, and `Spec.returnsWhen`, for when a function
  returns.

### Changed

- `ProtocolParams.fromBlockfrostJson`, `toBlockfrostJson` and `fromCardanoCliJson` keep the exact
  value of a number, except thresholds and prices that no fraction of two `Long`s holds, which are
  rounded to 18 places.
- `BlockfrostProvider` sends a request again when the host answers HTTP 429, for about a minute, and
  gives an `AuthenticationError` for HTTP 401 on submission.
- The JavaScript `evaluator.evaluateTx`, `TxEvaluator`, `balanceTx`, `Emulator` and the deprecated
  `evalPlutusScripts`, and the bloxbean `ScalusTransactionEvaluator`, decode a transaction at the
  protocol version they are given, where they decoded it at 9, so a transaction with V4 scripts
  decodes from 12. A `protocolMajorVersion` below 1 is a `TypeError`.
- `MachineParams.fromCostModels` reads the cost model parameters by name, from one list of names
  for each Plutus language. It builds the machine parameters about three times faster, and
  `scalus.js` is 222 kB smaller (2,365 kB minified, 607 kB gzip in this release).
- From protocol version 12, the ledger's scope check of a script looks inside `constr` and `case`,
  as in Plutus 1.72: an out-of-scope index there fails the script before it runs.
  `DeBruijn.checkScope(term, protocolVersion)` makes the check of a protocol version.
- From protocol version 12, builtins run under `BuiltinSemanticsVariant` F (PlutusV1, V2) and G
  (V3, V4), as in Plutus 1.71: D and E without the bounds on integer arguments, in the JIT too.
- `CommonSubexpressionElimination` is about 100 times faster on large scripts: 14 ms instead of
  2.1 s on a 7,400-node validator, 18 ms instead of 13.5 s on the stablecoin use case. Each pass
  extracts all candidates that do not nest with a better one, and keys compare as ints.
- `scalus-testkit` generators changed their distribution. `Arbitrary[Value]` (on-chain) no
  longer generates negative amounts: use `genAnyValue` or `genMintValue`. `Arbitrary[TxOut]` always
  holds lovelace ≥ 1, the `mint` of `Arbitrary[TxInfo]` is signed and holds no lovelace, and
  `Arbitrary[Coin]` now generates 0 and values up to the max supply. `Arbitrary[Data]` generates
  `Constr` tag 0 and tags up to 2^64 − 1, integers at the CBOR boundaries, and byte strings of
  the hash and chunk lengths; `Arbitrary[Program]` generates versions 1.0.0 and 1.1.0, and
  String constants.
  `Arbitrary[Interval]` generates validity ranges in 2020 to 2040, points and short windows.
  `Arbitrary[TxInfo]` holds 1 to 16 inputs, outputs and signatories, and now fills reference
  inputs, certificates, withdrawals, redeemers, datums and the treasury amounts in half of the
  samples.
  `Arbitrary[Address]` gives 64 % base, 12 % enterprise, 4 % pointer, 16 % Byron and 20 % stake
  addresses; `genPaymentAddress` never gives a stake address or a network other than 0 and 1.
  `Arbitrary[TransactionOutput]` uses `genPaymentAddress`; `Arbitrary[TransactionBody]` holds 1
  to 16 inputs and outputs, leaves each optional field empty in half of the samples, and puts the
  `ttl` after the validity start; `Arbitrary[ExUnits]` and `Arbitrary[Slot]` reach the protocol
  limit and `Long.MaxValue`. The derived ledger instances no longer discard samples at small sizes,
  and `arbitrary[Option[A]]` in the ledger chain gives `None` in half of the samples.
- A decoded transaction body keeps the order of its required signers (key 14), where it sorted
  them, so a body whose signers are not sorted re-encodes with other bytes than before. A printed
  body lists its `guards` in place of `requiredSigners`.
- Protocol parameters: preprod is at epoch 334 and preview at epoch 1526, with the cost model of
  PlutusV4. Mainnet did not change.
- The conformance tests run on the Plutus 1.71.0.0 corpus, the version of cardano-node 11.2.4: 1009
  cases, none skipped.
- `UplcCli.evalFlat` takes the semantics variants F and G, which need the `uplc` of Plutus 1.71 or
  later.
- Dependency updates: Scala.js 1.23.0, Scala Native 0.5.13, jsoniter-scala 2.45.0, borer 1.19.0,
  jackson-databind 2.23.1, Yaci 0.4.8, Bouncy Castle 1.87.
- Snapshot versions have no javadoc jar.

### Deprecated

- On-chain `MerkleTree.verifyMembership(root, element, proof)`: use `verifyMembershipAtDepth`.
- `scalus-testkit`: `EvalTestDsl`, `ResultAssertions`, `MultiResultAssertions` and `Expected`: use
  `EvalTestKit.assertEvalEq`, or `assertSuccess` and `assertFailure` for a `Result`.
  `BaseValidatorTest`: use `ScalusTest`. `assertScriptFail`: use `buildFails`.
  `ScalaCompilerVersion`: use budget pins.
- `ProtocolParams.blockfrostParamsReadWriter` and `cardanoCliParamsReadWriter`, and
  `CostModels.cardanoCliReadWriter`: use the `from...Json` and `to...Json` methods.
- `scalus.utils.DynJson`: use `scalus.json.DynJson`.
- `scalus-testkit`: `ImmutableEmulator.clearAppliedTxs`: start a new `ImmutableEmulator` for an
  empty log.
- The constructor, `apply` and `copy` of `TransactionWitnessSet` without `plutusV4Scripts`, and
  `AuxiliaryData.given_Decoder_AuxiliaryData`, which reads at protocol version 9; kept for code
  compiled against 1.5.0.
- The given decoders of 1.5.0 of `TransactionOutput`, `ScriptRef`, `Script`, `Script.Native`,
  `Timelock`, `RedeemerTag`, `Utxo`, `MultiAsset`, `Mint` and `Value`, and `Utxos.mapDecoder`,
  `pairsDecoder` and `mapOrPairsDecoder` without a protocol version, which read at protocol version
  9; kept for code compiled against 1.5.0.
- `Script.fromCbor(cbor)`, `Script.Native.fromCbor(cbor)` and `Timelock.fromCbor(cbor)`, which read
  at protocol version 9. Use the overloads that take the protocol version.
- `Certificate.given_Decoder_Certificate`, which reads at protocol version 9; kept for code
  compiled against 1.5.0.
- `TransactionBody.requiredSigners`: use `guards`, or `keyHashGuards` to read the key hashes. The
  constructor, `apply` and `copy` of `TransactionBody` without the fields of protocol version 12,
  kept for code compiled against 1.5.0, and `txRequiredSignersL`: use `txGuardsL`.
- `StepError.UnsupportedPlutusVersion`: the builder attaches scripts of every version and no
  longer returns it.
- `PlutusParams`, `PlutusV1Params`, `PlutusV2Params`, `PlutusV3Params`, `PlutusV4Params`,
  `BuiltinCostModel.fromPlutusParams` and `CekMachineCosts.fromPlutusParams`. Use
  `MachineParams.fromCostModels`, which reads the cost model array of the protocol parameters.
- `UplcParser.stringChar`, `escapeSequence`, `decimalChar`, `octalChar`, `hexChar` and
  `unicodeChar`: they read a numeric escape as one `Char`. Use `UplcParser.stringLiteral`.

### Removed

The API that 1.5.0 and earlier releases deprecated. The JavaScript `new Emulator(...)` constructor
stays deprecated.

- `RewardsCalculation` and `StakeDistribution`: use `Emulator.pendingRewards` and `snapshots`.
- The 5-field constructor, `apply` and `copy` of `EmulatorInitialState`: start from
  `EmulatorInitialState.empty` and use the `with` methods, or the Java `Builder`.
- `clearAppliedTxs` of `Emulator`: start a new `Emulator` for an empty log.
- `StreamingEmulator.syntheticBlockHash`: the stream delivers real blocks, named by their header
  hash.
- `CekValue.VList`: nothing created it. Remove its case from a `match` on `CekValue`.
- `SIRHashCodeInRec`: it never worked.
- `scalus-verification` (experimental): `scalus.verify.lean.LeanExporter`, which nothing called.
  The Lean of a statement is the module `sbt leanExport` writes, over the programs of its tests.

### Fixed

- The compiler calls a method with no parameter list wherever the code names it. A local
  `def check: Unit` used as a statement was never called, and most other uses of such a method did
  not compile.
- A method with an empty parameter list beside another one, such as `def f()(x: A)`, compiles.
- `Unit` as a type argument, as in `Option[Unit]` or `List[Unit]`, has the `Data` form
  `Constr 0 []`; it did not compile, or failed at run time (#552).
- `ToData.derived` and `FromData.derived` work for a type with type parameters, such as `Box[A]`, and
  agree with the on-chain representation (#551).
- Two threads can compile copies of one script at the same time; it could throw
  `ArrayIndexOutOfBoundsException`.
- `==` and `hashCode` of `Data`, and so the `equalsData` builtin, overflowed the stack on data
  nested a few thousand levels deep, which a transaction can hold: they now recurse at most 128
  levels and continue below them from a list on the heap (#420).
- `BlockFile` decodes a block's transactions at the lowest protocol version of the block's era, as
  the node does, not at the version in the header, which may be one major version ahead: a valid
  Conway block whose header says 12 failed on the rules of 12.
- `listData`, `mapData`, `constrData`, `writeBits` and the multi-scalar multiplications fail for a list
  of another type, as Plutus does. They looked at the elements only, so an empty list of any type
  passed, and a script that the ledger fails succeeded (#589).
- `Data.Map(List.Nil)` in a contract compiled without the UPLC optimizer gives `mapData` an empty
  list of pairs. It gave an empty list of data, which `mapData` refuses on chain (#589).
- The flat decoder rejects a constant with type tags left over after its type, as Plutus does; it
  dropped them, so a malformed script passed as well formed (#558).
- `MissingRequiredDatumsValidator` lets a Plutus V4 script spend an output without a datum, as
  from V3 on; it flagged a missing datum.
- A redeemer repeated in the array form keeps only its last entry, as the ledger reads the array
  into a map; both were kept, and counted twice in `totalExUnits`.
- From protocol version 9 the assets of an output or a mint fail to decode with a zero amount, a
  policy without assets or a repeated key, and at every version when they are too big for the
  ledger's compact form, as in the ledger. Scalus dropped the first two, kept the last value of a
  repeated key, and had no size limit (#559).
- From protocol version 9 a repeated key fails in a block's auxiliary data and in a UTxO map. From
  Mary to Babbage, a transaction whose mint is empty, or has only zero amounts, decodes, without a
  mint (#559).
- `TxBuilder` reports `WrongCredentialType` for a script stake registration that states its
  deposit (tag 7) without the script, as the ledger needs the script; it built a transaction the
  ledger rejects.
- A transaction body decodes from an indefinite-length map, and with an empty input set, as the
  ledger decodes it; both failed. The ledger rejects a transaction without inputs in its UTXO rule,
  as `EmptyInputsValidator` does. A body without inputs, outputs or fee fails with a decoding
  error; without a fee it threw `NoSuchElementException`, and without inputs or outputs it decoded.
- A certificate's array must hold exactly the elements of its certificate, as the ledger's
  `decodeRecordSum` checks, and may have an indefinite length; the length was not checked, and an
  indefinite one failed.
- Builtins cost a string by its code points in semantics variants A to C, as Plutus does. A
  character above U+FFFF counted twice, so a script could run out of budget in Scalus only (#560).
- The JS emulator built a V4 debug script as a V3 one, whose hash differs, so it never replaced
  the release script.
- Auxiliary data in the array form `[metadata, scripts]` with an indefinite length failed to
  decode.
- Outputs, datum options, governance actions, DReps, relays, voting thresholds, rationals,
  protocol-parameter updates and Alonzo to Conway blocks decode from arrays and maps of an
  indefinite length, as in the ledger; they failed. A governance action, DRep, relay, set of voting
  thresholds, rational or block with an element too many fails, and so does an output with an
  unknown or repeated key. A value with assets decodes from an array of an indefinite length from
  protocol version 12; the ledger refuses it before that (#561).
- A byte or text string of an indefinite length holds only chunks of a definite length, as in the
  ledger; a chunk could itself be made of chunks.
- Text in metadata, relays, anchors and pool metadata must be valid UTF-8, in each chunk on its own,
  as in the ledger; an invalid byte was replaced by U+FFFD.
- `PlutusScript.isWellFormed` rejects a script with a constant whose type has more than 32 nodes
  or a `constr` with more than 1024 fields, as the ledger's deserialiser does (Plutus 1.70 from
  protocol version 11, 1.72 at every one). Scalus accepted them.
- From protocol version 11 (builtin semantics variants D and E), the integer arithmetic and
  comparison builtins fail on an integer argument outside -2^262143 to 2^262143 - 1, and most
  bytestring builtins on a bytestring argument of more than 65536 bytes, as in Plutus (`CInteger`,
  `CByteString`). Scalus ran them, so a script could pass in Scalus and fail on chain.
- The UPLC optimizer no longer removes an unused call of a builtin that the target's variant
  bounds, such as `addInteger` (D, E) or `sha2_256` (D to G); Plutus fails it over the bound.
- From protocol version 11 (variants D and E), `writeBits` fails on an input of more than 4096
  bytes, before it looks at the indexes, as in Plutus. Scalus ran it.
- At protocol version 12, a `case` on `Data` in a program of 1.1.0 fails, as in Plutus 1.71, where
  Scalus ran it.
- The flat decoder keeps a program version component too large for an `Int` as `Int.MaxValue`,
  where it wrapped it: `1.2^32.0` read as `1.0.0`, and a program with `constr` behind it failed to
  decode where Plutus decodes it (#419). The UPLC parser allows `constr` and `case` in a program of
  2.0.0, as Plutus does.
- A script whose Plutus Core version its language may not declare at the protocol version fails
  before it runs, where Scalus ran it (#425).
- `constrData` follows the index type of Plutus in each builtin semantics variant (#421). Before
  protocol version 11 it takes any integer, so a script can build a negative index, where it failed.
  From protocol version 11 it fails on an index of 2^64 or more, where it built the constructor.
  The optimizer no longer removes an unused `constrData`, `shiftByteString`, `rotateByteString` or
  BLS12-381 `scalarMul`, which can fail from protocol version 11.
- `Data.fromJson` and the upickle `Data` codec reject a constructor index outside 0 to 2^64 - 1,
  as cardano-api does. The Cardano Client Lib `Interop` reads an index of 2^63 or more as its
  value, where it saw a negative one, and `toPlutusData` rejects an index that CCL cannot hold.
- The UPLC pretty printer escapes string constants like `uplc convert`: `"`, `\` and control
  characters no longer give text that parses back to another string or does not parse. The parser
  reads `\&` as no character and numeric escapes above U+FFFF as one code point.
- `ExUnits.fee` and `MinTransactionFee` compute the fee exactly for units above the protocol limit,
  where they threw "Reduced fraction overflows Long". `FeesOkValidator` now rejects such a
  transaction with a fee error.
- The Merkle tree verifiers accepted values that nobody inserted (GHSA-9fh7-hwcw-32h4): the value
  behind an unused leaf in `MerkleTree`, `IncrementalMerkleTree` and `FrontierMerkleTree`, and the
  preimage of an internal node in the static `MerkleTree`. See Upgrading.
- `PlutusVM.evaluateScript` no longer throws `IndexOutOfBoundsException` when the result has a
  free variable inside `constr` or `case`. Like Plutus, PlutusV1 and PlutusV2 accept the result and
  PlutusV3 fails with `InvalidReturnValue`. `DeBruijn.fromDeBruijnTerm` now names such a variable
  `free<k>` instead of throwing (#474).
- Script contexts keep the ADA entry of an output value and of a V1/V2 fee when it holds zero
  lovelace, as the ledger does: such a value is now `{"": {"": 0}}`, where it was empty. This
  applies to `LedgerToPlutusTranslation` and to the Bloxbean `Interop` translator (#468).
- sbt plugin: `blueprint` now regenerates when only a dependency changes. Before, a Scalus upgrade
  that left the contract classes unchanged kept the old `plutus.json`, with the old script hash.
- A match on integer, bytestring or string constants compiled with the Scott or sum-of-products
  backend failed at run time: the lowering forced the comparison builtin.
- A bound constant pattern, `case n @ "a" =>`, keeps its name. A match on 5 or more constants
  compares them in source order; the order followed a hash before.
- A V3 script context has no donation when the donation is zero, in the Bloxbean `Interop` too, as in
  the ledger.
- `UnitInterval` and `NonNegativeInterval` convert to the nearest `Double`; the last digit could be
  wrong.
- A Plutus V4 script file has the type `PlutusScriptV4`: it was written as `PlutusScriptV3`, and could
  not be read.
- `BuiltinCostModel.fromJsonString` reads what `toJsonString` writes; it threw on a constant cost.
- The `vr` interpolator of the Term DSL keeps its arguments: `vr"o$j"` gave the variable `o`.
- `SIRType` converts the types of all builtins from UPLC, and `SIR.Let` accepts a single binding named
  `args`; both threw.

## 1.5.0 (2026-11-04)

### Highlights

- **Test forks and rollbacks in a unit test, with no devnet.** The Emulator now works as a small
  Cardano node: a mempool, real blocks, forks and rollback. dApp, wallet and indexer authors can
  check what their code does with a pending, dropped or rolled-back transaction, from Scala, Java
  or JavaScript.
- **Test staking, rewards and governance across epochs.** The Emulator runs the ledger's epoch
  boundary: stake snapshots, rewards, pool retirement, and the expiry, ratification and enactment
  of proposals. It is tested against 533 epoch transitions of the Haskell ledger.
- **Assert the node's own error names.** `Emulator.ledgerFailures(tx)` lists every ledger failure
  of a transaction by its cardano-ledger name, such as `MissingRedeemers`. A test can check that
  a bad transaction fails for the right reason, or port a Haskell ledger test as it is.
- **Run one compiled validator on many transactions.** The JIT compiles a script once, and
  `applyTo` runs it on each script context, with the CEK machine's result and budget. This suits
  indexers, chain replays and fuzzers.
- **Write a validator with two imports.** `scalus.cardano.onchain.plutus.v3.*` and `prelude.*` now
  also bring `OutputDatum`, the builtin data types and `Compile`.
- **Get the node's verdict on unusual bytes.** A deeply nested datum decodes, and a script with
  bytes after its program, or a string that is not UTF-8, fails as on chain.

### Upgrading

- The Emulator runs the epoch rules at each epoch boundary, with no off switch. A test that
  crosses two or more boundaries and asserts an absolute treasury, reserves or reward balance
  changes.
- `Context.testMainnet()`, `UtxoEnv.testMainnet()` and the JavaScript `Emulator.create` without
  `treasury` hold the mainnet treasury, not 0. Use `emulator.treasury` as `currentTreasuryValue`.
- The Emulator rejects a PlutusV3 transaction that spends and references one UTxO, and the
  proposals and votes that the ledger rejects, such as a vote by an unregistered DRep.
- `ProtocolParams.monetaryExpansion` and `treasuryCut` are `UnitInterval`, and
  `poolPledgeInfluence` is `NonNegativeInterval`; read them with `.toDouble`. Recompile a 1.4 jar
  that calls `ProtocolParams.copy` with named arguments: it fails with `NoSuchMethodError`.
- `GovState` is a case class, not an `Array[Dom.Element]`. Use `GovState.empty` and `==`.
- A positional pattern on `PoolsState`, `VotingState`, `EmulatorState`, `EmulatorInitialState` or
  the testkit `ImmutableEmulator` no longer compiles. Use the field accessors.
- `Block.hash` is the header hash. The old value is `block.header.headerBody.blockBodyHash`.
- `checkTransaction` reports `NotFound` for a transaction of an imported applied-tx log.
- Flat decoding (`decodeFlat`, `fromCbor`, `PlutusScript.program`) rejects bytes after the filler.
  Read a program that other bytes follow with `decodeFlatWithRemainingBytes`.
- `SubmitError.rule` is `PassedUnexpectedly` or `CollectErrors` where it was `IllegalArgument`.
- `UplcEvaluator` has a new abstract method, `applyTo`. An implementation outside Scalus must add
  it.
- `scalus-plugin` is no longer published for Scala 3.3.7. Use Scala 3.3.8 or 3.3.9.
- The API deprecated in 1.3.0 is removed. See Removed.

### Added

- Emulator chain: `ChainConfig.manual` keeps submitted transactions in a mempool until
  `produceBlock()`; `ChainConfig.instant`, the default, forges one block per submit.
  `txStatus(hash)` reports `Pending`, `Confirmed`, `Dropped`, `RolledBack` or `NotFound`.
- Forks and rollback: `produceBlock(on, txs)` forges a block anywhere in the block tree, chain
  selection takes the longest chain, and `rollback(n)` removes blocks. `ChainConfig.orphanTxs`
  sends orphaned transactions back to the mempool or drops them.
- `findUtxos(query, view)` reads the tip, the mempool or a `ChainView.Stable(depth)` block.
  `EmulatorBase.diff(from, to)` gives the `ChainEvent`s between two tips (experimental).
- `StreamingEmulator` streams the Emulator's real blocks, forks and rollbacks included.
- Epoch boundary: stake snapshots, the reward update and its payout, pool reaping, proposal
  expiry, ratification and enactment, and DRep expiry with dormant epochs.
  `ChainConfig.withPoolPerformance`, `withActiveSlotsCoeff` and `withBlockIssuer` set how pools
  earn.
- Governance: the Conway GOV rule, a `GovState` with proposals, votes, roots, the committee and the
  constitution, and committee hot keys and resignations. `EmulatorInitialState` takes
  `committee`, `committeeHotKeys`, `constitution` and `reserves`.
- `Emulator.ledgerState` returns the whole ledger state in the node's `NewEpochState` shape.
  `snapshots`, `pendingRewards`, `pendingRatify`, `govState`, `reserves` and `currentEpoch` read
  its parts.
- `Emulator.ledgerFailures(tx)` and `TransactionException.ledgerNames` give every ledger failure
  in the ledger's order, with the ledger's names.
- Java: `EmulatorJavaApi` gains `tryProduceBlock`, `tryRollback`, `getMempoolTxs`, `getDiff`,
  `getLedgerState` and `getLedgerFailureNames`. The new parameterless enums are Java enums.
- JavaScript: `Emulator.create` takes the chain, governance and reward options. The emulator gains
  `produceBlock`, `rollback`, `getTxStatus`, `awaitTx`, `getLedgerState` and `ledgerFailures`.
- AI agents in TypeScript projects: scalus.org serves `llms-ts.txt`, the npm README and
  `scalus.d.ts` in one file. The `scalus` Claude Code plugin (1.9.0) adds the `scalus:typescript`
  skill and loads its routing table in any project whose `package.json` depends on `scalus`.
- `ProtocolParamUpdate.applyTo(params)` applies a parameter update as the ledger enacts it.
- `BlockHeader.hash` and `Block.bodyHash(...)`.
- JIT: `UplcEvaluator.applyTo(args*)` evaluates a compiled script applied to constant arguments.
- `scalus.cardano.onchain.plutus.v3` re-exports `OutputDatum`, the builtin data types and
  `Compile`.
- `scalus-verification` (experimental): quantify over enums, lists, maps and `Data` encodings
  (`forAllData`, `forAllDataLimited`, `DataEncoding`), and over types that contain themselves.
  `Budget.Within(n)` proves a statement on the runs that end within `n` steps.
- Examples: the USDCx minting policy, recreated from its Plinth script (446 bytes against 483),
  and verified guarantees of the one-shot minting policy.

### Changed

- `StreamingEmulator` keeps up to `securityParam` blocks and delivers rollbacks. Its default
  `rollbackHorizon` is `Some(0)`, and `newEmptyBlock()` forges through `produceBlock()`.
- A script context error starts with the ledger's `ContextError` name, for example
  `InlineDatumsNotSupported: ...`.
- The `_3` library artifacts are built with Scala 3.3.9.
- `scalus.js` grows by about 83 KB for the chain features.
- Dependency updates: jsoniter-scala 2.41.6, jackson-databind 2.22.4, Yaci DevKit 0.4.7.

### Deprecated

- `RewardsCalculation` and `StakeDistribution`: use `snapshots` and `pendingRewards`.
- The `EmulatorInitialState` constructor, `apply` and `copy`: start from
  `EmulatorInitialState.empty` and use the `with` methods, or the Java `Builder`.
- `clearAppliedTxs`, `StreamingEmulator.syntheticBlockHash`, and the `initialAppliedTxLog` and
  `appliedTxLog` parameters (in the scaladoc only). Use `snapshot()`.
- `SIRHashCodeInRec`: it never worked.

### Removed

The API deprecated in 1.3.0. The JavaScript `new Emulator(...)` constructor stays deprecated.

- The `scalus.prelude` package-object forwarders (`===`, `asScalus`, `pow`, `log2` and the
  others): use the same names in `scalus.cardano.onchain.plutus.prelude`.
- The `scalus.builtin` aliases `G1Element`, `G2Element`, `MLResult` and the JavaScript
  `NodeJsPlatformSpecific`: use `scalus.uplc.builtin` and `scalus.uplc.builtin.bls12_381`.
- `Value.lovelaceAmount`: use `getLovelace`.
- `CaseDataBranchError`: use `CaseDataNonConstrError` or `CaseIndexOutOfBounds`.
- `TallyingBudgetSpenderLogger.getLogsWithBudget`: use `traces`, or `getLogs` for the text.
- `VarUInt`: use `Pointer.toBytes` and `Pointer.parseFrom`.
- The `DelegationState` maps `rewards`, `deposits`, `stakePools` and `dreps`, and its 4-map
  constructor and `apply`: use `accounts`.
- The 4-argument `UtxoEnv` and the 6-argument `StakeCertificatesException` constructors and
  `apply`.
- `StakeCertificatesMutator`, `StakePoolCertificatesMutator` and `VotingCertificatesMutator`: use
  `CertsMutator`.
- `EmulatorState.datums` and the testkit `ImmutableEmulator.apply` with decoded `datums`: use
  `binaryDatums`.
- bloxbean `StakeStateResolver.resolveForTx(tx, epoch, defaultDeposit)`: use
  `resolveForTx(tx, slot)`.

### Fixed

- The Emulator checks what the ledger checks and it missed: a repeated VRF key at protocol version
  11, a pool metadata hash over 32 bytes, the Byron attributes of the collateral return, the
  output size as the ledger writes it, Byron `attributesSize`, and the reference-script limits of
  a block (1 MiB) and of the mempool (200 KiB).
- The Emulator keeps the ledger's bookkeeping: `State.deposited`, `DRepState.delegates`, DRep
  expiry and the committee state.
- Moving the slot back before a boundary that no block crossed restores the donations it moved.
- `Data` CBOR decoding, encoding and `serialiseData` have no nesting limit, as in Plutus.
  Metadata and native scripts stop at 1000 levels with an error, not a stack overflow.
- The flat decoder reads a `data` constant as its first CBOR item and rejects a `string` that is
  not UTF-8, as Plutus does. Its errors show the bytes around the failure.
- `PlutusScriptEvaluator` names a script it cannot decode, and the Emulator rejects it in phase 1.
- The compiler accepts a case class with a one-field wrapper of a `List`, such as `Varargs`, and
  `Validator` objects under `-Yexplicit-nulls`.

## 1.4.1 (2026-10-26)

### Highlights

- **Try the UPLC JIT compiler.** It is now published as `org.scalus::scalus-uplc-jit-compiler`
  (experimental), for hot evaluation loops on the JVM.
- **Evaluate faster with less memory.** The CEK machine takes 31% less time on the Plutus
  use-case scripts and allocates 62% less. Budgets and errors do not change.
- **Reuse a decoded script and a built machine in JavaScript.** `new PlutusVM(options)` and
  `uplc.decodeProgram` remove about 114 µs of setup from each evaluation.
- **Get the node's answer on `Data` maps and odd transactions.** `Data` equality sees map order,
  and transactions without the `isValid` flag decode, as on cardano-node 11.1.3.

### Upgrading

- `equalsData` and `Data` equality compare `Data.Map` entries in order, as Plutus does. Scala code
  that compares `Data` maps with `==` now sees the order.
- `scalus-verification` (experimental): `Tactic.run` takes `earlier: Option[Kept] = None`,
  `Tactic.restore` returns `Either[String, ExecutionResult]`, and `UplcBlaster.Artifact` has a new
  field `read`.
- Recompile code that calls `LeanProofs.check(statement)` against 1.4.0.

### Added

- The experimental JIT is published. `UplcEvaluator.run` returns the budget and logs of a script
  whose result is a function. `UplcCompiler.compile` and `JIT.jitUplc` take the protocol version.
- JavaScript: `new PlutusVM(options)`, `uplc.decodeProgram`, `new Program` and `Program.toFlat()`.
  `vm.evaluateScript` and `evaluator.evaluateScript` take a `Program`.
- `UplcBlaster` quantifies over `String`, and `equal` compares `ByteString` and `String` values.
- Kept proof results survive an update of Blaster or of the Lean library.
- `DeBruijnedProgram.fromCborPrefix` reads a program from the start of the input.

### Changed

- The CEK machine is 31% faster and allocates 62% less (1506 KB to 573 KB per evaluation).
- The inliner no longer takes quadratic time on deep terms; the examples compile about 15% faster
  to the same bytes.
- `scalus-verification` pins Lean-blaster `main` at `6c27ff9`.

### Deprecated

- `CekValue.VList`: Plutus has no list of non-constant values.

### Fixed

- `Interval.intersection` and `hull` order lower bounds that share a time, and `isNever` is true
  for an empty interval such as `(5,5]`.
- `Math.log(x, 1)` fails with a message instead of looping.
- UtxoCell keeps the beacon in the cell, and `UtxoFlow.define` reads script parameters from the
  closure, not from the datum.
- Example validators: `LotteryValidator`, the payment splitters, Vault, Groth16, Betting,
  `OracleValidator` and `PubKeyValidator` close double-satisfaction and token-stripping holes.
- `mkCons` fails for a non-constant head, as Plutus does. The plugin rejects
  `@UplcRepr(SumBuiltinList(UplcConstr))`.
- `Term.~=~` compares the number of `Constr` fields and `Case` branches.
- `Transaction.fromCbor` accepts a transaction without the `isValid` flag, and `maxTxSize` counts
  the size without it.
- A `HardForkInitiation` to a major version above 12 fails to decode, as in the ledger.
- The flat decoder rejects a `constr` tag or variable index that does not fit, as Plutus does.
- `PlutusScript.isWellFormed`, `program` and `deBruijnedProgram` read a script as
  `deserialiseScript` does: bytes after a V1 or V2 byte string are ignored, bytes after the program
  are rejected (#397).

## 1.4.0 (2026-10-20)

### Highlights

- **Get the node's signature verdicts.** On the JVM, Ed25519, secp256k1 and BLS12-381 run on the
  same C libraries as cardano-node, at the same commits. Ed25519 verification is also faster,
  30 µs against 52 µs.
- **Trust the Emulator on staking and treasury.** Withdrawals, delegation targets, the treasury,
  pool updates, pointer addresses and the bytes of datums and native scripts now behave as on
  chain. A test that passes is closer to a transaction that passes on a node.
- **Plug the Emulator into a JavaScript SDK.** The JavaScript Emulator gains what a Lucid
  Evolution provider needs: parameter overrides, rewards, the treasury, a wall clock and datums.
- **Prove properties of a compiled validator.** The new `scalus-verification` module (experimental)
  states properties in Scala and proves them against the compiled UPLC with Lean.
- **Evaluate many transactions faster.** `TxEvaluator` and `ScriptCache` reuse cost models and
  decoded scripts: 17–25% saved on recorded Midgard requests.

### Upgrading

- On the JVM, Ed25519, secp256k1 and BLS12-381 need the `scalus-crypto-jni` native library: Linux
  with glibc 2.34+, macOS 11+ (arm64) or 10.15+ (x64), or Windows x64. Elsewhere, including
  Alpine/musl, they throw `IllegalStateException`.
- `DatumOption` is a sealed trait, and `Inline` keeps its original CBOR. Two inline datums with
  the same `Data` and different bytes are not equal; use `contentEquals`. `EmulatorState.datums`
  and `ImmutableEmulator.datums` are `binaryDatums`.
- `Script.Native` keeps its original CBOR. Replace `Cbor.decode(bytes).to[Script].value` with
  `Script.fromCbor(bytes)`.
- `DelegationState` stores one `ConwayAccountState` per account in `accounts`.
- `UtxoEnv` has a fifth field, `treasury`. The old 4-argument forms and `Context.validate` use a
  treasury of 0, so they reject a non-zero `currentTreasuryValue`.
- `StakeCertificatesException` has two new fields.
- The V3 on-chain `Constitution` is a case class. Wrap the script hash in a
  `GovernanceAction.NewConstitution`.
- `CekValue.VBuiltin` keeps the arguments of a partly applied builtin.
- `Coin`, `MultiAsset`, `Value` and deposit arithmetic throw `ArithmeticException` on overflow.
- Pointer addresses use the CIP-19 byte order, so a pointer with a slot or index of 128 or more
  is a different address. An address with bytes after its pointer fails to decode.
- The Emulator rejects what a node rejects: a delegation to an unregistered pool or DRep, a wrong
  `currentTreasuryValue`, a withdrawal from a key-hash account with no DRep delegation (from
  protocol version 10), over 200 KiB of reference scripts, and a wrong proposal deposit.
- A drained reward account stays registered with balance 0.
- The fee of a pool registration, update or retirement rises by about 100 bytes per signing key.
- The API deprecated in 1.2.0 or earlier is removed. See Removed.

### Added

- JavaScript Emulator for SDK providers: `protocolParams`, `treasury`, `clock: "wall"`,
  `addRewards`, `getAccount`, `getTreasury` and `Utxo.script`.
- `Emulator.addDatum` and `ImmutableEmulator.withDatum`; the Scala Emulator gains `addRewards` and
  `treasury`.
- JavaScript `TxEvaluator` and `ScriptCache` (also on the JVM `PlutusScriptEvaluator`).
- `scalus-verification` and `scalus-verification-scalatest` (experimental): `Props`, the
  `UplcBlaster` tactic, and `LeanProofsSuite` for ScalaTest.
- `Spec.expects`, `Spec.ensures` and `ensuring` state a contract that the compiler erases.
- The `scalus` Claude Code plugin loads its routing skill at session start.
- `TxBuilder.updatePool(cert)`, and balancing and validation overloads that take a `CertState` or
  the treasury.
- `DatumOption.Inline.fromCbor`, `fromBinaryData`, `Script.Native.fromCbor` and
  `Script.fromCbor`.
- `Address.fromBytes(bytes, protocolVersion)` and the lenient address readers.
- bloxbean `StakeStateResolver.resolveForTx(tx, slot)` and `treasuryAt(epoch)`.

### Changed

- Script evaluation is 13–15% faster on the JVM and up to 19% faster in JavaScript on recorded
  Midgard replays.
- `CertsMutator` applies withdrawals, then certificates in transaction order, as the ledger does.
- JavaScript `Emulator.create` throws a `TypeError` for every invalid option.
- The UPLC parser and the flat decoder reject a `value` constant that is not canonical, as Plutus
  1.66 does.
- The conformance tests run on the Plutus 1.70.0.0 corpus: 1009 cases, none skipped.
- Dependency updates: cardano-client-lib 0.7.3, Yaci DevKit 0.4.6, BouncyCastle 1.86,
  jsoniter-scala 2.41.2, sttp client4 4.0.27, fs2 3.14.0, cats-effect 3.7.1, slf4j 2.0.20,
  jackson-databind 2.22.3, magnolia 1.3.24.

### Deprecated

- The `scalus.builtin` aliases and the `scalus.prelude` forwarders: use `scalus.uplc.builtin` and
  `scalus.cardano.onchain.plutus.prelude`.
- `Value.lovelaceAmount`: use `getLovelace`.
- `VarUInt`: use `Pointer.toBytes` and `Pointer.parseFrom`. It now writes the most significant
  group first.
- `StakeCertificatesMutator`, `StakePoolCertificatesMutator` and `VotingCertificatesMutator`: use
  `CertsMutator`.
- The `DelegationState` maps, the 4-argument `UtxoEnv`, the 6-argument
  `StakeCertificatesException`, `EmulatorState.datums`, the 9-argument `ImmutableEmulator.apply`,
  and `StakeStateResolver.resolveForTx(tx, epoch, defaultDeposit)`.

### Removed

The JavaScript `new Emulator(...)` constructor and the `Scalus` exports stay deprecated.

- V3 `TxInfo.findOwn*`: use `findInput`, `findDatum`, `findOutputsByScriptHash` and the others.
- V3 `TxInfo.getValidityStartTime`: use `validFromOrFail(message)`.
- V3 `Utils.getAdaFromOutputs` and `getAdaFromInputs`: use `TxInfo.valuePaidTo` and
  `valueSpentFrom`.
- `List.single` and `PairList.single`: use `singleton`.
- The `SIR` extensions `toLoweredValue` and `lowerToUplc`: use `toUplc`.
- The `Ordering[ExUnits]` given: use `fitsWithin` or `exceeds`.
- `scalus.compiler.sir.BooleanOptimizer` and `StaticArgumentTransformation`: use
  `scalus.compiler.sir.transform`.
- JavaScript `Emulator.getUtxosForAddress`, `getAllUtxos`, `withState`, `withAddresses` and the
  `EmulatorInitialState` type: use `getUtxos` and `Emulator.create`.
- `G1Element.apply(P1)`, `G2Element.apply(P2)` and `MLResult.apply(PT)`, with no deprecation
  first: blst-java is gone. Use `G1Element(ByteString)` or the builtins.

### Fixed

- The Emulator's value-conservation check summed `Long`s, so a sum past `Long.MaxValue` could
  create ADA from nothing. It now sums exactly.
- Ed25519, secp256k1 and BLS12-381 give the node's verdicts on every platform. Before, the JVM
  and JavaScript accepted some Ed25519 signatures that the node rejects.
- Builtins match Plutus at their edges: `verifyEcdsaSecp256k1Signature`, `hashToGroup`,
  `scalarMul`, `sliceByteString`, and BLS on Scala Native and JavaScript.
- `verifyEd25519Signature` is costed by the signature in semantics variant A.
- Pointer addresses decode as a node decodes them at the transaction's protocol version.
- The Emulator applies certificates in order, refunds stake deregistrations, accepts pool
  updates, rejects a reward withdrawn twice, and takes only collateral from a phase-2-invalid
  transaction.
- JavaScript `balancer.balanceTx` prices the signatures of withdrawals, certificates and votes.
- Inline datums and native scripts in a non-minimal encoding keep their bytes and hash.
- Native scripts with indefinite-length arrays decode; a wrong-size array is rejected.
- From protocol version 9, a repeat in a transaction set or map fails to decode, as on a node.
- Spending and referencing one UTxO follows the ledger at each protocol version, and its
  reference script is counted once in the fee.
- A V3 `UpdateCommittee` action lists members and the quorum as the node does.
- `snapshot()`, `fromEmulator` and `toEmulator` keep fees and donations.
- `.toData` on an enum case (#377), and an inline trait method next to a computed argument,
  compile.

## 1.3.0 (2026-09-28)

Scalus 1.3 balances transactions from JavaScript, evaluates scripts two to three times faster from
CBOR, and corrects Plutus cost-model and 64-bit tag handling.

### Added

- `balancer.balanceTx` settles a transaction's execution units, fee, and change together in
  JavaScript. Coin selection and change placement stay with the caller. **Experimental.**
- A CBOR-first JavaScript API: `uplc.applyParamsToScript`, `evaluator.evaluateScript`, and
  `evaluator.evaluateTx`, with `EvaluationOptions` records and a per-transaction budget.
- Protocol version 12 (Dijkstra) support, including `case` on `Data.Constr` when targeting it.
- `scriptHash`, `dataHash`, `ExUnits.toJSON()`, CIP-30 `[input, output]` UTxO decoders, and
  `Utxo.withScriptRef` for Lucid's `Script` shape.
- `PlutusScriptEvaluationError` carries the redeemer, script hash, logs, and the failing script's
  arguments. `FlatDecodingError` is public and is the only error flat decoding raises.

### Changed

- Evaluating scripts decoded from CBOR is **2.5–3.1x faster** on the JVM and **30–50% faster** in
  `scalus.js`. De Bruijn conversion is **3.5–3.8x faster** on larger programs.
- Building a `Value` from 1,295 assets in JavaScript drops from **337 ms to 3.6 ms**.
- `scalus.js` is **21% smaller** minified: the IANA timezone database is no longer linked in.
- **Breaking:** `PlutusScriptEvaluator` in `EvaluateAndComputeCost` mode enforces the transaction's
  `maxTxExecutionUnits`, so an over-budget transaction fails at build time, not on submission.
- **Breaking:** a cost parameter the supplied model does not reach is `Long.MaxValue`, as in Plutus,
  so an incomplete model cannot run. Supply the full model for your protocol version.
- **Breaking:** `Utxo.toCbor()` writes CIP-30 `[input, output]` instead of a one-entry map;
  `fromCbor` still reads both.
- **Breaking:** `Language.PlutusV4` is a Dijkstra (PV12) language, as in Plutus
  `ledgerLanguageIntroducedIn`.
- Script failures name the redeemer and script hash. Every other JavaScript evaluation failure is a
  native `Error`, and unreadable input is a `TypeError`.
- Traces no longer carry a budget suffix; per-trace budgets are in `ProfilingData.traces`.

### Deprecated

- The `Scalus` namespace object, `applyDataArgToScript`, `evaluateScript`, `evaluateScriptProfile`,
  and `evalPlutusScripts`. Use `uplc` and `evaluator`; `evalPlutusScripts` becomes
  `evaluator.evaluateTx`.
- `CaseDataBranchError` and `TallyingBudgetSpenderLogger.getLogsWithBudget`.

### Removed

- `VanRossemNewBuiltinCosts`. Its fallback was the defect: an incomplete cost model ran on reference
  costs instead of refusing to run.

### Fixed

- Matching on `Data` at protocol version 11 compiled to a `case` on a `Data` scrutinee, which a van
  Rossem node rejects. Tests and the Emulator passed while the script failed on chain. It now lowers
  through `chooseData`. **Affected script hashes change.**
- PV11 cost models were read by count, so half of a 332-parameter model was dropped, and a
  governance-set cost of exactly `300_000_000` was replaced by Scalus's own reference value.
- `Data` constructor indices and CEK constructor tags are unsigned 64-bit. Above 2^63,
  `serialiseData` produced a different hash than a node, and `constr` selected a live branch where a
  node answers `MissingCaseBranch`.
- Scripts with out-of-scope variables are rejected before evaluation, as the ledger rejects them.
- JavaScript exports survive destructuring: `const { evalPlutusScripts } = Scalus` no longer throws,
  which is how `@lucid-evolution/scalus-uplc` calls them.
- JavaScript rejects a `bigint` past 64 bits instead of silently wrapping it, and reads a `number`
  where a `bigint` is declared when it is a safe integer.

## 1.2.1 (2026-09-14)

npm-only release: it relaxes the Node floor and changes no Scala code.

### Changed

- The npm package requires Node 18 or newer, down from the Node 20 floor 1.2.0 shipped with. The
  floor came in with the browser bundle, whose crypto now resolves through `globalThis.crypto` -
  absent on Node 18. Nothing on the evaluation path reaches it: every Plutus crypto builtin is a
  pure-JS `@noble/*` implementation, and `globalThis.crypto` is used only by noble's `randomBytes`,
  which hashing and signature verification never call. Measured on Node 18.20.4 with
  `globalThis.crypto` undefined: `sha2_256`, `sha3_256`, `keccak_256`, `blake2b_256`,
  `verifyEcdsaSecp256k1Signature`, `verifySchnorrSecp256k1Signature`, `bls12_381_G1_uncompress`,
  G1 compress round-trip and `bls12_381_G1_add` all return results byte-identical to Node 22, and
  the full JavaScript Emulator suite passes.

## 1.2.0 (2026-09-12)

Scalus 1.2 makes generated validators smaller, ordered collections faster, and contract APIs safer.
It also brings a self-contained Emulator and streaming blockchain APIs to JVM and JavaScript.

### Added

- Safe on-chain APIs for unique lookups, validity bounds, whole-value checks, NFT checks, tagged
  payments, explicit rounding, and credential extraction.
- A complete Emulator provider with stable error codes, per-redeemer budgets, filtered UTxO
  queries, and rollback-aware subscriptions.
- `List.insertionSort` for very small bounded lists, plus `isSorted`, `isStrictlyAscending`, and
  comparator-based sorting.
- `SortedMap.fromLargeList` for lists that may be long or attacker-controlled.
- Blockchain streaming adapters for the standard library and fs2.
- All eight UPLC-CAPE benchmarks, with reproducible script-size and execution-budget measurements.
- Scala 3.9.0 support alongside 3.3.7, 3.3.8, and 3.8.4.

### Changed

- `List.sort` is now a stable natural merge sort. At 64 ordered items, worst-case execution fees
  fall **84%**, from 894,051 to 141,105 lovelace.
- `SortedMap.fromList` is **28x cheaper** at 64 ascending keys. This reduces measured `Value`
  construction costs by 11–13%.
- Common subexpression elimination and common context extraction now reuse repeated code in the
  smallest safe scope. Fee-aware decisions save another 514 bytes across the 23-contract release
  benchmark. See [measurements](docs/design/cse-measurements.md).
- The Scalus compiler tag now has **zero execution cost**, saving 300 memory units and 48,000 CPU
  units per run. **All release script hashes change.**
- The npm package now runs in browsers without Node crypto polyfills and requires Node 20 or newer.
  Ledger values use typed handles with `toObject()` instead of raw CBOR.
- **Breaking:** design-pattern callbacks now return `Unit`; `TxInfo.redeemers` is now an
  `AssocMap`; invalid `GovAction` and `ProposalProcedure` orderings were removed.
- **Breaking:** the JavaScript Emulator uses hex identifiers and `undefined` for missing values.
  Direct Scala.js users must migrate `SlotConfig` to the shared `Long`-based API.

### Deprecated

- Misnamed `TxInfo.findOwn*` methods, `getValidityStartTime`, and ADA-only input/output sums. Use
  the renamed `TxInfo.find*`, `validFromOrFail`, `valuePaidTo`, and `valueSpentFrom` APIs.
- `List.single`, `PairList.single`, and legacy JavaScript Emulator constructors and query methods.

### Fixed

- PlutusV1/V2 scripts now declare the correct UPLC version and avoid unsupported syntax on older
  protocol versions.
- Script-context ordering, redeemer lookup, voter/proposal indexing, and pointer-address staking
  credentials now match the Cardano ledger.
- Example validators now prevent token stripping and reject missing validity bounds.
- CommonJS `require("scalus")` works again, evaluation failures extend `Error`, and TypeScript
  declarations are generated from compiler metadata.
- Equality for `DCert` and PlutusV1 `ScriptPurpose`, pattern fallbacks, CEK value discharge, ledger
  decoding, and Plutus-compatible names were corrected.
- Preprod protocol parameters were updated to epoch 310.

## 1.1.1 (2026-08-25)

### Fixed

- `ByteString.toHex` is a plain `def` again. As a `@threadUnsafe lazy val` it cached a hex
  `String` twice the size of the bytes on every instance that was ever printed or encoded (about
  3x memory amplification), and that initialization is not safe under concurrent access.
  `@threadUnsafe` is gone from every remaining `lazy val` (#349, #350)
- `ShelleyPaymentPart.toHex` and `ShelleyDelegationPart.toHex` returned the hex wrapped in
  literal double quotes, because both went through `ByteString.toString`

### Performance

- `PlutusScriptEvaluator` passes the `TransactionHash` to `evalScript` instead of a pre-encoded
  hex string. The base path never reads it, so every redeemer of every fee-balancing pass paid
  for a hex `String` that only the custom `evalBudget` hook uses. The public callback type is
  unchanged
- `TypeScheme.arity` and `TypeScheme.numTypeVars` are plain eager `val`s. As `lazy val`s they
  compiled to a volatile field with a type test and an unbox on every read, on the per-node hot
  path of the UPLC optimizer (~277ns vs ~874ns per 1024 steady-state reads)

### JavaScript (npm `scalus` 1.1.1)

The npm package is published again after 0.18.1, and now carries the same version number as the
JVM libraries. What changed for JavaScript users since 0.18.1:

- **Protocol version 11 (van Rossem) is the default** for `Scalus.evaluateScript` and
  `Scalus.evalPlutusScripts`. Version 0.18.1 defaulted to PV10 (Plomin), so execution budgets
  differ. Pass `protocolMajorVersion` to `evalPlutusScripts` to select another version
- **`scalus.js` is a self-contained ES module** with the `@noble/*` crypto dependencies inlined.
  A browser loads it directly from `<script type="module">`; the old CommonJS shim no longer
  works. `require("scalus")` now fails with `ERR_PACKAGE_PATH_NOT_EXPORTED`, so CommonJS callers
  need `await import("scalus")`
- **`Emulator.withAddresses` funds each address with 10 000 ADA** when `lovelacePerAddress` is
  omitted. It funded 10 000 lovelace before, which is below min-ada, and both the README and the
  type declarations promised 10 000 ADA. The JVM `Emulator.withAddresses` already used 10 000
  ADA. This fix landed after the `v1.1.1` tag, so it reached the npm bundle only, not the Maven
  `scalus_sjs1` 1.1.1 artifact
- **`scalus.d.ts` matches the runtime again**: `ExUnits`, `Result` and `Redeemer` are declared as
  top-level exports (they were never members of `Scalus` at runtime), and the declarations gained
  the `Emulator` constructor's `initialStakeRewards` argument, the
  `submitTx(tx, debugScripts)` overload, and the `SlotConfig` fields

## 1.1.0 (2026-08-21)

### Added

- **Mutual recursion for top-level `def`s** in `@Compile` objects. Local mutual recursion inside
  a `compile {}` block now reports a clear error (`LocalMutualRecursionNotSupported`) instead of
  failing obscurely
- **UPLC source map**: full profile reports (`SCALUS_PROFILE=full`) now include
  `<scriptHash>-<tag>-<index>.uplc.json` – the pretty-printed UPLC of the script plus spans
  mapping the text back to Scala source positions and function names, indexed in
  `profile-manifest.json` as format `"uplc"`. Consumed by the Scalus Profile VS Code extension
  0.3.0 (compiled UPLC view with bidirectional cursor sync)
- Profile reports carry derived on-chain fee columns (lovelace/ADA per row)
- `plutus.v1.Value.containsAtLeast` – "does this value cover every asset of the other one", with
  the exact semantics of the CIP-153 `valueContains` builtin on canonical values, on every
  protocol version
- `plutus.v1.Value.insertCoin(cs, tn, amount)` – set one coin's amount (REPLACES, unlike `+`;
  zero deletes the coin), with the exact semantics of the CIP-153 `insertCoin` builtin, on every
  protocol version; lowers to that builtin at PV11
- `plutus.v1.Value.hasOnly(cs, tn, amount)` – "the tokens under this policy are exactly
  `{tn -> amount}`"; one `equalsData` on the policy's token map, ~35% cheaper in fee than the
  equivalent `tokens(cs) === SortedMap.singleton(...)`, portable to every protocol version
- `plutus.v2.OutputDatum.inlineOrFail[A]` (with an optional message overload) – decode an inline
  datum or fail, replacing the usual match boilerplate; `inline`, so calling it on a receiver
  statically known not to be inline is a compile error
- `ExUnits.fitsWithin` / `ExUnits.exceeds` – component-wise budget comparison matching the
  ledger's `pointWiseExUnits`
- **AI-assisted development**: scalus.org now serves llms.txt artifacts for coding agents –
  `llms.txt`, `llms-full.txt` (all docs as one file), `llms-examples.txt` (21 example
  contracts), and a version-pinned `llms-api.txt` API cheatsheet generated by the new
  `llmApiGen` sbt task. The Scalus skills (contract, contract-test, local-development,
  optimize-contract, smart-contract-security-review) ship as a Claude Code plugin:
  `/plugin install scalus@scalus`

### Performance

- **Self-application recursion** replaced the Z combinator in the recursion encoding: Knights
  benchmark -19.8% mem / -16.1% cpu, CAPE fibonacci_25 fee -23%, typical validators -4..12% cpu,
  smaller scripts
- **Static-argument transformation** (under `optimizeUplc = true`): loop arguments that never
  change are no longer re-passed; example corpus average -7.5% mem / -5.2% cpu, with recursive
  folds over constant context improving far more
- The SIR-to-UPLC lowering now runs through one unified pipeline (`sir.toUplc`, `lowerToUplc`
  and `CompiledPlutus` all route through it)
- Generated UPLC differs from 1.0.0: script hashes and pinned budgets change on upgrade.
  `Options.plomin` (PV10) still reproduces pre-van-Rossem output

### Deprecated

- `given Ordering[ExUnits]` – execution units are only partially ordered and the lexicographic
  ordering is wrong for budget checks; use `fitsWithin`/`exceeds`. Also fixed:
  `ExUnitsTooBigValidator` compared totals with that ordering and could accept a transaction
  over the CPU cap
- `SIR.toLoweredValue` and `SIR.lowerToUplc` – use `sir.toUplc` (the unified pipeline)

### Removed

- `EvaluatorReportConfig.profileThreshold` and `SCALUS_PROFILE_THRESHOLD` (never implemented)

### Changed

- **PV11 Value builtins (CIP-153).** At `targetProtocolVersion >= vanRossemPV`,
  `plutus.v1.Value` operations (`quantityOf`/`getLovelace`, `+`, `-`, `*`, `negate`, and the new
  `Value.containsAtLeast`) lower to the CIP-153 builtins – ~13-75x cheaper per operation.
  Behavior change: the builtins validate canonical form (strictly ascending keys, no zero
  amounts, no empty inner maps, keys <= 32 bytes, amounts within the signed 128-bit range) and
  fail on
  malformed values that the portable lowering tolerated; `unionValue`/`scaleValue` fail on
  128-bit overflow. Opt out with `Options.valueBuiltins = false`.
- `plutus.v1.Value.withoutLovelace` now deletes the `(adaPolicyId, adaTokenName)` coin (via
  `insertCoin(ada, ada, 0)`, lowering to the CIP-153 `insertCoin` builtin at PV11) instead of the
  whole empty-policy entry. Identical for ledger-shaped values; a non-ada token sitting under the
  empty policy now survives.
- The `scalus-testkit`-published `Value` generator (`plutus.v1.ArbitraryInstances.genAmount`) now
  draws token quantities from `+-(2^64)` instead of `+-(2^128)`, so generated values stay inside
  the CIP-153 quantity range; property tests that scale a generated `Value` must bound their
  factor to match
- **BREAKING (`scalus-sbt-plugin`)**: the sbt 1.x baseline is now **sbt 1.9.0**, up from 1.5.8.
  Consumers on sbt 1.5-1.8 must upgrade to sbt 1.9.0 or later. The plugin's shared-source shim
  moved to `sbt2-compat` 0.2.0, which itself requires sbt >= 1.9. The sbt 2.x axis is unchanged.
- Dependency refresh: BouncyCastle 1.84 -> 1.85.2 (20+ CVE fixes, incl. CVE-2026-14682),
  borer 1.16.2 -> 1.17.0, jsoniter-scala 2.38.16 -> 2.40.1, magnolia 1.3.21 -> 1.3.23,
  sttp client4 4.0.25 -> 4.0.26, dotty-cps-async 1.3.3 -> 1.3.4

### Fixed

- **AMM example**: two pools with identical parameters shared a script hash and LP policy,
  making LP tokens fungible across pools (mint cheap in one, redeem against a better reserve
  ratio in another). Each pool is now identified by a one-shot seed UTxO and a POOL NFT, with
  an explicit Init/Close lifecycle, and the LP token name is pinned in the mint check
- **EditableNft example**: the mint policy now pins the minted value to exactly the ref/user
  pair (extra tokens could ride along), requires the reference output to hold only the ref
  NFT, and burn is an exact-pair burn (burning just the user NFT orphaned the ref NFT forever)

## 1.0.0 (2026-07-30)

First stable release. `scalus-core`, `scalus-cardano-ledger` and
`scalus-bloxbean-cardano-client-lib` form the MiMa-checked stable API surface.
Migration guide: https://scalus.org/docs/get-started/migrating-to-1.0

### Fixed

- generated-name collisions in SIR lowering (prefix+counter conflation) and in the
  pattern-matching compiler (two matches on one source line) that could silently capture variables
- Transparent TypeVar conversions are checked against the registered byte shape instead of
  blindly relabeled; unknown shapes raise a positioned compile error

## 1.0.0-M2 (2026-07-30)

### Added

- `ScalusTest.runWithProfileReport` – profiling reports for direct UPLC evaluation, not just
  ledger-driven runs
- `YaciConfig.imageTag` and `YaciConfig.startupTimeoutSeconds`

### Changed

- **BREAKING**: profile rendering moved from `PlutusScriptEvaluator` internals into
  `scalus.uplc.eval.ProfileReportWriter` (removed classes were implementation-private)
- Yaci DevKit devnet defaults to `bloxbean/yaci-cli:0.12.0-beta5` in companion node mode – a
  protocol version 11 (van Rossem) node that runs PV11-compiled scripts
  (bloxbean/yaci-devkit#184, #185)
- dependency updates: yaci 0.4.5

### Fixed

- `BlockfrostProvider.localYaci` anchors slot-zero time on the chain's latest block instead of
  the Yaci admin `startTime`
- the testkit waits for the yaci-store index to reach the node tip before tests start
  (fixes "All inputs are spent" right after devnet startup)

## 1.0.0-M1 (2026-07-28)

First milestone of the 1.0 line. Protocol version 11 (van Rossem) is the default compile and
evaluation target, all previously deprecated API is removed, and `scalus-core`,
`scalus-cardano-ledger` and `scalus-bloxbean-cardano-client-lib` become the MiMa-checked stable
surface. Migration guide: https://scalus.org/docs/get-started/migrating-to-1.0

### Added

- Java-friendly Emulator API: Java collection accessors, `*OrNull` lookups, `SubmitResult`,
  `CompletableFuture`-based async methods, `EmulatorInitialState.builder()`
- `FlatCodec`/`Flats` Java facade for the flat codec with static encode/decode helpers and named
  `Flat` instances

### Changed

- **BREAKING**: `scalus.serialization.flat` package object converted to top-level definitions –
  source-compatible, but binary names changed
- **BREAKING**: `SIRVersion` bumped to 6.0 (`TypeVar` `optId` codec fix) – recompile precompiled
  SIR modules
- **BREAKING**: protocol version 11 (van Rossem) is now the default compile and evaluation
  target – every script hash changes; budgets drop ~30% and scripts shrink ~20%; use
  `Options.plomin` to reproduce pre-PV11 output
- Cardano protocol parameters updated: mainnet epoch 645, preprod 303, preview 1370
- ledger rules accept the van Rossem batch6 builtins on PlutusV1/V2/V3 at PV11

### Removed

- all previously deprecated API: `ReprTag`, top-level `scalus.ScalusDebug` and
  `scalus.CompileDerivations` aliases, `w7l`
- legacy experimental `scalus.bloxbean.TxEvaluator` – use `ScalusTransactionEvaluator` or
  `PlutusScriptEvaluator`
- the `multiIndexArray` builtin – a Scalus invention that no Plutus release implements; scripts
  using it could not decode under real Plutus tooling. Use `indexArray` per element

### Fixed

- `BlockfrostProvider.findUtxos` resolves reference scripts (previously `scriptRef` was always
  `None`, breaking reference-script fee calculation and UTxO selection); resolved scripts are
  hash-verified and cached per provider
- `PlutusVM` factories and `PlutusScriptEvaluator` now respect the target protocol version when
  selecting builtin semantics
- PlutusV1/V2 `Case`/`Constr` CEK step costs fell back to a ~300M placeholder instead of the
  Plutus reference values
- `List.at`/`!!` rejects negative and past-the-end indices on-chain, matching JVM semantics

## 0.18.2 (2026-06-19)

### Added

- CIP-57 blueprints embedded in the packaged JAR (`META-INF/scalus/blueprints/<Contract>.json`) on
  `package`, with a skip opt-out (`SCALUS_SKIP_BLUEPRINT` / `blueprint / skip`)
- `eject-examples` tool turns any bundled example into a standalone sbt project (build, compiler plugin,
  `sbt blueprint`/`deploy` wired up)
- profiling: `profile.json` in the Full report set; Scala 3 syntax highlighting in the annotated-source HTML

### Changed

- `scalus.js` published as an ES module (dropped `scalajs-bundler`), with `@noble` crypto inlined and
  minification enabled
- `ScalusBlueprintPlugin` renamed to `ScalusSbtPlugin` (old name kept as a back-compat alias);
  `scalus-sbt-plugin` cross-built for sbt 1 and sbt 2
- default LTS moved to Scala 3.3.8 (plugin still cross-builds 3.3.7/3.3.8/3.8.4); Scala Native unified on 3.8.4
- `scalus-testkit` packages the shared test helpers it exposes (e.g. `KeyPairGenerator`) so downstream
  projects compile
- dependency updates: esbuild 0.28.1, dompurify 3.4.11, magnolia, jsoniter-scala, jackson-databind

### Fixed

- security-hardening sweep across the example validators (Cardano Blueprint rosetta set) – amm drain,
  auction/lottery/vault/editablenft/crowdfunding/escrow and others
- `Eq` no longer warns on `===` for an `Eq` received as a using parameter, and JVM-module compiler warnings
  are cleared

## 0.18.1 (2026-06-15)

### Added

- Protocol Version 11 (van Rossem) evaluator support, matching `cardano-node` 11.0.1 / Plutus
  1.63.0.0. Adds builtin semantics variants `D` (PlutusV1/V2) and `E` (PlutusV3/V4) for PV11, plus
  cost models for the new builtins – `expModInteger`, `dropList`, the array operations,
  `bls12_381_G1/G2_multiScalarMul`, and the `Value` builtins (`insertCoin`, `lookupCoin`,
  `unionValue`, `valueContains`, `valueData`, `unValueData`, `scaleValue`) – wired to protocol
  parameters. PV11 semantics: UTF-8-byte-length text costing for `appendString`/`equalsString`/
  `encodeUtf8`, the `consByteString` `[0,255]` range check, `Int64`-bounded `shiftByteString`/
  `rotateByteString`, and `above_and_below_diagonal` CPU costing for `divideInteger`/`modInteger`.
  When a pre-PV11 cost model is supplied for a PV11 evaluation, the new builtins fall back to the
  vendored Plutus reference cost model instead of a placeholder cost
- CEK profiling data is now exposed through `scalus.js` (the interactive HTML report renderer stays
  JVM-side)
- UPLC text parser now accepts Haskell ASCII control-code escape mnemonics (`\NUL` … `\DEL`) and raw
  control characters inside string literals, matching Plutus's `charLiteral`

### Changed

- `scalus-core` and `scalus-cardano-ledger` build against Plutus 1.63.0.0; the bundled Plutus
  conformance suite is the 1.63 corpus, evaluated under semantics variant E
- the Plutus conformance test discovers every evaluation case in the corpus at compile time and runs
  them all by default, skipping only an explicit, documented ignore list (so new corpus cases are
  picked up automatically). Only 3 cases remain skipped – the `bls12_381_*_hashToGroup` DST-length
  cases blocked by a blst Java-binding bug (supranational/blst#232)
- MiMa compatibility baseline (`scalusStableVersion`) bumped to 0.18.0, and the now-obsolete MiMa
  problem filters removed
- dependency updates: sbt 1.12.12

### Fixed

- `bls12_381_G1/G2_multiScalarMul` rejects scalars outside the signed 4096-bit (512-byte) range, as
  Plutus does, instead of silently reducing them modulo the group order
- `unValueData` is costed by the input `Data`'s node count (matching Plutus `DataNodeCount`) rather
  than its full memory usage – it was over-charging by roughly 3× – and now rejects non-canonical
  `Value` encodings (currency symbols and token names must be strictly ascending, inner maps
  non-empty, no zero quantities) instead of silently normalizing them
- corrected a swapped `intercept`/`slope` in the `unValueData` memory cost in `builtinCostModelC.json`

## 0.18.0 (2026-06-09)

### Added

- Scala 3 cross-build: `scalus-plugin` and `scalus-core` now compile on both Scala 3.3.7 (LTS) and
  3.8.x. The plugin isolates the one diverging compiler-API call (phase registration) behind a
  version-specific `PluginCompat` trait; the remaining ~9.4k lines of dotty-internal API usage
  compile unchanged. The Native platform targets 3.8.3 while JVM/JS stay on 3.8.4, with
  version-conditional budget/size baselines for the cross-build
- V3 `==` now routes to structural equality: non-structural types (`Rational`, `AssocMap`) are
  excluded from the `Eq` system (their `given Eq` is replaced with a `compiletime.error` and the
  plugin errors on `Rational ==` / `AssocMap ==`, with `RationalEq`/`AssocMapEq` for explicit
  comparison), so every remaining `Eq` is structural; the V3 `List`/`Option` intrinsics
  (`contains`, `indexOf`, `deleteFirst`, `distinct`, `diff`, `Option.contains`) drop their dead
  `Eq` argument and compare via `equalsRepr`
- Conway certificate mutators in `scalus-cardano-ledger`: `StakePoolCertificatesMutator`
  (Shelley/Conway POOL transitions – registration, re-registration into `futureStakePoolParams`,
  retirement) and `VotingCertificatesMutator` (Conway GOVCERT DRep register/unregister/update with
  deposit validation). `SlotConfig` gains `epochLength`/`zeroEpoch` plus `epochOf`/`firstSlotOfEpoch`
  so the current epoch is derived from the slot (mainnet `zeroEpoch=208`, preprod `4`, preview
  1-day epochs) instead of treating the slot number as an epoch
- `EvaluatorReportConfig` – typed configuration for `PlutusScriptEvaluator` diagnostic output
  (output directory, artifact selection, profile level/outputs), overridable via the `SCALUS_DUMP`,
  `SCALUS_DUMP_DIR`, and `SCALUS_PROFILE*` environment variables; new `PlutusScriptEvaluator.apply`
  overload accepting it. The legacy `debugDumpFilesForTesting: Boolean` constructors are retained
  and map onto it
- profiling integrated into `PlutusScriptEvaluator`: when enabled (`SCALUS_PROFILE=summary|full`,
  `SCALUS_PROFILE_OUT=…`, or `EvaluatorReportConfig.profile`), each script's profile is rendered to
  the console or to per-script files. Output formats: a compact text summary, CSV, JSON, and a
  **self-contained interactive HTML report** – a tabbed UI with sortable/filterable tables and
  %-of-CPU bars, a "By Source Location" view with full source-position attribution and a recursive
  incoming-call tree, a call graph with inclusive (call-stack) cost and a Hot Paths tree showing
  where the budget flows from the entry point, a per-line cost-annotated source view (cross-linked
  from the location tables), and a transition-matrix heatmap with cost-weighted edges and a
  hot-edges table; the report title and per-entry fee are included
- `ProfileFormatter.toCsv` / `toJson` / `summary`, and `toHtml(data, sources)` with source
  annotation; `platform.createDirectories` and `platform.fileExists` for cross-platform file I/O

### Changed

- Evaluator debug dumps now use stable, overwriting filenames
  (`<scriptHash>-<language>-<tag>-<index>.flat`) instead of the volatile `script-<txid>-…` names,
  so fee-balancing re-evaluations overwrite rather than accumulate duplicate files; the per-builtin
  budget log is truncated once per evaluation (previously appended without bound) and renamed to
  `budget.log`; a `manifest.json` describing every dumped script is written alongside (#93)
- dependency updates: Yaci DevKit 0.4.4, cardano-client-lib/backend-blockfrost 0.7.2,
  jsoniter-scala 2.38.14, dotty-cps-async 1.3.3, jackson-databind 2.21.4, Scala Native libs 0.5.12,
  sttp client4 4.0.25, slf4j 2.0.18; security bumps for brace-expansion (CVE-2026-45149) and vitest
  (CVE-2026-47429) in `scalus-site`

### Fixed

- `EtaReduce` free-variable check had no cases for `Case`/`Constr` terms, so `λx.(f x)` was
  eta-reduced even when `f` referenced `x` inside a `Case`/`Constr` – dropping the binder and
  leaving `x` unbound; it now uses the canonical `TermAnalysis.freeVars`. Surfaced on Scala 3.8.x
  (Knights `depthSearch` lowering); latent on 3.3.x where the shape did not arise
- `TxBuilder` now accepts permissionless script stake-credential registration (registration is
  witness-free in the Conway ledger) instead of rejecting it as a credential/witness-type mismatch,
  while still honoring an explicitly attached script/native witness
- conformance vectors now run in cardano-ledger's Imp slot/epoch environment

## 0.17.0 (2026-05-05)

### Added

- `@UplcRepr` annotation system for fine-grained UPLC type representation control: opt types into
  native `UplcConstr` representation, propagate the annotation through lambda parameters/return
  types, intrinsic return types, `genSelect` field types, and `IfThenElse`/`Apply` target-type
  propagation; honored by `FromData`/`ToData` derivation
- native `UplcConstr` intrinsics: equality (`Eq` dispatch via `equalsRepr`), `Option` operations
  (`isDefined`, `isEmpty`, `get`, `getOrElse`, `map`, `flatMap`, `filter`, `exists`, `forall`),
  list `appendedAll` (eliminates per-element re-encoding when concatenating
  `@UplcRepr(UplcConstr)` lists, used by `Queue` in the Knights benchmark)
- Common Subexpression Elimination (CSE) UPLC optimizer pass – extracts repeated subterms into
  shared lets with descriptive names (also extracts `Force(Builtin)` and `Force(Force(Builtin))`)
- Common Context Extraction (CCE) UPLC optimizer pass – generalized to any single-hole position;
  extracts shared lambdas with descriptive names
- `Options.uplcOptimizers` for custom optimizer chain configuration
- CEK machine profiler: per-source-location and per-builtin-function breakdowns plus a state
  transition matrix; `optimize-contract` skill drives budget optimization workflow
- `UtxoFlow` framework for multi-transaction off-chain flows (Phase 1): branching, recursion/loop
  support for local tail-recursive functions, parameterized flows
  (`DataParameterizedFlowCellValidator`), compile-time checks for async closures and non-tail
  recursion
- `CellValidator` with full `UtxoCell` lifecycle: `CellContext`, `TxBuilder` integration,
  `transitionSpend`/`transitionMint` helpers, hardened against V011/V005/V016/V024 vulnerability
  patterns; `AuctionCell` reference example; `Factory` pattern for the Cardano UTxO model
- `scalus-blueprint-plugin` v0.1 – sbt plugin for CIP-57 blueprint generation, with `sbtn deploy`
  and `sbtn blueprint` commands
- Scalus plugin and example ejector (`#252`) – eject contract examples into standalone projects
  with cross-version sbt plugin support
- recursive auction contract example with `Bind` pattern handling fix
- agent-based testing model in `scalus-testkit` (`ContractTestActor`)
- opaque-type support in `FromData`/`ToData` derivation and the compiler plugin; top-level opaque
  types resolved via `$package` module scanning; `SIRModuleAnnotation` marker trait and
  `Module.anns` field
- variadic factory intrinsics for `Map.singleton` and `Map.empty`; `List.unboxedNil[A]` for
  unboxed empty list creation
- `Options.noWarn` to silence SIR lowering warnings
- `MiniBF`-compatible Blockfrost API endpoints; `UtxoSource.FromAsset` in `BlockfrostProvider`
- emulator preconfig support: pre-initialize from JSON files, allow custom datums, extended JS
  API (`tick`, `hasTx`, `getDelegation`, `getDatum`, `withState`)
- `assertEvalWithBudgets` and `PlutusV3.withOptions` for dual-budget testing across modes
- optional Scalus on-chain identification tag marker (spec + implementation)
- `DynJson` utility for dot-syntax JSON navigation
- gated CEK diagnostic assertions for representation/arity mismatches
  (`-Dscalus.assert.apply.data.to.uc=1`): `[APPLY-DATA-TO-NATIVE-UC]`,
  `[APPLY-VCONSTR-ARITY-MISMATCH]`, `[CASE-VCONSTR-ARITY-MISMATCH]`,
  `[CASE-DATA-ARITY-MISMATCH]`
- documentation: Advanced Optimisations chapter, Authenticated Collections (Merkle Trees, MPF,
  Bilinear Accumulators) split into static/incremental pages, Ledger Framework architecture,
  TxBuilder close-out report, unit/property/TDD testing pages, thorough Lottery and Auction
  example READMEs, Profiling page

### Changed

- **BREAKING**: removed deprecated APIs marked `@deprecated` since 0.14.x (including bloxbean
  CCL APIs); MiMa filters added for the removed surface
- `SumDataList`/`SumDataPairList` unified into parameterized `SumBuiltinList(elementRepr)`;
  `SumPairBuiltinList` separated for pair-element lists
- `PairData` and `ArrayData` aliases removed in favor of parameterized `ProdBuiltinPair(fstRepr,
  sndRepr)` and `ProdBuiltinArray(elementRepr)` carried throughout the lowering
- `PairList` intrinsic providers added; `SumDataPairList` head representation fixed
- forced builtins naming convention updated from `__builtin_Name` to `__Name`
- `cachedTopLevelHelpers` cache keys discriminate by call-site env capture and resolved `TypeVar`
  bindings (`captureFingerprint(tps)` plus `typeUnifyEnv.filledTypes`), so two callers with the
  same SIR shape but different repr environments get separate helpers
- `pendingTopLevelLetRecs` scoped per compile unit (no cross-compile leakage); only letrec
  bindings reachable from the lowering root are wrapped
- `stableKey` includes structural repr info to reduce `SumReprProxy` identity leaks across
  `cachedTopLevelHelpers` lookups
- `ProductCaseUplcConstrSirTypeGenerator.upcastOne` dispatches on `input.representation` rather
  than relabeling unconditionally – closes the unsafe-Data-as-UC relabel surface that produced
  4-arg native selectors against Data scrutinees
- `genConstrLowered` is the canonical Constr-dispatch API; `precomputedValues` removed and the
  dispatch chain pushed down into generators
- `TypeVarKind` simplified to `Transparent`/`Fixed`; `nativeTypeVarRepresentation` and
  `nativeListElements` flags removed (the `@UplcRepr` machinery keeps native representations
  end-to-end, eliminating dual lowering paths and per-test `if/else` budget snapshots)
- `typeProxy` replaced with `typeProxyRepr` for explicit representation control
- removed `MerklePatriciaForestry` radix-2/64 variants, keeping only the MPF-16 implementation;
  `Fork.neighborHash` reduced to a single slice+blake2b
- non-derived `Eq` instances now produce a warning; `Eq.keyPairEq` deprecated
- `scalus-plugin` published with `CrossVersion.full` to allow per-Scala-version publishing

### Fixed

- `ProdDataConstr` / `DataConstr` `.isCompatibleOn(_, TypeVarRepresentation(_))` was unconditionally
  permissive: any TypeVar kind matched. For `@UplcRepr(UplcConstr)` types whose default rep is
  native Constr, a Data → `TypeVarRepresentation(Unwrapped)` "compat" returned true, producing a
  pure relabel and leaving Data bytes labeled as Unwrapped. Downstream `genSelect` then emitted a
  4-arg native-UC selector against a 2-arg `Data.Constr` scrutinee, leaving a 2-arg residual
  lambda and a `MultiplyInteger Apply LamAbs` runtime crash. Fix: discriminate `TypeVarKind` –
  `Transparent`/`Fixed` stay compatible; `Unwrapped` only when
  `lctx.typeGenerator(tp).defaultRepresentation(tp) == this`
- KnightsTest:475 heisenbug: output `TypeVar` leak via wrong `eqClass` inheritance and
  non-deterministic tie-break in `chooseCommonRepresentation`
- intrinsic binding internal `TypeVar`s no longer leak across dispatches; rebound at unify time
  rather than stripped on merge-back
- `Fixed` `TypeVar` in `UplcConstr` fields falls back to default rep instead of leaking abstract
  Data marker; `Fixed` `TypeVar` no longer leaks into `ProdBuiltinPair`/`SumUplcConstr`
  `fieldReprs`
- representations propagate through `TypeVar` and `FreeUnificator` widenings so structural
  unification doesn't drop the caller's repr context
- `optTargetType` propagates through `IfThenElse` to branches; `lvApply` preserves `@UplcRepr`
  param reprs; CSE guarded against partial-builtin helpers
- lazy `Case` branch evaluation in JIT to match CEK semantics
- CEK and JIT evaluation of Plutus benchmark use-case scripts
- recursive enum derivation: allow unfilled type proxies in `AppliedType` args
- non-recursive let bindings scoping; opaque types with type alias returns filter the full inline
  proxy chain
- pair pattern variables added to scope in PV11 `genMatchPairData`
- UTxO query errors propagate as `TxBuilderException.UtxoQueryException`
- `slotToTime` uses `.toLong` for Scala.js `BigInt` compatibility
- CI JVM heap capped at 7GB to prevent OOM on GitHub Actions runners

## 0.16.0 (2026-03-06)

### Added

- compile-time partial evaluation in UPLC optimizer with occurrence analysis for smarter inlining
- source positions in UPLC Term and CEK error reporting for precise error diagnostics
- diagnostic replay for release scripts – `DebugScript` API re-evaluates stripped scripts with full
  traces for debugging
- `strip trace/log` statements for release builds
- `PairList` type to avoid `SumDataList`/`SumDataPairList` per-element conversions, used internally
  in `SortedMap` and `Value.zero` for cheaper on-chain operations
- `lovelaceAmount` on `Value` for efficient lovelace extraction via `PairList.head`
- `LinkedList` library implementation with on-chain validator and off-chain utilities
- Merkle Patricia Forestry variants (mpfb, mpfo) with on-chain `verifyMembership`/`verifyNonMembership`,
  off-chain trie operations, and Aiken cross-implementation compatibility
- `FrontierMerkleTree`, `MerkleTree`, `MembershipToken` data structures
- `IncrementalMerkleTree` (formerly AppendOnlyMerkleTree) with path-byte encoding optimization
- bilinear accumulator allowlist validator with `scalus-ethereum-kzg-ceremony` subproject
- Pippenger MSM optimization for BLS12-381 with allocation-free Montgomery NTT
- constant product AMM contract example
- multi-pool DEX example with multiple withdraw-zero scripts
- anonymous data contract with on-chain reading via reference inputs
- `DecentralizedIdentity` on-chain contract with `CompiledPlutus` mint and required signers
- upgradable proxy validator
- CAPE two-party escrow benchmark with factorial and fibonacci benchmarks
- `payTo` overloads for `CompiledPlutus` in `TxBuilder`
- `checkTransaction`, `pollForConfirmation`, and `submitAndPoll` on `BlockchainProvider`
- `ProtocolParams.diff` and `CardanoInfo.verify`
- `UtxoEnvDefaults` for inlined protocol parameters
- emulator stake state pre-initialization with `Map[Address, Coin]` and JS APIs
- `->` operator support in Scalus compiler plugin
- `assertEvalWithBudget` lambda overload to prevent constant folding in budget tests
- builtin totality annotations for improved dead code elimination
- Cardano protocol parameters updated to epoch 616
- `datumBuilder` for outputs with datums that depend on the final transaction shape

### Changed

- reorganized crypto packages – `crypto/trie`, `crypto/tree`, `crypto/accumulator`; flattened
  `bls12_381`
- moved off-chain crypto from `cardano.offchain.crypto` to `scalus.crypto`
- renamed `MerklePatriciaTrie` to `MerklePatriciaForestry`, `BinaryMerklePatriciaTrie` to
  `FusedMerklePatriciaForestry`
- merged `Compiled[A]` trait into `CompiledPlutus[A]`
- `requiredSigners` is now a transaction-wide concept; per-step `requiredSigners` APIs deprecated
- replaced `PlutusV4` with `PlutusV3` + `targetProtocolVersion`
- replaced `sourcePos` with `UplcAnnotation` in UPLC Term
- optimized `List.at` with direct tail-recursive traversal
- `List.single` and `PairList.single` are now `inline` for cheaper on-chain operations
- use `TaggedSortedSet.apply` instead of `TaggedSortedSet.from` for zero-cost wrapping of SortedSets
- removed deprecated code from 0.13.x and earlier
- removed unused `scalusPluginTests` project

### Fixed

- UPLC optimizer now uses position-ignoring equality to avoid false mismatches
- `Force(Delay)` elimination after inner optimization in Inliner
- free variable tracking in `substitute` to avoid name capture
- `Constr` with value args recognized as WHNF in `isValueForm`
- unsaturated builtin applications recognized as WHNF
- propagate `inlinedFrom` in `compileThrowException` for inline `require`
- `Math.sqrt` optimized with `log2`/`exp2` initial guess
- deterministic validator iteration order using `SortedSet`
- validate seed `TxOutRef` on-chain and harden off-chain helpers
- propagate spent budget through CEK/emulator error chain
- ignore zero-amount entries in assets map during minting
- fetch Yaci DevKit slot config from admin API instead of hardcoding

## 0.15.1 (2026-02-13)

### Added

- Merkle Patricia Forestry data structure for on-chain Merkle proofs
- variadic `log` function with auto-show for trace diagnostics
- `offsetOf[A]` compile-time macro for case class field indices
- `BuiltinList` pattern matching and optional Nil branch in `CaseList`
- `(con value ...)` syntax support in UPLC parser/printer
- `Future`/`Scenario` conversion and `EmulatorBase` API

### Changed

- simplified `Scenario` and `ContractScalaCheckCommands` APIs
- updated MaryEraValue builtin cost models to match Plutus 1.58.0.0 reference
- extracted dependency versions into build.sbt variables and bumped dependencies

### Fixed

- count native reference scripts towards minFee calculation
- use `Timelock.toCbor` for native ref script size instead of `Cbor.encode(Script)`
- account for sponsor VKey witness in fee estimation
- handle exceptions in `Scenario` monad and filter extra VKey witnesses in `TxBuilder.sign`
- filter auction UTxO by NFT asset to prevent spam UTxO attacks
- fix MaryEraValue builtins and pool retirement validation

## 0.15.0 (2026-02-05)

### Added

- all new builtins for protocol version 11 hard fork
- JavaScript Emulator support for cross-platform testing
- HD wallet implementation with BIP-39 mnemonic, BIP32-Ed25519 key derivation, and CIP-1852 account
- Conway era ledger state rules: `DELEG` and `POOL` transitions for stake delegation and pool
  registration management
- `TxBuilder.draft` method for unbalanced transaction assembly
- `txBuilder` function with `CardanoInfo` context parameter
- type-safe `UtxoQuery` DSL with parallel execution and rate limiting for UTxO queries
- `Transaction.scriptContexts` extension method for easier script context access
- `MaryEraValue` support (CIP-0153)
- `expModInteger` builtin (CIP-109) for modular exponentiation
- `bls12_381_G1_multiScalarMul` and `bls12_381_G2_multiScalarMul` builtins (CIP-0109)
- `g1` and `g2` string interpolators for BLS12-381 elements
- use `dropList` for case class field selection at index >= 2 on PlutusV4
- `Pretty` typeclass with automatic derivation for ADTs and Cardano ledger types
- `Eq.derived` for automatic equality typeclass derivation
- design patterns documentation: Merkelized Validators, Parameter Validation, OptimizedPaymentSplitter
- Crowdfunding, English Auction, Lottery, and PriceBet smart contract examples
- multi-environment integration testing infrastructure with Yaci DevKit consolidation
- comprehensive `scalus-testkit` API with `EvalTestKit` and `ScalusTest` base classes
- `Output` type alias for `TransactionOutput`
- `fetchScript` method to retrieve scripts from Blockfrost
- 5 ADA threshold for collateral return optimization

### Changed

- reorganized package structure - `scalus.builtin` types and `scalus.prelude` moved to new locations
- `Compile` and `Ignore` annotations moved to `scalus.compiler` package
- `Validator` traits moved from `prelude` to `v3` package
- `Provider` deprecated in favor of `BlockchainProvider`
- simplified `BlockfrostProvider` API with platform-specific backends
- BLS12-381 classes moved to `scalus.uplc.builtin.bls12_381` package with shorter names
- optimized `toData` for constant `ByteString`, `String`, `Boolean`, and `Integer` values
- optimized `mkNilData` builtin to constant
- optimized `Eq.derived` to use direct field access
- improved PlutusV3 match lowering to reduce script size
- renamed `__z_combinator` to `__Z`
- deprecated `Contract` trait
- removed deprecated code from 0.12.x

### Fixed

- suppress false warnings for type tests on enum variants
- handle inline accessors in compiler plugin
- ensure error messages appear in UPLC traces
- `ByteString` now extends `Serializable`
- security improvements for example validators: AuctionValidator, BettingValidator, Crowdfunding,
  VaultValidator, VestingValidator
- use Conway-style certificates for script-based stake registration
- platform-specific `modPow` for Scala.js and Scala Native compatibility

## 0.14.2 (2025-12-31)

### Added

- BLS12-381 cryptographic operations for Scala Native via FFI bindings to blst library, enabling
  full Plutus V3 support on Native platform
- pure Scala implementations of cryptographic hash functions for Native platform:
  - Keccak-256 and SHA3-256 (replaces Rust tiny_keccak_wrapper)
  - RIPEMD-160 (enables ripemd_160 builtin on Native)
- type-safe `Blueprint.plutusV3` factory methods with automatic schema derivation for CIP-57
  blueprints
- `PlutusV3.withErrorTraces` method for debug builds with error traces
- `ToData` and `FromData` instances for Conway era protocol parameters to support governance actions
  in Plutus V3 scripts
- `scalus-secp256k1-jni` project with custom secp256k1 JNI bindings (replaces bitcoin-s dependency)
- `Input` type alias for `TransactionInput` to improve code readability
- missing Plutus conformance tests for 100% coverage (108 new tests)
- documentation for builtin functions, protocol parameters, emulator, and TxBuilder

### Changed

- replaced bitcoin-s secp256k1 with scalus-secp256k1-jni using secp256k1 0.6.0
- `TransactionInput` comparison now uses efficient ByteString ordering instead of hex string
  conversion
- slot configuration variables renamed to camelCase with deprecation warnings
- deprecated old `Blueprint.apply` method in favor of type-safe `Blueprint.plutusV3` methods
- updated nixpkgs to version 25.11 and JDK to version 25

### Fixed

- collateral sufficiency check in `FeesOkException`
- error handling in `SIRCompiler`
- ECDSA signature component validation in secp256k1 on JavaScript platform
- overflow in `NonNegativeInterval` arithmetic with large denominators
- empty list handling in `Data.Map` lowering
- reward account conversion in `ProposalProcedure` translation for V3
- `ScriptDataHashGenerator.computeScriptDataHash` "no such element" exception
- native access for BLST JNI library on Java 22+
- blst-java JNI symbol conflict with nix blst library

## 0.14.1 (2025-12-22)

### Added

- CIP-0153 MaryEraValue (BuiltinValue) support with 7 builtin functions: `insertCoin`, `lookupCoin`,
  `unionValue`, `valueContains`, `valueData`, `unValueData`, `scaleValue`
- TypeScript tests for Scalus NPM package
- Yaci DevKit integration tests for TxBuilder
- native script minting integration test
- browser tests for NPM package

### Changed

- NPM bundle renamed to `scalus.js`
- removed pattern matching restrictions (guards section)
- documentation updated for new TxBuilder API

### Fixed

- include proposal deposits in `TxBalance.produced` calculation
- `BuiltinValue` type parameter support in SIR lowering
- JSON parsing for `ProtocolParams` to handle both string and number formats

## 0.14.0 (2025-12-19)

### Added

- Plutus V4 language support with Case instructions on boolean, integer, list, Data, and Pair types
- CIP-0138 Plutus Core Builtin Type Array implementation
- CIP-0156 Plutus Core Builtin Function `multiIndexArray`
- JIT compiler with 6x speedup over CEK interpreter
- `TxBuilder.complete` with iterative balancing, automatic UTxO selection, and async support
- `TxBuilder` staking and governance implementation with delegation, DRep registration, and voting
- `Data` pattern matching support
- `copy` method support for case classes in Scalus scripts
- `dropList` builtin implementation with saturating CostingInteger arithmetic
- cross-platform Ed25519 signing with type-safe opaque types (VerificationKey, Signature,
  SigningKey)
- `addr` and `stake` string interpolators for bech32 address parsing
- `ByteString.utf8` string interpolator support in SIR compiler
- `Blueprint.fromJson(InputStream)` overload for efficient parsing
- `Transaction.utxos` method for transaction chaining
- `Emulator` for transaction testing
- `StrictIf` optimization for if-then-else expressions
- `preprod` and `preview` constants in `CardanoInfo`
- SIR function application operator `$` with comprehensive test suite
- collateral with native tokens support per Babbage specification
- delayed redeemer support for minting operations
- `TermSanitizer` to sanitize variable names in UPLC terms
- field selection for Data subtypes (I, B, List, Map, Constr)
- `toLedgerValue` method for Value conversion
- `SortedMap.from` and `Value.unsafeFromSortedMap` methods
- `MultiAsset.onlyPositive` method
- Plutus conformance tests updated from 1.40.0.0 to 1.53.0.0
- comprehensive ledger rules validation tests

### Changed

- **BREAKING**: `mint` API unified - use `mint(script, assets, redeemer)` for attached scripts,
  `mint(policyId, assets, redeemer)` for reference scripts
- **BREAKING**: `Provider` consolidated to async-only, `AsyncProvider` renamed to `Provider`
- **BREAKING**: `scalus.sir` package moved to `scalus.compiler.sir`
- **BREAKING**: `builtin.Data` uses `scalus.prelude.List` instead of
  `scala.collection.immutable.List`
- **BREAKING**: `ChangeOutputDiffHandler` now accepts `Value` instead of `Coin`
- renamed `NodeEmulator` to `Emulator` and moved to scalus-cardano-ledger
- renamed `AsyncBlockfrostProvider` to `BlockfrostProvider`
- renamed `LucidEvolutionKeyPair` to `LucidKeyPair`
- `TxBuilder` async methods renamed: `completeAsync` to `complete` (returns `Future[TxBuilder]`)
- deprecated `Environment` type alias in favor of `CardanoInfo`
- deprecated `PaymentBuilder` in favor of `TxBuilder`
- deprecated `mintAndAttach` in favor of `mint(script, assets, redeemer)`
- deprecated `SpendWithDelayedRedeemer` in favor of `Spend` with delayed redeemer witness
- migrated sttp from v3 to v4
- updated jsoniter-scala-core to 2.38.6
- updated bcprov-jdk18on to 1.83
- updated pprint to 0.9.6
- optimized CEK machine with mutable HashMap for builtins initialization
- optimized list transformations using view for better performance
- JIT compiler eliminates VCon allocations for cost-calculating builtins

### Fixed

- floor division edge case on Scala.js for `Long.MinValue / -1`
- redeemer index recalculation after adding inputs in `TxBuilder.complete`
- collateral calculation precision in `calculateRequiredCollateral`
- inline datum handling for PlutusV1 scripts
- deterministic ordering in topological sort during SIR lowering
- wildcard case generation for product types in pattern matching
- `TransactionSigner` preserves existing witnesses when signing
- delayed redeemers recomputed after `complete` adds inputs
- `Interop.toScalusData` preserves order in Map
- zero-ada change output kept if it contains assets
- `SIRType.show` deterministic by removing hashcodes from type variable display
- collateral index output calculation in `PlutusScriptsTransactionMutator`
- various ledger rule validators: `ValueNotConservedUTxO`, `MissingRequiredDatums`,
  `MissingOrExtraScriptHashes`, `FeesOk`, `OutputsHaveNotEnoughCoins`
- `balanceFeeAndChange` correctly handling modifications that invalidate result
- bootstrap address attributes size validation in transactions

## 0.13.0 (2025-10-22)

### Added

- new pattern matching based on decision trees
- primitive constant pattern matching in `SimpleSirToUplcLowering` and `SirToUplc110Lowering`
  backends
- LazyVal transformation to float lazy lets closer to their usage points
- lambda barrier for let-floating optimization to prevent work duplication
- `evalPlutusScripts` to JScalus for JavaScript platform
- LinkedList pattern implementation with initialization and de-initialization
- PlutusScriptEvaluator benchmark for performance testing
- Fibonacci lookup implementation using pre-packed ByteString
- UTXO indexers using delayed redeemers
- `SortedMap.getOrFail` accepts custom error messages
- Ledger Rules Framework: TraitObjectScanner for automatic discovery of rule implementations
- `compileWithOptions` method accepting explicit compiler options

### Changed

- updated Scala version to 3.3.7
- **BREAKING**: repackaged txbuilder from `scalus.cardano.ledger.txbuilder` to
  `scalus.cardano.txbuilder`
- **BREAKING**: `ProtocolParams.costModels` type changed to `CostModels`
- **BREAKING**: removed `semanticVariant` from `MachineParams`
- moved `SlotConfig` to scalus-core
- **BREAKING**: replaced `bloxbean.SlotConfig` with `cardano.ledger.SlotConfig`
- renamed `UTxO` to `Utxos` for consistency
- updated jsoniter-scala-core to 2.38.3
- inheritance via inline override for validators
- updated builtin cost models to use CardanoInfo (reduces scalus-cardano-ledger-opt-bundle.js by ~
  100k)
- renamed `builtinsMeaning` to `getBuiltinRuntime` in Cek and PlutusVM
- pre-compute TxInfo for Plutus versions to optimize redeemer evaluation
- replaced ProtocolParams instantiation with CardanoInfo for consistency
- consolidated compile method handling in compiler plugin
- made validator helper methods public to support inheritance
- replaced `BuiltinsMeaning` with `CardanoBuiltins`
- removed deprecated methods and cleaned up code
- improved error diagnostics for wildcard case positioning
- enhanced SIRLinker debug logging and error handling
- modified base validator traits to use inline abstract methods
- disabled linker in compiler plugin (functionality moved to separate compilation phase)
- improved script witness computation and UTxO handling
- optimized ByteString handling and improved offchain method documentation
- refactored LinkedList contract to use failures instead of bools
- refactored HTLC and Vault validators for improved clarity

### Fixed

- Word64 flat format encoding
- `Term.Constr.tag` encoding as unsigned Word64 type
- pattern matching on primitive constants with default case
- `@` pattern bindings in nested positions
- duplicate wildcard cases in pattern match compilation
- incorrect typing of tail of list pattern
- bug in alphaEquality (case arguments may be variables)
- type substitution in constructors
- `Interop.getMintValue` resolves all BlocksValidation fails
- Boolean data representation compatibility with Plutus
- compilation on Windows
- bug with incorrect handling of `SIR.Const`
- non-recursive let bindings scoping bug
- performance regression in LinkedList tests
- S3LoweringDataAccess regression
- validation for non-negative integers in flat serialization
- Data CBOR encoding for large negative integers (Java adds an extra 0 byte)

## 0.12.1 (2025-10-08)

### Added

- Address constructors for Credentials
- Transaction and TransactionOutput constructors
- `NormalizedInterval` implementation for interval operations
- ledger rules: `missingRequiredDatums`, `validateOutputBootAddrAttrsTooBig`,
  `hasExactSetOfRedeemers`
- upstream tx editor and tx builder
- additional functions to StdlibTestKit

### Changed

- refactored and improved offchain MultiAsset, Coin and Value
- refactored HtlcValidator to follow scalus style
- deprecated prelude `orFail`, replaced `==` with `===` in several places
- simplified datum retrieval in Escrow, HelloCardano, and Vesting scripts
- refactored TransactionWitnessSet.apply
- moved BuildInfo to `scalus.utils`
- replaced Hex.hexToBytes calls with extension method
- rewritten patterns tests using UPLC

### Fixed

- not all tree is traversed during Apply handling in CaseConstrApply optimization pass
- plutus scripts error propagation to low level tx balancer
- wrong redeemers sorting in ScriptContext
- low level tx balancer fee change re-looping
- hardcoded change output values in transaction building
- budget calculation: wrong sorting order of redeemers

## 0.12.0 (2025-09-27)

### Added

- Cardano ledger rules implementation and validation
- experimental UPLC JIT compiler for improved performance
- `Show` typeclass implementation for better debugging in smart contracts
- new `Betting`, `Escrow` and `Simple transfer` examples
- CBOR codecs reserialize to the same bytes with `KeepRaw`
- experimental transaction builder with intention-based API
- `monocle` optics support for lens-based data manipulation
- Ed25519 compatibility for Cardano key derivation and message signing
- BLS12-381 scalar field support
- property-based testing utilities with ScalaCheck integration
- enhanced plutus script evaluation on JavaScript platform

### Changed

- major backwards compatible package reorganizations
- moved Cardano ledger types to `scalus.cardano.ledger`
- moved protocol parameters and cost models to appropriate packages
- transaction builder redesigned with cleaner intention-based API
- improved Value implementation using SortedMap
- enhanced error messages and debugging support
- updated build system and dependency management

### Fixed

- script data hash generation for PlutusV1 cost model serialization order
- various transaction building and balancing issues
- improved error handling in script evaluation
- better handling of native tokens in transaction building

## 0.11.0 (2025-07-28)

### Added

- new more efficient UPLC codegen
- CIP-57 Blueprints support
- improved Scalus standard library and tests
- `PlutusScriptEvaluator` for evaluating Plutus scripts using Scalus ledger domain types
- `ScriptDataHashGenerator` for computing script integrity hash
- added and improved Cardano Ledger rules
- Arbitrary instances for Plutus domain types
- Vesting example

### Fixed

- avoid expensive G1/G2 zero/generator constants initialization

### Changed

- Plutus `Value` uses `SortedMap` instead of `AssocMap`
- improved Cardano Ledger classes

## 0.10.4 (2025-07-16)

### Fixed

- large BigInt encoding occasionally added an extra byte to the CBOR encoding
- mint value doesn't contain 0 Ada in Plutus V3 scripts

## 0.10.3 (2025-07-16)

### Added

- updated to a new Maven Central repository

## 0.10.2 (2025-07-07)

### Added

- lazy cost model loading in `ScalusTransactionEvaluator`

### Fixed

- BLS builtins serialization
- cost parameters for `divideInteger`, `modInteger`, `quotientInteger`, `remainderInteger`

## 0.10.1 (2025-06-04)

### Added

- more Cardano ledger rules

### Changed

- moved Cardano Ledger domain types to scalus project
- refactor Hash types in ledger domain types

## 0.10.0 (2025-05-28)

### Added

- improved Scalus standard library
- Scalus Design Patterns project
- Scalus Examples: HTLC, PaymentSplitter
- Scalus benchmarks: Knights and Clausify
- new UPLC 1.1 generation `SirToUplc110Lowering` (experimental)
- Cardano Ledger domain types with CBOR codecs (experimental)
- Scalus Bilinear Accumulator implementation (experimental)

### Changed

- simplify `ToData`/`FromData` derivation allowing Scala 3 `derives`
- updated to Scala 3.3.6, Scala.js 1.19.0

### Fixed

- support for Scala argumentless functions in Scalus compiler

## 0.9.0 (2025-04-17)

### Added

- all Plutus V3 builtins from the Plomin hard fork
- improved Scalus standard library
- support for TupleN types
- support for destructuring: val (a, b) = Foo(2, “b”)
- BLS12-381 primitives work on JVM and Javascript
- Groth16 SNARK implementation works on JVM and Javascript
- Cardano native scripts support: Timelock
- advanced UPLC optimization: case/constr instead of apply
- generate better error traces for UPLC
- PaymentSplitter example
- simple Validator trait for writing validators
- Scalus Testkit: a simple test framework for testing Plutus scripts

### Changed

- better SIR code generation (remove recursivity)
- better UPLC optimizations: eta-reduce
- better error messages in the compiler
- renamed `Maybe` to `Option` to follow Scala naming conventions
- cardano-client-lib 0.6.4

### Fixed

- bug with Select fields during linking of SIR

## 0.8.5 (2025-02-16)

### Added

- Scalus Scala Native support with all Plutus V1/V2 builtins
- a C example using libscalus native library for script evaluation and budget calculation
- compile synthetic DataType.apply as a primary constructor
- better error messages during Scalus on-chain script compilation
- async-profiler support for profiling

### Changed

- dependencies updated: Scala 3.3.5, Scala.js 1.18.2
- speedup MemoryUsage calculation

### Fixed

- removed unnecessary bitcoin-s-crypto dependency
- Data.unit type is Data, not Constr

## 0.8.4 (2025-01-05)

### Added

- CIP-117: fail on non-unit results in Plutus V3 scripts

### Fixed

- OptimizingSirToUplcLowering threw an exception when generateErrorTraces was enabled

## 0.8.3 (2024-12-20)

### Added

- customizable UPLC Inliner optimization pass
- Prelude List functions: single, cons, length, map2
- experimental Groth16 SNARK implementation
- Data `toCbor` and `fromCbor` extensions
- add generated ScalaDocs to website

### Changed

- code is updated to Scala 3.5+
- use latest dependencies

### Fixed

- BLS12-381 G1/G2 compressed zero points encoding

## 0.8.2 (2024-10-11)

Nothing changed, just pushed the wrong commit under 0.8.1.

## 0.8.1 (2024-10-11)

### Fixed

- cost model for `integerToBytestring` and `bytestringToInteger`
- flat encoding of SIR `Data` was wrong for `Map` and `List` types

## 0.8.0 (2024-10-03)

### Added

- initial Plutus V3 support:
    - all builtins work on JVM
    - V3 `ScriptContext` etc for script compilation
    - V3 script evaluation and cost calculation
- Cardano Client Lib can use `ScalusTransactionEvaluator` for V3 script evaluation
- improved `deriveEnum` for `ToData` and `FromData` (see Tutorial)

### Changed

- few renames and API changes in `scalus-bloxbean-cardano-client-lib` `Interop` module

## 0.7.2 (2024-08-11)

### Added

- `VM.evaluateDebug` with useful info about the execution: budget, costs, builtins, logs
- `eval`, `evalDebug`, `show`, `showHightlighted` extensions for `Term` and `Program`
- `toUplcOptimized` extension for `SIR` to generate optimized UPLC code
- `?` tracing operator and `log` function similar to Aiken's `?` operator

### Changed

- don't remove top-level eta-expansions in `compile` method

### Fixed

- fieldAsData/field didn't work for aliaed types
- small fix in `OptimizingSirToUplcLowering` with tracing errors
- multiple inner matches in pattern matching code generation

## 0.7.1 (2024-08-04)

### Added

- implemented all Plutus V1/V2 builtins on JVM and JavaScript platforms
- passing all Plutus Conformance Tests on JVM and JavaScript platforms
- `OptimizingSirToUplcLowering` SIR to UPLC lowering with built-in optimizations
- PlutusV3 constr/case support
- `Data.to*` extension methods

### Changed

- speedup `UplcParser` by 10x

### Fixed

- use Java 11 on Github CI and release builds

## 0.7.0 (2024-05-29)

Scalus CEK and cost calculation implementation is now feature complete.

We were able to validate transactions from whole Cardano Epoch 484 using Scalus and Cardano Client
Lib.

### Added

- `ScalusTransactionEvaluator` - Cardano Client Lib (CCL) `TransactionEvaluator` implementation. You
  can now use Scalus
  to evaluate scripts and their costs off-chain during transaction building.
- SIR and UPLC optimizations: `RemoveRecursivity`, `EtaReduce`
- `evaluateScriptRestricting` mode
- Advanced documentation
- `Data` JSON codec

### Changed

- optimized From/ToData instances to generate less code
- `PlutusV1Params`, `PlutusV2Params` are now classes with Long fields
- Removed type parameter from `Interval`
- bytesToHex uses lowercase hex characters

### Fixed

- memoryUsageInteger was wrong in certain cases
- sliceByteString wrong order of parameters
- Data CBOR encoding of large integers must be chunked by 64 byte chunks
- typo in `ConstAboveDiagonal` cost calculation implementation

## 0.6.1 (2024-04-18)

### Added

- compile `==`, `!=` operators as Plutus builtins for `Boolean`, `ByteString`, `String` and `Data`
  types
- `++` operator, `size` and `length` functions for `ByteString`

### Fixed

- wrong `ConstAboveDiagonal` cost calculation used in division

## 0.6.0 (2024-04-05)

### Added

- fast debruijned CEK machine implementation
- CEK machine benchmarking, runs on par with high performance Haskell implementation
- CEK machine execution budget calculation
- cost model for CEK machine loading from Cardano CLI and Blockfrost API JSONs
- updated to Scala 3.3.3
- updated to Scala.js 1.16.0, 3x reduction in JS bundle size

### Changed

- lots of internal refactoring

## 0.5.0 (2024-02-17)

### Added

- better error messages in the compiler
- Scalus Intermediate Representation (SIR) now has a version number (requires recompilation of
  existing SIR)
- SIR and UPLC pretty printers can print normal and syntax highlighted code using XTerm colors
- UPLC pretty printer outputs a better indented code
- added Blake2b 224 builtin implementation on JVM
- updated dependencies: Scala 3.3.2
- use uplc cli from Plutus 1.15.0.1

### Changed

- moved scalus.uplc.Data to scalus.builtin.Data
- renamed scalus.builtins to scalus.builtin

### Fixed

- Plutus Data Map can have duplicate keys; fixed Data CBOR codec to handle this case.
