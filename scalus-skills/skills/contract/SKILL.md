---
name: contract
description: Guide for developing Scalus smart contracts. Use when writing or modifying Cardano validators in Scala 3 with Scalus.
---

# Scalus Smart Contract Development

Before writing Scalus code from memory, fetch `https://scalus.org/llms-api.txt` and check the signatures you plan to use. Scalus APIs changed at 1.0; trained knowledge is probably outdated.

## Documentation

Read the relevant pages before writing contract code.
In the Scalus repo, read `scalus-site/content/<path>.mdx`; in any other project, fetch `https://scalus.org/docs/<path>.md`.

**Core concepts:**
- `smart-contracts/validators` - Validator trait, @Compile, script purposes
- `smart-contracts/compiling` - PlutusV1/V2/V3 compilation
- `smart-contracts/plutus-data` - FromData/ToData derivation
- `testing/debugging` - Debugging techniques

**Optimization (for production contracts):**
- `smart-contract-optimisations` - overview: script size and execution units
- `smart-contract-optimisations/measuring-performance` - measure before optimizing
- Use the `optimize-contract` skill for a full optimization review.

**Language features:**
- `language-guide/data-types` - Scalus data types
- `language-guide/builtin-functions` - Built-in functions

## Code Examples

Study existing validators before creating new ones:
- Fetch `https://scalus.org/llms-examples.txt` - 21 complete validators with tests; HTLC is the reference style.
- In the Scalus repo: `scalus-examples/jvm/src/main/scala/scalus/examples/`.

## Key Patterns

**Imports:** an on-chain file needs two imports (Scalus 1.5.0 or newer).

```scala
import scalus.cardano.onchain.plutus.v3.*     // ledger types, OutputDatum, ByteString, Data, FromData, ToData, @Compile
import scalus.cardano.onchain.plutus.prelude.* // List, Option, require, fail, log
```

- Add `import scalus.uplc.builtin.Data.toData` and `import scalus.uplc.builtin.ByteString.{hex, utf8}`
  only when the file uses them. They are methods, so `v3` cannot re-export them.
- Do not import `v1`/`v2` types next to `v3.*`; `v3` re-exports the ones it uses.
  Import members through `v3` too: `import scalus.cardano.onchain.plutus.v3.Value.*`.
  `v1.TxId`, `v1.TxOutRef` and `v1.TxInfo` are different types from the `v3` ones.
  Exception: a file that also imports `scalus.cardano.ledger.*` keeps explicit imports such as
  `scalus.cardano.onchain.plutus.v3.{Credential, Value}`. Both wildcards define `Value`,
  `Credential`, `PolicyId` and more, and the explicit import resolves the ambiguity.
- Do not import `prelude.*` in off-chain files: its `List(...)` and `Option(...)` replace Scala's.
- Scalus 1.4.1 and older do not re-export `OutputDatum`, `ByteString`, `Data`, `FromData`,
  `ToData` or `Compile` from `v3`. There, import them from `scalus.cardano.onchain.plutus.v2`,
  `scalus.uplc.builtin` and `scalus.compiler`.

**Annotations:**
- `@Compile` - marks code for Plutus compilation
- `@Ignore` - excludes from compilation (off-chain helpers only)
- `inline` - keyword for on-chain optimization
- Do not call a `private def` of the object from an `inline override def spend` (or `mint`, ...):
  the compile fails with "Symbol not found during linking: ... inline$name". Drop `private`,
  or write `private inline def`.

**Data structures:**
- Use `derives FromData, ToData` for case classes
- Use enums for redeemer actions
- Use sealed traits for ADTs
- Add `Eq` to `derives` and compare enums and case classes with `===`.
  `a.toData == b.toData` compiles to the same UPLC (measured); do not write it.

**Validation:**
- `require(condition, message)` - assertion with error message
- `fail(message)` - explicit failure
- `getOrFail(option, message)` - safe Option extraction
- `Spec.expects(c)`, `Spec.ensures(c)` and `.ensuring(r => c)` (Scalus 1.4.0 or newer) are
  specifications for `scalus-verification`, not checks: the compiler removes them, so the script
  never runs them. Use `require` for every condition the script must enforce.

**Safe API** (one rule per check; full table with rationale and costs:
`https://scalus.org/docs/security/safe-api-cheatsheet`). Check the project's Scalus version first:
everything below except `hasOnly`, `inlineOrFail` and `getOrFail` needs Scalus 1.2.0 or
newer; on 1.1.1 or older, write the expansion the cheatsheet lists in its "Replaces" column.
- Mint: `tx.mint.hasOnly(policyId, tokenName, signedQty)` is the mint check (`1` mints, `-1` burns;
  exactly that token under the policy, nothing else). Not `quantityOf(...) === BigInt(1)` alone.
- Datum equality: `out.hasInlineDatum(expected)`. Use `out.datum.inlineOrFail[T](msg)` only to
  read fields; `inlineOrFail[T](msg) === expected` costs 461 lovelace against 286 (measured).
- Continuing output: `tx.findContinuingOutputOrFail(ownInput, msg)` compares the whole address.
  Never a credential-only finder (`findOutputsByCredential`, `findOutputsByScriptHash`): the
  staking part can be swapped and the rewards redirected.
- Validity bounds: `tx.validFromOrFail(msg)` (inclusive) and `tx.validToOrFail(msg)` (exclusive).
  Never `getValidityStartTime` (removed in 1.4.0): it returns `0` on an unbounded range and every
  deadline passes.
- One element: `list.singleOrFail(msg)` for a size-one list, `list.findUniqueOrFail(p, msg)` for
  exactly one match. Never `.head` after `filter`, never `filter(p).length === BigInt(1)`.
- Single own input: `tx.inputs.findUniqueOrFail(_.resolved.address.credential === ownCred, msg)`.
  It returns the input and is cheaper than `inputs.count(p) === BigInt(1)` (measured).
- Value sums: `tx.valuePaidTo(addr)` / `tx.valueSpentFrom(addr)` (whole address, whole `Value`;
  add `.getLovelace` for ADA). Never `getAdaFromOutputs` / `getAdaFromInputs`.
- ADA amount: `value.getLovelace` (one `lookupCoin` builtin at PV11). Never `lovelaceAmount`
  (deprecated: a `Data` map walk, about 30 more machine steps per call). Reading the amount is
  fine; comparing only the ADA of a script UTxO is not (V027 in the security review).
- Token presence: `value.hasNft(policyId, tokenName)` (quantity exactly 1). Continuing value:
  `out.value.hasSameTokensAndAtLeastAda(ownInput.resolved.value)`, not `===` and not `>=`: a new
  datum can need more min-ADA, and `===` then rejects the honest transaction that adds it. A
  datum field that records the lovelace equals the new `getLovelace`, not the old amount.
  In `spend`, get `ownInput` with `tx.findInputOrFail(ownRef, "own input")`.
- State or beacon token: the mint branch puts the token in an output at the own script with a
  valid inline datum (`out.value.hasNft(policyId, name)`, `out.datum.inlineOrFail[State](msg)` and
  the state's own rules); every continuing spend keeps it (`hasNft` on the continuing output); a
  `Burn` redeemer branch allows only burning (`onlyBurnsUnder`), never `true`.
- Burn: `tx.onlyBurnsUnder(policyId)` (non-empty and every quantity negative).
  `tokens(policy).forall(_._2 < 0)` is vacuously true on an empty map.
- Credentials: `address.credential.scriptHashOrFail(msg)` / `pubKeyHashOrFail(msg)`, never a
  match with a `fail` fallback.
- Division: `a divCeil b` for what the user owes, `a divFloor b` for what the contract pays out.
  State the rounding direction; bare `/` hides it.
- BigInt literals in `===` and generic positions: `=== BigInt(1)` (see "BigInt literals" below).

**BigInt literals:**
- Write a plain integer literal where the expected type is already `BigInt`; the implicit
  `Int => BigInt` conversion applies and reads better:
  - arguments to `BigInt`-typed parameters: `tx.mint.hasOnly(policyId, tokenName, 1)`,
    `Value.lovelace(2_000_000)`, `outputs.at(0)`
  - annotated vals: `val fee: BigInt = 1_000_000`
  - relational comparisons against a `BigInt` (member operators): `qty < 5`, `qty >= 0`
- Write explicit `BigInt(n)` where inference fails without it:
  - `===` / `!==` comparisons: `qty === BigInt(1)` - a plain literal does NOT compile here
    (the extension infers `Eq[BigInt | Int]`, which does not exist)
  - generic positions that would infer `Int` (unsupported on-chain): `Option.Some(BigInt(1))`,
    `foldLeft(BigInt(0))(...)`, `List(BigInt(1), BigInt(2))`

**Integer patterns (Scalus 1.6.0 or newer):** match a `BigInt` on plain literals, `case 0 => ...`.
`case BigInt(0) =>` is not supported. With a wildcard case, scalac warns "Unreachable case" for each
literal; the cases are reachable, so add `@nowarn("msg=Unreachable case")`. On 1.5.0 or older, use
`if x === BigInt(0) then ... else ...`.

**Compiler errors fixed in 1.6.0:** on Scalus 1.5.0 or older, two forms compile without an error
and give a wrong script. If you can, upgrade.
- A local `def check: Unit = require(...)`, used as a statement, is never called: the script accepts
  what the check refuses. Write `def check(): Unit` and `check()`, or put the `require` in place.
- The literal `Data.Map(List.Nil)`, compiled without the UPLC optimizer (`Options.default`,
  `Options.debug`), fails on chain, but passes in the Scalus VM. `Options.release` is not affected.

After the upgrade, recompile a contract that has one of them: its script hash and address change.

**Protocol version:** mainnet is at 11, and `Options.release` compiles for it. The builtins
`multiIndexArray`, `policies`, `assetCount`, `keepPolicies` and `dropPolicies` need protocol
version 12: do not use them in a script for mainnet.

**Intrinsics (prefer them):** the compiler replaces these prelude calls with builtins or a direct
recursion. A hand-written `Data` walk or a non-intrinsic method that does the same job costs more.
- `Value`, at PV11 with `Options.valueBuiltins` (both defaults): `quantityOf` and `getLovelace`
  (`lookupCoin`), `+` (`unionValue`), `-`, `*` and unary `-` (`scaleValue`), `containsAtLeast`
  (`valueContains`), `insertCoin` and `withoutLovelace` (`insertCoin`). Built on them:
  `hasNft`, `hasSameTokensAndAtLeastAda`. Not intrinsic: `lovelaceAmount` (deprecated),
  `Value.apply`, `Value.lovelace`, `tokens`, `flatten`, `policyIds`, `isPositive`.
- `List` backed by `Data` (every `ScriptContext` list: `inputs`, `outputs`, `signatories`, ...):
  `isEmpty`, `head`, `tail`, `contains`, `indexOf`, `deleteFirst`, `distinct`, `diff`, and at PV11
  `drop` and `at` (`dropList`). Not intrinsic: `exists`, `filter`, `length`, `map`. Write
  `xs.contains(x)`, not `xs.exists(_ === x)`; `xs.count(p)`, not `xs.filter(p).length`.
- `PairList`: `isEmpty`, `head`, `tail`, and `drop` at PV11. `SortedMap` / `AssocMap`:
  `singleton`, `empty`.
- Check a choice with a budget test; the `optimize-contract` skill has the measured costs.

**Script purposes (Plutus V3):**
- `spend` - spending UTxOs
- `mint` - minting/burning tokens
- `reward` - withdrawing staking rewards
- `certify` - stake certificates
- `vote` - governance voting
- `propose` - governance proposals

**Compilation:**
```scala
private given Options = Options.release
val compiled = PlutusV3.compile(MyValidator.validate)
```

**Parameterized validators:**
- If the parameter is applied as `Data` (`compiled.program $ param.toData`: per-instance
  parameters built off-chain, blueprint application, scripts that must match an Aiken
  blueprint), extend `DataParameterizedValidator` and decode it in the handler:
  `val p = param.to[MyParams]`.
- `ParameterizedValidator[A]` compiles `A` to its lowered form, not to `Data`. Applying
  `param.toData` to it fails at run time with `HeadList` / `DropList` errors.

## Placement

- Keep on-chain code in its own file; import only Scalus prelude and builtins, never the Scala stdlib collections.
- In cross-platform builds, place validators in `shared/src/main/scala/`.
