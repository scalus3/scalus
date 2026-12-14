---
area: none
---

# Ogmios and Kupo providers – design

## Overview

*Informative.*

A Scalus user who wants no third party runs a cardano-node, with Ogmios and Kupo beside it.
Today Scalus reaches a chain only through the Blockfrost API. This design adds three public
types to `scalus-cardano-ledger`, for JVM and JS:

- `OgmiosProvider` is a `BlockchainProvider` that talks to Ogmios only.
- `KupoClient` is a typed client for the Kupo HTTP API. It is not a provider.
- `KupmiosProvider` is a `BlockchainProvider` that combines the two.

`KupmiosProvider` is the production form. For a UTxO query it first asks Kupo which output
references match. Then it asks the node, through Ogmios, for exactly those references. It
returns only what the node returns, so every UTxO that reaches `TxBuilder` comes from the
ledger state of the validating node. Kupo is a lookup index and nothing more. A stale Kupo
answer can hide a new UTxO for a moment, but it cannot put a spent input in a transaction.

Ogmios alone serves protocol parameters, the tip, submission, and UTxO queries by address or
by input. Kupo adds the queries that need an index: by asset, by transaction, by payment
credential, and a datum by its hash.

All requests are plain HTTP. Ogmios accepts stateless JSON-RPC requests as HTTP `POST`, so
this design needs no WebSocket.

## Goals and non-goals

*Informative.*

Goals:

- Build and submit transactions against a self-hosted node, with no third-party API.
- Use Ogmios alone, Kupo alone, or both.
- Work on JVM and JS with the sttp `Backend[Future]` that `BlockfrostProvider` uses.

Non-goals:

- Chain streaming (`BlockchainStreamProvider`). It needs Ogmios chain-sync over WebSocket,
  and the public streaming API is not settled on `master`. It is a later design.
- `TransactionStatus.Pending`. Ogmios mempool monitoring is stateful and needs WebSocket.
- A `KupoProvider`. Kupo has no protocol parameters and cannot submit.
- A raw `OgmiosClient` with all JSON-RPC methods. Add it with streaming.
- A shared trait for "any UTxO index". Add it with the second index.
- A check that the Kupo patterns cover a query. See `[kupmios.assume.patterns]`.
- A check of how far Kupo is behind the node. `KupoClient.health` and the checkpoint of
  `KupoClient.matches` give the data to an application that wants the check.
- Ogmios `evaluateTransaction`. Scalus evaluates scripts locally.
- A JavaScript-facing API (`@JSExport`, `scalus.d.ts`). The types compile on Scala.js, as
  `BlockfrostProvider` does.
- New public API in `scalus-testkit`.
- Scala Native.

## Approaches

*Informative.*

### Decision: Kupo finds the references, the node confirms them

Status: Accepted
Area: none
Context: A UTxO query needs an index, but the goal is that the validating node is the source of every UTxO.
Options:
- Kupo answers the whole query: one service per query. Extra requests for datums and scripts. The answer is the view of the index.
- Kupo finds, the node confirms: two requests per query at any size. The answer is the ledger state of the node.
- Ogmios only: no index to run. The address scan is slow on mainnet, and asset queries are not possible.
Chosen: Kupo finds, the node confirms, because a wrong or stale index cannot then put a spent input in a transaction.
Consequences: Adds `[kupmios.find-then-confirm]` and `[kupmios.node-is-source]`.

### Decision: Two usable parts and one combination, not one class

Status: Accepted
Area: none
Context: The owner wants to use Ogmios and Kupo as separate services too.
Options:
- One `KupmiosProvider` class: least API. No use of one service alone.
- `OgmiosProvider`, `KupoProvider`, `KupmiosProvider`: symmetric. `KupoProvider` must invent protocol parameters.
- `OgmiosProvider`, `KupoClient`, `KupmiosProvider`: each part is honest about what it can do.
Chosen: The third option, because `BlockchainReader` requires `cardanoInfo` and Kupo cannot supply it.
Consequences: Three public types are under MiMa.

### Decision: Read and write JSON with `scalus.json.Json` over jsoniter-scala

Status: Accepted
Area: none
Context: The Ogmios and Kupo codecs need a JSON library. `BlockfrostProvider` uses upickle. The protocol parameter parsers in `scalus-core` already use `scalus.json.Json`.
Options:
- upickle, as `BlockfrostProvider`: one style in the module. Adds use of a library that the project moves away from.
- jsoniter-scala derived codecs only: fastest. Ogmios answers are unions with dynamic keys, which derived codecs fit badly.
- `scalus.json.Json`, with a derived codec where a shape is flat: one tree reader for the union shapes. Exact numbers. A missing key throws.
Chosen: `scalus.json.Json`, because the Ogmios parameter parser then sits beside `readBlockfrost` and `readCardanoCli` and shares their helpers.
Consequences: Adds `[kupmios.json.tree]`, `[kupmios.json.no-upickle]` and `[kupmios.ogmios.params-entry]`. Changes `[kupmios.ogmios.params]`.

## Assumptions

- Ogmios and Kupo follow the same node, or nodes on the same network. The operator makes
  this true. `[kupmios.assume.same-chain]`
- The Kupo patterns cover every address, credential and policy that the application queries.
  The operator makes this true with the `--match` options of Kupo. `[kupmios.assume.patterns]`
- Kupo runs without `--prune-utxo` when the application calls `checkTransaction`. The
  operator makes this true. `[kupmios.assume.no-prune]`
- The application does not query a genesis output by address, credential or asset. Kupo
  does not index the genesis outputs of a network. The node serves them through
  `FromInputs`. `[kupmios.assume.no-genesis-outputs]`
- The network path to Ogmios and Kupo is trusted. The operator makes this true, for example
  with `localhost` or a private network. `[kupmios.assume.trusted-path]`

## Definitions

- **Ogmios** – a JSON-RPC bridge to the mini-protocols of a cardano-node.
- **Kupo** – an indexer of transaction outputs that match configured patterns.
- **pattern** – a Kupo expression that selects outputs by address, credential, asset or
  output reference.
- **output reference** – a transaction id and an output index.
- **source** – a `UtxoSource` of a `UtxoQuery`.
- **leaf source** – a source that is not `UtxoSource.Or` or `UtxoSource.And`.
- **checkpoint** – the slot of the most recent block that Kupo indexed.

## Placement and construction

*Informative.* The three types live in package `scalus.cardano.node`, in
`scalus-cardano-ledger/shared`, beside `BlockfrostProvider`. The JSON codecs for the two
services are private to the module, except the parser of the protocol parameters. That
parser lives in `scalus-core`, beside the Blockfrost and cardano-cli parsers.

- The codecs of `OgmiosProvider` and `KupoClient` MUST read and write JSON through
  `scalus.json.Json`. `[kupmios.json.tree]`
- The codecs of `OgmiosProvider` and `KupoClient` MUST NOT use upickle. `[kupmios.json.no-upickle]`
- The codecs of `OgmiosProvider` and `KupoClient` MUST NOT use `DynJson` or `.dyn`. `[kupmios.json.no-dyn]`
- A codec MAY read a flat list, such as the Kupo matches, with a derived jsoniter-scala
  codec. `[kupmios.json.derived-flat]`

**Why:** `Json` keeps a number as `BigDecimal`, so a lovelace amount stays exact. `Json`
throws on a missing key, which gives `[kupmios.ogmios.params-strict]` for free.
`[kupmios.json.no-dyn]` exists because Ogmios and Kupo outputs have a key `value`, and
`value` is also a member of `DynJson`. Through `.dyn`, `out.dyn.value` returns the wrapped
tree, not the key.

*Example, illustrative.*

```scala
val out      = Json.read(body)("result")(0)
val lovelace = out("value")("ada")("lovelace").num
```

- Public constructors and factories MUST NOT have default parameters. `[kupmios.api.no-defaults]`
- `OgmiosProvider` MUST have an asynchronous factory that takes a base URL and returns
  `Future[OgmiosProvider]`. `[kupmios.api.ogmios-factory]`
- `KupmiosProvider` MUST have a constructor that takes an `OgmiosProvider` and a
  `KupoClient`. `[kupmios.api.compose]`
- `KupmiosProvider` MUST take `cardanoInfo` and `executionContext` from its `OgmiosProvider`. `[kupmios.api.shared-info]`

*Example, illustrative.*

```scala
val ogmios  = OgmiosProvider.create("http://localhost:1337").await(30.seconds)
val kupo    = KupoClient("http://localhost:1442")
val kupmios = KupmiosProvider(ogmios, kupo)
```

## Operation: OgmiosProvider

### Overview

*Informative.* `OgmiosProvider` sends one JSON-RPC request per operation as an HTTP `POST`.
Ogmios runs each ledger query on the tip of the node. The factory reads the protocol
parameters, the Shelley genesis and the era summaries once, and builds `CardanoInfo` from
them.

### Who

Application code, `TxBuilder`, and `KupmiosProvider`.

### Trigger

Any call of a `BlockchainProvider` method.

### Structure

| Scalus operation | Ogmios method | Params |
|---|---|---|
| factory, `fetchLatestParams` | `queryLedgerState/protocolParameters` | none |
| factory | `queryNetwork/genesisConfiguration` | `{"era": "shelley"}` |
| factory | `queryLedgerState/eraSummaries` | none |
| `currentSlot` | `queryLedgerState/tip` | none |
| `findUtxos`, `FromInputs` | `queryLedgerState/utxo` | `{"outputReferences": [...]}` |
| `findUtxos`, `FromAddress` | `queryLedgerState/utxo` | `{"addresses": [...]}` |
| `submit` | `submitTransaction` | `{"transaction": {"cbor": "<base16>"}}` |

An Ogmios transaction output has `address`, `value`, and the optional `datumHash`, `datum`
and `script`. `datum` is base16 CBOR. A Plutus `script` has `language` and `cbor`. A native
`script` has `language`, `json`, and `cbor` only when Ogmios runs with
`--include-script-cbor`.

### Checks enforced here

- `OgmiosProvider` MUST send each request as a JSON-RPC 2.0 HTTP `POST` to its base URL. `[kupmios.ogmios.http-post]`
- `ProtocolParams` MUST have the public entries `fromOgmiosJson(json: String)` and
  `fromOgmiosJson(json: InputStream)`, beside `fromBlockfrostJson`. `[kupmios.ogmios.params-entry]`
- `OgmiosProvider` MUST map the Ogmios protocol parameters to `ProtocolParams` with
  `ProtocolParams.fromOgmiosJson`. `[kupmios.ogmios.params]`
- `fromOgmiosJson` MUST take the `result` object of `queryLedgerState/protocolParameters`,
  not the JSON-RPC envelope. `[kupmios.ogmios.params-input]`
- The parser MUST fail when a field that `ProtocolParams` requires is absent. `[kupmios.ogmios.params-strict]`
- The parser MUST accept `maxReferenceScriptsSizePerTransaction` and its Ogmios v6 name
  `maxReferenceScriptsSize`. `[kupmios.ogmios.params-v6-name]`

  *Implementation status: `ProtocolParams` has no field for this size, so the parser maps
  neither name. It reads the parameters of Ogmios v6.14 and v7.*
- The factory MUST build `SlotConfig` from the last era summary and the `startTime` of the
  Shelley genesis. `[kupmios.ogmios.slot-config]`
- The factory MUST take `Network` from the `network` field of the Shelley genesis. `[kupmios.ogmios.network]`
- `OgmiosProvider` MUST serve the leaf sources `FromInputs` and `FromAddress`. `[kupmios.ogmios.sources]`
- `OgmiosProvider` MUST return `UtxoQueryError.NotSupported` for a query that contains any
  other leaf source. `[kupmios.ogmios.unsupported-source]`
- `OgmiosProvider` MUST decode a native script from `cbor` when present, and from `json`
  when `cbor` is absent. `[kupmios.ogmios.native-script]`
- `OgmiosProvider.getDatum` MUST return a failed `Future` with
  `UnsupportedOperationException`. `[kupmios.ogmios.no-datum-lookup]`
- `OgmiosProvider.checkTransaction` MUST return a failed `Future` with
  `UnsupportedOperationException`. `[kupmios.ogmios.no-tx-status]`
- `OgmiosProvider.submitAndPoll` MUST return a failed `Future` with
  `UnsupportedOperationException` before it sends any request. `[kupmios.ogmios.no-submit-and-poll]`
- `OgmiosProvider.pollForConfirmation` MUST return a failed `Future` with
  `UnsupportedOperationException`. `[kupmios.ogmios.no-poll]`
- `OgmiosProvider` MUST send the requests of one query one after the other, not in
  parallel. `[kupmios.ogmios.sequential-batches]`
- `OgmiosProvider` MUST ask the node for one side only of an `And` source, and for the
  `FromInputs` side when the `And` has one. `[kupmios.ogmios.and-one-side]`
- `OgmiosProvider` MUST keep, from the outputs of that side, those whose data at the node
  matches the other side. `[kupmios.ogmios.and-match]`
- `OgmiosProvider.submit` MUST return `Right` with the transaction id of the Ogmios result
  on success. `[kupmios.ogmios.submit-ok]`
- `OgmiosProvider.submit` MUST return `Left` with a `NodeSubmitError` when Ogmios answers
  with a JSON-RPC error. `[kupmios.ogmios.submit-rejected]`
- `OgmiosProvider.submit` MUST return `Left` with a `NetworkSubmitError` when the HTTP
  request fails. `[kupmios.ogmios.submit-transport]`
- `OgmiosProvider` MUST return `UtxoQueryError.NetworkError` when a query request fails or
  the response does not parse. `[kupmios.ogmios.query-transport]`

**Why:** `[kupmios.ogmios.slot-config]` uses the era summary because the public networks
have a Byron era with a different slot length, so `startTime` is not the time of slot 0
there. The era summary is the node's own slot arithmetic, so it holds on every network,
custom networks included.

*Example, normative for `[kupmios.ogmios.slot-config]`.* The last era summary has
`start = {time: T seconds, slot: S, epoch: E}` and
`parameters = {slotLength: L milliseconds, epochLength: N}`:

| `SlotConfig` field | Value |
|---|---|
| `zeroTime` | `startTime` in milliseconds + `T` × 1000 |
| `zeroSlot` | `S` |
| `slotLength` | `L` |
| `epochLength` | `N` |
| `zeroEpoch` | `E` |

Test vector: `startTime = 2017-09-23T21:44:51Z`, `T = 89856000`, `S = 4492800`, `E = 208`,
`L = 1000`, `N = 432000` gives a `SlotConfig` equal to `SlotConfig.mainnet`.

`[kupmios.ogmios.no-tx-status]` exists because the inherited `checkTransaction` maps
`NotSupported` to `NotFound`. That is a wrong answer that looks like a real one. A failed
`Future` tells the caller that Ogmios alone cannot answer.
`[kupmios.ogmios.no-submit-and-poll]` exists because the inherited `submitAndPoll` submits
first and asks for the status second. It would send the transaction and then report a
failure, and a caller that retries pays twice. `[kupmios.ogmios.sequential-batches]` keeps a
query over a large address from sending many ledger queries to the node at once. `[kupmios.ogmios.no-datum-lookup]` has the same reason:
`None` would mean "no such datum".

*Example, illustrative.* `findUtxos` on `OgmiosProvider`:

| Query source | Result |
|---|---|
| `FromAddress(a)` | UTxOs at `a`, from the node |
| `Or(FromAddress(a), FromInputs(i))` | union of the two |
| `FromAsset(p, n)` | `Left(NotSupported)` |
| `Or(FromAddress(a), FromAsset(p, n))` | `Left(NotSupported)` |

### Checks delegated elsewhere

None.

## Operation: KupoClient

### Overview

*Informative.* `KupoClient` wraps four Kupo endpoints. It returns Kupo data as it is, with no
node check. Kupo returns an empty list for a pattern that it does not index.

### Who

Application code and `KupmiosProvider`.

### Trigger

Any call of a `KupoClient` method.

### Structure

| Method | Kupo request | Result |
|---|---|---|
| `matches(pattern, unspentOnly)` | `GET /matches/{pattern}`, with `?unspent` when `unspentOnly` | matches and the checkpoint |
| `datum(hash)` | `GET /datums/{datum-hash}` | `Option[Data]` |
| `script(hash)` | `GET /scripts/{script-hash}` | `Option[Script]` |
| `health` | `GET /health` | connection status and the checkpoint |

A match holds at least the output reference, the address, the value, `datum_hash`,
`script_hash`, `created_at` and `spent_at`.

### Checks enforced here

- `KupoClient` MUST put the pattern in the request path as it is, with no percent-encoding. `[kupmios.kupo.raw-pattern]`
- `KupoClient.matches` MUST return the slot of the `X-Most-Recent-Checkpoint` response
  header with the matches. `[kupmios.kupo.checkpoint]`
- `KupoClient.datum` MUST return `None` when Kupo answers `null`. `[kupmios.kupo.datum-null]`
- `KupoClient` MUST return a failed `Future` when the HTTP request fails or the response does
  not parse. `[kupmios.kupo.transport]`

**Why:** `[kupmios.kupo.raw-pattern]` exists because `/`, `*`, `.` and `@` are syntax in a
Kupo pattern, as in `GET /matches/*/*?unspent`. A pattern holds only hex digits, bech32
characters and these four characters.

### Checks delegated elsewhere

- The operator configures the patterns. `[kupmios.assume.patterns]`

## Operation: KupmiosProvider

### Overview

*Informative.* `KupmiosProvider` sends parameters, the tip, and submission to its
`OgmiosProvider`. For a UTxO query it turns each leaf source into a Kupo pattern, reads the
unspent matches, and then asks the node for those output references. The filters, `limit`,
`skip` and `minTotal` of the query apply to the outputs that the node returned.

### Who

Application code and `TxBuilder`.

### Trigger

Any call of a `BlockchainProvider` method.

### Structure

| Leaf source | Kupo pattern | Then |
|---|---|---|
| `FromInputs(inputs)` | none | Ogmios by output reference, directly |
| `FromAddress(address)` | the address | confirm on the node |
| `FromPaymentCredential(credential)` | `{credential hash, 56 hex digits}/*` | confirm on the node |
| `FromAsset(policyId, assetName)` | `{policyId}.{assetName}`, both in hex | confirm on the node |
| `FromTransaction(transactionId)` | `*@{transactionId}` | confirm on the node |

### Checks enforced here

- `KupmiosProvider` MUST delegate `fetchLatestParams`, `currentSlot` and `submit` to its
  `OgmiosProvider`. `[kupmios.delegate]`
- `KupmiosProvider` MUST serve every leaf source of `UtxoSource`. `[kupmios.all-sources]`
- For a leaf source other than `FromInputs`, `KupmiosProvider` MUST read the unspent Kupo
  matches first, and query Ogmios for their output references second. `[kupmios.find-then-confirm]`
- `KupmiosProvider` MUST return only outputs that the Ogmios response contains. `[kupmios.node-is-source]`
- `KupmiosProvider` MUST take the address, value, datum and script of each output from the
  Ogmios response. `[kupmios.node-output-data]`
- `KupmiosProvider` MUST return an output only when the output that the node returned
  matches the source of the query. `[kupmios.node-matches-source]`
- `KupmiosProvider` MUST judge `[kupmios.node-matches-source]` on the address, the value and
  the output reference from the Ogmios response. `[kupmios.match-on-node-data]`
- `KupmiosProvider` MUST NOT call Kupo for `FromInputs`. `[kupmios.inputs-direct]`
- `KupmiosProvider` MUST NOT call Ogmios when Kupo returns no matches. `[kupmios.empty-short-circuit]`
- `KupmiosProvider` MUST send at most 500 output references in one Ogmios request. `[kupmios.batch]`
- `KupmiosProvider` MUST return, for an `Or` source, the outputs that match either side. `[kupmios.combine-or]`
- `KupmiosProvider` MUST return, for an `And` source, the outputs that match both sides. `[kupmios.combine-and]`
- `KupmiosProvider` MUST NOT need a Kupo match for the `FromInputs` side of an `And`
  source. `[kupmios.and-inputs-direct]`
- `KupmiosProvider` MUST apply the filter, `skip`, `limit` and `minTotal` of the query after
  the node confirms the outputs. `[kupmios.filter-after-confirm]`
- `KupmiosProvider.getDatum` MUST return the result of `KupoClient.datum`. `[kupmios.datum]`
- `KupmiosProvider.getDatum` MUST return a failed `Future` when the blake2b-256 hash of the
  datum bytes from Kupo differs from the requested hash. `[kupmios.datum-verified]`
- `KupmiosProvider.checkTransaction` MUST query Kupo for `*@{transactionId}` without the
  `unspent` flag. `[kupmios.tx-status.query]`
- `KupmiosProvider.checkTransaction` MUST return `Confirmed` when Kupo returns one match or
  more, and `NotFound` when it returns none. `[kupmios.tx-status.result]`
- `KupmiosProvider.checkTransaction` MUST NOT return `Pending`. `[kupmios.tx-status.no-pending]`
- `KupmiosProvider.pollForConfirmation` MUST call `checkTransaction` until it returns
  `Confirmed`, at most `maxAttempts` times. `[kupmios.poll.loop]`
- `KupmiosProvider.pollForConfirmation` MUST wait `delayMs` between two calls. `[kupmios.poll.delay]`
- `KupmiosProvider.pollForConfirmation` MUST return the last status when no call returns
  `Confirmed`. `[kupmios.poll.last-status]`
- `KupmiosProvider.pollForConfirmation` MUST treat a failed `checkTransaction` call as one
  call with the status `NotFound`. `[kupmios.poll.failed-call]`
- `KupmiosProvider` MUST return `UtxoQueryError.NetworkError` when a Kupo or Ogmios request
  of a query fails. `[kupmios.query-transport]`

**Why:** `[kupmios.node-is-source]` and `[kupmios.node-output-data]` together make the node
the source of every UTxO. See the first decision block. `[kupmios.node-matches-source]`
closes the other half: the node confirms that a reference exists, not that it answers the
query. Without this rule a wrong Kupo answer for an asset query returns a live output that
does not hold the asset, and an application reads a datum it must not trust. With it, Kupo
only proposes candidates, and the node's data decides. `[kupmios.datum-verified]` makes a
datum from Kupo self-proving, so `checkTransaction` is the one answer that rests on Kupo
alone. `[kupmios.filter-after-confirm]`
keeps `limit` exact: a filter before the confirmation would count outputs that the node then
drops. `[kupmios.tx-status.query]` omits `unspent` because a confirmed transaction can have
all its outputs spent. `[kupmios.tx-status.result]` depends on `[kupmios.assume.patterns]`:
a transaction with no output under a Kupo pattern reads `NotFound`. It also depends on
`[kupmios.assume.no-prune]`: a Kupo that prunes spent outputs forgets a transaction whose
outputs are all spent. `checkTransaction` is the one answer that comes from Kupo alone, with
no node check, because Ogmios has no lookup of a transaction by its id. The rules
`[kupmios.poll.loop]` and `[kupmios.poll.delay]` exist because the inherited
`pollForConfirmation` makes one call, and Kupo has not indexed the block right after
`submit`. `[kupmios.poll.failed-call]` exists because one failed Kupo request must not end
a poll that has attempts left. `BlockfrostProvider` does the same. The value 500 of
`[kupmios.batch]` is a builder default, not a limit of Ogmios.

*Example, illustrative.* Kupo is one block behind the node. Output `a#0` was spent in the
newest block, and `b#1` was created in it.

| Step | Data |
|---|---|
| Kupo unspent matches | `a#0`, `c#2` |
| Ogmios answer for `a#0`, `c#2` | `c#2` |
| `findUtxos` result | `c#2` |

*Example, illustrative, for `[kupmios.node-matches-source]`.* The query is `FromAsset(p, n)`.
Kupo returns `d#0` and `e#1`. The node returns both. `d#0` holds the asset and `e#1` does
not.

| Step | Data |
|---|---|
| Kupo unspent matches | `d#0`, `e#1` |
| Ogmios answer | `d#0` with the asset, `e#1` without it |
| `findUtxos` result | `d#0` |

`a#0` drops out. `b#1` is missing until Kupo indexes the newest block. A caller that needs
`b#1` at once reads it with `FromInputs`.

### Checks delegated elsewhere

- Kupo decides which outputs it indexes. `[kupmios.assume.patterns]`
- The node validates the submitted transaction.

## Tests

- Each rule MUST have a test that cites its ID. `[kupmios.test.cite]`
- Unit tests use recorded JSON of the two services behind an sttp stub backend, in the style
  of `BlockfrostRetryTest`. They run on JVM and JS where the stub allows.
- The recorded Ogmios JSON comes from Ogmios v7, the version for cardano-node 11.
- One integration test in `scalus-cardano-ledger-it` builds, submits and confirms a
  transaction through `KupmiosProvider`. `YaciContainer` already exposes the Ogmios port.
  The test reads the ports from the container. It adds no public API to `scalus-testkit`.
  The transaction of the test has a validity interval, so the test also checks
  `[kupmios.ogmios.slot-config]` on a custom network.

## Execution order

*Informative.* Each step ends with `sbt quick` green.

1. `ProtocolParamsJson.readOgmios` and `ProtocolParams.fromOgmiosJson` in `scalus-core`,
   with tests in the style of `ProtocolParamsJsonTest`.
2. The other Ogmios JSON codecs: UTxO, tip, genesis, era summaries, submit result and error.
3. `OgmiosProvider` with its factory and unit tests.
4. `KupoClient` with unit tests.
5. `KupmiosProvider` with unit tests.
6. Integration test.
7. Docs: a section in `scalus-site/content/dapp-development/blockchain-providers.mdx`, and a
   `CHANGELOG.md` entry. The docs state `[kupmios.assume.patterns]` and that
   `OgmiosProvider` alone has no `checkTransaction`.

## Left to the builder

- The exact case classes of a Kupo match and of the health result.
- Whether a derived jsoniter-scala codec is worth its compile-time dependency on
  `jsoniter-scala-macros` in `scalus-cardano-ledger`.
- The mapping from Ogmios error codes to the cases of `NodeSubmitError`.
- How the JS and JVM default backends are shared with `BlockfrostProviderPlatform`.
- Overloads that take an explicit `Backend[Future]` and `ExecutionContext`.

## Open questions

*Informative.* Both questions of the first draft are closed by the integration test.

- Kupo starts in the Yaci DevKit container only with `kupo_enabled=true`, which
  `YaciContainer` cannot set without new `scalus-testkit` API. So the integration test starts
  its own Kupo container against the Ogmios of Yaci DevKit.
- Yaci DevKit ships Ogmios v6.14. Every codec reads its real output. Ogmios v7 is covered
  only by recorded JSON that follows the v7 schema. No test runs a real Ogmios v7.
