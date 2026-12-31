Source: https://scalus.org/docs/dapp-development/blockchain-providers

# Blockchain Providers

The `Provider` trait is Scalus's abstraction for interacting with the Cardano blockchain. Providers allow you to send transactions and query blockchain state in a consistent way, regardless of whether you're working with a real blockchain, test node, or local emulator.

## Overview

The `Provider` interface provides methods for:
- Querying UTxOs by address, datum, or tokens
- Submitting CBOR-encoded transactions
- Retrieving transaction information
- Accessing blockchain state

## Available Providers

### Emulator

The `Emulator` implements the `Provider` trait but operates entirely locally, without any network connection. It provides:
- In-memory UTxO set management
- Local transaction validation using [ledger rules](/ledger/ledger-rules)
- Instant feedback without network delays
- Perfect isolation for testing

The Emulator is ideal for:
- Unit test suites
- Rapid development iterations
- Scenarios where launching a local node would be inconvenient

Learn more about the Emulator in the [Emulator documentation](/docs/testing/emulator).

### BlockfrostProvider

`BlockfrostProvider` connects to the Cardano blockchain via any Blockfrost-compatible API. The Blockfrost API has become a de-facto standard implemented by multiple providers including [Demeter](https://demeter.run/docs/blockfrost), [Yaci DevKit](https://github.com/bloxbean/yaci-devkit), and others.

This provider is useful for:
- Verifying transactions and scripts against a real blockchain
- Testing against testnets (preview, preprod) or local devnets
- Production deployments

**Creating a BlockfrostProvider:**

```scala
import scalus.cardano.node.BlockfrostProvider
import scalus.utils.await
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.duration.*

// Connect to preprod testnet through Demeter
val provider = BlockfrostProvider.demeterPreprod("your-demeter-key").await(30.seconds)

// Other networks:
// BlockfrostProvider.demeterMainnet("your-demeter-key").await(30.seconds)
// BlockfrostProvider.demeterPreview("your-demeter-key").await(30.seconds)
// BlockfrostProvider.localYaci().await(30.seconds)
```

The same API works on both JVM and JavaScript platforms.

**Demeter:**

[Demeter](https://demeter.run/docs/blockfrost) serves the Blockfrost API. Create a Blockfrost
port for one network in the Demeter console and use its key. A key works for one network only.

**blockfrost.io:**

Blockfrost shuts down: preview on 15 December 2026, preprod on 30 December 2026, mainnet on
31 January 2027. Until then `BlockfrostProvider.mainnet`, `preprod` and `preview` connect to
blockfrost.io with a Blockfrost project id.

Demeter differs from Blockfrost in a few places:
- It answers HTTP 429 when you are over the request limit of your plan. The provider waits and
  sends the request again. It sends a request 7 times at most, over about one minute.
- `GET /` gives the version only. `fetchApiRoot` returns an empty `url`.
- A host with an older Dolos can have no mempool endpoints. `checkTransaction` then reports a
  submitted transaction as `NotFound`, not `Pending`, until a block contains it.

For any other Blockfrost-compatible host, pass its base URL:

```scala
import scalus.cardano.address.Network
import scalus.cardano.ledger.SlotConfig

val provider = BlockfrostProvider
    .create("your-api-key", "https://your-host.example", Network.Testnet, SlotConfig.preprod)
    .await(30.seconds)
```

### Self-hosted node: Ogmios and Kupo

`KupmiosProvider` reads the chain from your own cardano-node. It needs no third-party service. It uses two services that sit next to the node:

- [Ogmios](https://ogmios.dev) gives the protocol parameters, the tip and the submission of a transaction. It also gives UTxOs by address and by output reference.
- [Kupo](https://cardanosolutions.github.io/kupo/) is an index of the chain. It finds outputs by address, asset or transaction, and it finds datums and scripts.

The node is the source of every UTxO that a query returns. Kupo only tells the provider which output references to look up. An output that Kupo lists and the node does not hold is dropped. An output that the node holds is dropped too, when its address, value or reference at the node does not match the query. A datum from Kupo is checked against its hash.

**Creating a KupmiosProvider:**

```scala
import scalus.cardano.node.{KupmiosProvider, KupoClient, OgmiosProvider}
import scalus.utils.await
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.duration.*

val ogmios = OgmiosProvider.create("http://localhost:1337").await(30.seconds)
val kupo = KupoClient("http://localhost:1442")
val provider = KupmiosProvider(ogmios, kupo)

val utxos = provider.findUtxos(myAddress).await(30.seconds)
```

`OgmiosProvider.create` reads the protocol parameters, the genesis and the era summaries once. Scala code passes the `ExecutionContext` as a `given`. Java and Kotlin code pass it as the last parameter: `OgmiosProvider.create(url, ec)` and `KupoClient.apply(url, ec)`.

The tested versions are Ogmios v6.14 and Kupo v2.12.

**Starting the services:**

```bash
# Ogmios, next to a cardano-node
ogmios --node-socket /path/to/node.socket --node-config /path/to/config.json --host 127.0.0.1 --port 1337

# Kupo, with Ogmios as its source of blocks
kupo --ogmios-host localhost --ogmios-port 1337 --host 127.0.0.1 --port 1442 \
     --since origin --match '*' --workdir /path/to/kupo-db
```

Ogmios and Kupo must follow the same network. Neither service has authentication, so keep the path to them private: `localhost` or a private network.

The command above indexes the whole chain. That fits a devnet. On mainnet it needs a long sync and a large database. There, give `--match` only the patterns that the application queries, and give `--since` a point shortly before the first transaction of the application.

**Operator notes:**

- Kupo answers only for the patterns it indexes. A query for an address that `--match` does not cover gives an empty result, not an error. Use `--match '*'` or list every address, asset and transaction pattern that the application queries.
- Do not start Kupo with `--prune-utxo` if the application calls `checkTransaction`. The status of a transaction comes from the outputs that the transaction created, and pruning removes the spent ones.
- `checkTransaction` gives `Confirmed` or `NotFound`. It never gives `Pending`, because Kupo does not see the mempool.
- A new UTxO shows up in a query when Kupo has indexed its block. To read an output at once, query it by input with `FromInputs`: that query goes to the node only. So does `FromInputs && other`: the node checks the other source.
- The provider does not check how far Kupo is behind the node. `KupoClient.health` shows the most recent checkpoint of Kupo and the tip of the node.
- Kupo does not index the genesis outputs of a network. On a devnet, a wallet that has funds from the genesis is not found by an address query until it receives a transaction output. Reading it by transaction input works.
- In `pollForConfirmation`, a failed status request counts as one attempt.

### OgmiosProvider

`OgmiosProvider` works without Kupo. It serves:

- `fetchLatestParams`, `currentSlot`, `cardanoInfo` and `submit`
- UTxO queries by address (`FromAddress`) and by output reference (`FromInputs`)

It has no index. A query by asset, by transaction or by payment credential gives `UtxoQueryError.NotSupported`. The methods `getDatum`, `checkTransaction` and `pollForConfirmation` fail with `UnsupportedOperationException`, because Ogmios cannot look up a datum or the status of a transaction. `submitAndPoll` fails the same way, before it sends the transaction. To submit with `OgmiosProvider` alone, use `submit`. Use `KupmiosProvider` when you need the other methods.

```scala
val ogmios = OgmiosProvider.create("http://localhost:1337").await(30.seconds)
val result = ogmios.submit(tx).await(30.seconds)
```

### KupoClient

`KupoClient` is a small client of the Kupo HTTP API. It is not a `BlockchainProvider`. It has four methods: `matches(pattern, unspentOnly)`, `datum(hash)`, `script(hash)` and `health`.

```scala
val kupo = KupoClient("http://localhost:1442")
val found = kupo.matches(myAddress.encode.get, unspentOnly = true).await(30.seconds)
found.matches.foreach(m => println(s"${m.input}: ${m.value.coin}"))
```

Interacting with remote APIs incurs network delays, making them less suitable for rapid development cycles or unit tests. For fast local testing, use the Emulator or Yaci DevKit.

## Example Usage

Here's how you might use different providers interchangeably:

```scala
import scalus.cardano.node.{BlockfrostProvider, BlockchainProvider, Emulator}
import scalus.cardano.txbuilder.TxBuilder
import scalus.cardano.ledger.Value
import scalus.utils.await
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.duration.*

// Using Demeter, a Blockfrost-compatible API, for production/testnet
val blockfrostProvider = BlockfrostProvider.demeterPreprod("your-demeter-key").await(30.seconds)

// Using Emulator for fast local testing
val emulatorProvider = Emulator(
  Map(
    input(0) -> adaOutput(Alice.address, 100)
  )
)

// Same code works with both providers
def buildAndSubmit(provider: BlockchainProvider) = {
  val tx = TxBuilder(provider.cardanoInfo)
    .payTo(Bob.address, Value.ada(10))
    .complete(provider, Alice.address)
    .await(30.seconds)
    .transaction

  provider.submit(tx).await(30.seconds)
}

// Works with Demeter
buildAndSubmit(blockfrostProvider)

// Works with Emulator
buildAndSubmit(emulatorProvider)
```

## Querying UTXOs

Providers offer several ways to query UTXOs from the blockchain.

### Basic Queries

```scala
import scalus.cardano.address.Address.addr

val myAddress = addr"addr_test1qz2fxv2umyhttkxyxp8x0dlpdt3k6cwng5pxj3jhsydzer..."

// Query all UTXOs at an address
val utxosResult = provider.findUtxos(myAddress).await(30.seconds)

utxosResult match {
  case Right(utxos) =>
    println(s"Found ${utxos.size} UTXOs")
    utxos.foreach { case (input, output) =>
      println(s"  ${input.transactionId.toHex}#${input.index}: ${output.value.coin} lovelace")
    }
  case Left(error) =>
    println(s"Query failed: $error")
}

// Find a specific UTXO by transaction input
val specificUtxo = provider.findUtxo(Input(txHash, 0)).await(30.seconds)
```

### Query DSL

For more complex queries, use the `queryUtxos` DSL which provides a type-safe way to filter and paginate results:

```scala
import scalus.cardano.ledger.{Coin, PolicyId, AssetName}

// Query UTXOs with a specific native token
val policyId = PolicyId.fromHex("abc123...")
val assetName = AssetName.fromString("MyToken")

val tokenUtxos = provider.queryUtxos { u =>
  u.output.address == myAddress && u.output.value.hasAsset(policyId, assetName)
}.execute().await(30.seconds)

// Query with minimum lovelace amount
val largeUtxos = provider.queryUtxos { u =>
  u.output.address == myAddress && u.output.value.coin >= Coin.ada(10)
}.execute().await(30.seconds)

// Query with early termination once you have enough funds
val enoughFunds = provider.queryUtxos { u =>
  u.output.address == myAddress
}.minTotal(Coin.ada(50)).execute().await(30.seconds)

// Combine multiple conditions
val complexQuery = provider.queryUtxos { u =>
  u.output.address == myAddress &&
  u.output.value.coin >= Coin.ada(5) &&
  u.output.value.hasAsset(policyId, assetName)
}.limit(10).execute().await(30.seconds)
```

### Supported Query Expressions

The DSL supports these expressions:
- `u.output.address == addr` - filter by address
- `u.input.transactionId == txId` - filter by transaction
- `u.output.value.hasAsset(policyId, assetName)` - filter by native token
- `u.output.value.coin >= amount` - filter by minimum lovelace
- `u.output.hasDatumHash(hash)` - filter by datum hash
- `&&` - AND combination
- `||` - OR combination

Query modifiers:
- `.limit(n)` - limit number of results
- `.skip(n)` - skip first n results
- `.minTotal(amount)` - stop early once total lovelace reaches amount (optimization)

## See Also

- [Emulator](/ledger/emulator) - Local development and testing
- [Transaction Builder](/transaction-builder) - Building transactions with providers
- [Ledger Rules](/ledger/ledger-rules) - Understanding transaction validation
