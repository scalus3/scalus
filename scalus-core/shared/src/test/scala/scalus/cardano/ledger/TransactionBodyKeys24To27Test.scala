package scalus.cardano.ledger

import io.bullet.borer.Cbor
import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.address.{Network, StakeAddress, StakePayload}
import scalus.uplc.builtin.{ByteString, Data}

import scala.annotation.nowarn
import scala.collection.immutable.SortedMap
import scala.deriving.Mirror

/** Keys 24 to 27 of a transaction body, from protocol version 12: the required top-level guards,
  * the direct deposits, and the two kinds of account balance intervals. They follow
  * `DijkstraTxBodyRaw`'s decoder and encoder (Dijkstra/TxBody.hs) and `AccountBalanceInterval`'s
  * (Dijkstra/Scripts.hs). Upstream has no golden fixtures for them.
  */
class TransactionBodyKeys24To27Test extends AnyFunSuite with TransactionBodyCbor {
    import AccountBalanceInterval.*

    private val v11 = ProtocolVersion.vanRossemPV
    private val v12 = ProtocolVersion.dijkstraPV

    private val A = AddrKeyHash.fromHex("0a" * 28)
    private val S = ScriptHash.fromHex("05" * 28)
    private val keyGuard: Credential = Credential.KeyHash(A)
    private val scriptGuard: Credential = Credential.ScriptHash(S)

    // A script account sorts before a key account, as in the ledger's `Ord AccountAddress`
    private val scriptAccount = RewardAccount(StakeAddress(Network.Mainnet, StakePayload.Script(S)))
    private val keyAccount = RewardAccount(
      StakeAddress(Network.Mainnet, StakePayload.Stake(Hash(ByteString.fromHex("0a" * 28))))
    )

    private val input =
        TransactionInput(TransactionHash.fromByteString(ByteString.fromHex("01" * 32)), 0)
    private val plain = TransactionBody(TaggedSortedSet(input), IndexedSeq.empty, Coin(0))
    private val full = plain.copy(
      requiredTopLevelGuards = SortedMap(keyGuard -> None, scriptGuard -> Some(Data.I(BigInt(1)))),
      directDeposits = SortedMap(keyAccount -> Coin(2), scriptAccount -> Coin(3)),
      accountBalanceIntervals = SortedMap(
        keyAccount -> Exact(Coin(7)),
        scriptAccount -> BothBounds(Coin(1), Coin(5))
      ),
      startingAccountBalanceIntervals = SortedMap(
        keyAccount -> UpperBound(Coin(9)),
        scriptAccount -> LowerBound(Coin(1))
      )
    )

    // The CBOR of the keys and values above
    private val scriptCredentialHex = "8201581c" + "05" * 28
    private val keyCredentialHex = "8200581c" + "0a" * 28
    private val scriptAccountHex = "581df1" + "05" * 28
    private val keyAccountHex = "581de1" + "0a" * 28
    private val key24 = "1818a2" + scriptCredentialHex + "01" + keyCredentialHex + "f6"
    private val key25 = "1819a2" + scriptAccountHex + "03" + keyAccountHex + "02"
    private val key26 = "181aa2" + scriptAccountHex + "820105" + keyAccountHex + "07"
    private val key27 = "181ba2" + scriptAccountHex + "8201f6" + keyAccountHex + "82f609"

    private val plainHex = hex(Cbor.encode(plain).toByteArray)
    private val fullHex = "a7" + plainHex.drop(2) + key24 + key25 + key26 + key27

    private def bytesOf(hexString: String): Array[Byte] = ByteString.fromHex(hexString).bytes

    private val nullItem: Item = _.writeNull()

    private def cborMap(entries: (Item, Item)*): Item = { w =>
        w.writeMapHeader(entries.size)
        entries.foreach { (k, v) =>
            k(w); v(w)
        }
    }

    private def indefiniteMap(entries: (Item, Item)*): Item = { w =>
        w.writeMapStart()
        entries.foreach { (k, v) =>
            k(w); v(w)
        }
        w.writeBreak()
    }

    private def interval(i: AccountBalanceInterval): Item = value(i)

    // The base of a hand-written body: inputs, outputs and fee
    private val base = Seq(0 -> value(plain.inputs), 1 -> cborArray(), 2 -> value(Coin(0)))

    private def decodeInterval(item: Item) =
        Cbor.decode(cbor(item)).to[AccountBalanceInterval].valueTry

    test("keys 24 to 27 come after the fields of Conway, each map in the order of its keys") {
        assert(plainHex.startsWith("a3"))
        assert(hex(Cbor.encode(full).toByteArray) == fullHex)
    }

    test("a body with keys 24 to 27 decodes at version 12, and keeps its bytes") {
        assert(decode(bytesOf(fullHex), v12).get == full)
        val kept = decodeKeepRaw(bytesOf(fullHex), v12).get
        assert(kept.value == full)
        assert(hex(kept.raw) == fullHex)
    }

    test("maps in another order, or of an indefinite length, decode and re-encode in key order") {
        val decoded = body(v12)(
          (base ++ Seq(
            24 -> indefiniteMap(
              value(keyGuard) -> nullItem,
              value(scriptGuard) -> value(Data.I(BigInt(1)): Data)
            ),
            25 -> cborMap(
              value(keyAccount) -> value(Coin(2)),
              value(scriptAccount) -> value(Coin(3))
            ),
            26 -> cborMap(
              value(keyAccount) -> interval(Exact(Coin(7))),
              value(scriptAccount) -> interval(BothBounds(Coin(1), Coin(5)))
            ),
            27 -> indefiniteMap(
              value(keyAccount) -> interval(UpperBound(Coin(9))),
              value(scriptAccount) -> interval(LowerBound(Coin(1)))
            )
          ))*
        ).get
        assert(decoded == full)
        assert(hex(Cbor.encode(decoded).toByteArray) == fullHex)
    }

    private val oneEntry: Map[Int, Item] = Map(
      24 -> cborMap(value(keyGuard) -> nullItem),
      25 -> cborMap(value(keyAccount) -> value(Coin(2))),
      26 -> cborMap(value(keyAccount) -> interval(Exact(Coin(7)))),
      27 -> cborMap(value(keyAccount) -> interval(Exact(Coin(7))))
    )

    test("below protocol version 12 keys 24 to 27 are unknown") {
        for (key, item) <- oneEntry do
            assert(body(v12)((base :+ (key -> item))*).isSuccess, key)
            assertRejected(
              body(v11)((base :+ (key -> item))*),
              s"Unknown key $key in TransactionBody"
            )
    }

    test("an empty map fails at each key") {
        val names = Map(
          24 -> "Required top-level guards",
          25 -> "Direct deposits",
          26 -> "Account balance intervals",
          27 -> "Starting account balance intervals"
        )
        for (key, name) <- names do
            assertRejected(
              body(v12)((base :+ (key -> cborMap()))*),
              s"$name (key $key of TransactionBody) must be non-empty"
            )
    }

    test("a repeated key in a map fails") {
        val repeated = Map(
          24 -> cborMap(value(keyGuard) -> nullItem, value(keyGuard) -> nullItem),
          25 -> cborMap(value(keyAccount) -> value(Coin(2)), value(keyAccount) -> value(Coin(3))),
          26 -> cborMap(
            value(keyAccount) -> interval(Exact(Coin(7))),
            value(keyAccount) -> interval(Exact(Coin(8)))
          ),
          27 -> indefiniteMap(
            value(keyAccount) -> interval(Exact(Coin(7))),
            value(keyAccount) -> interval(Exact(Coin(7)))
          )
        )
        for (key, item) <- repeated do
            assertRejected(body(v12)((base :+ (key -> item))*), "Repeated map key")
    }

    test("an interval decodes in each form of the CDDL, and encodes in its form") {
        val forms = Seq(
          LowerBound(Coin(1)) -> cborArray(value(Coin(1)), nullItem),
          UpperBound(Coin(5)) -> cborArray(nullItem, value(Coin(5))),
          BothBounds(Coin(1), Coin(5)) -> cborArray(value(Coin(1)), value(Coin(5))),
          Exact(Coin(7)) -> value(Coin(7))
        )
        for (expected, item) <- forms do
            assert(decodeInterval(item).get == expected)
            assert(
              hex(Cbor.encode(expected: AccountBalanceInterval).toByteArray) == hex(cbor(item))
            )
        assert(
          decodeInterval(indefiniteArray(value(Coin(1)), value(Coin(5)))).get ==
              BothBounds(Coin(1), Coin(5))
        )
    }

    test("an interval without bounds, with three, or with a negative coin fails") {
        assertRejected(
          decodeInterval(cborArray(nullItem, nullItem)),
          "Both interval bounds cannot be nil."
        )
        assertRejected(
          decodeInterval(cborArray(value(Coin(1)), value(Coin(5)), value(Coin(9)))),
          "AccountBalanceInterval has 2 bounds, got 3"
        )
        assertRejected(
          decodeInterval(indefiniteArray(value(Coin(1)), value(Coin(5)), value(Coin(9)))),
          "AccountBalanceInterval has 2 bounds, got more"
        )
        assertRejected(decodeInterval(value(-1L)), "Coin must be non-negative")
    }

    test("copy keeps keys 24 to 27, and fromProduct takes them, or the 20 fields of Scalus 1.5") {
        val withFee = full.copy(fee = Coin(1))
        assert(withFee.fee == Coin(1))
        assert(withFee.copy(fee = Coin(0)) == full)
        assert(legacyCopy(full) == full)

        val mirror = summon[Mirror.ProductOf[TransactionBody]]
        assert(mirror.fromProduct(Tuple.fromArray(full.productIterator.toArray)) == full)
        assert(
          mirror.fromProduct(Tuple.fromArray(full.productIterator.take(20).toArray)) == plain
        )
    }

    @nowarn("cat=deprecation") // the copy of Scalus 1.5, with every field positional
    private def legacyCopy(body: TransactionBody) = body.copy(
      body.inputs,
      body.outputs,
      body.fee,
      body.ttl,
      body.certificates,
      body.withdrawals,
      body.auxiliaryDataHash,
      body.validityStartSlot,
      body.mint,
      body.scriptDataHash,
      body.collateralInputs,
      body.requiredSigners,
      body.networkId,
      body.collateralReturnOutput,
      body.totalCollateral,
      body.referenceInputs,
      body.votingProcedures,
      body.proposalProcedures,
      body.currentTreasuryValue,
      body.donation
    )

    test("the printed body shows keys 24 to 27") {
        import scalus.utils.Pretty
        val printed = Pretty[TransactionBody].pretty(full, scalus.utils.Style.Normal).render(200)
        for label <- Seq(
              "requiredTopLevelGuards:",
              "directDeposits:",
              "accountBalanceIntervals:",
              "startingAccountBalanceIntervals:"
            )
        do assert(printed.contains(label), printed)
        assert(printed.contains(s"- KeyHash(${A.toHex})"), printed)
        assert(printed.contains(">= 0.000001, < 0.000005"), printed)
        assert(printed.contains("== 0.000007"), printed)
        assert(printed.contains("< 0.000009"), printed)
    }
}
