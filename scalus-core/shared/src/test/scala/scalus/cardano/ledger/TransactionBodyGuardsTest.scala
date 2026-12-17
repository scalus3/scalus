package scalus.cardano.ledger

import io.bullet.borer.Cbor
import org.scalatest.funsuite.AnyFunSuite
import scalus.uplc.builtin.ByteString

import scala.annotation.nowarn
import scala.deriving.Mirror

/** Key 14 of a transaction body: the guards, and `requiredSigners`, their deprecated mirror.
  *
  * The decoding tests follow upstream's `goldenGuards` (Dijkstra `Binary/Golden.hs`), for a
  * top-level body (`TopTx`), with another key hash. The mirror tests are the rows of the table in
  * docs/design/plutus4/01-ledger-model.md, "The mirror invariant".
  */
class TransactionBodyGuardsTest extends AnyFunSuite with TransactionBodyCbor {
    private val v8 = ProtocolVersion.valentinePV
    private val v9 = ProtocolVersion.conwayPV
    private val v11 = ProtocolVersion.vanRossemPV
    private val v12 = ProtocolVersion.dijkstraPV

    // A < B < C
    private val A = AddrKeyHash.fromHex("0a" * 28)
    private val B = AddrKeyHash.fromHex("0b" * 28)
    private val C = AddrKeyHash.fromHex("0c" * 28)
    private val S = ScriptHash.fromHex("05" * 28)

    private def k(hash: AddrKeyHash): Credential = Credential.KeyHash(hash)
    private val s: Credential = Credential.ScriptHash(S)

    private def guards(credentials: Credential*): TaggedOrderedStrictSet[Credential] =
        if credentials.isEmpty then TaggedOrderedStrictSet.empty
        else TaggedOrderedStrictSet.from(credentials)

    private def signers(hashes: AddrKeyHash*): TaggedSortedSet[AddrKeyHash] =
        TaggedSortedSet.from(hashes)

    private val input =
        TransactionInput(TransactionHash.fromByteString(ByteString.fromHex("01" * 32)), 0)
    private val noGuards = TransactionBody(TaggedSortedSet(input), IndexedSeq.empty, Coin(0))
    private def withGuards(credentials: Credential*) = noGuards.copy(guards = guards(credentials*))

    @nowarn("msg=requiredSigners") // the deprecated mirror, read as an old caller reads it
    private def requiredSigners(body: TransactionBody): Seq[AddrKeyHash] =
        body.requiredSigners.toSeq

    /** Asserts the guards of `body`, and that both mirrors hold their key hashes, sorted */
    private def assertGuards(body: TransactionBody, expected: Credential*): Unit = {
        assert(body.guards.toSeq == expected)
        val keyHashes = expected.collect { case Credential.KeyHash(hash) => hash }
        assert(body.keyHashGuards.toSeq == keyHashes.sorted[AddrKeyHash])
        assert(requiredSigners(body) == keyHashes.sorted[AddrKeyHash])
    }

    private def assertDisagree(create: => TransactionBody): Unit = {
        val e = intercept[IllegalArgumentException](create)
        assert(e.getMessage.contains("requiredSigners and guards disagree: set only guards"))
    }

    // ---- Decoding: upstream's fixtures ----

    // The body of upstream's fixtures: no inputs, no outputs, no fee, and key 14 when given
    private val base = Seq(0 -> tagged(), 1 -> cborArray(), 2 -> value(Coin(0)))
    private def withKey14(key14: Item) = bodyBytes(base :+ (14 -> key14))

    private val keyHashElement = value(A)
    private val credentialElement = cborArray(value(0), value(A))

    private val tagForms: Seq[(String, Item => Item)] = Seq(
      "untagged" -> (item => item),
      "tagged" -> (item => w => item(w.writeTag(io.bullet.borer.Tag.Other(258))))
    )
    private val listForms: Seq[(String, Seq[Item] => Item)] = Seq(
      "definite" -> (items => cborArray(items*)),
      "indefinite" -> (items => indefiniteArray(items*))
    )
    private val elementForms =
        Seq("key hashes" -> keyHashElement, "credentials" -> credentialElement)

    private val forms: Seq[(String, Seq[Item] => Item)] =
        for
            (tagName, tag) <- tagForms
            (listName, list) <- listForms
        yield (s"$tagName $listName", (items: Seq[Item]) => tag(list(items)))

    // tag 258, a definite array, the key-hash form
    private val canonical = withKey14(tagged(keyHashElement))

    test("upstream's guards decode at 12 in every form, and replay their bytes") {
        val omitted = bodyBytes(base)
        val decoded = decodeKeepRaw(omitted, v12).get
        assert(decoded.value.guards.toSeq.isEmpty)
        assert(hex(decoded.raw) == hex(omitted))

        for
            (formName, form) <- forms
            (elementName, element) <- elementForms
        do
            val bytes = withKey14(form(Seq(element)))
            val decoded = decodeKeepRaw(bytes, v12).get
            assert(decoded.value.guards.toSeq == Seq(k(A)), s"$formName $elementName")
            assert(hex(decoded.raw) == hex(bytes), s"$formName $elementName")
    }

    test("upstream's empty and repeated guards fail at 12 in every form") {
        for (formName, form) <- forms do
            assertRejected(
              decode(withKey14(form(Seq.empty)), v12),
              "Guards (key 14 of TransactionBody) must be non-empty"
            )
            for (elementName, element) <- elementForms do
                assertRejected(
                  decode(withKey14(form(Seq(element, element))), v12),
                  "Final number of elements: 1 does not match the total count that was decoded: 2"
                )
    }

    test("a decoded body re-encodes its guards in the canonical form") {
        for
            (formName, form) <- forms
            (elementName, element) <- elementForms
        do
            val decoded = decode(withKey14(form(Seq(element))), v12).get
            assert(
              hex(Cbor.encode(decoded).toByteArray) == hex(canonical),
              s"$formName $elementName"
            )
    }

    test("other forms keep the order and the kinds of their guards") {
        val scriptElement = cborArray(value(1), value(S))
        val bElement = cborArray(value(0), value(B))
        val aElement = cborArray(value(0), value(A))

        val credentials = decode(withKey14(indefiniteArray(scriptElement, bElement, aElement)), v12)
        assertGuards(credentials.get, s, k(B), k(A))
        // A script guard needs the credential form, tagged and definite
        assert(
          hex(Cbor.encode(credentials.get).toByteArray) ==
              hex(withKey14(tagged(scriptElement, bElement, aElement)))
        )

        // Credentials that are all key hashes re-encode in the key-hash form, in their order
        val keyHashes = decode(withKey14(cborArray(bElement, aElement)), v12)
        assertGuards(keyHashes.get, k(B), k(A))
        assert(
          hex(Cbor.encode(keyHashes.get).toByteArray) ==
              hex(withKey14(tagged(value(B), value(A))))
        )
    }

    test("a Dijkstra body with the key-hash guards [B, A] re-encodes as [B, A]") {
        val bytes = withKey14(tagged(value(B), value(A)))
        val decoded = decode(bytes, v12).get
        assertGuards(decoded, k(B), k(A))
        assert(hex(Cbor.encode(decoded).toByteArray) == hex(bytes))
    }

    test("from 12 every guard takes the form of the first") {
        assert(decode(withKey14(tagged(cborArray(value(0), value(A)), value(B))), v12).isFailure)
        assert(decode(withKey14(tagged(value(A), cborArray(value(0), value(B)))), v12).isFailure)
    }

    test("below 12 guards are key hashes, which keep their wire order") {
        for pv <- Seq(v8, v9, v11) do
            assert(decode(withKey14(tagged(credentialElement)), pv).isFailure)
            assert(decode(withKey14(tagged(cborArray(value(1), value(S)))), pv).isFailure)

            val bytes = withKey14(tagged(value(B), value(A)))
            val decoded = decodeKeepRaw(bytes, pv).get
            assertGuards(decoded.value, k(B), k(A))
            assert(hex(decoded.raw) == hex(bytes))
            assert(hex(Cbor.encode(decoded.value).toByteArray) == hex(bytes))
    }

    test("from protocol version 9 empty or repeated guards fail; below it they decode") {
        for pv <- Seq(v9, v11) do
            assertRejected(
              decode(withKey14(tagged()), pv),
              "Guards (key 14 of TransactionBody) must be non-empty"
            )
            assertRejected(
              decode(withKey14(tagged(value(B), value(B))), pv),
              "does not match the total count that was decoded"
            )
        assertGuards(decode(withKey14(tagged()), v8).get)
        assertGuards(decode(withKey14(tagged(value(B), value(B), value(A))), v8).get, k(B), k(A))
    }

    // ---- The mirror ----

    test("copy follows the rule of the mirror, row by row") {
        val ba = withGuards(k(B), k(A))
        // A Conway body requiring B: the old field sorted the set
        assertGuards(withGuards(k(B)).copy(requiredSigners = signers(A, B)), k(A), k(B))
        assertGuards(ba.copy(fee = Coin(1)), k(B), k(A))
        assertGuards(ba.copy(requiredSigners = signers(C)), k(C))
        assertGuards(ba.copy(requiredSigners = signers()))
        assertGuards(
          ba.copy(requiredSigners = TaggedSortedSet.from(requiredSigners(ba) :+ C)),
          k(A),
          k(B),
          k(C)
        )
        assertGuards(ba.copy(guards = guards(k(B), s, k(A))), k(B), s, k(A))
        assertGuards(ba.copy(guards = guards()))
        assertGuards(withGuards(k(B), s, k(A)).copy(requiredSigners = signers(A, C)), s, k(A), k(C))
        assertGuards(
          withGuards(k(A)).copy(guards = guards(k(B), k(A)), requiredSigners = signers(A, B)),
          k(B),
          k(A)
        )
        assertDisagree(
          withGuards(k(A)).copy(guards = guards(k(B)), requiredSigners = signers(A, C))
        )
    }

    test("apply follows the rule of the mirror, row by row") {
        def apply(
            requiredSigners: TaggedSortedSet[AddrKeyHash],
            guards: TaggedOrderedStrictSet[Credential]
        ) = TransactionBody(
          inputs = TaggedSortedSet(input),
          outputs = IndexedSeq.empty,
          fee = Coin(0),
          requiredSigners = requiredSigners,
          guards = guards
        )
        assertGuards(apply(signers(B, A), guards()), k(A), k(B))
        assertGuards(apply(signers(), guards(k(B), s, k(A))), k(B), s, k(A))
        assertGuards(apply(signers(A, B), guards(k(B), k(A))), k(B), k(A))
        assertDisagree(apply(signers(A), guards(s)))
        // Cannot be told apart from a legacy call: the old signers with empty guards
        assertGuards(apply(signers(A), guards()), k(A))
    }

    test("a body without guards builds through apply and through copy") {
        assertGuards(noGuards)
        assertGuards(withGuards(k(A)).copy(requiredSigners = signers()))
        // a map of inputs, outputs and fee: no key 14
        assert(hex(Cbor.encode(noGuards).toByteArray).startsWith("a3"))
    }

    test("fromProduct takes the 21 fields by the rule of apply, and the 20 of Scalus 1.5") {
        val mirror = summon[Mirror.ProductOf[TransactionBody]]
        def product(
            requiredSigners: TaggedSortedSet[AddrKeyHash],
            guards: TaggedOrderedStrictSet[Credential]
        ) = {
            val fields = noGuards.productIterator.toArray
            fields(11) = requiredSigners
            fields(20) = guards
            Tuple.fromArray(fields)
        }
        assert(noGuards.productArity == 21)
        assertGuards(mirror.fromProduct(product(signers(), guards(k(B), s, k(A)))), k(B), s, k(A))
        assertGuards(mirror.fromProduct(product(signers(B, A), guards())), k(A), k(B))
        assertDisagree(mirror.fromProduct(product(signers(A), guards(s))))

        val old = noGuards.productIterator.take(20).toArray
        old(11) = signers(B, A)
        assertGuards(mirror.fromProduct(Tuple.fromArray(old)), k(A), k(B))
    }

    @nowarn("cat=deprecation") // the overloads of Scalus 1.5
    private def legacyCalls(signers: TaggedSortedSet[AddrKeyHash], body: TransactionBody) = {
        val constructed = new TransactionBody(
          TaggedSortedSet(input),
          IndexedSeq.empty,
          Coin(0),
          None,
          TaggedOrderedStrictSet.empty,
          None,
          None,
          None,
          None,
          None,
          TaggedSortedSet.empty[TransactionInput],
          signers,
          None,
          None,
          None,
          TaggedSortedSet.empty[TransactionInput],
          None,
          TaggedOrderedSet.empty,
          None,
          None
        )
        val applied = TransactionBody(
          TaggedSortedSet(input),
          IndexedSeq.empty,
          Coin(0),
          None,
          TaggedOrderedStrictSet.empty,
          None,
          None,
          None,
          None,
          None,
          TaggedSortedSet.empty[TransactionInput],
          signers,
          None,
          None,
          None,
          TaggedSortedSet.empty[TransactionInput],
          None,
          TaggedOrderedSet.empty,
          None,
          None
        )
        val copied = body.copy(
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
          signers,
          body.networkId,
          body.collateralReturnOutput,
          body.totalCollateral,
          body.referenceInputs,
          body.votingProcedures,
          body.proposalProcedures,
          body.currentTreasuryValue,
          body.donation
        )
        (constructed, applied, copied)
    }

    test("the 20-parameter constructor, apply and copy of Scalus 1.5 are legacy calls") {
        val body = withGuards(k(B), s, k(A))
        val (constructed, applied, unchanged) = legacyCalls(signers(B, A), body)
        assertGuards(constructed, k(A), k(B))
        assertGuards(applied, k(A), k(B))
        // copy keeps the guards of the body, and follows the rule of copy
        assertGuards(unchanged, k(B), s, k(A))
        val (_, _, changed) = legacyCalls(signers(A, C), body)
        assertGuards(changed, s, k(A), k(C))
    }

    // ---- Encoding of built bodies ----

    private def key14Hex(body: TransactionBody): String = {
        val encoded = hex(Cbor.encode(body).toByteArray)
        encoded.substring(encoded.indexOf("0ed90102"))
    }

    test("a body built through requiredSigners encodes key 14 as before: tag 258, sorted") {
        val sortedAB = "0ed90102" + "82" + "581c" + "0a" * 28 + "581c" + "0b" * 28
        assert(key14Hex(withGuards(k(B)).copy(requiredSigners = signers(A, B))) == sortedAB)
        assert(
          key14Hex(
            TransactionBody(
              inputs = TaggedSortedSet(input),
              outputs = IndexedSeq.empty,
              fee = Coin(0),
              requiredSigners = signers(B, A)
            )
          ) == sortedAB
        )
    }

    test("guards encode in their order, with a script guard in the credential form") {
        assert(
          key14Hex(withGuards(k(B), s, k(A))) ==
              "0ed90102" + "83" + "8200581c" + "0b" * 28 + "8201581c" + "05" * 28 + "8200581c" +
              "0a" * 28
        )
        assert(
          key14Hex(withGuards(k(B), k(A))) ==
              "0ed90102" + "82" + "581c" + "0b" * 28 + "581c" + "0a" * 28
        )
    }
}
