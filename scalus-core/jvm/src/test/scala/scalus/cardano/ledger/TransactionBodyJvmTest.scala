package scalus.cardano.ledger

import org.scalatest.funsuite.AnyFunSuite
import scalus.uplc.builtin.ByteString

import java.lang.reflect.InvocationTargetException

/** The mirror of `requiredSigners` and `guards` from Java and through reflection: the constructor,
  * public in bytecode, checks it.
  */
class TransactionBodyJvmTest extends AnyFunSuite {
    private val A = AddrKeyHash.fromHex("0a" * 28)
    private val B = AddrKeyHash.fromHex("0b" * 28)
    private val S = ScriptHash.fromHex("05" * 28)
    private val guards: TaggedOrderedStrictSet[Credential] = TaggedOrderedStrictSet(
      Credential.KeyHash(B),
      Credential.ScriptHash(S),
      Credential.KeyHash(A)
    )

    private val input =
        TransactionInput(TransactionHash.fromByteString(ByteString.fromHex("01" * 32)), 0)
    private val body = TransactionBody(TaggedSortedSet(input), IndexedSeq.empty, Coin(0))
        .copy(guards = TaggedOrderedStrictSet(Credential.KeyHash(A)))

    test("Java changes the guards with withGuards, and with copy of every field") {
        for changed <- Seq(
              JavaTransactionBodyInterop.withGuards(body, guards.toSeq),
              JavaTransactionBodyInterop.copyWithGuards(body, guards.toSeq)
            )
        do
            assert(changed.guards.toSeq == guards.toSeq)
            assert(changed.keyHashGuards.toSeq == Seq(A, B))
    }

    test("Java cannot repeat a guard: the type of guards erases to a sequence") {
        val e = intercept[IllegalArgumentException](
          JavaTransactionBodyInterop.withGuards(
            body,
            IndexedSeq(Credential.KeyHash(A), Credential.KeyHash(A))
          )
        )
        assert(e.getMessage.contains("guards must not repeat a credential"))
    }

    test("a reflective call of the bytecode constructor fails when the mirror does not hold") {
        val constructor = classOf[TransactionBody].getConstructors
            .find(_.getParameterCount == 21)
            .get
        def construct(requiredSigners: TaggedSortedSet[AddrKeyHash]) = {
            val fields = body.copy(guards = guards).productIterator.toArray
            fields(11) = requiredSigners
            constructor.newInstance(fields.map(_.asInstanceOf[AnyRef])*)
        }
        assert(construct(TaggedSortedSet(A, B)).asInstanceOf[TransactionBody].guards == guards)
        val e = intercept[InvocationTargetException](construct(TaggedSortedSet(A)))
        assert(e.getCause.isInstanceOf[IllegalArgumentException])
        assert(e.getCause.getMessage.contains("requiredSigners must be the key hashes of guards"))
    }
}
