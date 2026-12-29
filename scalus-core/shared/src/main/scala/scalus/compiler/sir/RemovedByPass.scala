package scalus.compiler.sir

import scalus.cardano.onchain.plutus.prelude.fail
import scalus.compiler.Compile

/** What a function does that only a pass of [[scalus.compiler.Options.sirPasses]] gives a meaning.
  *
  * A library whose pass replaces the calls of a function writes the body of the function as a call
  * of [[removedBy]], with the name of the pass. A program that is lowered with such a call still in
  * it was compiled without the pass, and is refused with the name of the pass. Without the refusal
  * it would be a script that always fails.
  */
@Compile
object RemovedByPass {

    /** Code that the pass named `pass` removes. `pass` is a string literal. */
    def removedBy[A](pass: String): A = fail("code that a SIR pass removes is run")
}
