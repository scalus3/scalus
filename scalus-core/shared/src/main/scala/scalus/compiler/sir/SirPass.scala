package scalus.compiler.sir

/** A pass over SIR that the compiler is given, in [[scalus.compiler.Options.sirPasses]].
  *
  * A library that gives its code a form the script must not have writes a pass that removes it. The
  * compiler runs the pass on the SIR it lowers, before its own passes, and lowers what the pass
  * returns.
  *
  * A pass is a walk of the term, and no match on its root. The SIR it is given is linked, and is
  * not always a program as it was compiled: a `CompiledPlutus` applied to a parameter is the
  * program applied to a constant, with the same options, and `SIR.toUplc` lowers any term. So a
  * pass must give the same code for a program and for the program inside another term.
  *
  * The functions that only the pass gives a meaning are written with [[RemovedByPass]], so that a
  * program compiled without the pass is refused.
  *
  * What a pass returns is checked by nothing but the lowering: it must be SIR that is well typed,
  * with every variable bound. A later version may have an option to check the types, of what each
  * pass returns or of the final SIR only. The type checker for it is in
  * `scalus.compiler.sir.typing`, and only tests run it now.
  *
  * The definitions around the program, the `let`s at its head whose names have a dot, are nested
  * again after the passes, in the order the code uses them. One that the code does not use is left
  * out. A pass must leave the definitions at the head: those it moves inside the code, as where it
  * puts a lambda around the whole program, keep the order they have, which can depend on the
  * specification clauses.
  *
  * A verifier reads the SIR after the passes: the types of the functions, and the clauses of
  * [[scalus.cardano.onchain.plutus.prelude.Spec]]. So a pass must keep each clause of a function
  * that it keeps, in that function and with the source position of its call. It can write the
  * condition in another way only where the condition says the same of the new code; a clause inside
  * the condition of another is a part of that condition. The compiler removes the clauses after the
  * passes, and `FunctionDef.fromCompiled` of scalus-verification refuses a program whose passes
  * lose one. It knows a function by its name, so it does not look for the clauses of a function
  * that a pass renames.
  */
trait SirPass {

    /** The name of the pass, for what reports a pass by its name. */
    def name: String

    /** The SIR of the same program after the pass. */
    def apply(sir: SIR): SIR
}

object SirPass {

    /** A pass of the given name that applies `transform`. */
    def apply(name: String)(transform: SIR => SIR): SirPass = {
        val passName = name
        new SirPass {
            def name: String = passName
            def apply(sir: SIR): SIR = transform(sir)
        }
    }
}
