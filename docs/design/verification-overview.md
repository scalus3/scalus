# Verification in Scalus — overview

Status: **draft design**, partly built (§1, §9). Date: 2026-10-01; §1 brought up to date
2026-11-02, §6.4 2026-11-17, §9 2026-11-24.

This document fixes the design. The details are in
[`verification-details/`](verification-details/):
[statement semantics](verification-details/prop-semantics.md),
[statement capture](verification-details/prop-capture.md),
[the `blaster-uplc` tactic](verification-details/uplc-blaster.md),
[the Lean server](verification-details/lean-server.md), which the tactic runs its checks in, and
[Lean types for Scala types](verification-details/lean-types.md), which a workspace has for
proofs written by hand, [statements as Lean modules and as documents of the Universal
Annotation Language](verification-details/lean-export.md), and
[which clauses of a specification are checked](verification-details/specification-checks.md),
and [function mappings](verification-details/function-mappings.md): a Scala function equals a Lean
function, for compiled code and for code that runs off-chain only (proposed), and
[a protocol step in Scala and in Lean](verification-details/protocol-steps.md): a step's claim,
guard and shape, so that its validator, its builder and a Lean model are one step (proposed), and
[properties over several transactions](verification-details/multi-transaction.md): an invariant
of a thread of outputs, from statements of one transaction and a lemma in Lean (proposed), and
[a contract as a state machine](verification-details/state-machine.md): a state, its actions and
a transition function, from which Scalus writes the validator, the builder and a Lean model, with
Blaster's `#bmc` and `#kind` over the model (proposed), and
[the call rule](verification-details/call-rule.md): a call of a function with a proved contract
replaced by a value of which its postcondition holds (proposed), and
[proofs that read from the code](verification-details/readable-proofs.md): a test writes the
clause it proves over the handler's parameters and names the specs it assumes by their functions
(done), and the verifier prints the proof against the source lines (proposed).

This document describes how logical statements about Scalus code are written in Scala and how they
are proved. It fixes four layers and the contracts between them:

1. **`Prop`**, a runtime logical statement in Scalus: typed binders, connectives and tests.
2. **Syntax capture**, a compile-time mapping from Scala statement syntax to the explicit `Prop`
   nodes. Scala lambdas are only notation for introducing binders; they are not stored in `Prop`.
3. **Verification requests**, Scala values that pair a statement with the tactic that should prove it.
4. **Tactics**, the pluggable backends that discharge a statement: `blaster-uplc`, `lean-direct`,
   `scalacheck`, and later others.

The statement side lives in Scala, type-checked by scalac against the real definitions. The proof
side stays in the backends: Lean 4, Blaster and Z3 today.

---

## 1. Where we are

**`scalus-verification`** (formerly `scalus-lean-proofs`) holds what is built:

- the `scalus.verify` statement model, and the macros that capture statements (§4.3);
- the first tactic, `blaster-uplc` (`UplcBlaster`), which proves `Prop` statements about compiled
  UPLC through Lean and Blaster (§6.2), at a budget the caller gives or one it finds
  (`Budget.Auto`), or proves them of the inputs whose runs end within a budget
  (`Budget.Within`);
- quantified variables of `BigInt`, `Boolean`, `ByteString`, `String`, `Data`, lists and maps,
  and case classes and enums of them; `forAllData`, over a type's `Data` encodings, which states
  and checks what `forAll` does, and `forAllDataLimited`, which bounds the lengths of a variable's
  collections (§6.2);
- contracts (§3.7): `contract`, `totalContract`, `returnsWhen` and `failsWhen` beside a function,
  and in its body `Spec.expects`, `Spec.ensures`, `Spec.returnsWhen` and `ensuring`, which are in
  scalus-core's prelude, are erased before lowering and are read by `FunctionContract.inSource`. `verifier.guarantees` and
  `verifier.obligations` state what a validator's clauses promise and what a call owes;
- the kept results (§5.6): a run without Lean passes on the results committed beside a suite;
- one Lean server that runs the checks
  ([the Lean server](verification-details/lean-server.md));
- `LeanProofs`, which states proofs without a test framework, and `LeanProofsSuite`, its ScalaTest
  layer, in the artifact `scalus-verification-scalatest`;
- a project's Lean workspace: `LeanWorkspaceTool.init` unpacks the library from the jar, and the
  sbt plugin has `leanWorkspace`, `leanInit` and `leanBuild`.
- Lean types for a contract's case classes and enums, with their `Data` encodings
  (`LeanTypes`), written into the workspace as a module that is generated
  ([Lean types for Scala types](verification-details/lean-types.md)): the first part of a
  workspace that holds statements as Lean and takes proofs by hand (§6.4).
- the record of which clauses of the functions' specifications are checked, and by what proof,
  which a suite of proofs is held to
  ([which clauses are checked](verification-details/specification-checks.md));
- the statements proved, as Lean modules of the workspace, of which a proof by hand is a theorem,
  and as documents of the Universal Annotation Language; the sbt plugin's `leanExport` and
  `ualExport` ([statements as Lean modules](verification-details/lean-export.md)). A statement
  Scalus proved is written with the axiom `proved` of its result, which a proof by hand may cite;
- the tactic `lean-manual` (`LeanManual`), in a first version: a theorem written by hand in the
  workspace is checked to prove a statement, its kind and the lemmas it cites are read from its
  axioms, and its result is kept (§6.4). The AMM's deposit has such a proof.

The statements are about real code. `PreludeProofsTest` restates the theorems first written by
hand in Lean (§8.1). In the examples, `VestingVerificationTest`, `HtlcVerificationTest`,
`PaymentSplitterVerificationTest` and `MintingPolicyVerificationTest` prove properties of
validators over script contexts written as `Data`. The one-shot minting script, with its
deserializer, as the ledger runs it, is proved on every context of at most two inputs, two
policies and two tokens of each. ci-jvm passes on the kept results, and the Lean-Proofs workflow
recalculates them nightly and on a push that changes what the proofs are made of.

Outside `scalus.verify`, `UsdcxMintingPolicyVerificationTest` checks IOG's own statements of the
USDCx minting policy against the script Scalus compiles, in a Lean workspace of their own (§8.4).

`Spec` replaces the `spec.requires` / `spec.ensures` clauses of the first prototype, and
`VestingValidator` states its guarantees with it (§8.2), as does the one-shot `MintingPolicy`
(`scalus.examples.oneshotmint`), in `mint`, the inline function of the policy on the minting
context that a deserializer reads.

Statements are declared by name, `statement` or `refute` for a negative control, and run as
`VerificationRequest`s by `LeanProofs`, which holds each to its `ExpectedOutcome` (§4.5, §5.2).

Not built yet:

- the other tactics (§6.3, §6.5–§6.7), and what rests on `lean-direct`: induction, Lean mappings,
  lemmas in a proof, `split` and `cases`, and the contract VCG for modular proofs (§3.7, §5.5);
- script targets, target capture and `Verifier.default` (§3.6, §4.5), and function tables read
  from `@Compile` objects
  ([statement capture](verification-details/prop-capture.md#function-tables-from-compile-objects-proposed));
- a serializable `Prop`;
- the `sbt verify` runner of §5.4, which discovers verifier instances, and a report. Proofs run as
  test suites instead, and the sbt plugin's `verify` runs those suites with Lean required;
- failing a suite without a negative control (§7);
- statements harvested from `require` (§8.3);
- properties over several transactions: the lemma over a thread of outputs, and the statements
  of a step that it takes
  ([several transactions](verification-details/multi-transaction.md), phase 3a of §9).

§9 has the phases with the status of each. [The plan](verification-plan.md) orders what is not
built yet.

---

## 2. Architecture at a glance

```
 Scala source     verifier.statement("abs_nonneg", Math.abs) { f => forAll[BigInt](x => f(x) >= 0) }
                  def clamp(...) = { Spec.expects(lo <= hi); (...).ensuring(r => ...) }
                  (Scala syntax for building a typed logical statement)
      │
      │  capture — at compile time: macros build the skeleton, the plugin compiles the leaves (§4.3)
      ▼
 Prop             ∀ (x : Integer). Bool(f x ≥ 0)   with f := target `Math.abs`
                  (first-order, typed binders, SIR tests, serializable)
      │
      │  tactic
      ├──► blaster-uplc  Lean workspace: #import_uplc / #prep_uplc_run + generated goal + #blaster
      ├──► lean-direct   Lean workspace: functions and statements mapped to Lean + blaster / tactics
      ├──► scalacheck    optional backend with its own generators and evaluator
      ▼
 Verdict ──► Verifier.verify ──► Proven(Proof) / Refuted(Proof) / Inconclusive
                                └──► report, proof cache, policy tests
```

| Term | Meaning |
|---|---|
| `Prop` | The runtime logical statement object. Its syntax sugar is compiled into explicit binders, terms and logical constructors. |
| `Prop.Bool` | A Boolean SIR expression interpreted as a logical leaf by a backend. |
| SIR binder | A quantified variable represented by SIR, with its `SIRType`. |
| Target | What the statement is about: a `@Compile` function, or a compiled script such as a `PlutusV3[A]`. |
| Contract | A function's precondition and postcondition, written in its body (`spec.*`) or next to it (`contract(f)`). |
| Statement | A named logical claim that can be submitted for verification. |
| Verification request | A statement, its expected outcome and the tactic selected to check it. |
| Theorem | A statement together with a proof, produced by successful verification. |
| Tactic | A backend that turns a statement into a verdict. |
| `Verifier` | The runtime context containing function representations, statement declarations, available proofs and tactics. |
| `Verifier.verify` | Prepares and runs a tactic, returning a proof, refutation, unsupported report, inconclusive result, or backend failure. |
| `Proof` | A backend-specific proof artifact and the proved lemmas it used. |

---

## 3. `Prop`: logical statements

### 3.1 Surface

```scala
package scalus.verify
import Props.*

enum Prop { ... }                   // explicit runtime logical object; see below

object Props {
    inline def forAll[A: Quantifiable](inline body: A => Prop | Boolean): Prop // also 2 and 3 binders
    def forAllSIR[A](ident: PropExpr.Ident[A], body: Prop): Prop              // runtime constructor
    inline def exists[A: Quantifiable](inline body: A => Prop | Boolean): Prop
    inline def existsLet[A: Quantifiable](inline witness: A)(inline body: A => Prop | Boolean): Prop
    def existsSIR[A](ident: PropExpr.Ident[A], witness: Option[PropExpr[A]], body: Prop): Prop
    inline def denotes[A](inline e: A): Prop
    inline def equal[A](inline a: A, inline b: A): Prop
    // call, whenReturns, callRef, whenReturnsRef: §3.8
    implicit inline def booleanToProp(inline b: Boolean): Prop // a Boolean is one test
}
object Prop {
    inline def apply(inline b: Boolean): Prop // compiled Boolean leaf
}

// members of Prop
def &&(q: Prop): Prop
def ||(q: Prop): Prop
inline def ==>:(inline premise: Prop): Prop   // premise ==>: this, right-associative
inline def ==>?:(inline premise: Prop): Prop  // premise ==>?: this, a test: where it is false, premise does not hold; where it fails, nothing
def <=>(q: Prop): Prop
def unary_! : Prop
inline def implies_:(inline premise: Prop): Prop  // ==>: with the lowest precedence
def iff(q: Prop): Prop              // <=> with the lowest precedence
```

Implemented in `scalus-verification/.../scalus/verify/Prop.scala`. There `Prop` is an `enum`
holding the statement's explicit logical form at runtime. The Scala lambdas in the declarations
above are syntax sugar; compilation turns them into binder and body nodes. The verifier does not
execute a Scala callback to establish the claim.

An operator whose name ends in `:` is right-associative in Scala, as implication is read:
`p ==>: q ==>: r` means `p ==>: (q ==>: r)`. Such an operator is a method of its right operand, so
the premise is its parameter, an inline one: Scala evaluates the left operand of such a call first,
into a local value, except for an inline parameter, so a Boolean premise reaches its conversion as
code. A Boolean on either side is a test. Scala ranks an operator by its
first character, so `==>:` binds like `==` and `<=>` like `<`, both tighter than `&&` and `||`, on
either side: `p && q ==>: r` means `p && (q ==>: r)`, and `p ==>: q && r` means `(p ==>: q) && r`.
`implies_:` and `iff`, whose names begin with a letter, bind loosest: `p && q implies_: r && s`
means `(p && q) implies_: (r && s)`, and `implies_:` is right-associative, as its name ends in
`:`. Nor does Scala mix operators of one precedence and of both associativities: `x == y ==>: p` is
a compile error, written `(x == y) ==>: p` or `x == y implies_: p`. `==>?:`
binds as `==>:` does. It differs from `==>:` only where the claim fails, which it counts as
holding, and is checked in the rejecting form
([statement semantics, §4](verification-details/prop-semantics.md#4-connectives)).

The nested syntax for `∀z ∀x. x ≠ 0 ⇒ ∃y. x·y > z` is:

```scala
forAll[BigInt](z => forAll[BigInt](x =>
    (x !== BigInt(0)) ==>: exists[BigInt](y => x * y > z)
))
```

Binder bodies are statements, so this nests as written (§3.2). Without the `x ≠ 0` guard the
claim is false at `x = 0, z = 0`, which makes it a good negative control.

`existsLet` is the explicit-witness form of an existential. Its signature can be read as:

```scala
inline def existsLet[A: Quantifiable](inline witness: A)(inline body: A => Prop | Boolean): Prop
```

- `A: Quantifiable` says that values of type `A` may be used as quantified values.
- `witness` is a term that supplies one particular value of type `A`. It may refer to
  variables bound by surrounding `forAll`/`exists` expressions.
- `body` describes what must hold for that supplied value: a statement, or a Boolean test.

Logically, `existsLet(w)(body)` means `body(w)`: it proves an existential by naming the witness
instead of asking the backend to search for one. For example:

```scala
forAll[BigInt](x =>
    (x > 0) ==>: existsLet(x + 1)(y => y > x)
)
```

states that for every positive `x`, the explicitly supplied witness `x + 1` satisfies the body.
By contrast, `exists[BigInt](y => y > x)` leaves the witness to the verification backend.

### 3.2 Scala syntax and the runtime object

The Scala lambdas of `forAll`, `exists`, `existsLet` and a call's continuation are source
notation for binders, and their bodies are statements. The lambdas are not stored in `Prop`.
Capture (§4.3) makes two changes:

- each binder becomes a `PropExpr.Ident` with its `SIRType`;
- each leaf becomes a SIR term that refers to the binders it uses. A leaf is a Boolean test, the
  operand of `denotes` or `equal`, a call's argument, or an `existsLet` witness.

The quantifier stays in `Prop`; the computation in each leaf is SIR.

A binder's body is either a statement or a Boolean. A Boolean body is one test, whatever it
contains, so `forAll[Boolean, BigInt]((flag, x) => if flag then x > 0 else x < 0)` is a single
test, and so is a body with a `match` or local `val`s. A Boolean operand of a connective also
becomes one test, through an implicit conversion: in `(lo <= hi) ==>: call(...)`, `lo <= hi` is a
test.

In a statement body, a binder variable used outside a leaf would make the shape of the statement
depend on its value, so it is a compile error. For example, an `if` or `match` that chooses
between statements is outside the subset of §4.1; state the cases with `==>:` instead.

The explicit representation gives the verifier stable scoping, serialization and backend access.
How the macros build it is described in
[statement capture](verification-details/prop-capture.md).

**`@Compile` code has SIR at runtime.** The Scalus plugin compiles every `@Compile` object to SIR
and stores it in the object itself, in the generated `sirModule` and `sirDeps` fields
(`scalus-plugin/.../SIRPreprocessor.scala:33-34`). The linker can compile any of its definitions
to UPLC on demand. So:

- a function defined in a `@Compile` object is not opaque. It has typed SIR at runtime, and
  `blaster-uplc` can verify its compiled code directly, with no hand-written export (§3.6);
- a leaf that calls such a function keeps a reference into that SIR, which a backend resolves
  from its function table (§3.8);
- in-body contracts are to be stored with that SIR too (§3.7, §4.3).

### 3.3 Semantics

In full, with examples: [statement semantics](verification-details/prop-semantics.md).

- **`∀ (x : A)` ranges over values of `A` as a Scalus program sees them.** For `BigInt`,
  `ByteString`, `Boolean` and `Data` that means every value. For a case class it means every value
  built from its constructors: the image of `FromData`, not arbitrary `Data`. The difference
  matters for validators. A validator must be safe on *all* `Data`, so quantifying over the raw
  input is written explicitly as `forAll[Data]`.
- **A test holds iff it evaluates to `true`.** Evaluation uses the on-chain semantics of the
  compiled code. An error or non-termination is *not* true.
- **`denotes(e)` holds iff `e` evaluates without error.** It is a separate predicate, so totality
  claims are stated explicitly instead of being implied by tests.
- **Connectives are classical**, as they are in Lean and in SMT.

One consequence users must know: when `e` can fail, `!Bool(e)` is not `Bool(!e)`. For example,
`!(xs.head > 0)` holds on the empty list, while `xs.head <= 0` does not. `!` applied to a `Prop`
stays at the `Prop` level. `!` applied to a `Boolean` stays inside the test. Capture keeps
exactly the distinction the user wrote.

### 3.4 Quantifiable types

`Quantifiable[A]` marks a type that can be quantified over. It contains no generators, edge
cases or sampling configuration. The static information comes from the type itself at capture:
the `SIRType`, the Lean type, and how a Lean value is lifted to a UPLC term. A testing backend can
supply its own generator registry without changing this marker.

| Version | Types |
|---|---|
| v1 | `BigInt`, `Boolean`, `ByteString`, `String`, `Data` |
| v2 | case classes and enums deriving `ToData`/`FromData` (Lean `structure`/`inductive` plus `IsData` are generated); `List` and `Option` of quantifiable types |
| v2 | ledger types (`ScriptContext`, …), with the ledger validity predicate as a premise, `isValid` (§6.2) |

Built for `blaster-uplc`: v1; case classes and enums of quantifiable types, `Option` among them;
and lists and maps (`List`, `SortedMap`, `AssocMap`, `Value`). A case class is passed to Lean as
its fields, and an enum as a constructor's number and the fields of every constructor, not as a
generated `structure` or `inductive`
([the tactic's fragment](verification-details/uplc-blaster.md#the-fragment)); one that would be
more than 20 Lean variables so is passed as one `Data`, restricted to its encodings
([mapping a variable](verification-details/uplc-blaster.md#mapping-a-variable)). Ledger
types such as `ScriptContext` are quantified over with `forAll` or `forAllData`, which give one
check, and `forAllDataLimited`, as values of their type. The ledger's validity of a script
context of Plutus V3 is a premise a statement states, `isValid(ctx)`: the rules of IOG's
CardanoLedgerApi, which Lean evaluates, and no program runs
([Lean predicates](verification-details/uplc-blaster.md#lean-predicates-the-ledgers-validity)).

Type parameters and function-typed binders are out of scope for quantifiers. Function types appear
only as targets (§3.6).

### 3.5 Backend interpretation

The frontend captures a Scala statement as an explicit `Prop` (§4). `Prop` defines the logical structure;
it does not choose an evaluator or a testing library. Formal proof backends translate the IR
and its expressions to their own representation.

ScalaCheck may also be offered as an optional backend. That backend owns its evaluator, generators,
sample counts and seeds, using ScalaCheck directly. None of those belong in `Prop`, `Quantifiable`
or the core function table. JVM sampling provides evidence about Scala execution, and cannot
replace replay of a counterexample about compiled bytes (§5.2).

### 3.6 Targets: what a statement is about

A statement quantifies over values, but it is *about* functions. The functions a statement is
about are its **targets**. Source lambdas introduce their binders, which become explicit variables in `Prop`:

```scala
val verifier = Verifier.default
val absNonneg = verifier.statement("abs_nonneg", Math.abs) { f =>
    forAll[BigInt](x => f(x) >= 0)
}
val result = verifier.verify(absNonneg, blasterUplc(budget = 40))
```

Here `verifier` is an instance of `Verifier`, and `statement` is its method. The verifier owns the
function table and the available lemmas. Calling `statement` registers a named statement and its
target in that context; calling `verify` later runs the selected tactic. A proof can be added to
the verifier as a lemma only after its proof dependencies have been checked.

`statement(...)` declares the claim. `verify(statement, tactic)` runs verification with the
chosen tactic. Only a successful verification produces a `Theorem`, pairing that statement with
its `Proof`. The same statement can be checked by several tactics without being declared again.

A target is one of two things.

- **A `@Compile` function**, named directly (`Math.abs`, `VestingValidator.linearVesting`). Its SIR
  is available (§3.2), so no export step is needed. `blaster-uplc` compiles it standalone, as
  `FunctionDef(Math.clamp)` does, and embeds that program verbatim. `lean-direct` translates its SIR. An optional testing backend supplies
  any additional representation it needs.
  An `inline def`, such as `Math.abs`, `Math.min` and `Math.max`, has no SIR definition of its
  own. A target that names one stands for its eta-expansion (`x => Math.abs(x)`), which is
  compiled the same way. Today such a function is registered under a synthetic name, with
  `FunctionDef.named("abs", (x: BigInt) => Math.abs(x))`.
- **A compiled script**, such as a `PlutusV3[A]` value or a contract's compiled validator. This
  is what ties a claim to a **script hash**, so claims about a deployed contract name the script.

Each tactic instantiates a target with its own view of the same definition. The claim is therefore
about the target, whichever tactic proves it.

**Nested propositions.** A formula is a runtime `Prop` object built from explicit logical
constructors. In `forAll[BigInt](x => Prop(f(x) >= 0))`, the lambda is source notation; compilation
produces a quantifier node whose body contains a variable reference for `x`.

The Boolean expression is stored as a typed SIR term in the test node. The proof backend reasons
about that term (or its compiled UPLC), with no opaque Scala function involved.

An optional ScalaCheck backend may interpret the same `Prop` object by sampling, but its
generators and evaluator are backend concerns and are not part of the `Prop` model.

| Scala expression | Representation inside the statement |
|---|---|
| `x` | A variable occurrence (`SIR.Var`) referring to a binder in scope. |
| `r.amount` | A field selection (`SIR.Select`) on the expression for `r`. |
| `f(x)` | A function application (`SIR.Apply`) inside a value expression. |
| `Prop(r.amount >= 0)` | A `Prop.Bool` containing `PropExpr[Boolean]`, whose payload is the Boolean SIR expression. |
| `call(fn, x)(r => Prop(r.amount >= 0))` | A `Prop.Call` naming a function-table entry, with a result binder and a test in its continuation (§3.8). |

The outer formula handles logical connectives and quantifiers; SIR handles the computation inside
each test. A Boolean conditional such as `if flag then x > 0 else x < 0` stays inside the
test as `SIR.IfThenElse`. A conditional returning `Prop` is outside the accepted subset (§4.1).

A helper call such as `Math.abs(x)` can therefore occur inside the test's expression even when
`Math.abs` is not a named target. In that case the helper is compiled together with the test, so
the optimizer may inline or specialize it. Naming the function as a target instead preserves the
standalone compiled program at the application boundary (§6.2). Use that form when the claim is
about that particular compiled function.

### 3.7 Function contracts: pre- and postconditions

The most common statement about a function has one shape: for all arguments that satisfy a
precondition, the result satisfies a postcondition. It is first-class, and it can be written in two
equivalent forms.

**In the function's body**, with the clauses of `Spec` in scalus-core's prelude:

```scala
@Compile
object Math {   // illustrative: the prelude's clamp carries no clauses today
    def clamp(x: BigInt, lo: BigInt, hi: BigInt): BigInt = {
        Spec.expects(lo <= hi)
        (if x < lo then lo else if x > hi then hi else x).ensuring(r => lo <= r && r <= hi)
    }
}
```

**Next to the function**, as a function-property statement. This form suits functions you do not
own, or a contract that belongs to a proof suite rather than to the code. It is implemented:

```scala
val clamp = FunctionDef(Math.clamp)
val clampInRange = verifier.contract(
  "clamp_in_range",
  contract(clamp)(
    expects = (x, lo, hi) => lo <= hi,
    ensures = (x, lo, hi) => r => lo <= r && r <= hi
  )
)
// Proven, in a Lean server that `lean` gives
verifier.verify(clampInRange, UplcBlaster(Budget.LeanSteps(120), lean))
```

`Props.contract` builds the statement below, with `whenReturns`; `Props.totalContract` builds it
with `call`. Both return a `FunctionContract`: the function, its variables, the precondition and the
guarantees, from which its statement is derived.
`verifier.contract` registers it as the function's contract (`Origin.Contract`), and
`verifier.contracts(clamp.ref)` finds it. The parameters must
be quantifiable. How the two lambdas come to speak of the same variables is in
[statement capture](verification-details/prop-capture.md#contracts).

Both forms elaborate to the same statement, with `f` bound to the target:

```
∀ args. expects(args) ⇒ ( denotes(f(args)) ⇒ ensures(args)(f(args)) )
```

- **Partial correctness is the default.** The reading is "if `f` returns, the result is good".
  For a validator handler it is exactly "if the script succeeds, `P` holds", because rejection
  *is* an error. Totality is a separate, explicit clause (`spec.total`, or `totalContract`), which
  adds `expects(args) ⇒ denotes(f(args))`.
- **The outcome can be stated by region.** `contract(…).returnsWhen(c)` says that `f` returns
  where `c` holds, and `.failsWhen(c)` that it fails there; arguments that satisfy neither are
  left open. A total contract is `.returnsWhen(_ => true)`. See
  [statement semantics](verification-details/prop-semantics.md#6-contracts).
- **In-body clauses cost nothing on-chain.** They are erased before the code reaches UPLC.
  `SpecTest` checks that a script, and one applied to its parameter, has the same bytes with and
  without its clauses, under four sets of compiler options.
- **Contracts compose.** When a `@Compile` function `g` calls `f`, `f`'s precondition at that call
  site is an obligation of `g`, and `f`'s proved postcondition can be assumed about the call. That
  modular use needs a verification-condition generator over `g`'s SIR, and a backend that can
  treat `f` abstractly. `lean-direct` can do that (and later `smt` and `kernel`). `blaster-uplc`
  cannot abstract a callee inside compiled code, so it checks each contract as a statement about
  the function's whole compiled program; with calls as unknowns it can, which is
  [the call rule](verification-details/call-rule.md) (proposed). The caller's side is implemented
  for it: `verifier.obligations(g)` declares, for each call in `g` of a function with a contract, the
  statement that the call's arguments satisfy the precondition
  ([statement semantics](verification-details/prop-semantics.md#call-site-obligations)).

  A validator's entry point takes a script context, whose lists have any length, and the tactic
  cannot follow a loop over one. `Props.limitedData[ScriptContext](ctx => limits)`, given to
  `guarantees` or `obligations`, makes the function's parameter a `forAllDataLimited` variable:
  the statements are of every context within the limits, as a hand-written statement over
  `forAllDataLimited` is. `guarantees(f, parameter, Connective.Rejects)` states each clause with
  `==>?:`: a clause that reads the datum as the validator does fails where the validator cannot
  read it, which rejects the spend too, and says nothing there.

### 3.8 Calls and the function table

A statement calls a function explicitly, with `call(f, arg)(r => P)` (the call returns and `P(r)`
holds: total correctness) or `whenReturns(f, arg)(r => P)` (if it returns, `P(r)` holds: partial
correctness, the contract form of §3.7). Here `f` can be a method of a `@Compile` object or a
`FunctionDef`. Use `callRef` or `whenReturnsRef` when `f` is already a `FunctionRef`.
The call node stores only a typed name, a
`FunctionRef[A, R]`, and each proof method looks the function up in the verifier's
**function table**.

- **The name is the function's identity**: for a `@Compile` definition, the fully-qualified name
  SIR uses (`…prelude.Math$.clamp`), taken from a method reference by `FunctionRef(Math.clamp)`
  or `FunctionDef(Math.clamp)`; otherwise a synthetic name without dots. The macro accepts a
  direct eta-expanded method reference and rejects arbitrary lambdas and methods outside a
  `@Compile` object. It is never a file name or a Lean identifier.
- **An entry holds one representation per proof method**, and each method takes the one it needs:
  the compiled UPLC for `blaster-uplc`, and the SIR (or a declared Lean mapping) for `lean-direct`.
  `FunctionDef(Math.clamp)` provides SIR and UPLC. A backend can add a representation under its own
  `Representation.custom` key, for example a Scala callback for a testing backend. A method that
  finds its representation missing fails with an error naming the function.
- **An entry records its calling convention.** `FunctionDef.fromCompiled` adds a `UplcSignature`:
  the representation in which the V3 lowering passes each parameter and the result, computed with
  the options the program was compiled with. `blaster-uplc` checks it against the one its tests
  call the function with.
- **An entry has the SIR after the passes of `Options.sirPasses`**, which is what the program is
  lowered from. The clauses and the types are read there, before the compiler erases the clauses.
  `FunctionDef.fromCompiled` refuses a program whose passes lose a clause.
- **A function of several parameters takes them as one tuple.** An entry records its `arity`, and
  a call passes a tuple written out as `(a, b, ...)`. Its compiled programs are curried, so
  `blaster-uplc` applies the program to each component in turn. A function of one parameter whose
  type is a tuple takes the whole tuple.

Implemented in `scalus-verification/.../scalus/verify/Function.scala`.

For example, `FunctionRef(Math.clamp)` obtains the SIR method name without compiling a UPLC
program. `call(Math.clamp, (x, lo, hi))(r => r >= lo)` captures the same reference, compiles the
argument to SIR, and binds the result `r` in the continuation, which is a statement. `callRef(ref, arg)(r => condition)` uses a
reference already in hand. The verifier still needs a matching `FunctionDef` in its function
table to analyze the named method.

---

## 4. Syntax capture: Scala expression → `Prop`

### 4.1 The accepted subset

```
prop  ::= forAll[T](x => prop) | exists[T](x => prop) | existsLet[T](term)(x => prop)
        | call(function, term)(result => prop) | whenReturns(function, term)(result => prop)
        | prop && prop | prop || prop | prop ==>: prop | prop <=> prop | !prop
        | denotes(term) | equal(term, term) | { val v = term; prop } | bool
bool  ::= a Boolean expression in the @Compile subset
term  ::= an expression in the @Compile subset
T     ::= a Quantifiable type, statically known
```

The free variables of `bool` and `term` must be binders in scope, target binders, or anything
`compile` already accepts (constants, `@Compile` definitions).

The capture macros do not accept `{ val v = term; prop }` yet, where `prop` is a statement. A
binder variable used in `term` is outside every leaf, and `v` is not a binder, so leaves cannot
close over it. `existsLet(term)(v => prop)` states the same thing. When the block is a Boolean, it
is one test and is accepted.

These are rejected with a compile error:

- a quantifier inside a test, for example inside `xs.forall(...)`;
- `if` or `match` that produces a `Prop` (write `==>:`; case analysis is a v2 item);
- recursion at the `Prop` level (use lemmas and induction tactics instead).

### 4.2 Algorithm

Capture works over Scala's typed tree, in the macros behind the combinators (§4.3).

1. **Recognize the combinators** (`scalus.verify.forAll`, …). Each one is a macro.
2. **Turn every binder into an SIR binder** with its `SIRType`, and keep the list of binders in
   scope, in order. Target binders come first. A call adds its result binder
   only to the call's continuation; its argument uses the enclosing scope.
3. **Capture every leaf (`bool` or `term`) as SIR** under the variables in scope. Under the scope
   `[z, x, y]`, the test `x * y > z` becomes an SIR expression with references to those three
   Prop variables. The macro compiles it as a closed lambda over the variables it uses, and at
   runtime the lambda's parameters become those references. The quantifier nodes remain in
   `Prop`; SIR represents only the computation in the leaf.
4. **Produce the `Prop` value.** The backend receives the quantifier structure and the SIR
   expression of each leaf, and supplies any evaluation or translation needed to discharge it
   (§3.5).

### 4.3 Capture: macros for statements, the plugin for contracts

The Scala versions the build supported when this was checked, 3.3.8, 3.8.4 and 3.9.0, run the relevant
phases in this order (checked with `-Xshow-phases`):

```
typer → posttyper → [ScalusPrepare] → pickler → inlining (macros) → firstTransform → [Scalus] → patternMatcher
```

A statement mixes two kinds of parts. Its logical skeleton must stay `Prop`, and its computations
must become SIR that refers to the bound variables. Two phases matter, and each sees only one
of these parts:

- macros expand in `inlining` and never see SIR;
- the `Scalus` phase, which runs after `firstTransform` (`scalus-plugin/.../Plugin.scala:169`),
  produces SIR, but by then the skeleton is ordinary code that builds `Prop` values.

So either the statement is split before the plugin runs, or the plugin learns the combinators.

**Statements: macros (implemented).** `forAll`, `call`, `Prop(...)` and the other combinators are
macros. They build the skeleton in Scala, and emit a `compile(...)` call for each leaf. The plugin
compiles those calls like hand-written ones (`Plugin.scala:273-276`), so it needs no changes. The
compiler inlines from the inside out, so each leaf expands before the binders around it. It is
compiled as a closed lambda over the binder variables it uses; see
[statement capture](verification-details/prop-capture.md).

The same route can serve the target binders of §3.6: in `f => forAll(x => f(x) >= 0)`, the leaf
closes over `f` as well, and a backend substitutes the target for it.

**Specifications in `@Compile` bodies: SIR pseudo-functions (built for `Spec`).** A macro cannot capture
a clause written inside a `@Compile` function: the clause must be erased from the function's code,
yet travel with its SIR in `sirModule`, because verifying a caller in another module or jar needs
the callee's contract (§3.7). The earlier branch made its `spec` clauses `inline` no-ops, which
the inliner erased before the plugin saw them.

The clauses are calls to a marker object, `Spec.expects(c)` and `body.ensuring(r => c)`, the way
`UniversalDataConversion` works. The plugin compiles them like any call, so they stay in the
function's SIR. `FunctionContract.inSource` reads them from the SIR a `FunctionDef` holds, and
`EraseSpecifications` drops them at the head of the lowering pipeline, so the on-chain bytes do
not change. Reading them from `sirModule`, for a whole object, is still proposed. The same marker approach
can capture whole statements, with `forAll` and the other combinators as Boolean pseudo-functions.
It needs no plugin change and no SIR type for `Prop`: the two costs this section once attributed
to taking statements from SIR. See
[statements in SIR](verification-details/prop-capture.md#statements-in-sir-boolean-pseudo-functions-proposed).
What the clauses mean, on chain and on the JVM, is in
[statement semantics](verification-details/prop-semantics.md#7-specifications-in-the-functions-body).

**What actually has to be SIR, and why.** Not the statement as a whole.

| Part | SIR? | Why |
|---|---|---|
| Tests and witnesses | **yes** | They are executable code. `blaster-uplc` compiles them to UPLC, and `lean-direct` translates them from SIR. Only the Scalus compiler can produce either. |
| SIR binder types | `SIRType`s | They decide the Lean binder type and how a value is lifted to a UPLC constant. The plugin computes them, from a compiled identity lambda. |
| The skeleton (quantifiers, connectives) | **no** | The macros build it from explicit `Prop` constructors. |
| Contracts | **stored with the function's SIR** | A contract is part of a function's interface. Verifying a caller, possibly in another module or another jar, needs the callee's contract (§3.7). Kept as `Spec` calls in the definition's SIR, it travels in `sirModule` with the code it describes. |

So cross-module use is the reason for exactly one case, contracts. Standalone statements in a proof
suite are consumed only by the runner, and need SIR only for their tests.

### 4.4 Runtime `Prop` representation

`Prop` is the intended first-order runtime representation consumed by the verifier. Its binders
use explicit identifiers and bodies; its value expressions are represented as SIR.

The earlier prototype called this same structure `PropIR`. That separate type is unnecessary when
`Prop` is already explicit, typed and serializable. Keeping both types would duplicate every
logical constructor and require a pointless conversion between them. A backend may still lower a
`Prop` into its own private form, but that lower form is not a second public proposition model.

```scala
enum Prop:
    case Forall[A](ident: PropExpr.Ident[A], body: Prop)
    case Exists[A](ident: PropExpr.Ident[A], witness: Option[PropExpr[A]], body: Prop)
    case Call[A, R](fn: FunctionRef[A, R], arg: PropExpr[A],
                    result: PropExpr.Ident[R], total: Boolean, body: Prop)
    case And(a: Prop, b: Prop)
    case Or(a: Prop, b: Prop)
    case Implies(a: Prop, b: Prop)
    case Iff(a: Prop, b: Prop)
    case Not(a: Prop)
    case Bool(expr: PropExpr[Boolean])
    case Denotes[A](expr: PropExpr[A])
    case Equal[A](a: PropExpr[A], b: PropExpr[A])

enum PropExpr[A]:
    case Ident(name: String, id: Long, tp: SIRType)
    case SIRExpr(sir: SIR)

// `Call` uses the same typed function name as `Prop.Call` (§3.8).
// `arg` closes over the enclosing binders; `result` is in scope only in `body`.
// `total = true` means `call`; `total = false` means `whenReturns`.

enum TargetRef:                                  // planned, with target capture (§3.6)
    case Function(fullName: String, sir: SIR)   // a @Compile definition, or an inline def's eta-expansion
    case Script(program: Program)                // a compiled script, e.g. `PlutusV3[A].program`

enum Origin:
    case Explicit                                // statement(...) / refute(...)
    case Contract(contract: FunctionContract[?, ?])      // contract(f)(...)
    case Obligation(caller: FunctionRef[?, ?], callee: FunctionRef[?, ?],
                    contract: String, line: Int) // obligations(g): a call owes the callee's precondition
    case Guarantee(function: FunctionRef[?, ?], line: Int)         // guarantees(f): one Spec clause
    case Guarantees(function: FunctionRef[?, ?], lines: List[Int]) // guarantees(f): all together
    case Harvested                               // planned: from a `require` (§8.3)

final case class Statement(
    name: String,
    targets: List[TargetRef],                    // planned
    prop: Prop,
    origin: Origin,
    expected: ExpectedOutcome,                   // Valid, or Falsified for a refute (§5.2)
    pos: SIRPosition                             // planned
)
```

Built: a `Statement` has its name, `Prop`, origin and expected outcome. `targets` and `pos` wait
for target capture, and `Harvested` for harvesting (§8.3).

`SIR` and `SIRType` already have flat codecs. `Prop` needs its own codec for the logical nodes,
including `Call`; the call's `FunctionRef` is serialized by name, while `arg` and `result` retain
the SIR types of the call. A statement's content hash, together with
its targets' script hashes, is its identity in the proof cache (§5.4).

Built: a statement declared without a name is named by its content hash, `#` and 16 hexadecimal
digits (`PropIdentity`). It is a hash of the logical nodes, the SIR of the tests without their
annotations, and the types, with each function a call names by its name. Nothing of where the
statement is written is in it: the compiler names a statement's variable after its offset in
the file (`x_1042`), and a variable is hashed by its place among the binders, with the name it
is written with for a statement's variable, and by its place alone for a variable a test binds.
The same statement, on another line or in another test, is the same statement; a statement's
variable renamed is another one, as a counterexample is kept under the variables' names.

### 4.5 Runtime representation

Compilation produces a `CapturedStatement` containing the runtime `Prop` and the `Statement`
with its `Prop` for backends. Neither representation contains sampling configuration. The
combinators capture a statement where it is written (§4.3), and the `statement`, `refute` and
`contract` methods register it. Capture does not select a tactic or run a proof.
For batch runs, a `VerificationRequest` records a statement, a tactic and the expected outcome;
the runner passes its statement and tactic to `verify`.

```scala
final case class CapturedStatement(surface: Prop, statement: Statement)
enum ExpectedOutcome:
    case Valid, Falsified
final case class VerificationRequest(
    statement: CapturedStatement, tactic: Tactic, expected: ExpectedOutcome
)
```

The implemented `Verifier.empty` owns a function table, named declarations and available theorems.
`addFunction` and `addFunctions` populate its table; `statement(name, prop)` registers a runtime
`Prop`; `prove(statement, tactic)` (also named `verify`) passes the context to a tactic and returns
a theorem, a confirmed refutation, an unsupported report, an inconclusive result, or a backend
failure (§5.3). Successful theorems become
available as lemmas, apart from the goal's own. `statement(prop)` and `refute(prop)` name a
statement by its content (§4.4): stating the same content again gives the statement declared, or
that of a theorem of that content that was imported. An explicit name may not begin with `#`.
`addTheorem` imports a theorem from another verifier.
`contract(name, …)` and `contracts` declare a function's contracts, `guarantees` and `obligations`
what follows from them (§3.7), and `Verifier.keeping(results)` is a verifier that keeps its
results (§5.6). `refute(name, prop)` declares a negative control, which expects a refutation;
each statement carries its `ExpectedOutcome`, and a `VerificationRequest` defaults to it.
`LeanProofs.verify` runs a request in its verifier and returns the result, which the caller holds
to what it expects: `result.meets(statement)`, the statement's `ExpectedOutcome`. Source capture
methods such as `statement(name, target)` remain planned.

The compiler can emit verifier descriptors alongside `sirModule`: functions and in-body contracts
from a `@Compile` module, with their SIR names and source positions. A planned `Verifier.default` builds a
fresh verifier from the available descriptors when the application or `sbt verify` starts. A
project can extend that context with statement declarations, explicit function representations and
proved lemmas. Discovery and assembly run at runtime; Lean and SMT do not run during Scala
compilation.

---

## 5. Theorems and proofs in Scala

### 5.1 Syntax

The current runtime API accepts an already constructed `Prop` and registered `FunctionDef`s:

```scala
val verifier = Verifier.empty
val clamp = FunctionDef(Math.clamp)
verifier.addFunction(clamp)
val claim = verifier.statement(
    "clamp_example",
    callRef(clamp.ref, (BigInt(2), BigInt(0), BigInt(10)))(r => r == BigInt(2))
)
val result: VerificationResult = verifier.prove(claim, tactic)
```

Here `tactic` is a proof backend implementing `Tactic`. The following source syntax is planned;
target capture is not implemented yet.

`UplcBlaster`, in `scalus.verify.uplcblaster`, is the first `Tactic`. It accepts universal and
existential quantifiers over `BigInt`, `Boolean`, `ByteString`, `String`, `Data`, lists and maps,
and case classes and enums of them.
`existsLet` is eliminated by applying the statement body to its supplied witness.

- Each leaf of the body (a Boolean test, a total call, `denotes`, `equal`) is compiled to its own
  UPLC predicate over the quantified values. A partial call, `whenReturns`, is
  `denotes(f(a)) ==>: call(f, a)(…)`, the form of §3.7.
- The connectives become a Lean proposition that reads each leaf by the polarity rule of §6.2.
- The tactic replays a counterexample on the Scalus CEK before it reports `Refuted` (§5.2).
- A closed statement, one without quantified variables, is decided by evaluation in Lean instead
  of by Blaster (proof kind `LeanNative`).

See [the `blaster-uplc` tactic](verification-details/uplc-blaster.md) for how it works. `forAll`
accepts one, two or three binders, and its body is any statement of the fragment:

```scala
val clamp = FunctionDef(Math.clamp)
forAll[BigInt, BigInt, BigInt]((x, lo, hi) =>
    (lo <= hi) ==>: callRef(clamp.ref, (x, lo, hi))(r => lo <= r && r <= hi)
)
```

The Lean that Scalus generates states a statement over the compiled programs of its tests
(`UplcBlaster.statementModule`, [statements as Lean modules](verification-details/lean-export.md)).
A translation of a statement to a Lean proposition over native Lean values is `lean-direct`'s
(§6.3), which is not built.

```scala
object MathProofs {                        // plain Scala; each statement is compiled to SIR (§4.3)
    val verifier = Verifier.default

    val absTotal = verifier.statement("abs_total", Math.abs) { f => forAll[BigInt](x => denotes(f(x))) }

    val absNonneg = verifier.statement("abs_nonneg", Math.abs) { f => forAll[BigInt](x => f(x) >= 0) }

    val minMaxSum = verifier.statement("min_max_sum", Math.min, Math.max) { (mn, mx) =>
        forAll[BigInt](x => forAll[BigInt](y => mn(x, y) + mx(x, y) === x + y))
    }

    val absPositive = verifier.refute("abs_positive", Math.abs) { f => forAll[BigInt](x => f(x) > 0) } // x = 0

    // the contract of §3.7, stated about clamp's compiled code
    val clampContract = verifier.contract(Math.clamp)

    // a claim about a deployed contract names its script, which fixes the script hash
    val vestingNeedsSignature = verifier.statement("vesting_needs_signature", VestingContract.compiled) { script => ... }

    val mulUnbounded = verifier.statement("mul_unbounded") {
        forAll[BigInt](z => forAll[BigInt](x =>
            (x !== BigInt(0)) ==>: existsLet(x * (Math.abs(z) + 1))(y => x * y > z)
        ))
    }
}
```

For a direct run, supply the tactic at the call site:

```scala
val result = MathProofs.verifier.verify(MathProofs.absNonneg, blasterUplc(budget = 40))
```

For `sbt verify`, a suite supplies requests to its verifier, for example:

```scala
val requests = List(
    VerificationRequest(MathProofs.absNonneg, blasterUplc(budget = 40), ExpectedOutcome.Valid),
    VerificationRequest(MathProofs.absPositive, blasterUplc(budget = 40), ExpectedOutcome.Falsified)
)
```

These are data for the runner. It calls `verify(request.statement, request.tactic)` and checks
`request.expected` against the result; constructing the list does not execute a tactic.

`existsLet` removes the ∃ in Scala. What remains is a goal with only ∀, which avoids asking Z3
to handle alternating quantifiers. Here the remaining goal is still nonlinear, and Z3's nonlinear
integer arithmetic is incomplete. The witness helps, but it does not guarantee a verdict.

### 5.2 Expected outcomes

| Declaration | Expected verdict | On the opposite verdict |
|---|---|---|
| `statement` | Valid | fail; show the counterexample, replayed (below) |
| `refute` | Falsified, with a replayed counterexample | fail: the negative control did not bite |

Every counterexample is **replayed** in the semantics of its reported target. For a compiled program
claim, the runner evaluates the complete composed test and target UPLC on the Scalus CEK without
a step limit; evaluating only the target would miss differences between JVM and on-chain test
semantics. For a `Jvm` claim, replay belongs to the testing backend. A `Source` claim needs a matching
source-semantics replay or remains inconclusive. A counterexample that does not replay is reported
as spurious. §6.2 explains why budgeted backends can produce spurious ones.

### 5.3 Results

```scala
enum Verdict:
    case Valid
    case Falsified(counterexample: Map[String, Data])
    case Undetermined
    case Timeout
    case Unsupported(reason: String)

// The public result of Verifier.verify; Verdict is the lower-level backend result.
enum VerificationResult:
    case Proven(proof: Proof)
    case ProvenWithin(proof: Proof, bound: String) // of the inputs whose runs end within `bound`
    case Refuted(proof: Proof)
    case Unsupported(report: CompatibilityReport)
    case Inconclusive(reason: String)
    case Failed(reason: String)

trait Tactic:
    type Prepared
    def prepare(goal: Goal): Either[CompatibilityReport, Prepared]
    def run(prepared: Prepared, earlier: Option[Kept] = None): ExecutionResult

trait ProofArtifact:
    def kind: ProofKind

final class Verifier {
    def addFunction(definition: FunctionDef[?, ?]): Unit
    def addFunctions(table: FunctionTable): Unit
    def statement(name: String, prop: Prop): Statement
    def statement(prop: Prop): Statement                  // named by its content (§4.4)
    def refute(name: String, prop: Prop): Statement       // a negative control (§5.2)
    def refute(prop: Prop): Statement
    def contract(name: String, contract: FunctionContract[?, ?]): Statement // §3.7
    def contracts(function: FunctionRef[?, ?]): List[Statement]
    def guarantees(function: FunctionRef[?, ?]): StatedGuarantees
    // over the values of the one parameter that `parameter` says, a forAllDataLimited variable
    def guarantees(function: FunctionRef[?, ?], parameter: LimitedData): StatedGuarantees
    def guarantees(function: FunctionRef[?, ?], parameter: LimitedData,
                   connective: Connective): StatedGuarantees // Implies (==>:) or Rejects (==>?:)
    def obligations(caller: FunctionRef[?, ?]): CallObligations
    def obligations(caller: FunctionRef[?, ?], parameter: LimitedData): CallObligations
    def addTheorem(theorem: Theorem): Unit
    def prepare(statement: Statement, tactic: Tactic): Either[CompatibilityReport, PreparedRun]
    def prove(prepared: PreparedRun): ExecutionResult
    def prove(statement: Statement, tactic: Tactic): VerificationResult
    def verify(statement: Statement, tactic: Tactic): VerificationResult // alias
}

object Verifier {
    def empty: Verifier
    def keeping(results: KeptResults): Verifier          // §5.6
}

enum ProofKind:
    case Blaster                    // goal closed by `axiom blasterProven`, not by a kernel proof
    case LeanKernel
    case LeanNative                 // decided by `native_decide`: trusts the Lean compiler

final class Theorem private[verify] (val statement: Statement, val proof: Proof)

final class Proof private[verify] (
    val artifact: ProofArtifact,
    val usedLemmas: List[Theorem]
)
```

Only the verifier constructs and registers a `Theorem`, from proof evidence returned by a tactic;
passing samples alone do not qualify. `VerificationResult.Proven` returns the `Proof`, while the
registered `Theorem` is available as a lemma for later goals. An artifact carries the backend's proof material and any target
identity needed to check what was verified. Tactics are responsible for validating artifacts and
deciding whether an artifact-backed lemma applies to a goal. The verifier checks that the statement
is registered and that used lemmas are available. Each tactic resolves the function references it
supports from the goal's function table. The proof retains its artifact and lemma dependencies. A spurious
model, timeout, or unsupported goal is `Inconclusive`. The result has explicit proven, refuted,
and inconclusive cases.

`VerificationResult.ProvenWithin` is the result of a bounded check, such as `blaster-uplc`'s
`Budget.Within`. It proves a weaker statement: the statement on the inputs on which each test's
program ends within the bound. It is not a theorem and no later goal uses it as a lemma. A kept
file keeps it as `proved within`, apart from a proof
([a check within a budget](verification-details/uplc-blaster.md#a-check-within-a-budget)).

`VerificationResult.Refuted` carries a `Proof` of the negated claim. Its artifact may contain a
replayed, concrete falsifying execution or backend proof material for the negation. A concrete
input can refute a universal claim, but it cannot by itself refute an existential claim; that
requires proof of the negation. A passing `scalacheck` run likewise provides evidence, not a
`Proven` result.

A proof's trust level can then be checked by an ordinary test:

```scala
test("vesting authorisation is proved about the shipped script") {
    // cachedResults is the runner's map of statement names to VerificationResult.
    val proof = cachedResults("vesting_needs_signature") match
        case VerificationResult.Proven(value) => value
        case other => fail(s"expected a proof, got $other")
    assert(proof.artifact.kind == ProofKind.Blaster)
}
```

### 5.4 When proofs run

- **Not in scalac.** Lean runs take seconds to minutes, and Z3 is not fully deterministic. At
  compile time we only capture: statements become values.
- **`sbt verify`** discovers verifier instances and their batch requests the way test frameworks
  discover suites. It calls each verifier's `verify` method and keeps the results (§5.6).
  Built in part: the sbt plugin's `verify` discovers the suites of proofs, the tests that extend
  `LeanProofsSuite`, and runs them with Lean required and the kept results in use, then builds the
  proofs written by hand (`scalus-verification/README.md`).
- **At test time**, `VerificationResult`s are read from what is kept, and policy tests like the
  one above run.
- **In CI**, keep the split that `scalus-verification` already uses. At PR time, a cheap check that
  the statements and targets still match what is kept. Nightly, the full proof run, which
  recalculates every result.

### 5.5 Lemmas and composition

- `verifier.verify(statement, leanDirect.using(lemmaA, lemmaB))` adds proved `Theorem`s as hypotheses. The resulting proof records the lemmas it used, and its `kinds` include their proof kinds. The tactic checks that each lemma artifact applies to the goal's target and semantics.
- Structural steps can run on the Scala side before a backend is called: `split` breaks ∧ into
  subgoals, `cases(x)` splits over constructors, `intro` introduces a binder. Each subgoal can use
  its own tactic, as in `verifier.verify(statement, split(blasterUplc(40), leanDirect))`.
- This is the seed of a Scala-side proof kernel. A full LCF-style kernel is deliberately not part
  of this design (§6.7).

### 5.6 Kept results

A result is kept with a hash of everything it rests on, so that a later run need not ask the
backend again for a statement that has not changed. It is the same for every tactic: the
verifier keeps and looks up, and a tactic says what its results rest on.

Built: `KeptResults` and `Verifier.keeping(results)`, the tactic's side for `blaster-uplc`, and
the suites of proofs about code, `PreludeProofsTest`, `VestingVerificationTest`,
`HtlcVerificationTest`, `PaymentSplitterVerificationTest` and `MintingPolicyVerificationTest`,
each with its file. A suite about the tactic itself keeps nothing: what it tests is not in a
statement's fingerprint, and Lean is to be asked every time.

**What is kept, by the result.**

| Result | Kept | On a later run | What is trusted |
|---|---|---|---|
| `Refuted` | the counterexample's values | replayed on the Scalus CEK, without the backend | nothing: it is checked again each time |
| `Proven` | that it was proved, and with what | taken as it is | the run that proved it |
| `ProvenWithin` | the same, as `proved within`, with the bound in its fingerprint | taken as it is | the run that proved it |
| `Inconclusive`, `Failed` | nothing | the tactic runs | |

- **A refutation is its own evidence.** The replay of §5.2 takes milliseconds and needs no Lean.
- **A proof is not.** Blaster and the solver say `Valid` and give nothing that could be checked
  again. A kept proof is the word of an earlier run. Should Blaster come to give proofs that
  Lean's kernel checks, a kept proof could be checked like a counterexample.
- **The rest depends on the machine and its time limits,** and says nothing worth keeping.

**The fingerprint.** A tactic gives, for a statement it has prepared, the hashes of what its
result rests on. Preparing needs no backend, so the fingerprint is known wherever the code compiles.

```scala
trait Tactic:
    ...
    /** The hashes of everything a result for `prepared` rests on, part by part.
      * None where the tactic's results are not kept. */
    def fingerprint(prepared: Prepared): Option[Fingerprint]
    /** What is kept of a result: a proof, or a refutation with its counterexample. */
    def keep(prepared: Prepared, result: ExecutionResult): Option[Kept]
    /** The result that `kept` stands for, made without the backend, or why it no longer stands. */
    def restore(prepared: Prepared, kept: Kept): Either[String, ExecutionResult]
```

`run` gets what was kept of an earlier result, where there is one, to start from: a budget that
was found, for instance. A tactic that defines none of these runs as before. A hash is the first 16 hexadecimal digits of
a SHA-256: the file is guarded against a change, not against a hand, and the whole hash would
say no more and read worse.

For `blaster-uplc` it is over:

- the program of each test, and the statement as it is given to Lean: the text of the check,
  without the paths of its files and without the budget. A change of the validator, of a
  function it calls, of the compiler or of how the tactic reads a statement changes one of them;
- the Lean side: the toolchain, the revisions of Blaster and PlutusCore, and Scalus's own Lean
  library. A fix of a soundness bug in one of them must not leave the proofs made before it;
- nothing of lemmas: this tactic uses none. One that does has to put the fingerprints of the
  lemmas a proof used into its own, or a kept proof would outlive what it was proved from.

The budget is not in it. A proof at any budget holds without the budget, and a refutation is
replayed without one. A check within a budget (`Budget.Within`) is the exception: its proof is of
the inputs whose runs end within that budget, so the budget is in its fingerprint.

A fingerprint is kept in its parts, not as one hash of them all: the statement, each program,
the Lean side. Two fingerprints are the same where every part is. A reader of the file then
sees what a result rests on, and a change of the file says which part moved: the program of
the second test, or the revision of Blaster.

**The file** is one for a suite, in JSON that is written out in lines, with the statements in
the order of their names. It is made to be read: in an editor, in a review, with `jq`. It lies
beside the suite's source, as `<Suite>.proofs.json`.

```json
{
  "environment": {
    "uplc-blaster": {
      "Blaster": "a06919767488",
      "PlutusCore": "71872c19a90b",
      "ScalusProofs": "5a10c6146b425009",
      "toolchain": "leanprover/lean4:v4.24.0"
    }
  },
  "results": {
    "#4f1c0a9e2d7b3c58": {
      "tactic": "uplc-blaster",
      "result": "refuted",
      "statement": "d46783623238bc41",
      "programs": [
        "b0c9bf770bc8e08c"
      ],
      "notes": {
        "budget": "320",
        "kind": "Blaster"
      },
      "counterexample": {
        "a": -1,
        "b": 0
      },
      "tests": [
        "a fold over a two-element list is the sum"
      ]
    },
    "prelude.fold.sum_of_two": {
      "tactic": "uplc-blaster",
      "result": "proved",
      "statement": "8a52e61f0c3d9b74",
      "programs": [
        "5d0c1d4f7b6e29a3"
      ],
      "notes": {
        "budget": "320",
        "kind": "Blaster"
      },
      "tests": [
        "the fold of a sum, and of a product"
      ]
    }
  }
}
```

- **A name for every statement:** the name it was declared with, or, for a statement stated
  without one, its content hash (§4.4). A statement moved to another line or another test keeps
  its result, and two tests that state the same statement have one entry.
- **An entry says the tests that state it,** and what is of no test goes. After a run that
  keeps, a test that ran to its end is taken out of the entries it no longer states, and so is a
  test the suite no longer has, as one renamed; an entry goes when no test is left. A test that
  failed, was canceled or did not run keeps its entries. A statement names the functions it calls
  by their names, so two functions of one name in one suite are an error, not one entry for
  both.
- **Used by the fingerprint, replaced by the name.** An entry counts only where its fingerprint
  is that of the statement now. A statement that changed gets a new entry under its name, in
  place of the old one, so the file does not grow with every change of the compiler.
- **The backend's side is said once,** for the file and the tactic. A change of the toolchain or
  of Blaster is then one line that changes, and every entry of the tactic is stale with it. The
  first result that is kept for the new side moves the others to the file's `former` results:
  they were proved with the old one, and are no results. They are still a start, until each is
  kept again or no test states it, also in a later run than the one that moved them: where the
  statement and its programs are as they were, the tactic gets the old entry to begin from, and
  a refutation, which it replays without the backend, is restored as it was
  (`KeptResults.keptOnAnotherSide`).
- **What a statement of the name was kept with is a start,** where nothing is kept for it as it
  is now, on either side: the tactic gets the entry under its name to begin from, whatever
  statement and programs it was kept for, and takes no result of it, not even a refutation
  (`KeptResults.keptUnderName`). A change that every statement of a file has, as a module that
  every check imports, is then no search of each from the start.
- **A tactic keeps its own notes with a result.** `blaster-uplc` keeps the budget its search came
  to, which a later run starts from
  ([Finding the budget](verification-details/blaster-budget-search.md)), and how the statement
  was decided.
- **A counterexample is kept as the values of the variables,** as JSON: a number, `true` or
  `false`, bytes in hexadecimal, `Data` as Plutus writes it. They are under the names the
  statement gives its variables, without the number the compiler makes each unique with, which
  is another after every compilation.
- **The text of the statement is not kept,** only its hash. As Lean is given it, it is three
  times the rest of an entry, and reads to few.

**Three ways to run.**

| | An entry with the statement's fingerprint | None, or another fingerprint |
|---|---|---|
| **use** | the kept result; a refutation is replayed | the tactic runs, and the result is kept |
| **recalculate** | the tactic runs; a result that differs is a failure, and one that agrees leaves the entry as it is | the tactic runs, and the result is kept |
| **frozen** | the kept result; a refutation is replayed | the statement is stale: no result, and its test is canceled |

A suite chooses by where it runs, and the environment variable `SCALUS_KEPT_RESULTS` says it
outright: `use`, `recalculate`, `frozen`, or `off` for a run that keeps and takes nothing.

- **Use** is for work on a machine with the backend, and what a suite does where Lean runs.
- **Recalculate** is what keeps the kept proofs honest. The Lean-Proofs workflow is one, as
  every run is that requires Lean (`SCALUS_REQUIRE_LEAN`): it takes nothing from the file, and
  a proof that no longer comes out is found there. It is also the way to run the proofs again
  after a change of the tactic that no fingerprint shows. An entry whose result comes out again
  is not written again, so a file that such a run changed had an entry that was missing or
  stale. The workflow fails on a file that changed: the files in the repository are then not
  those of its code, and are to be made again and committed.
- **Frozen** is for where no backend runs, as in `ci-jvm`, and what a suite does without Lean.
  Before, every proof was canceled there, and a change that broke one was seen a day later.
  With the file, the same build passes the proofs that are kept, and sees at once that a change
  touched code that is proved: its fingerprint is not in the file, and its test is canceled
  with the part that moved as the reason.

**The file is committed.** Frozen has nothing to look at otherwise, and a result that changes is
then seen in review. It is of the programs of one compiler. Scalus is built with several, their
programs differ, and a build with another finds no entry.

---

## 6. Tactics

### 6.1 Interface

```scala
enum VerificationResult:
    case Proven(proof: Proof)
    case ProvenWithin(proof: Proof, bound: String)
    case Refuted(proof: Proof)
    case Unsupported(report: CompatibilityReport)
    case Inconclusive(reason: String)
    case Failed(reason: String)

trait Tactic {
    type Prepared
    def name: String
    def prepare(goal: Goal): Either[CompatibilityReport, Prepared]
    def run(prepared: Prepared, earlier: Option[Kept] = None): ExecutionResult
}

final case class Goal(statement: Statement, functions: FunctionTable, lemmas: List[Theorem])
```

`PreparedRun` is opaque evidence tied to the verifier, statement, tactic, function-table snapshot
and available lemmas that were checked. `prove(prepared)` returns `ExecutionResult`, a subtype of
`VerificationResult` that excludes `Unsupported`. The one-step API maps a failed preparation to
`VerificationResult.Unsupported`; a backend process that fails after preparation is `Failed`, not
an incompatibility.

### 6.2 `blaster-uplc`: proofs about the compiled bytes

**Lowering.**

1. Compile every SIR term to UPLC, and every `@Compile` function target standalone. A compiled
   script target is taken as it is. Each program is identified by its **content hash**, which
   the proof artifact records. A function's name is its identity in the function table, never a
   file name. Today compilation uses
   `Options.releaseUntagged.copy(valueBuiltins = false)`, as `scalus-verification` does (see
   Limits). A script target compiled with other options cannot be checked until the Lean model
   gains those builtins.
2. Apply each test program to the target terms with a plain `Term.Apply`, and run **no
   optimization across that boundary**. The target's bytes then appear unchanged inside the
   program that Lean evaluates.
3. Lift bound variables to UPLC constants in `#prep_uplc_run`'s inputs function, chosen by binder
   type: `Integer`, `ByteString`, `Bool` and `Data` constants, and the constructor encoding for
   case classes.
4. Map quantifiers to Lean binders, writing `∃ x, p x` as the classically equivalent
   `¬ ∀ x, ¬ p x`.

**The polarity rule.** `#prep_uplc` evaluates with a step budget. An exhausted budget ends in the
same `State.Error` as a genuine failure. With ∃ and → in the language, how a test is read under
the budget must depend on its position.

| Position of the test | Reading at budget *b* |
|---|---|
| positive: a conclusion, under ∃ | strong, "halts within *b* steps with `true`" |
| negative: a premise, under ¬ | weak, "does not halt within *b* steps with a non-`true` result or an error" |

`denotes` is read the same way, with success in place of `true`. `<=>` is split into two
implications before translation, because its tests occur in both positions.

The weak reading needs a failure told apart from an exhausted budget, and PlutusCore's
`runSteps` returns `State.Error` for both. The tactic therefore runs each test with
`ScalusProofs.Run.runFor` (`#prep_uplc_run`), which makes the same steps but ends an exhausted run
in the state it reached. `State.Error` then means that the program failed within *b* steps. That
makes failure provable: `!denotes(e)`, and `!Bool(e)` for an `e` that fails, hold when the program
fails within the budget. With `runSteps` alone the weak reading of `denotes` would be `True`, and
a premise `denotes(f(x))`, which is the partial-correctness reading of §3.7, would carry no
information.

*Why this is sound.* Let T be the unbudgeted truth of a test, S_b the strong reading and W_b the
weak one. Then S_b ⊆ T ⊆ W_b. Replacing positive occurrences with something stronger and negative
occurrences with something weaker gives a formula that implies the original one. **A Valid verdict
at any budget therefore implies the statement with no budget.**

The reverse does not hold. A formula falsified under the budget may be true without it, because
running out of steps turns a strong reading false. That is why every counterexample is replayed
without a step limit (§5.2).

*Consequences.*

- A program whose step count does not depend on its input, such as `abs`, proves over the whole
  domain.
- A program whose step count grows with its input, such as `gcd`, does not prove over an unbounded
  domain. The user must write the restriction into the statement, for example
  `(Math.abs(x) < 65536) ==>: …`. It then shows up in the report instead of hiding in a budget
  number.

**Budgets.** A request gives the budget, `Budget.LeanSteps(n)`, or lets the tactic find it,
`Budget.Auto`. Proof cost grows steeply with the budget
([measurements](verification-details/uplc-blaster.md#budgets)), so budgets are measured, not
guessed. `Budget.Auto` starts small; where Lean's counterexample is spurious, it has Lean's own
machine count each program's steps on that counterexample, and goes on at the least budget at
which the statement holds there ([the budget search](verification-details/blaster-budget-search.md)).
No calibration between Scalus's metering and Lean's steps is needed. `Budget.Within(n)` reads a run
that the budget cuts in the statement's favour, and so proves the statement of the inputs whose
runs end within `n` steps: a `ProvenWithin`, not a theorem (§5.3). It is for statements that no
budget proves, as one about every list
([a check within a budget](verification-details/uplc-blaster.md#a-check-within-a-budget)).

**Limits.**

- Quantified variables are `BigInt`, `Boolean`, `ByteString`, `String`, `Data`, lists and maps
  (as their representation passes them, restricted to their type's values by a predicate derived
  from the type), or case classes and enums of them; values inside tests, such as call arguments
  and results, can have any type.
- A loop over a list of unknown length has no budget that proves a statement about every length.
  `forAllDataLimited` bounds the lengths of a variable's collections, with a guard that every test
  runs first, so the loops end and the statement is proved of the values within the limits
  ([limits of a variable's collections](verification-details/uplc-blaster.md#limits-of-a-variables-collections)).
  The paths of the symbolic run multiply with the bound: the one-shot minting script is proved at
  two inputs, policies and tokens in about 2 minutes, and at three Lean's symbolic run alone took
  3.5 hours.
- Programs must be compiled without the CIP-153 `Value` and CIP-138 array builtins, which the
  Lean model lacks at the revision Scalus pins (upstream `main` has them since 2026-11-13). A
  ledger `Value` represented as `Data` is unaffected.
- Programs that read single bytes or reach the CIP-121/122 bitwise builtins cannot be proved over
  symbolic inputs.
- PlutusCore is pinned to a fork until PR #40 merges.
- Ordinary `exists`, emitted as `¬∀¬`, still requires existential SMT reasoning after
  normalization, so goals with alternating quantifiers can come back Undetermined. Prefer
  `existsLet`.

Details and upstream references are in
[the tactic's limits](verification-details/uplc-blaster.md#limits).

The artifact identifies the exact compiled bytes. **Proof kind:** `Blaster`.

### 6.3 `lean-direct`: mapping to functions and statements defined in Lean

Instead of evaluating compiled code, `lean-direct` maps each Scalus function a statement uses to a
**Lean function**, and the statement to a **Lean proposition** over those functions. The proof is
then ordinary Lean: `blaster`, or a Lean tactic script, with Lean's libraries available.

**Where the Lean function comes from.** There are two sources.

- **Generated** from the function's SIR, as a shallow translation over native Lean types:
  - `BigInt` → PlutusCore `Integer`, `Boolean` → `Bool`, `ByteString` → PlutusCore `ByteString`;
  - `List` and `Option` → their Lean counterparts;
  - case classes and enums → generated `structure` / `inductive`.

  Recursive definitions need a termination argument in Lean. How to produce one is an open
  question.
- **Declared.** The user maps a Scalus function to a Lean term of the matching type: a definition
  from Lean core or Mathlib, or a hand-written Lean specification.

  ```scala
  leanMapping(Math.gcd, "fun a b => (Int.gcd a b : Int)")
  ```

  Statements about `Math.gcd` can then use everything Lean already knows about `Int.gcd`
  (`Int.gcd_comm`, `Int.gcd_dvd_left`, …). A statement can be mapped the same way, to an existing
  Lean theorem whose proof then closes it.

**A declared mapping is a claim, and it can be proved.** `leanMapping(f, g)` asserts
`∀ args. f(args) = g(args)`, including that `f` returns at all. Whether that holds for every
input, for example at zero or for negative arguments, is exactly what proving the mapping settles.
It is never trusted silently:

- until it is proved, a statement that relies on it remains an open goal rather than a theorem;
- it is a statement like any other, so it can be proved. `blaster-uplc` is the natural tactic,
  because its generated Lean theorem can mention `g` directly: "the compiled `Math.gcd` applied to
  `a b` halts within the budget with `(Int.gcd a b : Int)`".

**Proving mappings with `blaster-uplc` combines the two tactics.** `blaster-uplc` ties the Lean
function to the compiled bytes, once. Lean then reasons about the Lean function, with induction
and its libraries. A theorem proved this way is about the compiled bytes, on the
domain the mapping was proved for. When a function's step count grows with its input, as `gcd`'s
does, that domain needs an explicit restriction (§6.2), and every theorem that goes through the
mapping inherits it.

**Partiality.** A generated function returns `Option` or `Except`, and SIR `Error` becomes `none`.
A test becomes `t = some true`, and `denotes` becomes `isSome`. A mapping to a total Lean
function also claims that the Scalus function is total on the mapped domain. There is no fuel, so
the polarity rule is not needed.

**Equality.** `===` maps to Lean `=`. This is sound because Scalus accepts only `Eq.derived` and
`Eq.structural` (`SIRCompiler.scala:1352`). `Eq.structural(f)` is itself an unchecked user claim.
Each use needs a separate proof obligation before it can support a theorem:
`forAll[A](a => forAll[A](b => f(a, b) <=> equal(a, b)))`.

**Discharge.** By `blaster`, or by a Lean tactic script given in the verification request, such as
`leanDirect(tactic = "induction xs <;> blaster")`. That script is the escape for the lack of
automatic induction in SMT.

**Trade-off.** It gets induction, quantifier-rich statements, no fuel, Lean's libraries, and
faster SMT on native integers. The price is trust in the generated translation, or in declared
mappings until they are proved.

The artifact identifies the compiled bytes when every function the statement uses goes through a
mapping proved by `blaster-uplc`; otherwise it identifies the SIR translation. Unproved mappings
leave the program claim open.
**Proof kind:** `Blaster`, or `LeanKernel` when the script does not use `blaster`.

### 6.4 `lean-manual`

The statement is generated by either lowering, and the proof is written by hand in a Lean file that
is never regenerated. The runner checks that the file compiles, and it classifies the result with
`#print axioms`: `LeanKernel` when neither `blasterProven` nor `sorry` appears.

Built, a first version, in phase 2a (§9): `LeanManual`, and `verifyByHand` of a suite. A statement
is written into the workspace as a Lean module without the axiom of a proof, a theorem written by
hand in the workspace is checked to prove it, and its axioms say its kind and the lemmas it cites
([checking a proof by hand](verification-details/lean-export.md#checking-a-proof-by-hand-lean-manual)).
What a proof names a contract's values by is in
[Lean types for Scala types](verification-details/lean-types.md). The statement is of `blaster-uplc`'s
lowering only; one of `lean-direct`'s is to come with that tactic.

**What a written statement is about.** A module written today states that the programs return
`true`: `fromFrameToBool (…_prepared0 x0 …) = some true`. Each `prepared` is defined by
`#prep_uplc_run` as Blaster's optimization of the program's run on Lean's machine. That is a term
of integer arithmetic and `dite'` over the variables, which a person can read and unfold. Of the
AMM's redemption, for example, one test ends in
`decide' ¬ x2 * (x1 + -((x1 * x3).tdiv x2)) < x1 * (x2 + -x3)`. So a proof by hand of
arithmetic needs no `blaster`. The two proofs of vesting in the workspace use `blaster` all the
same, and are no proof Lean's kernel checks.

But the optimized term is not the run by Lean's definitions. `rfl` does not close
`prepared = runProgramFor program arguments budget`: on the AMM's redemption (2026-11-17), Lean
unfolds the run in 46 s and finds another term. The optimizer gives no proof of its rewriting.
So a proof by hand of a written statement is a kernel proof about Blaster's optimized run. It no
longer rests on Z3 or on `blasterProven`, but still rests on Blaster's optimizer, as every check of
`blaster-uplc` does. To reach the program itself, one of these is needed:

- a lemma `prepared = run`, proved in Lean, for example with Blaster's rewriting lemmas
  (`Blaster/Optimize/Lemmas`) as `simp` rules. To be tried;
- a proof that the optimizer produces. Upstream work.

Until then, the kind of such a proof says what it rests on: the kernel, over the optimized run,
and not the kernel over the program.

**A statement of runs of any number of steps.** A statement of a walk over a list of any length
holds at no budget: its programs run longer than any fixed number of steps on long enough lists.
`LeanManual.ofAnyRun` (`verifyByHand(statement, module, theorem)`, with no budget) writes it of the
runs themselves: each test is `ScalusProofs.Runs.returns … true` of the program as `#import_uplc`
reads it, and a `denotes` is `ScalusProofs.Runs.succeeds`, with no `#prep_uplc_run`. A proof of it
on Lean's own axioms is of the run as Lean defines it, of kind `LeanKernel`. Scalus's Lean library
has the means: a big-step semantics of PlutusCore's CEK machine, `ScalusProofs.BigStep.Big`,
proved sound for the machine's runs: what a derivation says a part computes, the machine computes,
over any stack (`Big.run`). The converse holds too (`ScalusProofs.Proofs.BigOfRun`, 2026-12-10):
where the machine, from where a part starts on no stack, comes to a value, the part computes it
(`Big.of_reaches`), so a program that returns has a derivation (`big_of_returns`), and a part
computes one value (`Big.unique`). A proof that a program returns needs only `Big.run`; a proof
whose premise is that a program returns reads, from the derivation the converse gives, what the
program's parts computed, as each application of a closure whose code no proof knows.
`big_step` applies its rules where the term and the values decide them. A loop is then an
induction over its list, with no state of the machine written by hand. The first such proof is of
`Value.minus`'s contract
(`scalus-examples/jvm/src/test/lean/LinearVesting/LinearVesting/Proofs/ValueMinus.lean`,
2026-11-27): five loops, and a model of what `minus` returns. A failing run has a semantics of its
own, `ScalusProofs.BigStep.Fails`, proved sound as `Big` is: such a part errs over any stack, so
the program does not succeed (`not_succeeds_of_fails`). With it, `findInputOrFail`'s contract
(`LinearVesting/Proofs/FindInput.lean`, 2026-11-30) is proved of both its parts: where the lookup
succeeds, an input spends the reference, as otherwise it fails; and where `exists` says one does,
the lookup returns, as a run has one result (`returns_of_big_eq`). `big_inv`
(`ScalusProofs.Proofs.Inversion`, 2026-12-11) reads the derivation the converse gives as
`big_step` builds one: it inverts it as far as the term and the values decide its rules, and stops
at the application of a closure whose code no proof knows and at a `case` of what it returned.
Such a value is of any kind, and `asBool` is the Boolean a `case` of two branches takes of it
(`case2_inv`). So the contract stated around a call of `findUniqueOrFail` (`ListContracts` of
`ListProofsTest`; `List.scala` does not state it yet) is proved of every closure
(`ScalusProofs.Proofs.FindUnique`).

**What Blaster proved, as a lemma of a proof by hand.** "What Blaster proves holds" is no theorem
of Lean: Blaster closes a goal with the axiom `blasterProven : ∀ {α}, α`, and rebuilds no proof. So
a statement Scalus proved is written with an axiom of its own, `proved : statement`, in the
statement's module ([statements as Lean modules](verification-details/lean-export.md)). A proof
by hand may use it, and `#print axioms` names each such axiom it rests on. `lean-manual` reads
them as the lemmas of the proof (§6.6): each has to name a statement that is proved of the code as
it is, and the proof's result records it. A proof that rests on none is a kernel proof.

**A clause whose condition excludes a loop is proved with the condition as a premise.** The
test of an `ensuring` clause computes the function before it reads the clause's condition, so
the budget has to cover the function's run on every input, the excluded ones too. The AMM's
deposit clause excludes the first deposit, whose `Math.sqrt` loops longer than any fixed budget
on large enough amounts: the clause's statement is false at every budget, whoever proves it.
Stated with its condition as a premise, the excluded run is not asked for, and the statement holds
at a budget that covers the proportional deposit. It is proved by hand
(`Amm/Proofs/Deposit.lean`, 2026-11-17): Lean's kernel, over the optimized runs, with no
`blasterProven`. The proof passes over the branch of the first deposit, which Blaster cannot
translate, without unfolding it.

A proof that needs induction, as one over a loop, needs a Lean function to do induction on. That
is a declared mapping (§6.3): the program, run on any arguments, returns what the function
returns. It is proved by `blaster-uplc`, and the proof by hand is then about the function. So
phase 2a builds the mappings its statements need, ahead of the rest of `lean-direct`.

**The Lean packages a proof needs.** A proof by hand may use a library besides Scalus's: Mathlib
above all, for nonlinear arithmetic over integers (`nlinarith`) and its lemmas of `Int.sqrt` and
division. Lake resolves packages once for a workspace, not for a statement. So "use Mathlib" is a
setting of the workspace, declared in Scala, where the workspace is declared (the suite, and the
sbt plugin's `leanWorkspace`):

- it is written into the lakefile of a workspace that is created. The lakefile of one that exists
  is the project's and is not written again; where it lacks a declared package, that is a note
  of `LeanWorkspaceTool.init`, and the statements that import the package fail with it;
- its revision is the one built for the workspace's Lean, `v4.24.0` for Mathlib today, and its
  prebuilt modules come with `lake exe cache get`, not a build of hours;
- a statement or a request names the modules it imports, not the package: a check that imports
  all of Mathlib loads gigabytes;
- the revisions are in the fingerprint of a kept result already: `LeanWorkspace.environment` has
  every package the manifest clones. Adding the package makes the kept results of the workspace
  stale once.

Scalus's own library, which every check imports, does not require Mathlib.

**A workspace that builds from a fresh checkout.** The library of proofs, `<Package>Proofs`,
globs `<Package>/Generated` and `<Package>/Proofs`, and Lake does not build it where either
directory is missing (`no such file or directory`). A checkout has no directory that was empty,
as git keeps none: before a statement is written, or a proof, `lake build <Package>Proofs` fails
there. `LeanWorkspaceTool.init` makes both directories on every call, and `leanProve` makes the
workspace ready first, so the failure is that of Lake run by hand, of a person or of a CI step,
in a checkout where no task has run. The AMM's workspace, written by hand, had no `Amm/Proofs`
after its suite ran, although the suite makes its workspace ready: why is to be found. The fix:

- `init` writes a file that git keeps into each directory it makes, and the project commits it:
  into `Generated` its `.gitignore` (the programs as text, `*.uplc`), which the export writes
  today, and into `Proofs` a `README.md` that says what belongs there: a theorem of
  `<module>.statement`, and the axioms `<module>.proved` it may cite. Lake builds a glob of a
  directory that has no module (checked 2026-11-17), and neither file is a Lean source the kept
  results rest on;
- the example workspaces, `LinearVesting` and `Amm`, get the same files;
- a test that a workspace `init` made builds `<Package>Proofs` with both directories as a
  checkout has them: holding only those files.

### 6.5 `scalacheck`

This is an optional backend, implemented separately from the verifier core. It uses ScalaCheck
directly and owns generators, sampling settings, shrinking and its evaluator. Its dependencies
and configuration do not appear in `Prop` or `Quantifiable`. Any Scala function callbacks it needs
are attached under a backend-defined representation key.

The backend may check Scala semantics or evaluate compiled programs on the Scalus CEK; its artifact
identifies which target it checked. A passing sample run is evidence, not a proof. Existentials without a
verified witness remain undetermined when sampling cannot settle them.

Passing samples are **evidence, never proof**; the runtime verifier returns `Inconclusive` for
that outcome.

### 6.6 Explicit premises

A conditional claim states its premise in `Prop`, for example with `Implies`. A proved helper is
passed as a `Theorem` and recorded in `usedLemmas`. The current `Proof` has no free-form list of
assumptions: a string cannot establish what proposition was assumed or whether it was discharged.
Unproved premises leave the goal open.

### 6.7 Later

- **`smt`**: send the `lean-direct` fragment straight to Z3 through anthill, without Lean. It is
  faster to iterate with, but trusts a second translator.
- **`kernel`**: an LCF-style Scala kernel in which `Theorem` can be built only by inference rules and
  tactics are untrusted. It is justified only by a real backlog of lemmas that SMT cannot do,
  typically induction over lists and maps. Build it when that backlog exists, not before.

### 6.8 Comparison

| Tactic | Artifact target | What a Valid verdict rests on | Handles ∃ | Induction | Needs fuel |
|---|---|---|---|---|---|
| `blaster-uplc` | compiled bytes | Lean CEK model, Blaster axiom, Z3, polarity rule | poorly (use witnesses) | no | yes |
| `lean-direct` | source (SIR), or compiled bytes via proved mappings | Blaster axiom or Lean kernel, Z3; the generated translation, or the declared mappings (proved by `blaster-uplc`, or assumed) | yes | via Lean tactics | no |
| `lean-manual` | either | Lean kernel (plus Blaster if used) | yes | yes | depends |
| `scalacheck` | JVM or bytes | nothing: evidence only | witnesses only | no | no |

---

## 7. Trust model

- **A Valid verdict is never shown without its proof artifact and used lemmas.** "Proved" alone
  says nothing about whether the claim is about the shipped bytes, or whether Z3 produced it.
- **What is trusted in the Lean backends:**
  - the PlutusCoreBlaster CEK model, which is checked against the Plutus conformance suite
    (1134 cases);
  - Blaster's translation, which closes goals with `axiom blasterProven`;
  - Z3;
  - for a closed statement decided by `native_decide`, the Lean compiler, through the axiom
    `Lean.ofReduceBool`, instead of Blaster and Z3;
  - our own lowering: the polarity rule, the value lifting, the verbatim target embedding, the
    `runFor` runner, and, for a statement with limits, the guards and the rewriting of `dropList`
    into its steps (`DropLists`), which the proved programs carry in place of the compiled ones.
    Proving that a program fails takes the model's `State.Error` as a
    Plutus evaluation failure, so the model must not fail where Plutus returns a value. The
    conformance suite's success cases check exactly that; its failure cases run on `runSteps`,
    and cannot tell a failure from an exhausted budget;
  - and, for `lean-direct`, the generated translation, plus any declared mapping that has not
    been proved.
- **Negative controls are required.** A suite that uses a Lean tactic must contain at least one
  `refute` for each combination of target, tactic and budget, and the runner fails a suite that
  does not. A broken template or a vacuous encoding would otherwise report Valid for everything,
  indistinguishable from success. `PreludeProofsTest` follows this rule per function; the runner
  does not enforce it yet.
- **Counterexamples are replayed** (§5.2). A solver model alone is not a finding.
- **A kept proof is an earlier run's** (§5.6). Beside what that run trusted, it trusts the file
  it is kept in, and that the fingerprint leaves out nothing the result rests on. The file can be
  written by hand; the run that recalculates and the review of the file are what stand against
  that. A kept refutation is replayed, and trusts none of this.

---

## 8. Relation to other work

### 8.1 The existing `blaster-uplc` suite

The `scalus-verification` module is the intended home for everything in this document. Its first
`blaster-uplc` suite was written by hand in Lean, over UPLC exported by a target catalogue. It is
now stated in Scala, in `PreludeProofsTest`, as `Prop` statements over `FunctionDef` targets. Each
function has samples, and each proved property has a negative control. The catalogue, the exporter
and the hand-written Lean files are gone. What the suite covers, and why the rest is not stated,
is described in
[the tactic's details](verification-details/uplc-blaster.md#what-preludeproofstest-covers).

### 8.2 The `spec` clauses of the first prototype

History. The first in-body clauses, `spec.requires` and `spec.ensures`, and a `VestingValidator`
annotated with them, were written on the branch `feature/verification-blaster` (last commit
2026-08-17). That branch was never pushed and is obsolete. `Spec` in scalus-core's prelude
replaces the clauses (§3.7, §4.3), and the rewritten `VestingValidator` states its guarantees with
it again, so nothing is left to bring forward from it.

### 8.3 Obligations nobody has to write

Every `require(cond, msg)` in a validator compiles to `if cond then () else error`. These can be
harvested into statements automatically, for example "the script does not succeed unless `cond`".
Every existing contract then gets checkable obligations with no new syntax. The obligation model
above is designed so that harvested, `spec`-derived and hand-written statements all land in the
same place. Not built.

### 8.4 IOG's statements of the USDCx minting policy

`scalus.examples.usdcx` recreates IOG's USDCx minting policy from its compiled Plinth script, which
CardanoLedgerApiBlaster ships; the Plinth source is not public.
`UsdcxMintingPolicyVerificationTest` checks IOG's three statements of that policy, unchanged,
against the script Scalus compiles: two are valid, and the third is falsified, as IOG states it to
be. Another test checks that the script the workspace reads is the one compiled from the Scala
source, in the Scala 3.3 build.

None of it goes through `scalus.verify`: there is no `Prop`, no tactic and no kept result. The
statements are Lean, over CardanoLedgerApi's ledger types, and the test runs `lake build` in a
workspace of their own, `scalus-examples/jvm/src/test/lean/UsdcxMintingPolicy`. It pins Blaster,
PlutusCore and CardanoLedgerApi to the revisions IOG checked the statements with. That Blaster
needs Z3 5.3.1 or later (the flake's `lean-z3-5` shell), the first build of the packages takes
about 30 minutes, and CI does not build the workspace.

Its statements quantify over script contexts as CardanoLedgerApi models them, with that library's
validity predicate `validMintingContext` as a premise. Stating such claims as `Prop`s, with the
ledger's validity predicates as premises, is phase 3 (§9).

---

## 9. Plan

The table records what each phase built. What comes next, and in what order, is in
[the plan](verification-plan.md).

| Phase | Deliverables | Exit criterion | Status (2026-11-17; 3a 2026-11-25; 3b 2026-12-17) |
|---|---|---|---|
| **0** | `scalus.verify` surface (`Prop`, `forAll`, connectives, `Quantifiable` for `BigInt`/`Boolean`/`ByteString`); verifier-owned `statement` / `refute` methods; generated verifier descriptors; statement capture by macros (§4.3); `Prop` with flat serialization; `@Compile` function and script targets; `blaster-uplc` for ∀-prefix statements with the polarity rule; `sbt verify` generating a Lean workspace and parsing verdicts | the `Math.lean` theorems and controls, restated in Scala over `Math.*` targets, give the same verdicts; generated files replace the hand-written ones | Built, in part by other means: the surface (`Quantifiable` also for `String`, `Data`, lists, maps, case classes and enums), capture by macros, `@Compile` function targets, `blaster-uplc` with the polarity rule. The `Math.lean` theorems are restated in `PreludeProofsTest`, and the hand-written files are gone (§8.1). Proofs run as ScalaTest suites, not through `sbt verify`. Not built: verifier descriptors, script targets, a serialized `Prop`. |
| **1** | `exists` / `existsLet`, `denotes`, `equal`; `refute` with replay; `scalacheck`; external contracts (`verifier.contract(f)`); `Theorem`, report, cache; PR-time freshness check and nightly run | a suite without a negative control fails; a planted spurious counterexample is reported as spurious; `Math.clamp`'s contract proved about its compiled code | Built: `exists` / `existsLet`, `denotes`, `equal`; replayed refutations, and spurious counterexamples reported as such; external contracts, proved about compiled code; `Theorem`; the kept results, with ci-jvm passing on them and the Lean-Proofs workflow nightly and on a push; and `refute`, `ExpectedOutcome` and `VerificationRequest`, run by `LeanProofs.verify`; statements without a name named by their content hash (§4.4), and kept results pruned. Beyond the plan: budgets the tactic finds (`Budget.Auto`), and checks within a budget (`Budget.Within`, `ProvenWithin`). Not built: `scalacheck`, a report, and failing a suite without a negative control. |
| **2** | in-body `spec` capture in the plugin; `lean-direct` for integers, `Bool`, `ByteString`, `List`, `Option` and case classes; declared Lean mappings, proved by `blaster-uplc`; `using`, `split`, `cases`; contract VCG for modular proofs | adding clauses leaves the script hash unchanged; a list lemma proved with `induction xs <;> blaster`; a Mathlib `Int.gcd` theorem transferred to the compiled `Math.gcd` through a proved mapping; a caller's obligation discharged with its callee's contract | Built: in-body `Spec` capture, with the script's bytes unchanged (`SpecTest`), and the caller's side of contracts (`obligations`). Not built: `lean-direct`, mappings, `using` / `split` / `cases`, the VCG, proposed for `blaster-uplc` as [the call rule](verification-details/call-rule.md) (2026-11-25). |
| **2a** | proofs written by hand (§6.4), on the AMM example (`scalus.examples.amm`): `Spec` clauses on `AmmMath` (`depositDatum`, `redeemDatum`, `swapResult`) and the validator, proved by `blaster-uplc` where it finishes; the AMM's Lean workspace, with its statements and types written by `leanExport`, and a guide to reading a written statement; the `lean-manual` tactic: a statement names a theorem of the workspace, the runner builds it, reads `#print axioms`, and keeps the result with a kind that says what the proof rests on (§6.4: the optimized run, or the program) and the statements Blaster proved that it uses, by the axiom `proved` of each statement's module; the declared mappings these proofs need (`Math.sqrt` for the first deposit), proved by `blaster-uplc` and written as Lean lemmas between program and function; Lean packages of a workspace declared in Scala ("use Mathlib", §6.4); a workspace whose library of proofs builds from a fresh checkout (§6.4); a try at proving `prepared = run` in Lean | a property of the AMM is proved by a theorem written by hand, whose axioms have neither `blasterProven` nor `sorry`: the redemption's contract, which `blaster-uplc` also proves with Z3, and then the deposit's, which `blaster-uplc` does not check (`Math.sqrt`); its result is kept and recalculated by the Lean-Proofs workflow; a broken proof fails its test, and a change of `AmmMath` makes the result stale; `lake build <Package>Proofs` passes in a fresh clone of a workspace `init` made, before any statement or proof is in it | Started 2026-11-17. Built: `ensuring` clauses on the three `AmmMath` functions, with the script's bytes unchanged under four option sets; `AmmVerificationTest`, in the AMM's own workspace, `src/test/lean/Amm`: the swap's contract (the product of the reserves does not decrease, the pool is not drained) and the redemption's are proved by `blaster-uplc` with Z3 (614 and 556 steps, about 40 s together), each beside a refuted control; the deposit's is open, as Blaster does not translate the `Nat.log2` that `Math.sqrt` reaches (Lean-blaster#273); the two proved contracts written into the workspace by `leanExport`, each with the axiom `proved` of what the proof found, which a proof by hand may cite; functions, statements and contracts of four and five parameters in the verifier. Found: a written statement is about Blaster's optimized run, which is not the run by Lean's definitions (§6.4). The deposit's property, with its condition as a premise, is the statement `amm.deposit.dilutes_no_token`, proved by hand in `Amm/Proofs/Deposit.lean` and checked by `lean-manual` (`LeanKernelOfOptimizedRuns`; the clause as written is false at every budget, §6.4, and stays open), beside a control that a theorem of another statement is refused. `lean-manual` is built in a first version (§6.4). Lemmas a proof by hand needs of Blaster's terms (`dite'` and `decide'` as `if` and `decide`) are in that file; they belong in Scalus's Lean library, whose change makes every kept result stale once. Built before the phase: statements and types written into a workspace, the `<Package>Proofs` library, `leanProve`, and two proofs of vesting closed by `blaster`. |
| **3** | validators: `ScriptContext` targets with the CardanoLedgerApiBlaster validity predicates; bring the first prototype's Vesting annotations forward (§8.2) | one real contract (Vesting) with authorisation and conservation properties proved about its script hash | In part: Vesting, HTLC and the payment splitters have properties proved about their validators, over real script contexts (`forAllData[ScriptContext]`, or `forAllDataLimited` of a few inputs, outputs or signatures), with some statements Lean does not finish tagged `Unfinished`, and Vesting's annotations are back (§8.2). The one-shot minting policy states its guarantees in its code and has them proved, and its script, with its deserializer, is proved on every context of at most two inputs, two policies and two tokens of each (`forAllDataLimited`). IOG's statements of the USDCx policy hold of the script Scalus compiles, in a Lean workspace outside `scalus.verify` (§8.4). The ledger's validity of a V3 script context is a premise of a `Prop`, `isValid(ctx)`, which the HTLC statements have. Not built: the validity predicates of one purpose and of V1 and V2, and proofs about the published script hash, which wait for Value and array builtins in PlutusCoreBlaster: the proved programs are compiled with the tactic's options. |
| **3a** | properties over several transactions ([several transactions](verification-details/multi-transaction.md)): a thread of outputs, and the lemma that an invariant every step keeps holds of every output and every input of a thread, proved by hand once in Scalus's Lean library (`ScalusProofs.Thread`), with the link of a transaction to the output it spends as its hypothesis; the statements of a step, of one script context each, as `Spec.ensures` clauses that a validator carries its state, checked by `blaster-uplc`; lemmas that give the lemma's step from a statement in the form of its lowering; on vesting first: a fourth guarantee of `spend`, that a partial withdrawal leaves the rest under the same datum, and the control, the validator without its datum check | on vesting: in every thread from a deposit of `initialAmount` under a datum, what has been withdrawn is at most what has vested, at every withdrawal: a theorem written by hand and checked by `lean-manual`, whose axioms are the kernel's and the `proved` of its step statements, and whose premises, the link and the deposit, are printed with it; the validator without its datum check refutes the fourth guarantee, while the first three still hold | Proposed 2026-11-24. In part (2026-11-25): the third guarantee, the step's bound, is proved of every script context with the walks as unknowns; the trace lemma is `ScalusProofs.Thread`, and the vesting theorem of every thread is proved from the third and fourth guarantees as hypotheses (`LinearVesting.Proofs.Thread`). Since then the fourth of the validator itself is proved with the [call rule](verification-details/call-rule.md) and the library's contracts (2026-11-27), and the control, which accepts a withdrawal that leaves the rest under another datum, keeps the first three, proved of every context (2026-12-09). Not built: the hypotheses read from the statements Scalus proved ([plan](verification-plan.md), M6). |
| **3b** | a contract as a state machine ([state machine](verification-details/state-machine.md)): a state of the developer's own type, its actions and a transition function written in direct style, from which Scalus makes the validator and the builder, through an encoding of the state and one of the action; what holds of every state as a function to `Boolean`, `invariant`, and of every step as `ensures` and `ensuring` of the transition function; an invariant's two statements of one step, written by Scalus and exported to Lean as statements are; a refinement statement of one script context, that an accepted transaction is a step of the machine; in Scalus's Lean library (`ScalusProofs.Machine`), the machine, the induction over its runs, and the simulation lemma over `ScalusProofs.Thread`, proved once, with an adapter to `Blaster.StateMachine` for `#bmc` and `#kind` as tools of search; a new module, `scalus-state-machine`, with the counter and the auction as its first machines | on the auction, written as a machine: two theorems of every thread of its cell from a first state its mint policy accepts, that Scalus wrote from what is stated in the machine and `lean-manual` checks, an invariant (the seller stays the same) and a guarantee of a step (no transaction lowers the highest bid), with their premises printed; the auction without its check of the bid refutes the guarantee, and the auction whose bid may name a new seller refutes the invariant | Proposed 2026-12-15, revised to 2026-12-17. Not built. Spikes of the Lean library built in Scalus's workspace, and are not in the repository ([plan](verification-plan.md), M10). |
| **4** | a Scala kernel only if a lemma backlog demands it | representative lemmas elaborate and discharge through `Prop` | Not started. |

---

## 10. Open questions

1. **Specification capture.** `Spec` clauses are read from SIR and erased by the lowering
   pipeline (§4.3). Still proposed: `Logic` pseudo-functions for whole statements. Open: how the
   runtime reaches an object's `sirDeps` to link a function, and when the reifier replaces the
   macros for statements in test code.
2. **Contract semantics.** Partial correctness by default, with totality opt-in (§3.7). Is
   `spec.total` the right spelling, and should validators default differently from helpers?
3. **`Prop` versus `Boolean` connectives.** `a && b` on two Booleans stays one test. Should
   `lean-direct` split it when both sides are total?
4. **Calling convention across representations.** For `blaster-uplc` this is settled: tests and
   programs both use each type's default representation, recorded as a `UplcSignature` and
   checked (see `verification-details/uplc-blaster.md`). Open: `lean-direct`'s mapping proofs
   and claims about a program's raw boundary need a Lean encoding per representation.
5. **Budget calibration** between Scalus CEK metering and PlutusCoreBlaster step counts.
   Settled: none is needed. `Budget.Auto` has Lean's own machine count the steps (§6.2).
6. **Commit policy.** The kept results are committed (§5.6): a build without the backend has
   nothing to compare with otherwise. Still open: the generated Lean input, so that Lean builds
   without a JVM.
7. **A stale statement in a build without the backend** (§5.6, frozen). Decided for now: its
   test is canceled, as every proof is there today, with a reason that says the proof is stale
   and what it no longer agrees with. A failure would make every change of a proved program
   wait for a run with Lean, the compiler's changes among them. The run that recalculates is
   where a stale proof is made again, or found broken, and it fails where the files are not
   those of the code: nightly, and on a push that changes what the proofs are made of. So a
   stale file does not stay unseen, and is not in the way of a change that only caused it.
8. **The default domain for validator inputs:** well-formed values or raw `Data` (§3.3).
9. **Where mappings are declared.** `leanMapping(f, "…")` in the verification module, or an
   annotation on the function itself, which would tie core code to Lean names?
10. **Naming:** `scalus.verify` and `statement` / `refute`. The precondition is `expects`, not
   `requires`, so that it does not read as the prelude's runtime `require`.
11. **Default verifier discovery.** How should compiler-generated descriptors from multiple jars
    be indexed and assembled without loading every `@Compile` object eagerly?
