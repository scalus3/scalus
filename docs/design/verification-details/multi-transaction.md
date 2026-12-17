# Properties over several transactions

How to prove a property of a contract over a sequence of transactions, such as "the beneficiary
never withdraws more than has vested", with the statements Scalus proves today, each about one
run of the validator, and one lemma in Lean, proved once for every contract.

Status: proposed, 2026-11-24. Nothing of it is built but what [What exists](#what-exists) lists.

## Why

Every statement of `blaster-uplc` is about one run of a validator, on one script context. Some
faults show only over several transactions. Remove the datum check of the vesting validator,
`require(contractOutput.hasInlineDatum(vestingDatum))`: each withdrawal still meets the three
guarantees of `spend`, as each is stated of the transaction's own datum. But a first withdrawal
can leave the rest under a datum of its own, with a duration of zero, and a second then takes
everything.

A protocol's claims are of this kind: no sequence of swaps lowers the product of the reserves
([protocol steps](protocol-steps.md)); everyone a pool ever pays proved, when they joined, that
they knew its code; the token is minted once.

## A state and a thread

A contract's **state** is the output that one of its transactions leaves for the next: its
address, its value and its datum. It is not the datum alone. The vesting validator reads the
amount released from the value: `initialAmount` less the lovelace locked.

A **thread** is a first output, and transactions each of which spends the output the one before it
left. The first output is made by a transaction that the script does not run on: the deposit.

## What the chain adds

Four facts of the ledger tie the transactions of a thread. None of them is in one script context.

1. **The link.** The next transaction spends the output that the previous one left. It names the
   output's reference, `(id, index)`, and the ledger puts the output, with its address, value and
   datum, into the next transaction's context as the resolved input.
2. **Time.** The next transaction is in a later block. Some block times `t1 ≤ t2` lie in the two
   validity ranges. A transaction's lower bound is at or before its block's time, but the next
   transaction's lower bound may be before the previous one's.
3. **The origin.** Anyone can make an output at a script's address, with any value and datum, and
   the script does not run. A property holds of the threads that start from a first state that
   satisfies a premise, `init`. A thread token, minted by a policy that checks the first datum,
   makes that premise a statement about the policy's code.
4. **Spent once.** An output is spent at most once in a chain. A property of a thread does not
   need this; a property of "ever", as that a token is minted once, does.

Threads are independent where a transaction cannot spend two outputs of the script: the vesting
validator rejects it (`MultipleVestingInputs`). A contract that merges or splits its outputs, as a
batcher does, has the set of its outputs at the address as its state.

CardanoLedgerApiBlaster has none of the four. It has the types of one transaction, the validity
of one script context (`validScriptContext`), and helpers on one context (`findOwnInput`,
`resolveInput`, `utxoConsumed`, `valueSpent`, `valueProduced`); no set of outputs, chain, trace or
block time. Its auction example, a protocol of many bids, proves properties of one transaction for
each redeemer. Blaster has a state machine of its own, `Blaster.StateMachine` (`init`, `next`,
`assumptions`, `invariants`), with `#bmc` for bounded search and `#kind` for k-induction, and no
ledger in it.

## Which properties are invariants

| Kind | Example | Form |
|---|---|---|
| of one transaction | an accepted withdrawal is signed by the beneficiary | a statement of one context: what is proved today |
| of a thread | what has left is at most what has vested, at every step | an invariant of the thread's state |
| of history | everyone a pool pays proved the code when they joined | an invariant, where the state keeps the history; a datum can (the list of who proved it) |
| global | the token is minted once | an invariant of the outputs of the whole chain, with fact 4 |
| liveness | the beneficiary can withdraw everything after the end | an invariant, and from every state it allows, an accepted transaction exists |
| of two traces | the order of two deposits does not change the shares | an invariant of a pair of traces, run side by side |

Every property that says that something bad never happens is an invariant, of a state that may
have to keep some history. This note is about those. The step of a liveness property, that an
accepted transaction exists, is a statement with `exists` over script contexts, the costliest kind
there is.

## The method

A property of every thread is proved from four parts.

1. **Init.** The first output satisfies the invariant `I`. No script runs, so this is a premise of
   the theorem, or a statement about a thread token's policy.
2. **The step.** A statement of `blaster-uplc` over one script context: where the validator accepts
   a context whose own input satisfies `I`, the output it leaves satisfies `I`. The input is the
   previous state, and it is in the context: what the previous transaction left, the ledger put
   there. The statement does not know which transaction made it, the deposit or the seventeenth
   withdrawal.
3. **Time.** Where the property speaks of a time, it holds at a later time too.
4. **The trace lemma.** In Lean, proved by hand once, for every contract: where the first output
   satisfies `I` and every step keeps it, every output of a thread satisfies `I`, and so does the
   input of every transaction of it. Its hypothesis is fact 1. It is an induction over the
   transactions of the thread.

```lean
inductive Thread : Output → List Context → Prop
  | done (o : Output) : Thread o []
  | last (o : Output) (c : Context) :
      ownInput c = o → accepted c → continuing c = none → Thread o [c]
  | next (o : Output) (c : Context) (cs : List Context) (o' : Output) :
      ownInput c = o → accepted c → continuing c = some o' → Thread o' cs →
      Thread o (c :: cs)

theorem thread_invariant (I : Output → Prop)
    (step : ∀ c o', I (ownInput c) → accepted c → continuing c = some o' → I o') :
    I o → Thread o cs → ∀ c ∈ cs, I (ownInput c)
```

A property of each step, such as a guarantee of the validator that holds where `I` holds of the
input, then holds of every transaction of the thread.

`Output`, `Context`, `ownInput`, `continuing` and `accepted` are parameters: the lemma holds of
any. An instance takes them from the statements of its step: `accepted c` is what the statement
says of the validator's run on `c`, and `ownInput` and `continuing` are the runs of the accessors
the statement uses. The link of fact 1 is the hypothesis `ownInput c = o`.

### An invariant has the thread's first state as a parameter

The vesting invariant, of a thread whose first datum is `C0`, and the property of each of its
steps `c`:

```
I(C0, o) := datum(o) = C0
P(C0, c) := C0.initialAmount − (lovelace(ownInput c) − amount(c)) ≤ linearVesting(C0, validFrom(c))
```

`lovelace(ownInput c) − amount(c)` is what stays locked after `c`. From a deposit of
`initialAmount`, with the value carried at each step, `P` says that what has been withdrawn is at
most what has vested.

Without `C0`, a datum replaced by a withdrawal would go unseen: with a duration of zero, a bound
measured by the new datum holds. With `C0`, the step is refuted.

### Vesting

The validator re-reads everything from its input each time, so its step needs nothing of the
previous state but its datum. `P` is guarantee #3, which `spend` states already, where `I` holds of
the input. The step that keeps `I` is a fourth guarantee, that the state is carried:

```scala
// 4. The state is carried. A withdrawal of less than everything leaves the rest in one
//    output at the address of the spent one, under the same datum, with the lovelace
//    locked less what is withdrawn: what the next withdrawal spends.
Spec.ensures(
  amountOf(redeemer) === lockedBy(txInfo, txOutRef) ||
      carriesTheRest(txInfo, txOutRef, datum, amountOf(redeemer))
)
```

`carriesTheRest` finds the one output at the spent output's address and compares its inline
datum and its lovelace. It is an accessor as `lockedBy` is: only the clauses use it, and it leaves
the script with them. The init premise is a deposit of `initialAmount`
under `C0`, with `initialAmount ≥ 0`.

With the lemma, `P` holds of every withdrawal of the thread. Its time is the withdrawal's lower
bound, at or before its block's time (fact 2), and the schedule does not decrease
(`vesting.schedule.does_not_decrease`, proved): what has been withdrawn is at most what has
vested, at the time of each withdrawal and at any time after.

The negative control is the validator without its datum check: #4 is refuted, and #1–#3 still
hold.

## Two transactions in one statement

A statement can range over two contexts, with the link as a premise written in Scala
(`spendsContinuingOutputOf(c2, c1)`). It is the plainest form to read, and it is bounded: it says
nothing of a third transaction. It costs two symbolic runs of the validator in one check. The
method above needs none: it proves what such a statement says, for every length.

A refuted step may have a counterexample whose input no thread reaches: the invariant is then too
weak, and the contract may be right. To tell, its context is run as a `Scenario` of the testkit,
from a first output through the transactions that make that input, on the emulator.

## What a theorem rests on

- the trace lemma: Lean's kernel;
- the link, time and the origin: the hypotheses of `Thread` and the init premise, printed with the
  result;
- the steps: what `blaster-uplc` rests on, Lean's model of UPLC, Blaster and Z3, about Blaster's
  optimized run ([lean-manual](../verification-overview.md#64-lean-manual)), and about the program
  compiled with the tactic's options.

A theorem of a thread is checked by `lean-manual`: it cites the axiom `proved` of each step
statement, and its axioms are those and the kernel's.

## The cost

The steps are statements over script contexts, of the costliest kind. Measured on vesting: Lean
does not finish #3 of the validator as it is, over every context, nor over contexts of two inputs;
with its walks as unknowns it does (way 4). #4 checks the continuing output, which the validator reaches last, after it sums
the beneficiary's inputs and outputs. Three ways to a step Lean finishes:

1. **Limits of exact length**, as the contexts of the minting policy's statements: one input, and
   the outputs of a partial withdrawal, the beneficiary's and the continuing one.
2. **The step's guard** ([protocol steps](protocol-steps.md)): the carry and the arithmetic in a
   function of the claim, with no list, which Lean runs on every input within one budget, tied to
   the validator by the decomposition statements.
3. **A proof by hand** of the step, checked by `lean-manual`. By induction over the lists the
   validator walks, it covers contexts of any length, where the first two have limits. It is then
   a proof about Lean's machine on the compiled program, with as many steps as a run takes, and not
   about Blaster's run of one budget ([lean-manual](../verification-overview.md#64-lean-manual)): a
   run on a longer list takes more steps than any one budget. The loops of such a proof are those of
   [function mappings](function-mappings.md), A3.
4. **Calls as unknowns.** A clause recomputes what the validator computed, with the same functions
   on the same arguments: #3 is the validator's bound, rearranged, over the same two walks
   (`findInputOrFail` and `getLovelace`). Each walk over a list becomes an unknown value, one for
   each call, shared by the validator and the clause, and the program left has no loop: one budget
   covers every context, and a proof for every value of the unknowns holds for the values the
   walks return. Where a clause needs more of a walk than that two calls agree, a lemma about the
   walk is a premise: #4 needs that the lovelace of `v − lovelace(a)` is that of `v` less `a`. The
   lemmas are proved once, by induction, for the library's functions: that each terminates, and
   what it returns where a statement needs it. One lemma ties a program to its form with unknowns,
   each set to what its call returns.

**Measured (2026-11-24).** `VestingWalksProbeTest` states #3 of a copy of the validator written by
hand with its walks as unknowns (`VestingWalksAsUnknowns`), of every context and every value of
the walks. It is proved at 1174 steps in 490 s; its control, that a withdrawal takes nothing, is
refuted in 21 s. Of the validator itself, Lean finishes #3 of no contexts. #4, with the lemma on
`Value` as a premise over the walks' values, is proved at 1305 steps in 381 s. Without the lemma
it is refuted in 22 s, with a value check that passes and a lovelace of the rest that does not
follow; of the copy without its datum check it is refuted in 22 s, with the rest under another
datum. With the walks given on
the JVM as the functions compute them, the copy accepts and rejects six samples as the validator
does. A counterexample of the copy may give the walks values that no context gives: its
beneficiary was an integer, which nothing reads once the signature is an unknown. So a proof carries
over to the validator, and a refutation is replayed on it.

## Calls as unknowns in the tactic

Proposed, 2026-11-24. The probe's copy of the validator is written by hand. The tactic is to make
the same copy of the program it compiles.

**Where.** On a leaf's SIR, before it is compiled to UPLC (`compileSirFunction`), so that the
calls have their SIR types and their arguments are still terms with names. The unknowns are
variables of the statement, so that two leaves that make the same call share one.

**What a walk is.** Every loop of a program is a recursion: a recursive `Let`
(`LetFlags.Recursivity`), as an inline helper's local `go`, applied to arguments, or an application
of a module function that is recursive, as `List.filter`. A call is made an unknown where its
arguments are terms of the statement's variables and of earlier unknowns, and not of a variable
that a lambda binds. A call inside a walk goes with it. A call that cannot be made an unknown
stays, and the tactic says which.

**The same call.** A key of the call: its function, by name or, for a recursive `Let`, by its body
with the bound names numbered, and its arguments in a normal form, over the statement's variables
and the unknowns. The validator and the clause each have their own copy of an inline walk, with
the same key. Where two calls the program makes with equal arguments get different keys, the
proof may fail; it is never wrong: an equal key is the same function on the same values, and the
two calls fail alike. So a value the program bound before the call stands in the key for the
value it bound, which the program has when it makes the call, but a `let` inside the call stays
in the key, used or not, as it may fail; and `fromData` of `toData` is the value only where both
are of one type. A key of no variable is of a constant, and no unknown: Lean computes it.

**The unknown.** A variable of the call's result type, as an `Option` where the call can fail: at
the call, `None` fails as the walk would. Lean has it as any variable of its type.

**Lemmas.** A fact of a library function, stated as a statement of Scalus over its arguments, as
`(x === v - Value.lovelace(a)) ==>: x.getLovelace == v.getLovelace - a`, with a pattern of calls.
Where a statement's calls match the pattern, the fact of their unknowns is a premise. A lemma is
proved once, by induction (`lean-manual`), and a proof that uses it cites it.

**Refutations.** A counterexample is replayed on the program with its walks, as every
counterexample is. Where the walks do not return the unknowns' values on its context, it is
spurious, and the result says so; the probe's counterexamples were of that kind.

**The result.** A proof with unknowns is of its own kind, `ProofKind.BlasterOfUnknowns`, which
says that it rests on the tie; the clause it checks is checked of every context, resting on it.
It is kept, as any result of `blaster-uplc`, under the statement with unknowns: its programs are
what it rests on. The Universal Annotation Language has no form of it yet. The tie of the
program to its form with unknowns is trusted at first, and tested: on the statement's samples, the
two programs, with each unknown set to what its walk returns, end alike. A lemma of the rewrite,
proved in Lean with each walk's termination, replaces the trust.

### Its steps

1. **The rewrite**, on SIR, with the keys, and the check on samples; an option of the tactic.
   Vesting's #3 proved of every context with it, as the probe is.

   Built, but for the check on samples (2026-11-24): `CallsAsUnknowns`, a tactic over an
   `UplcBlaster`, in `scalus.verify.uplcblaster`, and `CallsAsUnknownsTest`. Vesting's #3, of the
   validator itself, is proved of every context at 1262 steps in 1514 s in the probe suite, and at
   1328 as `vesting.spend.unvested_stays_locked` in `VestingVerificationTest`; the tactic made ten
   unknowns of it, and the clause's walks are the
   validator's. What the first runs taught:
   - An unknown of a record, as the spent input, is one `Data`, with no premise of its type. By
     fields, the `Value` in it was a list that Lean builds terms of, and Lean's symbolic run at 1789
     steps did not end in an hour, at 20 GB. A statement of every value of an unknown, of its type
     or not, holds of the values its call returns.
   - The clauses of a specification are left as they are: the pipeline erases them. Erased in one
     leaf, the linker's walk took the leaf's own `let`s for definitions, and moved them out of
     scope.
   - A refutation through unknowns is often of values no walk returns, as a length below zero; its
     replay on the statement as written says so, and the result is inconclusive. A value of an
     unknown is never outside its type, as it has no premise of it: the replay of the statement
     with unknowns takes it as it is, and the statement as written decides.
   - Of the validator itself, Lean finishes #4 of no contexts, nor of one input and two outputs in
     10 minutes. With the walks as unknowns it needs the lemma on `Value`, step 2: it is proved so
     of every context (2026-11-27), with the contracts of `Value.eq`, `Value.minus` and
     `Value.lovelace` proved ([the call rule](call-rule.md#what-to-prove), item 2).
   - Vesting's #1, of the validator itself, is proved of every context at 983 steps (2026-11-25,
     `vesting.spend.beneficiary_signed` in `VestingVerificationTest`; in the probe suite, at 937
     steps in 497 s). The clause's `isSignedBy` and the validator's are one unknown, and the
     statement holds of every value of it: it needs no mapping of `isSignedBy`. At first they were
     two: the clause reads its datum with the helper `configOf(datum)`, which the key kept as a
     call, and the validator with that code written out. Lean found refutations of the two
     unknowns that differ, each spurious, up to 1100 steps, and did not finish in 30 minutes. The
     key of a call of a definition that does not loop is now the key of its code, with each
     argument that is a value standing for its parameter, and any other bound as a `let`.
2. **Lemmas**, as the contracts of [the call rule](call-rule.md), which this tactic moves into:
   their statements, the premises they give; vesting's #4.
3. **The proofs of the lemmas** and of each walk's termination, by induction.
4. **The rewrite's lemma** in Lean.

### Open questions

1. **Every loop, or the library's.** Every loop gives the most; a contract's own loop whose result
   a claim needs, as a sum, then needs a lemma of the contract's author.
2. **The default.** On for every statement over script contexts, or an option. With it, limits of
   lengths are needed only where a claim reads what a walk returns.
3. **Calls under a lambda,** as the walks of a `forall`: an unknown there is a function, which a
   program of UPLC cannot take as a value Lean quantifies over.

## Calls as Lean functions

Proposed, 2026-11-25. A written statement is Lean, and `#prep_uplc_run` is only how a program
becomes a term Blaster reasons about: a statement can have parts of Lean and parts of UPLC, as
one with `isValid(ctx)` has already. So a walk's result need not be an unknown, any value: it
can be a Lean function of the same arguments, as `txSignedBy pk tx` of CardanoLedgerApi for
`isSignedBy(tx, pk)`.

- The program left has no loop, as with unknowns: `#prep_uplc_run` finishes, of every context.
- The statement has the walk's value, not any: a claim that needs a fact of the walk, as #4 the
  lovelace of `v - lovelace(a)`, has it from the Lean function's definition, as a lemma of Lean
  about a Lean function, proved by hand by induction over a Lean list.
- What a statement rests on is no trusted rewrite but lemmas: for each walk, a
  [function mapping](function-mappings.md), that the compiled walk computes the Lean function,
  `∀ tx pk, returns isSignedBy [toData tx, toData pk] (txSignedBy pk tx)`, of one loop, proved
  once for the library, by hand, by induction over the list; and, once for the machine, that a
  part of a program that ends in a value can be replaced by that value. Both are of the machine's
  run itself, `runProgramFor`, within some number of steps, and not of Blaster's run of one
  budget, and are checked by `lean-manual`.

`returns`, `succeeds` and `fails` of a program, within some number of steps, are new definitions
of Scalus's Lean library; adding them makes every kept result stale once.

### Its steps

1. **The mapping of `isSignedBy`**: its compiled program, the Lean function it maps to, and the
   lemma, proved by hand. This says what such a proof takes: lemmas of the machine's run that
   PlutusCore has, and those to write.

   Built (2026-11-25), in Scalus's Lean library: `ScalusProofs.Mappings.IsSignedBy`, with
   `ScalusProofs.Runs` (`returns`, `succeeds`, `fails` within some number of steps, and
   `runFor_eq_stepN`). `isSignedBy_txSignedBy`: the compiled program, on a transaction's fields and
   a key, returns CardanoLedgerApi's `txSignedBy pk tx`, for any number of signatories; its axioms
   are Lean's own. What it took:
   - PlutusCore's `step` reduces on values whose parts are any, so a run of known steps is `rfl`:
     59 steps from the start to the loop, 17 for an element to the case on `equalsData`, 4 for the
     end of the list; with the equality rewritten, 2 more to `True` or 11 to the loop on the rest.
     The counts were found by running the machine on concrete values and printing its states.
   - An induction over the list with PlutusCore's `stepN_add`; nothing of the machine had to be
     written but `runFor = stepN`.
   - `Recursor.any` and `Recursor.map` of CardanoLedgerApi are local recursive functions, with no
     name to unfold: by definition each is `x == pk || …` of the rest, and `congrArg` closes it.
   - The library is the Lean source alone, so the program is a term in the module, written by
     `LeanPrograms` from the compiled program. `IsSignedByMappingTest` fails where Scalus compiles
     `isSignedBy` to another, and the lemma is then to be proved again.
2. **A walk as a Lean function** in the rewrite: a call of a library function with a mapping is
   replaced by the mapped Lean function of its arguments, and the statement cites the mapping.
3. **Vesting's #1 of every context** with it, resting on the mapping of `isSignedBy` and on no
   trusted rewrite; then the mappings of `findInputOrFail` and `getLovelace`, and #3 and #4.

## Relation to other notes

- [Protocol steps](protocol-steps.md): a model's theorem over many steps, as
  `Swap.product_never_falls`, is this induction over the model's `step`. The method here is the
  same induction over the compiled validator.
- Blaster's `#kind` proves an invariant of a state machine by k-induction. Over a model, it could
  find the strengthened invariant a step needs. Over the validator, each of its steps is a
  symbolic run.
- `ScenarioExplorer` of the testkit searches threads on the emulator to a depth: a bounded,
  concrete search. A thread it finds that breaks an invariant is a counterexample of a step.

## What exists

- Statements of one context, in the rejecting form, and the guarantees of `spend`
  (`VestingVerificationTest`).
- `vesting.schedule.does_not_decrease`, the time part of the vesting invariant.
- `lean-manual`, which checks a theorem written by hand and reads the statements it cites.
- `isValid(ctx)`, CardanoLedgerApi's validity of a V3 context, as a premise.
- The thread and the trace lemma, in Scalus's Lean library: `ScalusProofs.Thread`
  (`scalus-verification/src/main/lean/ScalusProofs/Thread.lean`), `Steps`, `Thread`, and
  `invariant` and `property` by induction over the thread. Their axioms are Lean's own.
- The vesting theorem, of every thread, from guarantees #3 and #4 as hypotheses:
  `LinearVesting.Proofs.Thread.withdrawn_at_most_vested`, from a deposit of `initialAmount C0`
  under `C0`, the amounts withdrawn up to each withdrawal are at most what has vested at its time;
  `withdrawn_at_most_vested_later`, at any later time, for an amount that is not negative, with
  the schedule's not decreasing
  (`scalus-examples/jvm/src/test/lean/LinearVesting/LinearVesting/Proofs/Thread.lean`). A
  withdrawal of everything ends the thread. #3 and #4 are proved of the validator. A
  hypothesis is its guarantee read with `==>:`, where Scalus proves the rejecting form `==>?:`:
  that the clause returns wherever the validator accepts is tested on samples, not proved. That
  each hypothesis is the statement Scalus proved is step 4.
- The statements proved with calls as unknowns, in the workspace, for a proof by hand to cite: #1,
  #3 and #4 are `LinearVesting.Generated.vesting_spend_beneficiary_signed`,
  `vesting_spend_unvested_stays_locked` and `vesting_spend_state_is_carried`, of the validator's
  own programs, of runs of any number of steps
  ([statements as Lean modules](lean-export.md#a-statement-as-a-lean-module)). Step 4 starts from
  them.

## Steps

1. **Guarantee #4 on vesting**, with its statement of contexts of the limits of #3, and the
   control: a copy of the validator without its datum check, in the tests, whose #4 is refuted.
2. **A step Lean finishes**: one of the three ways of [The cost](#the-cost), on #3 and #4.
3. **The trace lemma** in Scalus's Lean library, `ScalusProofs.Thread`. Built (2026-11-25).
4. **The lemma from a statement.** A statement is written into the workspace in the form of its
   lowering, the rejecting form among them. A lemma for each form gives `step` from the statement.
   The rejecting form, `accepts ==>?: claim`, gives `accepts ⇒ claim` where the claim returns: the
   lemma needs too that it returns wherever the validator accepts, a statement of its own.
5. **The vesting theorem**: in every thread from a deposit of `initialAmount` under `C0`, what has
   been withdrawn is at most what has vested, at every step. Written by hand, checked by `lean-manual`.
   Its proof from the guarantees as hypotheses is built (2026-11-25); with step 4 it rests on the
   statements instead.
6. **A property of history**, on a contract whose datum keeps it, and **the origin** made a
   statement, by a thread token and its policy.

## Open questions

1. **The step's claim in Scala or in Lean.** A `Spec.ensures` clause is in the contract's code,
   and its accessors are compiled: an instance of the lemma takes their runs. A Lean predicate over
   CardanoLedgerApi's types, as `isValid` is, would have the lemma and the statement speak of the
   same functions, and the link of fact 1 would be about the ledger's own types.
2. **A thread over the ledger's types.** With the Scala accessors, `ownInput c = o` says what the
   accessors read. A statement that the accessors agree with `findOwnInput` on valid contexts
   would tie it to the ledger.
3. **A `Thread` type in Scala**, from which Scalus writes the instance of the lemma and its
   theorem's statement, or a convention. Proposed 2026-12-15: neither. The contract is written
   as a state machine, and Scalus writes the thread's instance from the encoding of its state
   ([a contract as a state machine](state-machine.md)).
4. **Blaster's `#kind`**, over a model or over the guard of a step. Proposed 2026-12-15: over the
   model, with `#bmc`, through an adapter ([state machine](state-machine.md#blasters-state-machine)).
