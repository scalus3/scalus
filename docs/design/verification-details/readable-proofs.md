# Proofs that read from the code

A proof should read in the order a person reads a program. First the function's code. Then the
clause the proof is of. Then the calls the clause depends on, and the spec each call is assumed
to meet. Every reference should be a Scala expression or a function, not a name to remember. The
verifier derives from the code what it can, and checks what the test says.

Status: parts 1 and 2 are done (2026-12-09). Parts 3 and 4, the outline and `Spec.holds` are
proposed.

## The problem, on the vesting validator

The fourth guarantee of `VestingValidator.spend` (`VestingValidator.scala:64`) says that a
withdrawal of less than everything carries the state on. Before this change (commit `057946201`),
its test was `VestingVerificationTest.scala:639-678`. To follow it, the reader had to do five
things:

1. **Compare two copies of the clause.** The statement, `stateIsCarried`, was built from
   `carriesTheState`, which is clause 4 written again over a `ScriptContext`, inside a match on
   `ScriptInfo`. The two are tied by `Verifier.specifications`, which finds them the same
   statement. Nothing in the test showed that.
2. **Know the names of the contracts.** The proof assumes five contracts:
   - `statedContractHolds`, the contract of `linearVesting`;
   - `valueEqContractHolds`;
   - `lovelaceContractHolds`;
   - `valueMinusContractHolds`;
   - `findInputContractHolds`.

   Each is defined 300 to 500 lines above the test, as
   `FunctionContract.inSource(f).map(stated => verifier.statement("value.eq.stated_contract_holds", ...))`.
   Nothing said why `Value.eq` matters: the validator does not name it. It writes `===` and `-`
   on values (`VestingValidator.scala:133`).
3. **Read bookkeeping as if it were proof.** The test proved the five contracts first, in a loop
   over `(Option[Statement], Statement => VerificationResult)` pairs. It skipped a contract that
   was a theorem already, by comparing names with `verifier.theorems`. This order is needed,
   because the verifier cites a contract only when a theorem of it exists. But it is not part of
   the argument.
4. **Notice that the contract used is not the contract in the code.** `Value.minus` states
   `ensuring` and nothing else (`Value.scala:481`). The test proves
   `stated.returnsWhen((a, b) => true)`, which is more.
5. **Separate what the test means from the tactic's settings**: the budget of 2400 steps, the
   timeout, and `CallsAsUnknowns` around `UplcBlaster`.

The tactic already knows the facts the reader is looking for. `CallsAsUnknowns` knows which calls
it replaced, and where each one is in the source (`anns.pos`). The specs it assumes are `Clause`s,
positions in the source (`CallsAsUnknowns.ofUnknowns`). The verifier cites, for each of them, the
theorem that proves it (`Proof.usedLemmas`). The test did not use this knowledge. Instead it named
what the tactic already knows by position.

## The form

The test as it is now (`VestingVerificationTest.scala:648-685`):

```scala
private val stateIsCarried = verifier.statement(
  "vesting.spend.state_is_carried",
  forAllData[ScriptContext](ctx =>
      accepts(ctx) ==>?: spending(ctx)((datum, redeemer, txInfo, txOutRef) =>
          amountOf(redeemer) === lockedBy(txInfo, txOutRef) ||
              carriesTheRest(txInfo, txOutRef, datum, amountOf(redeemer))
      )
  )
)

test("spend's fourth guarantee holds of every script context, with the library's contracts") {
    val result = verify(
      VerificationRequest(
        stateIsCarried,
        new CallsAsUnknowns(UplcBlaster(Budget.LeanSteps(stateIsCarriedBudget), lean, 60.minutes))
      )
    )
    assert(result.meets(stateIsCarried), result.show)
    assert(
      result.usesSpecs(linearVesting.spec, findInput.spec, lovelace.spec, valueMinus.spec, valueEq.spec),
      result.show
    )
}
```

The statement reads as what is proved: of every script context the validator accepts, the
clause holds of the arguments `spend` gets. The proof says which specs it assumes, by their
functions. There are four parts. Each part is a small change of its own.

### 1. A clause written over `spend`'s parameters (done)

`Props.spending(ctx)(condition)` takes the clause's condition as a lambda over `spend`'s
parameters, `(datum, redeemer, txInfo, txOutRef) => condition`. It is the condition of a spend:
the arguments are the ones `Validator` passes to `spend`,

```scala
case ScriptInfo.SpendingScript(txOutRef, datum) => spend(datum, sc.redeemer, sc.txInfo, txOutRef)
```

and a context of another purpose satisfies it. So the test writes the clause as the code does,
over the same names, and an unused parameter is `_`.

`spending` is a macro (`PropMacro.spending`). It puts the arguments in place of the parameters:
`ctx.txInfo` where the condition reads `txInfo`. It does not bind them to values first, as
applying the lambda would. So the statement compiles to the program of one written out by hand
over `ctx`. For the four guarantees of the vesting validator, the UPLC is the same, byte for byte,
as that of the copies it replaced. Their kept proofs and their Lean modules stand.

The statement is tied to the clause as before: `Tactic.identity`, the hash of the compiled check
and those of the programs, finds it the same statement as the one `verifier.guarantees` declares
of the clause (`validate/ensures#4`). A clause changed in the code and not in the test fails that
check at the end of the suite.

What it gives:

- **The test says what is proved, in the words of the code.** It reads without the validator open.
- **The code stays as it is.** It needs no labels, and the order of the clauses does not matter.
- **The four statements need no copies.** `signedByTheBeneficiary`, `withdrawsSomething`,
  `keepsTheUnvestedLocked` and `carriesTheState` (test object, :1353-1405) remain only for the
  negative controls (:749, :780, :858, :882, :896) and the sample check (:838-840). They can be
  written with `spending` too.

#### The clause finder

`Props.clause(f)(condition)` finds the clause of `f` whose condition is `condition`, as a
`Clause`: a position in the source. `verifier.guaranteeOf(clause)` gives the statement
`guarantees` declared of it. The finder compiles both sides to SIR over the same parameters, and
compares their normal forms:

- the inliner's alias lets (`val datum$proxy1 = datum`) are substituted;
- bound variables are renamed by position;
- source positions, types and casts are ignored.

An inline function, such as `spend`, is inlined into the lambda, and its clauses are found by
the position they are inlined from. Where no clause of `f` has the condition's normal form, the
finder fails. Its message lists `f`'s clauses and shows the first subterm where the nearest one
differs. The normal form is not semantic: `a > 0` and `0 < a` differ.

The vesting test does not use it. A first form wrote
`clause(VestingValidator.spend)(condition)` with a binder over contexts; it read as a lookup, and
hid what is quantified. `forAllData` with `spending` says it. The finder stays for a test that
names a clause, and for a precise report where the identity check finds no statement of a clause.

### 2. The assumed specs by their functions (done)

`f.spec` is the spec `f` states in its code: its `Spec.expects`, `Spec.ensures`, `ensuring` and
`Spec.returnsWhen` (`FunctionDef.spec`, read by `FunctionContract.inSource`). It throws where the
function states none.

`result.usesSpecs(f.spec, ...)` holds where the proof is `Proven` and the clauses it assumes are
exactly those of the specs listed:

- **It checks, and directs nothing.** `CallsAsUnknowns` takes every call of a function that states
  a spec as an unknown, and assumes the spec of it; the list neither adds a spec nor takes one
  away. It says in the test what the proof rests on, and fails where that changes.
- **`result.assumesSpecs(...)` is the same check.** The tactic assumes the specs, and the proof
  uses them: a test reads with either name.
- **The clauses it assumes** are those stated by the lemmas the proof cites, and those it assumes
  that no theorem proves (`Verifier.clausesAssumed`). They are compared as `Clause`s, positions,
  not as names.
- **A precondition is none of them.** The call rule never assumes a `Spec.expects`: it is the
  caller's obligation ([call rule](call-rule.md#the-rule)). So of a listed spec, its
  `Spec.ensures`, `ensuring` and `Spec.returnsWhen` count.
- **The list is exact.** A spec the proof assumes and the list leaves out fails the test. So does
  one listed that the proof does not assume: the list is stale. So the list stays honest, the way a
  list of imports does.
- **Each spec is proved.** `result.meets(statement)` holds only of `Proven`. A proof that rests on
  a spec no theorem proves is `ProvenAssuming`, and fails the test before `usesSpecs` is asked.

A function is a `FunctionDef`, a value of the test, and not a symbol. An inline function, such as
`findInputOrFail`, is wrapped in a lambda of its call:
`FunctionDef.named("find_input_or_fail", (tx, ref) => tx.findInputOrFail(ref))`.

**Specs are proved on demand.** The verifier cites a spec only when a theorem of it exists. Each
spec's statement declares how it is proved, where it is declared:

```scala
private val valueMinusContractHolds = FunctionContract
    .inSource(valueMinus)
    .map(stated => verifier.statement("value.minus.stated_contract_holds", stated.returnsWhen(...)))
    .map(statement => provedBy(statement)(proveValueMinus))
```

Before a proof with calls as unknowns that assumes specs, `LeanProofs` proves each declared spec
that is not yet a theorem. Where the spec's own test ran first, nothing is proved again. Where the
test of the guarantee runs alone, it proves the specs first. Kept results make each such proof a
lookup. The loop over pairs of the old test is gone.

Not done: where `usesSpecs` fails, `result.show` lists the lemmas the proof cites by their
statements' names. It should say, as `Clause.where` does, "the proof assumes the ensuring at
Value.scala:360, which the test does not list".

### 3. The library's theorems are imported (proposed)

The specs of the library are proved once, in the library's suites (`LedgerProofsTest`,
`ListProofsTest`), and their
results are kept. This is M2, item 4, and open question 9 of the
[plan](../verification-plan.md). A project's verifier imports them as theorems. So a spec of the
library is a theorem before the example's test runs, and the example declares no statement of it.

The call rule is sound only of the program the caller runs
([call rule](call-rule.md#the-rule)). A theorem of `Value.minus` is about `minus` compiled with
some options. The examples compile with `UplcBlaster.options`, and the library may compile with
others. So a theorem is imported with the code it is about, its hash, as kept results are kept
today. Where the caller's code of `minus` is different, the theorem is not imported, and the
assumption is not proved.

### 4. A spec is what the code states (proposed)

The test proves a function's spec as the code states it, and nothing more. A test that needs more
states it in the code. If every caller needs to know that `Value.minus` returns, `Value.scala`
says so with `Spec.returnsWhen(true)`. Then the spec a reader sees in the library is the one the
proofs use, and the test's statement of it is `f.spec` itself.

The tactic's settings are kept apart from the meaning, as in `.byCallsAsUnknowns(steps = 2400)`. A
budget that needs explaining is explained beside its own definition, as `stateIsCarriedBudget` is
(:641-646).

## The outline of a proof (proposed)

`spending` and `usesSpecs` make the test readable. The outline makes the proof readable. The
verifier prints, for each proof with calls as unknowns:

- the clause;
- the source lines on the path to it;
- at each call, its unknown, the premise the tactic assumed, and where that premise is proved.

The outline is kept beside the test, as the kept results are, so a change to it shows in review.
Lines from the code as it is now, with the premises abridged:

```text
VestingValidator.spend  ensures                                       VestingValidator.scala:64
  amountOf(redeemer) === lockedBy(txInfo, txOutRef) ||
      carriesTheRest(txInfo, txOutRef, datum, amountOf(redeemer))
  of every script context the validator accepts · Lean, calls as unknowns, 2400 steps

  :75   val ownInputInfo = txInfo.findInputOrFail(txOutRef)
          u1   u1.outRef == txOutRef                                 Contexts.scala:1008 · FindInput.lean
  :93   val availableAmount = linearVesting(vestingConfig, txEarliestTime) - released
          u2   0 <= u2 <= initialAmount, where initialAmount >= 0    VestingValidator.scala:154 · Blaster
  :127  val contractOutput = txInfo.findContinuingOutputOrFail(ownInputInfo, ...)
          u4   (no contract)
  :133  require(contractOutput.value === ownInput.value - Value.lovelace(requestedAmount), ...)
          Value.lovelace(requestedAmount)   u5   u5.getLovelace == requestedAmount
                                                                     Value.scala:99 · Blaster
          ownInput.value - u5               u6   u6.getLovelace == ownInput.value.getLovelace - u5.getLovelace
                                                                     Value.scala:481 · ValueMinus.lean
          contractOutput.value === u6       u7   u7 ⇒ contractOutput.value.getLovelace == u6.getLovelace
                                                                     Value.scala:360 · Blaster
  the clause: lockedBy (:168) is u1; carriesTheRest (:180, :181) is u1 and u4: the same calls

  rests on: BlasterOfUnknowns (tested) · 5 contracts, each proved
```

The last but one line is the heart of the proof. The clause and the validator make the same calls,
so they share the unknowns. The tactic knows this (equal calls share an unknown, rule 4 of the
[call rule](call-rule.md#the-rule)), and the outline shows it.

What the outline needs already exists:

- the unknowns and their positions (`CallsAsUnknowns`);
- the premises as `Clause`s;
- the lemmas each premise is proved by.

What is new is the rendering: source lines, not the SIR. It quotes the user's code and does not
print the compiled term.

## Later: facts stated in the code

Stainless and Dafny let a proof state intermediate facts in the code, as `assert`s. Where a step of
the reasoning is not obvious, the fact it gives is written where it holds:

```scala
require(contractOutput.value === ownInput.value - Value.lovelace(requestedAmount), ...)
Spec.holds(contractOutput.value.getLovelace === contractAmount - requestedAmount)
```

`Spec.holds(p)` is a statement about the body cut along the path to it, as a clause of
`guarantees` is. It is proved where it stands, and assumed after it. That is sound by the cut
rule. It does two things:

- **The argument is in the validator.** The reader does not reconstruct it from five specs.
- **The goals get smaller.** With the fact above, the fourth guarantee needs only that fact and
  the shared calls. It no longer needs a run of the validator to its last check. That run took a
  budget that climbed from 100 to 2400 steps (test :641-646).

This is a new feature of the verifier, where parts 1 to 4 are API and a report. It waits until a
proof needs it.

## Steps

Each step is one small change, stacked on the one before:

1. Done (`040de8036`): `spending`, and the four guarantees of the vesting validator written with
   it; the clause finder, `clause(f)(condition)` and `verifier.guaranteeOf`.
2. Done (`040de8036`): `f.spec`, `usesSpecs`, and specs proved on demand (`provedBy`), in place
   of the lemma loop of the fourth guarantee's test.
3. The controls and the sample check written with `spending`, and the copies of the clauses
   removed from the test object. A failure of `usesSpecs` that names the clauses.
4. The library's theorems imported, with the code they are about (with M2, item 4).
5. The outline, kept beside the test.
6. `Spec.holds`, when a proof needs it.

## Open questions

- **The statement's name.** It keys the kept result and names the generated Lean module
  (`Generated/vesting_spend_state_is_carried.lean`), and nothing else refers to it. A macro could
  take it from the `val` the statement is assigned to, but a renamed `val` would then rename the
  kept result and the module.
- **Other purposes.** `spending` is the condition of a spend. A minting, rewarding or voting
  handler needs its own, with the arguments `Validator` passes to it.
- **The clause finder.** No test of an example uses it yet. It stays if a test that names a
  clause, or the report of the identity check, needs it.
