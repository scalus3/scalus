# Proofs that read from the code

A proof should read in the order a person reads a program. First the function's code. Then the
clause the proof is of. Then the calls the clause depends on, and the contract each call is
assumed to meet. Every reference should be a Scala symbol, not a name to remember. The verifier
derives from the code what it can, and checks what the test says.

Status: proposed, 2026-12-09.

## The problem, on the vesting validator

The fourth guarantee of `VestingValidator.spend` (`VestingValidator.scala:64`) says that a
withdrawal of less than everything carries the state on. Its test is
`VestingVerificationTest.scala:639-678`. To follow it, the reader has to do five things:

1. **Compare two copies of the clause.** The statement, `stateIsCarried` (:634), is built from
   `carriesTheState` (:1343), which is clause 4 written again, inside a match on `ScriptInfo`.
   The two are tied by `Verifier.specifications`, which finds them the same statement. Nothing in
   the test shows that.
2. **Know the names of the contracts.** The proof assumes five contracts:
   - `statedContractHolds` (:132), the contract of `linearVesting`;
   - `valueEqContractHolds` (:249);
   - `lovelaceContractHolds` (:242);
   - `valueMinusContractHolds` (:259);
   - `findInputContractHolds` (:324).

   Each is defined 300 to 500 lines above the test, as
   `FunctionContract.inSource(f).map(stated => verifier.statement("value.eq.stated_contract_holds", ...))`.
   Nothing says why `Value.eq` matters: the validator does not name it. It writes `===` and `-`
   on values (`VestingValidator.scala:133`).
3. **Read bookkeeping as if it were proof.** The test proves the five contracts first, in a loop
   over `(Option[Statement], Statement => VerificationResult)` pairs. It skips a contract that is
   a theorem already, by comparing names with `verifier.theorems`. This order is needed, because
   the verifier cites a contract only when a theorem of it exists. But it is not part of the
   argument.
4. **Notice that the contract used is not the contract in the code.** `Value.minus` states
   `ensuring` and nothing else (`Value.scala:481`). The test proves
   `stated.returnsWhen((a, b) => true)`, which is more.
5. **Separate what the test means from the tactic's settings**: the budget of 2400 steps, the
   timeout, and `CallsAsUnknowns` around `UplcBlaster`.

The tactic already knows the facts the reader is looking for. `CallsAsUnknowns` knows which calls
it replaced, and where each one is in the source (`anns.pos`). The contracts it assumes are
`Clause`s, positions in the source (`CallsAsUnknowns.ofUnknowns`). The verifier cites, for each
of them, the theorem that proves it (`Proof.usedLemmas`). The test does not use this knowledge.
Instead it names what the tactic already knows by position.

## The form

```scala
test("spend: the state is carried, of every context") {
    prove(
      clause(VestingValidator.spend)((datum, redeemer, txInfo, txOutRef) =>
          amountOf(redeemer) === lockedBy(txInfo, txOutRef) ||
              carriesTheRest(txInfo, txOutRef, datum, amountOf(redeemer))
      ),
      anyContext
    ).byCallsAsUnknowns(steps = 2400)
        .assuming(
          TxInfo.findInputOrFail,          // the own input spends txOutRef
          VestingValidator.linearVesting,  // the vested amount is within the initial one
          Value.lovelace,                  // lovelace(n).getLovelace == n
          Value.minus,                     // the lovelace of a difference
          Value.eq                         // equal values have equal lovelace
        )
}
```

It has four parts. Each part can be a small change of its own.

### 1. A clause by its expression

The test writes the clause's condition as Scala, over the handler's parameters:
`clause(f)((p1, ..., pn) => condition)`. The parameters' types come from `f`'s signature, so the
test writes only their names. The verifier finds the clause of `f` whose condition has the same
normal form. The statement is the one `verifier.guarantees` declares of that clause today
(`validate/ensures#4`). Where no clause of `f` has that normal form, the test fails. The failure
lists `f`'s clauses and shows the first subterm where the nearest one differs.

Where the spec is a function, the test names the function:

- **A clause that calls a named predicate** is written in the test as that call. A clause
  `Spec.ensures(carriesTheRest(txInfo, txOutRef, datum, amount))` is
  `clause(f)((datum, redeemer, txInfo, txOutRef) => carriesTheRest(txInfo, txOutRef, datum, amount))`.
  A long condition is better given a name in the code, and the test is then one call.
- **A contract** is named by its function (part 2): the clauses the function states in its code,
  `ensuring`, `Spec.ensures`, `Spec.returnsWhen` and `Spec.expects`.

How the normal form is made:

- **Both sides are SIR, over the same parameters.** The macro compiles `f` over the lambda's
  parameters, as `FunctionDef.named` compiles an inline function today
  (`(tx, ref) => tx.findInputOrFail(ref)`, test :317). So `spend` is inlined into a function of
  `(datum, redeemer, txInfo, txOutRef)`. The macro finds the clauses in that code, as the verifier
  finds them (`clausesIn`). It compiles the test's condition over the same parameters.
- **The normal form:**
  - the inliner's proxies (`val datum$proxy1 = datum`) are substituted;
  - bound variables are renamed by position;
  - source positions and annotations are erased.
- **The normal form is not semantic.** `a > 0` and `0 < a` differ. So do `lockedBy(...)` and its
  body. A statement written in other words still checks a clause the way it does today: the
  tactic finds the two the same statement (`Tactic.identity`, the hash of the compiled check and
  those of the programs). That is how `carriesTheState` is tied to clause 4 today. The difference
  is where a mismatch shows:
  - today it only leaves the clause unchecked (`Verifier.specifications`), and the suite fails
    elsewhere;
  - with the expression, the test fails at its own line, with the diff.
- **The match finds a clause, which is a position.** The statement of `validate` is the one at
  that position. `spend` is inline in `validate`, and the verifier already finds `spend`'s
  clauses in `validate`'s code by their positions.

What it gives:

- **The test says what is proved, in the words of the code.** It reads without the validator open.
  The copy in the test is checked against the code, so a change of the clause in the code fails
  the test. That is wanted: a changed specification touches its proof.
- **The code stays as it is.** It needs no labels, and the order of the clauses does not matter.
- **The copies in the test go away.** These are `accepts`, `signedByTheBeneficiary`,
  `withdrawsSomething`, `keepsTheUnvestedLocked` and `carriesTheState` (test object,
  :1343-1395). Each is written over a `ScriptContext`, inside a match on `ScriptInfo`. The
  expression is written over `spend`'s parameters, as in the code. The copies have two other
  uses, and the clause serves both:
  - **The negative controls.** These state the clause of `VestingWithoutDatumCheck`, a copy of
    the validator that states no clauses (:739, :770, :848, :872, :886). They become
    `clause(VestingValidator.spend)(...).of(VestingWithoutDatumCheck.validate)`: the same
    condition, of another program.
  - **The sample check (:828).** It runs the conditions on one context. It becomes a run of the
    clause's statement on that context, as `holdsAsImplicationOn` runs a contract's statement
    today.
- **The statement's name is only a key.** It keys the kept result and names the Lean module.
  Nothing refers to it. The macro can take it from the `val` the clause is assigned to.

### 2. The assumed contracts by their functions

`assuming(f*)` takes functions, not statements. Each function stands for the contract it states in
its code. The macro turns each symbol into the position of that contract's clause, a `Clause`. The
tactic's premises are `Clause`s too, so the check compares positions, not names. It checks two
things:

1. **The list is exactly what the tactic assumed.** An assumption missing from the list fails the
   test, named as `Clause.where` names it: "the tactic assumes the ensuring at Value.scala:360,
   which the test does not list". A function in the list that the tactic did not assume also fails
   the test: the list is stale. So the list stays honest, the way a list of imports does. The
   comments beside the list are for the reader, and the build does not check them.
2. **Each contract is a theorem.** Otherwise the test fails and names the contract and its line.
   The proof is a theorem when every contract it assumes is one (`ProvenAssuming` otherwise).

An inline function, such as `findInputOrFail`, is no value. The macro takes the call as written,
`TxInfo.findInputOrFail`. Its typed tree keeps the symbol of the inlined call (`Inlined.call`).
To check in the prototype: whether the tree the macro receives still has it.

### 3. The library's theorems are imported

The contracts of the library are proved once, in the library's suite (`LedgerProofsTest`), and
their results are kept. This is M2, item 4, and open question 9 of the
[plan](../verification-plan.md). A project's verifier imports them as theorems. So the loop of
part 3 of the problem goes away: a contract of the library is a theorem before the example's test
runs.

The call rule is sound only of the program the caller runs
([call rule](call-rule.md#the-rule)). A theorem of `Value.minus` is about `minus` compiled with
some options. The examples compile with `UplcBlaster.options`, and the library may compile with
others. So a theorem is imported with the code it is about, its hash, as kept results are kept
today. Where the caller's code of `minus` is different, the theorem is not imported, and the
assumption is not proved.

### 4. A contract is what the code states

The test proves a function's contract as the code states it, and nothing more. A test that needs
more states it in the code. If every caller needs to know that `Value.minus` returns, `Value.scala`
says so with `Spec.returnsWhen(true)`. Then the contract a reader sees in the library is the one
the proofs use.

The tactic's settings are kept apart from the meaning: `.byCallsAsUnknowns(steps = 2400)`. A
budget that needs explaining is explained beside its own definition, as `stateIsCarriedBudget` is
today (:625-632).

## The outline of a proof

`clause` and `assuming` make the test readable. The outline makes the proof readable. The verifier
prints, for each proof with calls as unknowns:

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

- **The argument is in the validator.** The reader does not reconstruct it from five contracts.
- **The goals get smaller.** With the fact above, the fourth guarantee needs only that fact and
  the shared calls. It no longer needs a run of the validator to its last check. That run took a
  budget that climbed from 100 to 2400 steps (test :625-632).

This is a new feature of the verifier, where parts 1 to 4 are API and a report. It waits until a
proof needs it.

## Steps

Each step is one small change, stacked on the one before:

1. `clause(f)(condition)`, with the normal form and the diff on a mismatch. Then remove the
   copies of the clauses from `VestingVerificationTest`.
2. `assuming(f*)`, with its two checks, in place of the lemma lists of the vesting tests.
3. The library's theorems imported, with the code they are about (with M2, item 4).
4. The outline, kept beside the test.
5. `Spec.holds`, when a proof needs it.

## Open questions

- **Inline functions.** `spend` and `findInputOrFail` are inline, so neither is a value. Can a
  macro recover the symbol of an inline function from a reference to it (`Inlined.call`)? If
  not, `clause` and `assuming` take a wrapper of the call, as `FunctionDef.named` does today
  (:317).
- **The inliner's proxies.** Does the plugin's SIR of `spend`, inlined over the lambda's
  parameters, bind the parameters to proxies or substitute them? The normal form has to undo
  whichever the plugin does, on both sides.
- **The statement's name.** It has to stay a stable key of kept results. The name of the `val`
  is stable while the test keeps it.
