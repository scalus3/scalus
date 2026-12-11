# The call rule

Hoare logic's rule for a call, on statements about compiled programs: a call of a function whose
contract is proved is replaced by a fresh value, of which the contract's postcondition is assumed
where its precondition holds. It is the contract VCG for modular proofs of phase
2 ([overview §3.7, §9](../verification-overview.md#37-function-contracts-pre--and-postconditions)),
which the overview says `blaster-uplc` cannot do, as it cannot abstract a callee inside compiled
code. [Calls as unknowns](multi-transaction.md#calls-as-unknowns-in-the-tactic) now does: it is the
rule with the trivial contract, and moves into it.

Status: proposed, 2026-11-25. Step 1 is built, 2026-11-26: the contracts a function states in its
code are premises of the unknowns of its calls ([What exists](#what-exists)).

## The rule

At a call `f(a)` in a statement's program, where `f` has a contract (`expects`, `ensures`, and
`returnsWhen`, `failsWhen`; [statement semantics §6](prop-semantics.md#6-contracts)):

1. **`expects_f(a)` at the call is a statement of its own**: the caller's obligation, as
   `Verifier.obligations` declares today. The proof does not rest on it: the premises of 3 hold
   under `expects_f(a)`, and where it is false they say nothing of `u`. Its refutation is a caller
   that calls `f` outside its precondition, where the contract gave the proof nothing. Two other
   forms are unsound: `expects_f(a)` assumed as a premise makes the statement hold vacuously where
   it is false, and the premises of 3 assumed without it may be false of what the call returns
   there.
2. **The call is an unknown `u`**, of `Option` of `f`'s result type: `None` is the call failing.
3. **Premises of `u`**, from the contract, under `expects_f(a)`: `u = Some(r) ⇒ ensures_f(a)(r)`;
   `returnsWhen_f(a) ⇒ u ≠ None`; `failsWhen_f(a) ⇒ u = None`. By the contract's theorem they
   hold of what the call returns, for every `a`: the rule needs no check of `expects_f(a)` to be
   sound.
4. **Equal calls share `u`**: two calls of `f` with one key, as the calls as unknowns key them.
5. **The proof cites the contract's theorem** as a lemma (`Proof.usedLemmas`): it rests on it,
   and not on the call's obligation (1).

A call of a function with no contract is the rule with the trivial one, `expects = true` and
`ensures = true`: the unknown of `CallsAsUnknowns` today.

Where the rule is sound:

- **The contract is of the program the caller runs**: the compiled code of `f` as it is in the
  caller, not its source. Scalus inlines library functions; the lemma of a loop is of its term,
  for any stack and environment, as `loop_returns` of `isSignedBy` is.
- **Termination, where the statement needs it.** The rejecting form says that the program fails.
  A call that ran forever would not fail, so the rule needs that `f` ends, fails or returns: a
  total contract, or the lemma that its loop ends. `¬ succeeds` (the script never accepts) needs
  only the partial contract.
- **A statement of the cost** changes under the rule: the cost of `f`'s run is no part of `u`.

## What exists

- The rule in `CallsAsUnknowns`
  (`scalus-verification/src/main/scala/scalus/verify/uplcblaster/CallsAsUnknowns.scala`). A
  function's contract is read from its code as linked into the program (`Specifications.stated`):
  the `ensuring` and `Spec.ensures` its body ends or starts with, and `Spec.expects` as the guard.
  A function whose code is a call of another on all its arguments has the other's contract, as
  `valueEq` has `eq`'s; a postcondition that is no function literal is no contract. A call of a
  function with a contract is an unknown whether it loops or not. Its premise is
  `match u { None => true; Some(r) => let p = a in ensures(p, r) }`, with the values of the
  program that the arguments read bound inside the `Some` case: they are part of the call's key,
  and computed where it returned. Where the contract has a precondition, the premise is an
  implication of two such tests, `expects(p) ==> ensures(p, r)`, whose first is false where the
  call fails: so where the precondition fails, as `xs.head` on the empty list, the guarantee is
  not assumed, and the premise does not fail with it. The result has a name of its own, which no
  parameter has. The premise is rewritten as a program is, so a call in its arguments or its
  condition is an unknown of the key it has in the program or in a clause, with a premise of its
  own, up to four deep. A key takes a `let` whose value the body reads as an argument of a call
  as that value in its place, where the call's key keeps its arguments' (a walk's): the inline
  `v - w` is `let other = w in minus(v, other)`, and its key is that of `minus(v, w)`. A key is of
  the code without its clauses, as the script runs it: an inline function inlined with its
  `ensuring` and `returnsWhen`, as `findInputOrFail` in the validator, has the key that a
  definition calling it has, whose code is read without them (`lockedBy` in vesting's clause), so
  the walks of what the two return are one (2026-11-30). `withoutAssumptions` assumes none, for a
  statement that needs none, and a clause's condition is then no unknown.
- Proved statements as premises (2026-12-03): `VerificationRequest(statement, tactic)
  .assuming(premises*)`. A fact no contract states, as a ledger's rule of a valid context, is a
  statement of its own. Given as a premise, it is said of the statement's variables (as many,
  whose values are of the same types, in their order; one with limits, or the statement itself,
  is refused), and put before what the statement says, in the goal the verifier gives any tactic.
  With calls as unknowns, a walk of the premise is then the statement's unknown of its key: a rule
  that a valid spending context has its own input among its inputs
  (`ledger.spending.own_input_is_found`, `LedgerProofsTest`) makes the unknown of the validator's
  lookup of it a value. The proof rests on the premise (`Assumption.Stated`, beside a
  contract's `Clause`), and `Verifier.prove` cites a theorem of the same statement, of the same
  name and proposition, in its place.
- A contract stated in the code is partial: it says nothing where the call fails, and an unknown
  of the call may be `None`. A statement that reads what the call returns is stated where it
  returns, as the rejecting form `==>?:` does, or with `succeeds(...) ==>:`.
- What a proof rests on: `Proof.premises`, the clauses of the contracts it assumed. `Verifier.prove`
  cites a premise as a lemma where a theorem of the verifier, of every value, states its clause
  (`verifier.statement(name, FunctionContract.inSource(f))`, or `guarantees(f)`), and leaves the
  others as premises. A proof with premises left is `VerificationResult.ProvenAssuming`, of the
  weaker statement that the statement holds where the contracts do, as `ProvenWithin` is of one
  within a bound. It is not proved (`meets` is false), and no theorem: no later proof cites it, no
  tactic is given it, and it is not written into the Lean workspace. Its result names the
  contracts ("a proof, assuming the contracts of ensuring at Value.scala:481, ..., which are not
  proved"), and its clause is not checked in `Verifier.specifications`, which says so. Once a
  theorem proves each contract, the proof cites them and is `Proven`. A clause's place is where
  its code states it: a condition that is an inline function's code, as `a === b`, is placed where
  it was inlined to.
- Where a call returns: `Spec.returnsWhen(c)` at the head of a function's code, its contract's
  `c ==>: succeeds(f, parameters)`, is the premise `pre && c ==> unknown is some value` of the
  unknown of its call, with its condition computed where the call is made, as it is of the
  arguments alone (2026-11-28). So a statement that needs a call to return, as one past a lookup,
  has what it needs where the contract's condition holds (step 3).
- The library's contracts, as `ensuring` in `scalus-core`
  (`scalus-core/shared/src/main/scala/scalus/cardano/onchain/plutus/v1/Value.scala`):
  `eq(a, b)` gives `!equal || a.getLovelace === b.getLovelace`, `minus(a, b)` gives
  `r.getLovelace === a.getLovelace - b.getLovelace`, of values whose keys ascend as the type's do,
  and `lovelace(v)` gives `r.getLovelace === v`. Off-chain they are checked, as every `ensuring`
  is; they are no part of a script. The vesting suite proves the three, each with a negative
  control, and the fourth guarantee cites them
  (`scalus-examples/jvm/src/test/scala/scalus/examples/vesting/VestingVerificationTest.scala`,
  "The library's `Value`"): `eq`'s and `lovelace`'s by `blaster-uplc`, and `minus`'s by hand. A
  contract is stated of a function of the verifier, and a function of the verifier is linked into
  each statement that calls it as its own program: so the programs of the suite's other statements
  that call them changed with them, and were proved again.
- A proof by hand of a walk: `Value.minus`'s contract, of runs of any number of steps
  (`LeanManual.ofAnyRun`), on Lean's own axioms
  (`scalus-examples/jvm/src/test/lean/LinearVesting/LinearVesting/Proofs/ValueMinus.lean`). With a
  big-step semantics of the CEK machine, proved sound for its runs: what a derivation says a part
  computes, the machine computes, over any stack
  (`scalus-verification/src/main/lean/ScalusProofs/BigStep.lean`). With it, each of `minus`'s five
  loops is a lemma by induction over its list, and `minus` computes a model of what it returns; at
  the model's head is the difference of the heads' lovelace.
- A proof by hand of a total contract: `findInputOrFail`'s, of runs of any number of steps
  (`scalus-examples/jvm/src/test/lean/LinearVesting/LinearVesting/Proofs/FindInput.lean`). Where no
  input spends the reference, the lookup fails, a run the big-step semantics of failures follows
  (`Fails` in `BigStep.lean`, proved sound: such a part errs over any stack, so the program does not
  succeed). Where `exists` returns true, an input spends the reference, as a run has one result
  (`returns_of_big_eq`), and the lookup returns.
- Contracts: `Props.contract`, `Props.totalContract`
  (`scalus-verification/src/main/scala/scalus/verify/Prop.scala:514`, `:569`), and those a
  function states in its body with `Spec`, read by `FunctionContract.inSource` (`Prop.scala:197`).
- The caller's side: `Verifier.obligations`
  (`scalus-verification/src/main/scala/scalus/verify/Verifier.scala:412-431`, `Obligations.scala`).
- The unknown, its key and the trivial contract: `CallsAsUnknowns`
  (`scalus-verification/src/main/scala/scalus/verify/uplcblaster/CallsAsUnknowns.scala`; what is an
  unknown, `go` `:597`, `call` `:626`, `walk` `:647`; the key, `keyOf` `:808`).
- A postcondition given by hand as a premise: the probe's lemma on `Value`,
  `lovelaceOfTheRestFollows`
  (`scalus-examples/jvm/src/test/scala/scalus/examples/vesting/VestingWalksProbeTest.scala:282-283`),
  with which #4 of a copy of the vesting validator is proved (`:104-122`), and without which it is
  refuted (`:127-148`).
- A mapping proved by hand, the strongest `ensures`: the compiled `isSignedBy` returns
  CardanoLedgerApi's `txSignedBy pk tx`
  (`scalus-verification/src/main/lean/ScalusProofs/Mappings/IsSignedBy.lean:189`), with runs
  without a budget (`scalus-verification/src/main/lean/ScalusProofs/Runs.lean:41-50`).

## What to prove

Of vesting first: each library function its validator calls on the way to its four clauses
(`scalus-examples/jvm/src/main/scala/scalus/examples/vesting/VestingValidator.scala:75-133`). The
library functions are in `scalus-core/shared/src/main/scala/scalus/cardano/onchain/plutus/`.

| # | Statement | Of | Needed by | Status |
|---|---|---|---|---|
| 1 | the tie: in a run, a part that ends in a value can be replaced by the value | Lean's CEK machine, once | every proof with unknowns, so that it rests on no trusted rewrite (`ProofKind.BlasterOfUnknowns`, `Verifier.scala:127`) | not started; until then the axiom `tie` of each statement's module, from which Lean proves its `proved` with its check and the theorems it cites ([statements as Lean modules](lean-export.md#a-statement-as-a-lean-module)) |
| 2 | `getLovelace(v - lovelace(a)) = getLovelace(v) - a`, and with `===`: `x === v - lovelace(a) ⇒ x.getLovelace = v.getLovelace - a` | `Value.getLovelace` (`v1/Value.scala:720`, by `quantityOf` `:796`), `Value.minus` (`:480`), `Value.lovelace` (`:98`), `Value.eq` (`:359`) | vesting #4: the validator checks the value (`VestingValidator.scala:133`), the clause reads its lovelace (`:183`) | stated as a chain of three contracts, the `ensuring` of `eq`, `minus` and `lovelace`: `eq(x, y) ⇒ gl(x) = gl(y)`, `gl(minus(v, w)) = gl(v) - gl(w)`, `gl(lovelace(a)) = a`. Proved, in the vesting suite (2026-11-27): `eq`'s and `lovelace`'s by `blaster-uplc`, of values of any size (`value.eq.stated_contract_holds`, `value.lovelace.stated_contract_holds`), and `minus`'s by hand, by induction over the maps (`value.minus.stated_contract_holds`, `LinearVesting/Proofs/ValueMinus.lean`) |
| 3 | it returns `txSignedBy pk tx`, of any number of signatories | `TxInfo.isSignedBy` (`v3/Contexts.scala:1086`) | a statement that reads the signature as the ledger does | proved: `IsSignedBy.lean:189` |
| 4 | it returns the input whose `outRef` is the given one, or fails where there is none; it ends | `TxInfo.findInputOrFail` (`v3/Contexts.scala:994`, its loop `:1003-1007`) | #3, #4: `lockedBy` (`VestingValidator.scala:167-168`) | stated in its code: `Spec.returnsWhen(self.inputs.exists(_.outRef === outRef))` and `.ensuring(input => input.outRef.id.hash === outRef.id.hash && input.outRef.idx === outRef.idx)`, the contract of its loop where it is inlined. The guarantee compares the reference by its fields: `===` of two references is `equalsData`, which Blaster does not translate of values whose shape it does not know (PlutusCore's `eqData` is mutually recursive), and a statement that assumes the guarantee, as #4 does, needs it translated. Proved by hand (2026-11-30), of transactions of any number of inputs (`tx_info.find_input_or_fail.stated_contract_holds`, `LinearVesting/Proofs/FindInput.lean`); #4 cites it. Where it returns is the ledger's: on every valid spending context it returns the own input (`ledger.spending.own_input_is_found`, proved by hand in Scalus's library, 2026-12-02) |
| 5 | it returns the one element of which the predicate holds, or fails; it ends | `List.findUniqueOrFail`, `List.findUniqueOrElse` (`prelude/List.scala:1119`, `:1139`) | the validator's check of one vesting input (`VestingValidator.scala:82`), #4's continuing output (`v3/Contexts.scala:1057`) | proved by hand (2026-12-11), of every list of `Data` and every closure, of the contract stated around a call (`list.find_unique_or_fail.stated_contract_holds`, `ListProofsTest`, `ScalusProofs/Proofs/FindUnique.lean`); not yet stated in `List.scala`, where the proofs that assume it, as #7, are to cite it. The plan ([plan](../verification-plan.md), M2 item 3), generic in the predicate: to be stated in `findUniqueOrFail`'s code, of the predicate, `Spec.returnsWhen(self.count(predicate) == 1)` and `.ensuring(found => predicate(found) && self.count(predicate) == 1)`, with this proof as its theorem. Its code is a call of `findUniqueOrElse`, which loops, and has no loop of its own: its clauses are the contract of that call's walk, which the tactic assumes and the verifier takes for no guarantee of the caller (2026-12-09, `Specifications.isWalk`) |
| 6 | each ends | `TxInfo.findInputsByCredential`, `findOutputsByCredential` (`v3/Contexts.scala:1030`, `:1040`), the folds over values (`VestingValidator.scala:110-111`) | the rejecting form of #4, which runs the validator past them | not started |
| 7 | vesting #4 of the validator itself, of every context, with the contract of 2 | `vesting.spend.state_is_carried` (`scalus-examples/jvm/src/test/scala/scalus/examples/vesting/VestingVerificationTest.scala:579`), clause `VestingValidator.scala:64-66`, `carriesTheRest` `:174-184` | the step of the vesting thread ([several transactions](multi-transaction.md#vesting)) | proved with `CallsAsUnknowns`, at 2400 steps in two minutes (2026-11-26), citing the proofs of the three contracts of 2 (2026-11-27) and of `linearVesting`'s, which the validator also calls: a theorem, of kind `BlasterOfUnknowns` |
| 8 | #1 and #3 again under the rule, which they need no contract for: proved `withoutAssumptions`, assuming none | `VestingVerificationTest.scala:501`, `:543` | that the move of `CallsAsUnknowns` keeps them | proved with `CallsAsUnknowns` |

Of 2, two of the three contracts need no induction. `getLovelace` reads a value's first entry
only: the ada policy and token name are the empty bytes, the least keys, and the compiled search
of a sorted map ends at the first key that is not less than the one it looks for. And `eq` is
`equalsData`. So Lean runs `eq` and `lovelace` to their ends on values of any size, and
`blaster-uplc` proves their contracts, at 687 and 425 steps. `minus` is a walk over both values to
their ends: its program has five loops (the merges of the policies and of the tokens, `List.map`,
and two conversions between lists of pairs and `Data`), and UPLC computes the whole result before
`getLovelace` reads its first entry. Its contract is a lemma of a walk over maps of any size,
proved by hand, by induction (2026-11-27). With the walks as unknowns and no contracts of them,
nothing ties `minus`'s result to its arguments; with the rule for recursion (M4), the contracts of
its loops would each be proved by one pass through its body, as the merge's,
`gl(go(l, r)) = gl(l) - gl(r)` of lists whose keys ascend: where it drops an entry that comes to
nothing, it goes on to keys greater than the empty bytes. 4 to 6 are of loops over a list, each
to be proved by hand as `minus`'s loops are, with `ScalusProofs.BigStep`.

## The move of `CallsAsUnknowns`

- **Contracts in the tactic.** Where the function of a walk has a contract that is a theorem of
  the verifier, its unknown gets the premises of the rule, and the proof cites the theorem; where
  it has none, no premise, as today.
- **Obligations beside the proof.** A walk's `expects` is the caller's obligation at that call, a
  statement `Verifier.obligations` declares, proved or refuted on its own; the proof does not rest
  on it (the rule, 1).
- **The kind.** A proof rests on the tie and on the contracts it cites. With the tie proved (1),
  it is a proof of the statement as written, of the kind of its parts.
- **The library's contracts.** Stated with `Spec` in the library's source, as `spend` states its
  guarantees, they leave its compiled code as it is (`SpecTest`). Decided so (open question 3).

## Steps

1. Contracts as premises of unknowns, in `CallsAsUnknowns`; the contract of 2 stated, and #4 (7)
   proved with it, resting on 2 as trusted until it is proved. Done 2026-11-26. Its control, the
   validator without its datum check, has a counterexample under the premises, which the replay
   finds no context for: a refutation with unknowns is confirmed only where Lean's context
   realizes them. The context that refutes it is a sample the copy accepts.
2. The proof of 2. Done 2026-11-27: `eq`'s and `lovelace`'s by `blaster-uplc`, `minus`'s by hand,
   of runs of any number of steps. #4 cites the three, and is a theorem.
3. The lemmas that loops end (4 to 6), where a statement in the rejecting form needs them. 4's,
   `findInputOrFail`'s, done 2026-11-30: stated in its code with `Spec.returnsWhen` and `ensuring`,
   proved by hand, of runs of any number of steps; where no input spends the reference, the loop
   fails, a run the big-step semantics of failures (`ScalusProofs.BigStep.Fails`) follows. #4
   cites it.
4. The tie (1).

## Open questions

1. **A contract of an inline function.** Decided 2026-11-28: by the code around the loop.
   `findInputOrFail` is `inline`: in the caller's code there is no call of it, only its loop
   (`v3/Contexts.scala:1003-1007`). `findUniqueOrFail` is `inline` too, but its code is a call of
   `findUniqueOrElse`, a function of the library that loops: the clauses around that call are its
   walk's contract, as those around a loop are (plan, M2 item 3; a theorem of every predicate,
   as the clause is one at every call). A contract they state in their code is
   inlined with the loop: the `ensuring` and the head clauses of an expression whose code is a
   loop are that loop's contract, which `CallsAsUnknowns` assumes of its unknown, with no
   parameters, as the inlining wrote the arguments into the conditions. The clause's place is
   where the inline function states it, so a theorem of the function's own contract, declared
   with a wrapper (`FunctionDef.named(…, (tx, ref) => tx.findInputOrFail(ref))`), states the
   same clause, and a proof cites it. The loop is one unknown with its clauses and without them,
   as a definition that calls the function reads it: its contract is assumed where the first site
   that states it is, whichever site made the unknown (2026-12-02).
2. **The rewrite on SIR or on UPLC.** The tie is a lemma about two programs. Made on UPLC, the
   program with unknowns is the program with a part replaced; made on SIR, as now, the two are
   compiled each on its own, and are related only through the source.
3. **Where the library's contracts live.** Decided 2026-11-26: in `scalus-core`, with `Spec`, in
   the code of the functions they are of. The tactic reads them where the program links the
   function, and a contract of an inline function is inlined with its loop, which may answer open
   question 1.
