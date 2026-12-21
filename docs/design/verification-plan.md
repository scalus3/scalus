# Verification in Scalus — plan

Status: **plan**, 2026-11-26. The goals (§1) are proposed, for review. The order (§3) was
decided on 2026-12-17.

This document orders the verification work that is not built. [§9 of the
overview](verification-overview.md#9-plan) records what each phase built, and the designs are in
[`verification-details/`](verification-details/). Where an item has a design, it links to the
design, and this document says only what the order needs.

## 1. Goals

The goals are a sequence: each rests on less than the one before. Each has a check, and the
milestones of §3 that reach it.

Every goal keeps what the suites do now. The author of a validator states its guarantees in its
code, with `Spec`, which leaves its bytes as they are. Each guarantee is proved, refuted by a
counterexample that Scalus replays, or recorded as open with a reason. ci-jvm and the Lean-Proofs
workflow keep the results in step with the code. Each result says what it rests on
([overview §7](verification-overview.md#7-trust-model)).

| Goal | What holds | What it rests on | Check | Milestones |
|---|---|---|---|---|
| **G1** | Vesting's four guarantees, of every script context | Blaster and Z3; Blaster's optimizer; the CEK model; the call rule, trusted as a VC generator is; programs compiled with the tactic's options | the four are proved, and the validator without its datum check refutes the fourth (M1) | M0, M1 |
| **G2** | The same for every example: the payment splitters, HTLC, the one-shot minting policy | as G1 | no statement is tagged `Unfinished` without a named blocker (M2) | M2 |
| **G3** | G2's results, about the scripts as published | as G1, but the programs are the published bytes | the exit criterion of phase 3 (M5) | M5 |
| **G4** | The call rule proved sound for UPLC | as G3, without the call rule | no result of the examples is of kind `BlasterOfUnknowns` (M3) | M3 |
| **G5** | Chosen properties proved by Lean's kernel alone | the kernel and the CEK model | `#print axioms` names only Lean's own axioms, and the statement is about the run as Lean defines it, not Blaster's optimized run (M3, M7) | M3, M7 |

G1 to G3 are within reach now. G4 and G5 are stronger, and their cost is not known yet: M3 starts
with two spikes that measure it.

What the goals rest on:

- **The call rule.** A call whose callee has a contract is replaced by a value of which the
  postcondition holds where the precondition does, and a call of a function with no contract by
  any value: `CallsAsUnknowns` is the rule with the trivial contract. The contracts are proved as
  statements of their own; one not proved yet is cited as a premise and named in the result. The
  precondition at a call is the caller's obligation, a statement of its own that the proof does
  not rest on ([the call rule](verification-details/call-rule.md#the-rule), 1). The rule's
  soundness, and its implementation, are trusted, as a Hoare-logic tool's VC generator is. The
  implementation rewrites SIR, the program it makes is compiled apart from the original, and calls
  with one key share one unknown: a review found one key unsound (fixed in `d892e6d53`). G4
  proves the rule in Lean, with the rewrite moved to UPLC, so that the lemma is about the two
  programs themselves.
- **Blaster's optimizer.** `#prep_uplc_run` optimizes a run with Blaster's `Optimize.main`, and
  the statement is about that term, which is not `runProgramFor` by `rfl`. For a result Blaster
  closes, the optimizer is part of Blaster. For a proof by hand it is the one step left, which G5
  removes.
- **The tactic's options.** The programs proved are compiled without the `Value` builtins, which
  the pinned PlutusCore lacks. G3 moves the pin.

No goal removes two things: the lowering of a statement into Lean (overview §7), which the
statement's module shows as Lean text, and Scalus's compilation of the statement's leaves, which a
side track tests (§4).

The goals say what a result rests on. What kinds of property are covered is a second axis:
properties over several transactions, as an invariant of a thread of a contract's outputs;
arithmetic with loops and proofs by hand (the AMM); a Lean model of a protocol's steps; off-chain
code; a protocol of several validators with a thread token as the origin of its state; and a
contract written as a state machine, from which Scalus writes its validator, its builder and
the statements of its invariants (M6 to M10). Both axes are this one plan (§7, decision 1).

## 2. Where we are

- Statements of one script context about real validators, proved by `blaster-uplc` over real
  contexts. With calls as unknowns, vesting's first and third guarantees are proved of every
  context.
- Proofs by hand, checked by `lean-manual` (the AMM's deposit, with its condition as a premise),
  and a mapping proved by hand: the compiled `isSignedBy` computes CardanoLedgerApi's
  `txSignedBy`.
- The thread and its lemma in Scalus's Lean library (`ScalusProofs.Thread`), and the vesting
  theorem of every thread, from the third and fourth guarantees as hypotheses.
- The last three were merged with PR #488 on 2026-11-26.
- The contracts a library function states in its code, with `ensuring`, are premises of the
  unknowns of its calls, and a proof names those it assumes (M1, item 1): vesting's fourth
  guarantee is proved of every context, assuming the contracts of `Value.eq`, `Value.minus` and
  `Value.lovelace`. A proof that rests on a contract no theorem proves is no theorem.
- The three contracts are proved (M1, item 2): `eq`'s and `lovelace`'s by `blaster-uplc`, of
  values of any size, and `minus`'s by hand, of runs of any number of steps, on Lean's own axioms.
  The fourth guarantee cites them, and is a theorem of every context, as the first and the third.
  `minus`'s proof is the first of a statement about the run as Lean defines it, with only Lean's
  axioms (G5's check), with a big-step semantics of the CEK machine in Scalus's Lean library
  (`ScalusProofs.BigStep`).
- M1 is done (2026-12-09): the copy without the datum check, vesting's negative control, keeps
  the first three guarantees, proved of every context, and accepts a withdrawal that leaves the
  rest under another datum, so only the fourth sees the missing check. G1's check is met.
- A contract as a state machine is designed (2026-12-15 to 2026-12-17,
  [state machine](verification-details/state-machine.md)), and none of it is built. Spikes of its
  Lean built in Scalus's workspace: the machine with the induction, refinement and the
  simulation lemma over `ScalusProofs.Thread`, an adapter to `Blaster.StateMachine` on which
  `#bmc` and `#kind` ran on a counter, and the frame lemma for a state of many outputs. They are
  not in the repository (M10).
- Results today rest on what G1 lists. Of the exit criteria of §9, phase 0's is met. Phase 1's is
  met but for one part: a suite without a negative control does not fail yet. The criteria of the
  other phases are met in part.

## 3. Milestones

Each milestone has an exit criterion that a test or a Lean build checks. M1–M4 lead to the goals
of §1, and M6–M10 are the second axis. The side tracks of §4 fit in between.

What each milestone waits on:

```
M0 ─► M1 ─► M2 ─► M3 ─► M4           G1, G2, then G4 and G5, then the rule for recursion
M5                                   G3: waits on nothing
M6                                   several transactions: after M1
M7 ─► M8 ─► M9                       the AMM, Lean models, off-chain code; M7 also reaches G5
M10                                  a contract as a state machine: items 1 to 6 wait on nothing,
                                     7 on M2, 8 on M6, 10 on M8
```

The work is one sequence (§7, decision 1). Its order, decided 2026-12-17:

| # | Work | Why here |
|---|---|---|
| 1 | M2: the call rule beyond vesting, and the library's contracts of its walks | the next step to G2, and M10's refinement statement needs those contracts |
| 2 | M10, items 1 to 5: the API, the Lean library, the macro, the new module, the counter and the auction as machines | wait on nothing; Scala for the most part, so beside M2 |
| 3 | M6: the lemma from a statement, and vesting over every thread | small, and M10's first theorem needs its item 1 |
| 4 | M10, items 6 to 8: an invariant's statements, the refinement statement, the theorem of every thread | M10's exit criterion. Item 6 waits on nothing and can start with row 2 |
| 5 | M5: the published scripts, the `Value` builtins | results about the published bytes; a machine's state can then have native tokens |
| 6 | M7: the AMM by hand, `leanMapping` | |
| 7 | M8: protocol steps, the translator | |
| 8 | M10, items 9 to 11: vesting as a machine, a machine of Lean's own functions, a machine of many outputs | need M6, M7 and M8 |
| 9 | M3 and M4: the call rule proved, and the rule for recursion | the costliest, and their cost is not known. M3's two spikes, of a few days, can be done before, to learn it |
| 10 | M9, and M10's item 12, the merge | |

M3 and M4 come after the first theorem of a machine, and not before as the track of the goals
would have them. They make a result rest on less. A machine changes what a developer can write
and prove at all, and M3's cost is not known before its spikes.

### M0. Merge PR #488

Done, 2026-11-26: merged as `f1a55ab6b`, with Lean-Proofs green.

### M1. Vesting's guarantees of every context (G1)

1. Contracts as premises of unknowns in `CallsAsUnknowns`. The contract of `getLovelace` after
   `minus` is stated, and the fourth guarantee of the validator itself is proved with it. The
   contract is cited as a premise, and named in the result, until item 2 proves it
   ([the call rule](verification-details/call-rule.md#steps), step 1). Done 2026-11-26: the
   contract is a chain of three, the `ensuring` of `Value.eq`, `Value.minus` and `Value.lovelace`,
   and the fourth guarantee is proved of every context assuming them: a result that is no theorem
   (`ProvenAssuming`), and no lemma of another, until item 2.
2. The proof of those contracts ([the call rule](verification-details/call-rule.md#what-to-prove),
   item 2, step 2). Done 2026-11-27. `eq`'s and `lovelace`'s by `blaster-uplc`, of values of any
   size: `getLovelace` reads a value's first entry only, as the ada policy and token name are the
   least keys, and `eq` is `equalsData`. `minus`'s by hand
   (`scalus-examples/jvm/src/test/lean/LinearVesting/LinearVesting/Proofs/ValueMinus.lean`): it
   walks both values to their ends, which no run of a budget follows, so its statement is written
   of runs of any number of steps (`LeanManual.ofAnyRun`), and each of its five loops is a lemma by
   induction over its list. The fourth guarantee cites the three, and is a theorem.

Decided: the library's contracts live in its code (§7, decision 2).

Exit: vesting's four guarantees are proved of every script context. The validator without its
datum check refutes the fourth guarantee, while the first three still hold. With calls as
unknowns, Lean's counterexample of that control is of no context (call rule, step 1), so the
refutation is to come from a context: the sample the copy accepts, or a search with limits.

Status, 2026-12-09: done. The four guarantees are proved of every script context (2026-11-27),
and the copy without the datum check accepts a sample that leaves the rest under another datum.
The first three hold of the copy, proved of every script context as of the validator: the first
and the third with calls as unknowns, and the second without
(`vesting.control.beneficiary_signed_without_datum_check`, `something_is_withdrawn_…` and
`unvested_stays_locked_…`). On the Scalus CEK, on the sample that only the copy accepts, the
fourth's statement is false, which replays the refutation on its own programs, and each of the
three returns true, so none is vacuous.

### M2. The call rule beyond vesting (G2)

1. The statements tagged `Unfinished` in the example suites, through calls as unknowns and the
   contracts they need. On 2026-11-26 the tests tagged so are: 19 of the payment splitters, 6 of
   vesting (no longer the fourth guarantee, which M1 proves, nor its control), 6 of HTLC and 2 of
   the one-shot minting policy.
2. The contracts those statements need of the library: `findInputOrFail`, `findUniqueOrFail` and
   the other walks of the call rule's table (items 4 to 6). A call whose value a claim needs must
   return, so its contract says that it ends (step 3): total correctness, where a premise needs
   only partial correctness. Until M4, these contracts are proved by hand, by induction, as
   `Value.minus`'s loops are (`ScalusProofs.BigStep`). `findInputOrFail`'s, done 2026-11-30: it
   states in its code where it returns (`Spec.returnsWhen`) and what it returns (`ensuring`),
   and the vesting suite proves the two by hand, of transactions of any number of inputs
   (`scalus-examples/jvm/src/test/lean/LinearVesting/LinearVesting/Proofs/FindInput.lean`), with
   a big-step semantics of failing runs beside that of returning ones (`BigStep.Fails`). The
   fourth guarantee, whose proof assumes the contract of the lookup's loop, cites it.
   Where the lookup returns is a ledger rule: on a valid spending context the own reference is
   among the inputs (CardanoLedgerApi's `validScriptInfo`). The bridge to it, in Scalus's Lean
   library so that every contract can cite it: Scalus's encoding of the ledger's values is
   CardanoLedgerApi's (`ScalusProofs.Proofs.Encoding`, of the types of the inputs, 2026-12-02); then the
   statement that on a valid spending context the lookup of the own input returns it
   (`ledger.spending.own_input_is_found`, `ScalusProofs/Proofs/OwnInput.lean`, 2026-12-02); then
   proved statements as premises of a
   statement with unknowns, which the lookup's unknown needs to be a value
   (`VerificationRequest.assuming`, 2026-12-03).
3. `findUniqueOrFail`'s contract, generic in its predicate (§7, decision 8). It is inline, but
   its code is no loop: it calls `findUniqueOrElse`, a function of the library compiled once, with
   the predicate and a continuation that fails. Its contract is stated in its code, of the
   predicate: `Spec.returnsWhen(self.count(predicate) == 1)`, and
   `.ensuring(found => predicate(found) && self.count(predicate) == 1)`. Each call inlines it
   with its own lambda in place of the predicate, and so has its own instance of the contract.
   The clause is one, of its place in `List.scala`, at every call: a theorem of one call's lambda
   would be cited at a call of another, so the theorem is of every predicate. The contract holds
   of every predicate: where the lookup returns `r`, its run applied the predicate to `r` and had
   `true`, and to every other element and had `false`, and a run has one result; where `count` is
   1, the predicate returned a Boolean of every element, and the lookup applies it to the same
   ones. Partial correctness and where the call returns need no contract of the predicate. In
   steps:
   1. A contract stated around a walk. The `ensuring` and the head clauses of an inline
      function whose code is a call of a function of the library that loops, as
      `findUniqueOrElse`, are the contract of that call's unknown, as those around a loop are
      (`Specifications.loopClauses`, `CallsAsUnknowns`), and no guarantees of the code it is
      inlined into. Whether the callee loops is read from the definitions linked around the
      function's code. Done (2026-12-09): `Specifications.isWalk`, of the definitions
      `Specifications.looping` finds, which the tactic and the verifier share; the call is one
      unknown, named after the function it calls, and a statement that it returns where its
      `returnsWhen` says is proved assuming the clause (`CallsAsUnknownsTest`, `onlyPositive`).
      Before the call there may be only the `let`s that bind its arguments, and the clauses must
      be an inline function's: the compiler plugin records, on each call of `Spec`, the inline
      calls it was inlined through (`SIRPosition.inlinedFrom`, an inline call's argument leaving
      its call), so a clause a function writes in its own code around a walk stays its guarantee
      (`Specifications.isInlined`). The same holds of a contract around a loop.
   2. Statements of every function: a variable of a function type, as `A => Boolean`
      (`Quantifiable[A => B]`), in Scala only: `Quantifiable` is a marker,
      and what reads the binder makes the statement's Lean variable any lambda, `Term.Lam body`
      for every `body : Term`, which the statement's programs take as they take their other
      arguments. `lean-manual` takes such a statement where the variable stands for every
      value, as in a `forAll` in a positive position, of runs of any number of steps, and its
      theorem is of every closure.
      `blaster-uplc` takes it only where no expression of it uses the variable, as where the
      walks it was passed to are unknowns, and leaves its quantifier out; it refuses one that
      uses it, and says why: Blaster cannot run a closure whose code it does not know (§7,
      decision 10). `findUniqueOrFail`'s contract, stated in the code of a function that takes a
      function, is such a statement. Done (2026-12-10): `Quantifiable.function`,
      `UplcBlaster`'s variable of a function, and `FunctionVariables`, the check of what Blaster
      takes (`FunctionVariablesTest`; `CallsAsUnknownsTest` proves a statement of every function
      that only passes it to a walk).
   3. The theorems, in Scalus's Lean library: of every list and every predicate, of runs of any
      number of steps, about the compiled `List.find`, `findUniqueOrElse` and `count`. By hand,
      with `ScalusProofs.BigStep`, as a list of any length needs induction, which Blaster does
      not do, whatever its variables: `findInputOrFail`'s and `Value.minus`'s contracts take no
      function and are proved by hand for that reason. Of the predicate, an induction needs only
      that its application to the element at hand returned a Boolean, a `Big` of that
      application, which is its premise: `FindInput.lean`'s `find_loop` proves `List.find`'s
      loop so, of any closure, and `find` is compiled once, with its predicate a parameter. For
      `findUniqueOrElse`, the statement's premise gives it: `count(predicate) == 1` is a run that
      returns, so it applied the predicate to every element, and each application returned. To
      read that from a run, `ScalusProofs.BigStep` needs the converse of `Big.run`: a run of the
      machine that comes to a value has a `Big`, by induction over its steps, proved once. Done
      (2026-12-10): `ScalusProofs.Proofs.BigOfRun`, `Big.of_reaches` and, of a program,
      `big_of_returns` and `big_of_succeeds`; and `Big.unique`, a part computes one value.
      Done (2026-12-11), of the contract stated around a call of the library's
      `findUniqueOrFail`, of a list of `Data` (`ListContracts` of `ListProofsTest`,
      `list.find_unique_or_fail.stated_contract_holds`): `ScalusProofs.Proofs.FindUnique`, on
      Lean's own axioms, with `ScalusProofs.Proofs.Inversion`, its tactic `big_inv`, which reads
      from a derivation what its parts computed, and `asBool`, the Boolean a `case` takes of the
      value a closure computed, which may be of any kind. Each part of the contract builds the
      run of one program on the derivations it read from the other's, so it needs no
      `Big.unique`. The contract is not yet in
      `List.scala`: there, every proof with calls as unknowns of a program that calls
      `findUniqueOrFail` assumes it, as vesting's fourth guarantee does, and its module then
      imports a theorem of it, which is (4) with item 4 below.
   4. The callers that fix the predicate, as `TxInfo.findContinuingOutputOrFail`, cite it. Where
      the guarantee's instance compares a value of a structured type with `===`, which is
      `equalsData`, a solver may not use it (`findInputOrFail`'s guarantee compares fields for
      that reason): such a caller restates it by fields, proved from the generic one.
4. The library's contracts proved in the library (§7, decision 9). `findInputOrFail`'s theorem,
   and its proof by hand, are the vesting suite's, and so are `Value`'s (M1, item 2): a proof of
   another program that assumes the contract cites no theorem of it, and is no theorem. The
   proofs move into Scalus's Lean library, beside `ledger.spending.own_input_is_found`, and every
   verifier has the library's proved contracts as theorems. So does `findUniqueOrFail`'s (3).
   Scalus declares the library's statements and keeps their results (§7, decision 9). One
   statement serves every project: a statement's programs are compiled with the tactic's options
   (`UplcBlaster.options`), which are fixed, and a function of the library is linked from the
   library's SIR, so the statement has the same programs in every verifier of a version of
   Scalus. In steps:
   1. The programs of the library's statements written in their modules' text. A workspace has
      to build the library's statement modules, to cite them, and only the library's own
      directory does: `#import_uplc` reads a program from its path relative to the directory Lake
      runs in, and Lake runs `lean` in the directory it was started in, the workspace's, and not
      in that of the package a module is of. A module of `ScalusProofs.Generated` that a
      workspace imports would read its programs from the workspace's directory, where they are
      not. Done (2026-12-14, `UplcBlaster.inText`): a module of the library has each program in
      its text, as the CBOR in hexadecimal that a file would have, read by PlutusCore's
      `singleCborEncodedScriptFromHexM`, the decoder `#import_uplc` reads a file with, so it is
      the same program, under the name `#import_uplc` gives it: the proofs by hand that read
      them did not change. Lake sees a program that changes, as a change of the module's text.
      The library has no `.flat` files, and the jar none; `Leaf<n>.uplc`, the programs as text
      to be read, are written beside the module and not committed, as a project's are. A
      project's own modules read their programs from files still: whether they have them in
      their text too is measured first, as a validator is large.
   2. The library's statements in `scalus-verification`'s main code, each with a name that
      begins with `scalus.`, and their kept results in the jar, beside the Lean library. Scalus's
      own suite proves them and writes the file, and the Lean-Proofs workflow holds it to the
      code, as it holds the suites' `*.proofs.json`. A library statement's fingerprint is of the
      library's environment (`LeanWorkspace.environment` of the library's directory), and not of
      the workspace's: the library a project unpacks is the jar's, file by file, so the jar's
      entry is of the statement in every project of that version.
   3. Every `Verifier` has the library's statements. A premise of a clause that a library
      statement states is cited by it (`Verifier.cited`), and only then is the statement's
      result read: the jar's, where its fingerprint is the statement's, with Lean or without. A
      statement whose fingerprint is not the jar's entry's is checked where the verifier has Lean,
      in the project's workspace, which imports the library; without Lean it has no result, and
      the premise stays one.
      A setting, off by default, checks every statement of the library again with Lean, cited or
      not, and takes none of the jar's results: for a Scalus that someone else built or changed. A
      fingerprint tells a result from another statement's, and not a kept file that was written
      to agree with changed code; only Lean's check tells that. The setting is read as Lean's
      requirement is: the environment variable `SCALUS_LEAN_RECHECK_LIBRARY`, as
      `SCALUS_REQUIRE_LEAN`, or a resource the build puts on the class path of the tests, as the
      plugin's `verify` puts `scalus/verify/lean/require`. It requires Lean. The plugin's task
      `leanCheckLibrary` sets it and checks the library's statements alone, in the project's
      workspace, without the project's suites: what a project runs once, for a Scalus it did not
      take from a release.
   4. A kept result changes with the library's proofs it rests on. `LeanManual.proofSources`
      hashes the modules under the workspace's own `<Package>/Proofs` that a proof imports, and
      `LeanWorkspace.environment` leaves out the library's `ScalusProofs/Proofs`. So a proof of
      a workspace that imports `ScalusProofs.Proofs.BigOfRun` or `ScalusProofs.Proofs.Inversion`,
      which build there today, keeps its result where a new version of Scalus changed them. The
      sources of a proof take in the library's proof modules it imports, and the modules of the
      library's statements it cites, as the library's own proofs do.
   5. The contracts move. `findUniqueOrFail`'s into `List.scala` (3); `findInputOrFail`'s and
      `Value`'s, with their proofs by hand (`FindInput.lean`, `ValueMinus.lean`), from the
      vesting suite into the library. The vesting suite cites them, and so does every suite whose
      proofs assume them.

   A change of Scalus that changes the programs of a library statement, as the `Value` builtins
   will (M5, item 2), makes its proof by hand to be made again before the release: the proofs
   read the programs' terms. That is Scalus's work, and no project's.

Decided: an inline function's contract is found by the code around its loop, or around its
call of a function of the library that loops (§7, decisions 3 and 8). `findInputOrFail` and
`findUniqueOrFail` are inline, and state where they return with `Spec.returnsWhen`.

Exit: each statement tagged `Unfinished` in the example suites finishes, or its reason names the
lemma or the upstream issue it waits for. The library's contracts that the suites cite are
theorems of Scalus's library (items 3 and 4).

### M3. The call rule proved, and the run as Lean defines it (G4, G5)

1. **A spike of the tie**, 2 to 3 days: the lemma for one replaced subterm, in a fragment of the
   CEK machine without builtins. It measures what items 3 and 4 cost. The data points so far are
   proofs of programs: `isSignedBy`'s, one loop in about a day, stepping the machine by hand, and
   `Value.minus`'s, five loops and a model within a day, with the big-step semantics of
   `ScalusProofs.BigStep`. The estimate for items 3 and 4 before the spike, one to two months of
   Lean work, is a guess.
2. **A spike of `prepared = run`**, 1 to 2 days, on the AMM's redemption, where `rfl` gives up
   after 46 s: Blaster's rewriting lemmas (`Blaster/Optimize/Lemmas`) as `simp` rules
   ([overview §6.4](verification-overview.md#64-lean-manual)).
3. **The rewrite on UPLC.** Today the program with unknowns is compiled from SIR apart from the
   original, so no lemma relates the two (call rule, open question 2). On UPLC, the program with
   unknowns is the original with the calls' subterms replaced by variables. Finding a call's term
   is the hard part: an inline function leaves its loop, not a call.
4. **The tie** ([the call rule](verification-details/call-rule.md#what-to-prove), item 1, step 4):
   a simulation between two runs of PlutusCore's CEK machine, whose states are equal up to the
   replaced subterms, in terms, closures, environments and frames. Each case of `step` is a case
   of the proof. A proof with unknowns then rests on no rewrite, and `ProofKind.BlasterOfUnknowns`
   becomes the kind of its parts (G4).
5. **The run as Lean defines it** (G5): `prepared = run`, where the spike shows it can be
   proved. Otherwise, statements over `runProgramFor` itself, which `#blaster` optimizes inside
   its tactic. Those checks are slower (the deployed one-shot minting policy, its lists limited
   to one element: 858 s of `#blaster`'s optimization instead of 81 s), and a proof by hand of
   them steps through the CEK, as `isSignedBy`'s does.

The spikes can run at any time. Items 3 and 4 come after M2, because the tie has to cover every
form of unknown the rewrite makes, and M2 fixes those forms. Decide first: the rewrite on SIR or
on UPLC (§7, decision 4).

Exit: no result of the examples is of kind `BlasterOfUnknowns` (G4). A statement of the AMM is
proved by hand about the run as Lean defines it, and its `#print axioms` names only Lean's own
axioms (G5).

### M4. The rule for recursion

A recursive function's contract, proved from one pass through its body: the function's call of
itself is replaced by a value of which its contract holds, as the call rule replaces a call of
another function. With a measure that falls at each recursive call
([`Spec.decreases`](verification-details/function-mappings.md#a-measure-from-the-source-specdecreases)),
the contract is total.

1. The rule in `CallsAsUnknowns`: a `let rec` function's call of itself as an unknown under its
   own contract.
2. `Spec.decreases` on functions that are compiled, and the check that the measure falls at each
   recursive call and is not negative.
3. The rule's soundness in Lean, beside the tie of M3: induction over the run, or over the
   measure where the contract is total.

Exit: a contract of a loop of the library, as `findInputOrFail`'s, proved by `blaster-uplc` with
the rule, of lists of any length.

### M5. The published script (G3; closes phase 3)

1. PlutusCore at a revision with the `Value` and array builtins. They were merged into
   PlutusCoreBlaster `main` on 2026-11-12 (#12, arrays) and 2026-11-13 (#15, `Value`). Scalus
   pins a fork, `rssh/PlutusCoreBlaster` `case-scrutinee-on-main`: PR #40 merged with the `main`
   of 2026-11-10. So the pin moves to #40 merged with the current `main`, or to `main` itself once
   #40 merges.
2. Programs compiled with the `Value` builtins, which the tactic's options turn off today
   (`valueBuiltins = false`).
3. Script targets ([overview §3.6](verification-overview.md#36-targets-what-a-statement-is-about)):
   a statement about a `PlutusV3[A]` as published, so that its proof is about the script's bytes
   and hash.
4. The ledger's validity for one purpose, and for V1 and V2 (`validSpendingContext`, …), as
   premises ([Lean types](verification-details/lean-types.md#what-comes-next), item 3).

Item 1 does not wait on any other milestone, and makes item 2 possible.

Exit: the exit criterion of phase 3. Vesting's guarantees are proved about the script whose hash
its blueprint publishes.

### M6. Vesting over every thread (closes phase 3a)

1. The lemma from a statement
   ([several transactions](verification-details/multi-transaction.md#steps), step 4). A statement
   is written into the workspace in the form of its lowering, and a lemma for each form gives the
   thread's step from the statement. The rejecting form also needs a statement of its own: the
   clause returns wherever the validator accepts.
2. `withdrawn_at_most_vested` with the `proved` axioms of the third and fourth guarantees as its
   hypotheses, in place of the guarantees written by hand.

Item 1 can start now, on the third guarantee, which is proved. Item 2 needs M1's fourth.

Exit: the exit criterion of phase 3a. `lean-manual` checks `withdrawn_at_most_vested`. Its axioms
are the kernel's and the `proved` axioms of its step statements, and its premises (the link and
the deposit) are printed with it. The control of the criterion is M1's.

### M7. The AMM by hand and by mappings (closes phase 2a)

1. A workspace that builds from a fresh checkout. The fix is designed in
   [overview §6.4](verification-overview.md#64-lean-manual).
2. "Use Mathlib" as a setting of a workspace, also designed in §6.4.
3. The lemmas of Blaster's terms (`dite'`, `decide'` as `if`, `decide`) moved from
   `Amm/Proofs/Deposit.lean` into Scalus's Lean library.
4. `leanMapping(f, "g", expects)`
   ([function mappings](verification-details/function-mappings.md#steps), step 1):
   `AmmMath.redeemDatum` and `swapResult` mapped to the functions of a Lean model of the AMM,
   beside a refuted control.
5. The redemption's contract proved by hand, with Lean's kernel. `Amm/Proofs/Redeem.lean` only
   cites the statement's `proved` axiom, so it rests on Blaster's result, as the exit criterion
   does not allow.
6. The mapping of `Math.sqrt`, a loop (step 3). With it, the deposit's clause is a statement
   without a budget, and the clause as written is no longer false at every budget. The other way
   is Lean-blaster#273.

Exit: the exit criterion of phase 2a, with `lake build AmmProofs` passing in a fresh clone.

### M8. Protocol steps and off-chain code

1. The AMM's swap as the first step
   ([protocol steps](verification-details/protocol-steps.md#steps), step 2): `SwapClaim` and
   `SwapRules` in Scala; `Swap.guard` and `Swap.claim` in Lean; the mapping of the guard; the
   first decomposition statement; and `Swap.product_never_falls`.
2. Off-chain functions mapped to Lean functions
   ([function mappings](verification-details/function-mappings.md#steps), steps 2 to 4).
3. A protocol of several validators (protocol steps, step 4), with a thread token as the origin
   of its state ([several transactions](verification-details/multi-transaction.md#steps), step 6).

Depends on M7, for `leanMapping`. Item 3 depends on M6 as well.

Exit: `Swap.product_never_falls`, a theorem of the AMM's Lean model, holds of the validator
through the mapping of the guard.

### M9. `lean-direct`, decided again

Phase 2's `lean-direct` ([overview §6.3](verification-overview.md#63-lean-direct-mapping-to-functions-and-statements-defined-in-lean))
translates SIR to Lean. Most of what it was for is now reached another way: induction by a proof
by hand over a mapping (M7), and a callee's contract by the call rule (M1). What remains is A3,
the translator of off-chain functions applied to on-chain SIR (function mappings, step 4).

A machine's transition function is a second use of A3: its Lean form is a translation of its
SIR (M10, item 10).

Decide after M8 (§7, decision 6): `lean-direct` as a tactic of its own, or A3 as all of it. The
same holds for `using`, `split` and `cases`.

### M10. A contract as a state machine (closes phase 3b)

The design is [a contract as a state machine](verification-details/state-machine.md), proposed
2026-12-15 and revised to 2026-12-17. A developer writes a state, of their own type, its actions,
and a transition function in direct style, with what must hold of every state as a function to
`Boolean`, `invariant`. Scalus writes the validator and the builder from it, through an encoding of the state
and one of the action. An invariant's two goals are statements of one step, exported to Lean as
statements are. It holds of every thread through a refinement statement of one script context
and a simulation lemma over `ScalusProofs.Thread`, proved once. The developer writes no thread
and nothing in Lean. Blaster's `#bmc` and `#kind` run on the machine through an adapter, as
tools of search.

The items are the steps of the design, with the same numbers from 1 on.

1. The API of the general model, before any of it is built (step 0): a step over a state, with
   the encodings of the state and of the action, so that a machine of one output and one of
   many are written with one API (§7, decision 15).
2. The Lean library, `ScalusProofs.Machine` (step 1): the machine, the states it reaches, the
   induction, refinement of a step's whole result, the simulation lemma, the lemma for a
   guarantee of one step, and the adapter to `Blaster.StateMachine`. Spikes of each built in
   Scalus's workspace (2026-12-15 to 2026-12-17), and are not in the repository.
3. A step in direct style (step 2): a transition function written a rule a line, with
   operations of a step's context. First, in `scalus-core`: the compiler's options carry
   passes from SIR to SIR, which the pipeline runs before its own (2026-12-21). Then a pass
   over SIR, a function in `scalus-state-machine` that the compiler is given, removes the
   context: what the step asks for
   is passed from one line to the next in local values, so the script and the model are made of
   one SIR with no effect in it, and the pass makes the form of `foreach` with an operation in
   its function from the definition of `foreach`. Proposed 2026-12-19, and built 2026-12-21 on
   the counter and the pool, where it costs less than both forms with a monad; some forms of a
   step are refused yet. A spike
   with a monad and dotty-cps-async's transform is done (2026-12-17 to 2026-12-19), in
   `scalus-state-machine`, on a counter and on a step with branches, a read and a loop; the
   monad kept costs from a half more to nearly twice on chain, and is rejected.
4. A new module, `scalus-state-machine` (step 3): the machine's API, the encoding of a beacon
   cell, and its validator and builder made from a step's result; on the counter.
5. The auction as a machine, and the cost of its script against today's `AuctionCell` (step 3).
6. The invariant's statements (step 4): `invariant` in `StateMachine`; the two statements
   written by Scalus for each part of its conjunction and exported to Lean as
   statements are, with nothing written in Lean and no function mapped; and `#bmc` over the run
   of the compiled transition function, to measure it.
7. The refinement statement of the beacon cell, written by Scalus (step 5). Needs the contracts
   of the walks its shape uses (M2, item 2).
8. The theorem of every thread, written by Scalus (step 6), for an invariant and for a guarantee
   of one step, each with a control, and with the origin as a statement of the cell's mint
   policy. Needs the lemma from a statement (M6, item 1).
9. Vesting as a machine, beside its proof by hand (step 7). After M6, whose theorem it is
   compared with.
10. A machine of Lean's own functions (step 8), where `#bmc` over the compiled transition
    function is too costly, or a step has a loop: translated from the SIR of the transition
    function and of the invariants, and tied to the compiled code by a mapping. Needs
    `leanMapping` (M7, item 4) and the translator (M8, item 2).
11. A machine of many outputs (step 9): the state assembled from several, a step that consumes
    some and produces some, with an order book or a batcher as the example.
12. The merge into the main API, and `scalus-utxo-cell` removed (§7, decision 13). After the
    exit criterion.

Its place among the others:

- **What its theorems rest on** is what G1 lists: Blaster and Z3, Blaster's optimizer, the CEK
  model, the call rule, and programs compiled with the tactic's options. M5 moves them to the
  published scripts, and M3 removes the call rule, for a machine as for any validator. No goal
  of §1 is the machine's own.
- **M2**: the refinement statement is a statement of a validator over script contexts, with
  calls as unknowns, and needs the library's contracts of the walks the shape uses. The mint
  policy of a cell is a one-shot minting policy, an example of M2.
- **M6**: the lemma from a statement is shared. M6 uses it for vesting's thread, written by
  hand; item 8 uses it for every machine.
- **M8**: its item 1, the AMM's swap, is one step by hand of what a machine has for every
  action, and stays the first use of `leanMapping` on a guard; the AMM can become a machine
  after. Its item 2, the translator, is what item 10 needs. Its item 3, the thread token as the
  origin, is item 8 here for one validator; several validators stay with M8.
- **M9**: item 10 is a second use of the translation of on-chain SIR, and bears on whether
  `lean-direct` is a tactic of its own.
- **The Lean-Proofs workflow**: a suite of a machine has a Lean workspace of its own, as
  vesting's has, for the modules of its statements and the theorem that cites them.
- **Phases**: it is phase 3b of [§9 of the overview](verification-overview.md#9-plan), and the
  exit criterion below is that phase's.

Exit: for the auction, written as a machine, `lean-manual` checks two theorems of every thread
of its cell from a first state its mint policy accepts, that Scalus wrote from clauses stated in
the machine: an invariant, that the seller stays the same, and a guarantee of a step, that
no transaction lowers the highest bid. Their premises are printed with them. Two controls: the
auction without its check of the bid refutes the step's guarantee, by a step that lowers the bid
to one still above the first; the auction whose bid may name a new seller refutes
the invariant, by a counterexample of its step statement or a run that `#bmc` finds, which the
emulator replays. Items 1 to 8 reach it.

## 4. Side tracks

Each is small and can be done at any time. Each closes a gap that an exit criterion or the trust
model names.

- **A suite without a negative control fails.** The trust model requires it
  ([overview §7](verification-overview.md#7-trust-model)), and it is the last part of phase 1's
  exit criterion.
- **The statement's leaves checked against the JVM.** A leaf, as a clause's condition, is
  compiled with the release options, the optimizer among them, and Lean proves the formula with
  its leaves as compiled. A differential test runs each leaf on the JVM and as UPLC, on random
  inputs. The test that spend's conditions return true on the samples the validator accepts does
  part of this. A stronger form compiles the leaves without the optimizer: they are small.
- **The rewrite checked on samples.** Until the tie (M3), the program with unknowns, with each
  unknown given its value, and the program as written agree on the samples of the suite.
- **Blaster's optimized run checked on samples.** Until `prepared = run` (M3), `prepared` and
  `runProgramFor` agree on sample inputs.
- **A report** (phase 1): which clauses are checked, by what proof, and what each proof rests on.
  It starts from `Verifier.specifications`
  ([which clauses are checked](verification-details/specification-checks.md)).
- **A Lean type agrees with its predicate**: `T.isEncoding d` equals the predicate of
  `DataEncoding` ([Lean types](verification-details/lean-types.md#what-comes-next), item 1).
- **The PlutusCore pin's comment.** nau/PlutusCoreBlaster#1 was merged into #40's branch on
  2026-11-11, so the fork can point at #40's branch. M5's item 1 moves the pin again.
- **`SIRLinker.isDefinition`** took a binding for a definition when its name had a dot, and so
  also the plugin's names of a match's values (`_File.scala_L_C_match_…`). It was a bug: where a
  program starts with such a value and links a function that states a clause, the erasure of the
  clauses dropped the value. Found by the `Value` contracts of M1 (a closed statement of the HTLC
  suite) and fixed 2026-11-26, with a test in `SpecTest`.
- **A suite's Lean modules written as its kept results are** (a refactoring, to be discussed
  before it is built). Now only `sbt leanExport` (or `SCALUS_LEAN_EXPORT`) writes the modules
  under `<Package>/Generated`. Any other run holds a committed module to the code: where the code
  changed it, the test fails, or is canceled without Lean, and says to run `leanExport`; a new
  statement gets no module, and nothing says so. The kept results, by contrast, are written by
  every run with Lean. The setting is to be the suite's, in its source, with no flag to sbt:
  - a suite that names a Lean workspace of its own (vesting, its probe of walks, the AMM) writes,
    on every run, the modules of its statements and the checks of its proofs with calls as
    unknowns, and deletes the check of a statement no longer proved so;
  - a suite that names none runs its checks in the project's workspace and writes no module. A
    proof by hand cites a module, so it needs a suite of the first kind.

  To be decided first: whether the `leanExport` task stays beside the setting. It may be needed,
  for one, to debug. Where it goes, `SCALUS_LEAN_EXPORT` and the comparison with the code
  (`LeanProofs.heldToTheCode`) go with it. The Lean-Proofs workflow's check that the kept results
  are current covers `Generated/` too. One pull request, after #531 and #532, for every writer:
  the statements' modules, their checks, and the modules of the proofs by hand.
- **A module for a premise named by its content** (to be discussed before it is built). The
  module of a proof with calls as unknowns cites each premise that is proved by that premise's
  module, and a statement named by its content (`verifier.statement(prop)`, named
  `#<identity>`) has none: the export refuses such a proof, and says to name the premise. It
  could have a generated name instead: `content_<the formula's show, as a Lean name may have it,
  cut to about 40 characters>_<the 16 hex digits of its identity>`, as
  `content_forAll_x_ninefold_x_x_x_8_3f2a9c01b7e4d2a6`.
  - The identity (`PropIdentity`) is already of the formula without where it is written and
    without the numbers the compiler makes names unique with, so the name changes only where the
    statement is written otherwise.
  - The hash keeps apart two formulas that read the same once made a Lean name (`a + b`,
    `a * b`), and keeps a statement whose variable is renamed another statement, as it is now:
    a counterexample's values are kept under the variable's name. Variables numbered by their
    place would give two statements one module.
  - The module is written only where a proof cites the statement, of its theorem's budget and
    programs, and not for every statement named by its content.
  - A module whose statement is written otherwise is left behind, until a cleanup of the modules
    that no statement claims, which neither the export nor the setting above has yet.

## 5. Upstream

Checked on GitHub, 2026-11-26.

| Issue | State | What waits on it |
|---|---|---|
| input-output-hk/PlutusCoreBlaster#15 (`Value` builtins), #12 (arrays) | merged, 2026-11-13 and 2026-11-12 | nothing upstream now: M5, item 1 |
| input-output-hk/PlutusCoreBlaster#40 (`Frame.CaseScrutinee`) | open | the fork pin; every PV11 program uses `case` |
| input-output-hk/Lean-blaster#273 (`Nat.log2`) | open | the deposit by `blaster-uplc` (M7 goes around it by a mapping) |
| input-output-hk/Lean-blaster#389 (string goals unsound) | open | statements with `String` variables |
| input-output-hk/Lean-blaster#154 (`dite'` ill-typed) | open | proofs by hand over the optimized run; `prepared = run` (M3) |
| input-output-hk/Lean-blaster#463 (as-pattern recursion) | open | nothing: the ascending checks carry the previous key |

## 6. Proposed to drop or defer

| Item | Where | Why | Proposal |
|---|---|---|---|
| Verifier descriptors, `Verifier.default`, the `sbt verify` runner that discovers verifiers | overview §4.5, §5.4; phase 0 | test suites, and the sbt plugin's `verify`, which runs them with Lean required, do this | drop |
| A serialized `Prop` | overview §4.4; phase 0 | nothing reads one: kept results are named by fingerprints, and the exports are written from the lowering | defer until something needs it |
| Function tables from `@Compile` objects, `Logic` pseudo-functions | [statement capture](verification-details/prop-capture.md) | the macros capture what the suites state | defer |
| The `scalacheck` tactic | overview §6.5; phase 1 | evidence only, and property tests already stand beside the proofs | decide (§7, decision 7) |
| Statements harvested from `require` | overview §8.3 | no phase has it; with the call rule, a harvested statement costs little | decide (§7, decision 7) |
| Blaster's `#kind` over a model | several transactions, open question 4 | a model is now planned, and an adapter gives Blaster's machine from it ([state machine](verification-details/state-machine.md#blasters-state-machine)) | M10, with `#bmc`, as tools of search: no result rests on either |
| A blueprint's script as the scope of a UAL property; a consumer of the documents | [statements as Lean modules](verification-details/lean-export.md) | the scope fits with M5's script targets | with M5, or defer |
| A contract of a function for every function it takes (a contract of its argument inside its own), and so obligations of calls inside a function value | [statement semantics](verification-details/prop-semantics.md#call-site-obligations) | a contract generic in the function it takes, proved of every function (M2, item 3), needs no contract of the argument for what the call returns and where it returns | defer |
| The Scala kernel | overview §6.7; phase 4 | no backlog of lemmas calls for it | not planned |
| Refinement inference in the compiler; a counterexample as a runnable Scala test | the August plan, `docs/local/verification/implementation-plan.md` (not in git) | outside the phases of §9 | decide |

## 7. Decisions needed

1. Whether the second axis of §1 (M6 to M10: properties over several transactions, the AMM by
   hand, Lean models, off-chain code, a protocol of several validators, a contract as a state
   machine) is part of this plan, or a plan of its own. Decided 2026-12-17: one plan. The work
   is one sequence, done by the same people, so the milestones of both axes are ordered
   together, in §3.
2. Where the library's contracts live. Decided 2026-11-26: in `scalus-core`, stated with `Spec`
   in the functions' code, as `ensuring` of `Value.eq`, `Value.minus` and `Value.lovelace`
   ([the call rule](verification-details/call-rule.md#the-librarys-contracts)). They are one
   function's each, and a contract of several functions is a chain of them.
3. How an inline function's contract is found. Decided 2026-11-28: by the code around its loop,
   the `ensuring` and the head clauses of an expression whose code is a loop, which are the loop's
   contract and no guarantees of the code it is inlined into (call rule, open question 1). Where a
   function returns is stated in its code too, with `Spec.returnsWhen`.
4. The rewrite of calls on SIR or on UPLC (call rule, open question 2). It blocks M3's items 3
   and 4; G4 needs UPLC.
5. Where mappings are declared: in the verifier, or as an annotation on the function (overview,
   open question 9). It blocks M7.
6. `lean-direct` as a tactic of its own (M9).
7. `scalacheck` and statements harvested from `require`: planned or dropped (§6).
8. A contract of a function that takes a function. Decided 2026-12-09: stated in the function's
   code, of the function it takes, and proved once of every function. Not at each call: a clause
   is of its place, so a theorem of one call's lambda would be cited at the call of another. It
   needs statements of a variable of a function type (M2, item 3). `findUniqueOrFail`'s is proved
   by hand for its list of any length, not for its predicate.
9. How a verifier has the library's theorems (M2, item 4). Decided 2026-12-14: Scalus declares
   the library's statements, in `scalus-verification`'s main code, and keeps their results, in
   the jar; their proofs by hand are in Scalus's Lean library. Every verifier has them. A
   project's verifier reads a library statement's result only where a proof cites it, and takes
   the jar's, with Lean or without; it checks one with Lean only where the jar has no result of
   that statement. A setting, off by default, checks them all again with Lean, for a Scalus that
   someone else built or changed: `SCALUS_LEAN_RECHECK_LIBRARY`, or the plugin's
   `leanCheckLibrary` (M2, item 4, step 3). Rejected: each project proving the
   library's statements and keeping their results itself (every project would need Lean once, and
   check them again at every version of Scalus), and a table of trusted theorems that are no
   statements (a result would not say what it rests on).
10. A variable of a function type. Decided 2026-12-09: any lambda, `Term.Lam body` of any
    `body`, and not any term, as one that fails is no function; a proof by hand of a statement of
    it is of every closure (M2, item 3, steps 2 and 3). A lambda may return a value of no type
    of the function's result, so the variable is one only where it stands for every value, as a
    variable with more values than its type is (2026-12-10). Blaster takes such a statement only where
    no expression of it uses the variable (2026-12-10): it cannot run a closure whose code it does
    not know. Where a statement for Blaster
    needs one later, a table of the function's answers, which the program takes through a
    closure of UPLC that looks its argument up: a run applies the function to a few values only,
    and on them every function gives the answers of some table, with a bridge lemma from closures
    to tables proved by hand once; of a function of data to data only. Not an oracle, a Lean
    function that the machine applies: PlutusCore's machine has no such step, and a new one would
    part Scalus's PlutusCore from upstream's. Blaster's rewrite rules
    (input-output-hk/Lean-blaster#472) give none either: a rule is of every call of a Lean
    function, and that a closure returns given answers is the premise of one statement.
11. A machine's transition function. Decided 2026-12-15: a function with no effect that returns
    what the step asks for, written in direct style, a rule a line as today's cells are. A
    pass over SIR removes the step's context and passes what is asked for in local values
    (proposed 2026-12-19; a monad made by dotty-cps-async's transform is rejected for its cost
    on chain); the chain and the model are that one SIR
    ([state machine](verification-details/state-machine.md#written-in-direct-style)). Rejected:
    the result built by hand (hard to write), and today's calls on `CellContext` with a third
    interpretation for the model (the chain and the model would be two programs, and the
    refinement statement another for each contract). An operation is a method of the step's context, and for one
    inside a lambda the pass makes a second definition of the method the lambda is given to
    (2026-12-19).
12. Where a machine's invariant is stated. Decided 2026-12-15: in Scala, in the machine.
    Changed 2026-12-20: as a function of the first state and the current one to `Boolean`,
    `invariant`, and not as a clause of `Spec` (`Spec.invariant`, 2026-12-15). A machine has
    one invariant, the conjunction of its properties, and the goal of a step assumes the whole
    of it. Rejected: a function to `Prop`, which is no compiled code. A guarantee of one step is
    an `ensures` or an `ensuring` of the transition function. The
    developer who writes the machine must be able to read and to state what it guarantees, and
    Scalus writes the theorem from it. Rejected: in Lean only. Its two goals are statements of the existing language,
    exported to Lean as statements are (2026-12-17). `#bmc` and `#kind` need the machine in
    Lean beside them: the run of the compiled transition function, or Lean's own functions
    with a mapping.
13. Which module has the machine. Decided 2026-12-15: a module of its own,
    `scalus-state-machine`, not published and not under MiMa, which the examples depend on. Once
    the design is stable it is merged into the main API: the machine, its macro and the shapes
    into `scalus-core`, the builders into `scalus-cardano-ledger`, the Lean side into
    `scalus-verification`; then it and `scalus-utxo-cell` are removed
    ([state machine](verification-details/state-machine.md#where-it-lives)). Rejected:
    `scalus-core` from the start (MiMa, and dotty-cps-async as a dependency of every user before
    the design is settled) and `scalus-utxo-cell` (it is to go). Open: whether dotty-cps-async
    can be a dependency of compilation only at the merge (state machine, open question 7).
14. Requirements and reads in a machine's step. Decided 2026-12-16, after a review. A line of a
    step is a requirement, which returns nothing and is recorded in the step's result (who must
    authorize it, before or after a time, a transfer), or a read, which returns a value of the
    step's environment. The validator checks a requirement and the builder makes it hold; a
    read's value the builder must have first, looked up on chain or given by its caller. Both
    are allowed, and a requirement is the usual way to write a rule. A machine speaks of
    authorization, time and transfers, and an encoding realizes them as signatures, a validity
    range and outputs. What is locked is part of the state, so one step's output is the next
    one's input
    ([state machine](verification-details/state-machine.md#requirements-and-reads)). Rejected:
    no reads at all (a contract's logic may need a value), no requirements (the builder would
    need the transaction before the call that says what to build), and a second reading of the
    operations for planning. Refined 2026-12-16: a read is of a fact on chain only, which the
    builder looks up. A choice of whoever acts (who authorizes, when, which variant) is never
    read: the action carries the intention, and the step requires what must hold. An action has
    an encoding, the redeemer by default, or a contract's own pair of functions that reads part
    of the action from the transaction, with the builder checking that what it built decodes to
    the action asked for. Open: observations (state machine, open question 9).
15. The model is general. Decided 2026-12-16: there is no cell in the API. A machine has a
    state of the developer's own type, and its step is a function of a state to a state. An
    encoding assembles the state from the outputs of the contract that a transaction consumes
    and from what the transaction carries, and lays the next state out as the outputs it
    produces: Scalus has the usual ones, and a contract may give its own. Underneath, the
    contract's whole state is a bag of items, each an output with the machine's token; a step
    consumes some and produces some, the rest staying as they are, and a first state and an end
    are steps from nothing and to nothing
    ([state machine](verification-details/state-machine.md#the-general-model-items-and-local-steps)).
    The machine of one item is built first, with the API of the general one. Open: a step that
    spends several items runs the script once for each; facts of the whole state; the chain's
    side for a bag.
