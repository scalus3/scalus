# A contract as a state machine

How to write a contract once, as a state, its actions and a transition function, so that its
validator and its transaction builder come from that one definition, and an invariant stated
beside it and proved of one step holds of every sequence of transactions the validator accepts.

Status: proposed, 2026-12-15, and revised to 2026-12-17. Nothing of it is built but what
[What exists](#what-exists) lists. Its place in the plan is
[M10](../verification-plan.md#m10-a-contract-as-a-state-machine-closes-phase-3b), phase 3b of
[the overview](../verification-overview.md#9-plan).

It joins three notes. [Several transactions](multi-transaction.md) has the thread and its lemma,
over the compiled validator. [Protocol steps](protocol-steps.md) has the claim and the guard of one
step, and their Lean model. `scalus-utxo-cell` generates a validator and a builder from one
transition function. This note answers open questions 3 and 4 of the first and open question 1 of
the second.

## Why

The vesting theorem of every thread (`LinearVesting.Proofs.Thread`) is written by hand, by someone
who knows the thread: its author chose `ownInput`, `continuing` and `accepted`, stated the two
guarantees as hypotheses of the form the induction needs, and did the induction. A developer of a
contract should not need any of that.

- **The developer should not see `Thread`.** A thread is how the chain runs a contract. The
  developer thinks of a state and of what changes it.
- **Each invariant is a new induction.** With a machine, the induction is done once, and an
  invariant needs two goals of one step each.
- **A step's goal over the validator is the costliest check there is**
  ([protocol steps](protocol-steps.md#why)). Over a model it has no CEK machine and no script
  context in it.
- **Blaster's `#bmc` and `#kind` need a state machine.** They search and prove over
  `Blaster.StateMachine`, which has no ledger in it. A model is what they can run on.
- **`scalus-utxo-cell` has the definition already**: `transition(state, action, ctx)`, from which
  it makes the validator and the builder. A third reading of it, in Lean, is missing.

## Three layers

The same contract is described three ways, and two proofs join them.

```
 the machine    a state, an action, a step        what the developer writes, and what an
                                                  invariant is stated and proved of
      ▲  refinement: an accepted transaction is a step of the machine
      │              one statement for each contract, of one transaction
 the validator  one transaction: accept or reject   generated from the machine

 the chain      a sequence of transactions, each spending what the one before left
      │              exists: ScalusProofs.Thread
      ▼  simulation: where every transaction is a step, the sequence is a run of the machine
                     one lemma, for every contract
 the machine    a run: a first state, and steps
```

Read as an argument:

1. The validator accepts only steps of the machine (refinement, for each contract).
2. So a sequence of accepted transactions is a run of the machine (simulation, once).
3. So what is proved of every run of the machine holds of every such sequence.

| Who | Writes |
|---|---|
| the developer | the state, the actions, `step`, the invariant, and where Blaster does not close a goal, its proof |
| Scalus, for each contract | the validator, the builder, an invariant's two statements, the refinement statement, the theorem of every thread |
| Scalus, once | `Machine`, `Reach`, the induction, the simulation lemma, the usual encodings, the adapter to Blaster |

The thread stays, inside the library. A theorem of the machine alone says that the invariant
holds of the machine's runs. That a sequence of transactions is such a run has the ledger's link
as its hypothesis (fact 1 of [several transactions](multi-transaction.md#what-the-chain-adds)),
and `Thread` is the definition of that link. A state is tied to an output by the encoding's
`assemble` ([how a state is on chain](#how-a-state-is-on-chain)), which Scalus has for the usual
encodings, so a developer writes no thread and no mapping to one. They read `Thread` only in the
statement of the final theorem, as what "every sequence of transactions" means.

## The general model: items and local steps

Proposed 2026-12-16. The model is not one cell. A cell, one output in and at most one out, is its
simplest case.

There are two levels, and the developer writes at the upper one only.

**On chain, the contract's state is a bag of items.** An item is one output of the contract: its
data and what it holds. An auction has one item. An order book has an item for each order. A
pool with a batcher has the pool and the orders, items of two kinds. Nobody writes this level:
it is what the chain has.

**A step is local.** A validator sees its own transaction: the items it spends and the items it
makes. It does not see the contract's other outputs. So a step works on the part of the state
that its transaction touches.

**The developer writes a `State`, and no item.** `State` is the developer's own type, a case
class that compiles to Plutus as a datum's type does: what a step needs to know. The auction's
is `AuctionState`. Vesting's has its configuration and what is locked. A batcher's has the pool
and the list of the orders it takes. An encoding assembles it from the items the transaction consumes and from
what the transaction carries, and lays the state a step returns out as the items the transaction
produces ([how a state is on chain](#how-a-state-is-on-chain)). The step is a function of the
state alone:

```
the state assembled from the items consumed, the action, what is observed
    →  the next state, laid out as the items produced; the requirements; the transfers
```

The whole state of the contract changes by the frame rule: what is not consumed stays.

```
the state before = consumed + rest
the state after  = produced + rest
```

| A step | Consumes | Produces |
|---|---|---|
| a bid, a withdrawal (one cell) | 1 | 1, or 0 at the end |
| a new instance | 0 | 1 |
| an order placed | 0 | 1 order |
| a batch | the pool and N orders | the pool, with transfers to N users |
| a split, a merge | 1, many | many, 1 |

- **[SM-G1]** A machine's step is a function of a `State`, to a `State`. There is no type of a
  cell in the API. How many items a state is assembled from, and how many it is laid out as, is
  the encoding's, and none is fixed by the framework.
- **[SM-G2]** A first state and an end are no special cases: a step that consumes nothing makes
  an item, and a step that produces nothing ends one.
- **[SM-G3]** An item is an output that the machine made. Anyone can make an output at a script's
  address without the script running (fact 3 of
  [several transactions](multi-transaction.md#what-the-chain-adds)), so an item carries a token
  that only a step of the machine mints, and an output without it is no item. Minting is then
  part of the machine: the mint policy runs the steps that produce items from nothing.
- **[SM-G4]** An item has a kind where a machine has several, as a pool and an order: the data
  type is a sum, or each kind has its token name.

**In Lean**, there are the same two levels. The machine is over the developer's state, and what
a transaction may do to items is derived from it through the encoding:

```lean
/-- A machine over the developer's state, and how a state is assembled from items. -/
structure Encoded (Item S I O : Type) where
  eval : S → I → Option (Step S O)      -- the machine's step, as in "the model in Lean"
  assemble : List Item → Option S       -- none: these items are no state

/-- The consumed items assemble to a state, the machine steps, and the produced items assemble to
    the state the step leaves; none is produced at the end. -/
def Encoded.rule (E : Encoded Item S I O) (consumed : List Item) (i : I)
    (produced : List Item) (o : O) : Prop :=
  ∃ s r, E.assemble consumed = some s ∧ E.eval s i = some r ∧ r.out = o ∧
    (match r.next with
     | some s' => E.assemble produced = some s'
     | none => produced = [])

/-- A step of the contract's whole state, a list of items up to their order: the frame rule. -/
inductive BagStep (E : Encoded Item S I O) : List Item → List Item → Prop
  | mk : s.Perm (consumed ++ rest) → E.rule consumed i produced o →
      BagStep E s (produced ++ rest)
```

`rule` is a relation and no function: the validator does not lay a state out, it checks that what
was produced assembles to the step's state ([SM-E2]).

An invariant of the developer's state, kept by the machine's step, holds of what a rule produces
(`state_invariant`). An invariant of the contract's whole state follows from a goal of one rule,
with the frame proved once for each shape of invariant:

```lean
-- of every item: a rule keeps it of what it produces, given it of what it consumes
theorem every_item (P : Item → Prop)
    (keeps : ∀ consumed i produced o, (∀ x ∈ consumed, P x) →
      E.rule consumed i produced o → ∀ x ∈ produced, P x) :
    (∀ x ∈ s0, P x) → Reach E s0 s → ∀ x ∈ s, P x
```

Built in Scalus's workspace (a spike, 2026-12-16), on Lean's own axioms. A conserved total, as
"the sum of what the items hold stays", was built of an earlier form of the rule, and is to be
built again of this one.

**What is hard**, and not designed yet:

- **One step, several runs of the script.** A transaction that spends N items runs the script N
  times, once for each. The encoding has to check the step once, and to leave no item spent
  without it: one output must not satisfy the checks of two inputs.
- **A fact of the whole state**, as "there is one pool". No step sees it. A token minted once
  says it, so it is a statement of the mint policy.
- **The chain's side.** `ScalusProofs.Thread` is of one output spent and one left. A bag needs
  the transactions of a contract with the outputs each spends and makes, and that an output is
  spent once (fact 4).
- **The shapes of invariants.** Of every item and of a total are two. An invariant that relates
  two items, as a pool to its orders, needs a goal of its own.

The machine of the first examples has a state that one item holds: the auction, the counter,
vesting. Its chain's side is `ScalusProofs.Thread`. The API, requirements, reads, the macro,
`Spec` clauses, the encodings of the state and of the action, `Machine` with `eval`, and the
adapter to Blaster are the same for a state of many items.

## The definition in Scala

```scala
// @Compile: the validator, the builder and the model are this code
trait StateMachine[P, S, A] {
    def init(p: P, s: S): Boolean                              // a first state
    def step(p: P, s: S, a: A, env: Env): Option[Step[S]]      // None: rejected
    def invariant(p: P, first: S, s: S): Boolean = true        // what holds of every state
}

case class Step[S](next: Option[S], requires: List[Requirement], transfers: List[Transfer])   // next = None: the end
enum Requirement { case AuthorizedBy(who: PubKeyHash); case Before(t: PosixTime); case After(t: PosixTime) }
case class Env(...)                              // what a step observes on chain: see "requirements and reads"

// in the auction's machine: what holds of every state it reaches from the state `first`
override def invariant(p: Params, first: AuctionState, s: AuctionState): Boolean =
    first.seller === s.seller && first.auctionEndTime === s.auctionEndTime
```

- **[SM-1]** `step` is a function with no effect: of the parameters, the state, the action and
  what it reads (`Env`), to what the step asks for (`Step`). No `ScriptContext` and no `Value` in
  it, as a claim has none ([ST-1](protocol-steps.md#the-step-in-scala)).
- **[SM-1a]** `S` is the developer's `State`, and no cell. It has what a step needs, and the
  encoding assembles it: from a datum, from what an output holds, from several outputs, from
  what the transaction carries. A state is not the datum alone
  ([a state and a thread](multi-transaction.md#a-state-and-a-thread)): where a step needs what
  is locked, as vesting's does, the state has it as a field, assembled from the value. What a
  step leaves is then what the next step is given, so what is locked is tied from one step to
  the next by the state itself, and an invariant can speak of it.
- **[SM-1b]** A machine does not speak of a transaction. A step says who must authorize it, when
  it may happen and what is transferred. A signature, a validity range and an output are how an
  encoding on Cardano realizes them ([how a state is on chain](#how-a-state-is-on-chain)), and
  the machine and its proofs are the same under another encoding.
- **[SM-1c]** A line of a step is a requirement or a read
  ([requirements and reads](#requirements-and-reads)). A requirement returns nothing and is
  recorded in the `Step`. A read returns a fact on chain from `Env`, which the lines after it
  use. A choice of whoever acts is in the action, and is not read.
- **[SM-2]** The validator is not written. It is the shape of the state's encoding, which reads
  the state and the `Env` out of the context, calls `step` and checks the transaction against
  the `Step`: its requirements, its transfers and the output it leaves. No rule is checked
  outside `step` ([ST-3]).
- **[SM-3]** The builder is not written either: it reads the state from the chain, calls `step`
  and builds the transaction that meets the `Step`'s requirements and makes its transfers.
- **[SM-4]** The invariant is stated in Scala, in the machine, as a function of the first state
  and the current one to `Boolean`: `invariant` (decided 2026-12-15 that it is in the machine,
  and 2026-12-20 that it is a function and no clause of `Spec`; plan §7, decision 12). The
  developer who wrote the machine reads and writes what it guarantees where the code is. A
  property over the history of a machine is an invariant of a state that keeps the history
  ([which properties are invariants](multi-transaction.md#which-properties-are-invariants)).
- **[SM-4a]** A machine has one invariant, and several properties are its conjunction, written
  with `&&`. It is compiled code, as `step` is, and a condition as the conditions of `Spec`'s
  clauses are, with the same leaves. The validator does not call it, so it is not in the
  script. It runs: a test on the JVM, and `#bmc`, evaluate it of a state.
- **[SM-4d]** Why one, and not a theorem for each property: a property is often kept by a step
  only where another holds before the step. The goal of a step assumes the whole invariant
  ([SM-7]). The price is that the properties are proved together: nothing is a theorem of every
  state until the step goal of each is closed.
- **[SM-4e]** Not `Prop`: a `Prop` is a value on the JVM that holds SIR, in
  `scalus-verification`, and no compiled function returns one. The verifier takes the
  function as a `Prop` (`Prop.Bool`), as `returnsWhen` takes a `Boolean`. A property that
  needs a quantifier over what is not in the state is a statement written beside the machine,
  with the theorem `invariant` used by hand.
- **[SM-4b]** A guarantee of one step needs no new clause. `step` is a function, and `Spec.ensures`
  and `ensuring` on it say what holds of every step it accepts, as "the highest bid does not
  fall" and "a bid that is accepted transfers the bid before it back to its bidder". It is a contract of `step`,
  proved as a function's is, and through the refinement statement it holds of every transaction
  of a thread, the last one included ([`thread_steps`](#the-model-in-lean)). The pass of
  [SM-11] keeps the clauses at the head of the body and the `ensuring` around it.
- **[SM-4c]** Which of the two a property is: what compares a state with the one before it is a
  guarantee of a step, and what compares it with the first is an invariant. "The highest bid
  never falls" is of a step. As an invariant, `first.highestBid <= c.highestBid`, it would hold
  of bids of 2, then 10, then 5.

`Step` is the claim of protocol steps, the same for every step of a machine, and
`step` is its guard and its claim function in one. That is the guard that recomputes
([two kinds of guard](protocol-steps.md#two-kinds-of-guard)). Where the validator can only check
a result, a root or the result of a search, the action carries it and `step` checks it.

**Today's transition has effects.** `scalus-utxo-cell` writes
`transition(state, action, ctx: CellContext): Option[S]`, and the rules are calls on the context:
`ctx.txInfo.requireSignedBy`, `ctx.txInfo.outputs.add`, `ctx.setContinuingValue`. On chain each is
a check and off chain each is a builder step (`@OnChainSubstitute`). A Lean model needs a
function. `UtxoCellTransition(nextState, outputs)` is half of `Step` already.

### Written in direct style

A `Step` built by hand is hard to write: every rule threads what was read and what is owed. So
`step` is written as today's transition is, a rule a line, and a pass over its SIR makes the function
of it (decided 2026-12-15, plan §7, decision 11; how, proposed 2026-12-19).

```scala
def step(p: Params, s: AuctionState, a: AuctionAction, env: Env) = machine(env) {
    a match
        case Bid(bidder, amount) =>
            requireAuthorizedBy(bidder)
            requireBefore(s.auctionEndTime)
            requireThat(amount > s.highestBid)
            s.highestBidder match
                case Option.Some(prev) => transfer(prev, s.highestBid)
                case Option.None       => ()
            continue(AuctionState(s.seller, Option.Some(bidder), amount, s.auctionEndTime))
        case Close => ...
}
```

The lines are operations with an effect: each adds to what the step asks for, reads `Env`, or
rejects the step. Scala has the effect as it is written. SIR has no effects, so a pass over SIR
gives each line a local value for what is asked for so far (proposed 2026-12-19).

```scala
// what the developer writes                  // its SIR after the pass
requireAuthorizedBy(s.owner)                   val out1 = requireAuthorizedBy(s.owner, out0)
transfer(s.owner, 10)                          val out2 = transfer(s.owner, 10, out1)
continue(s)                                    Step(continue(s), out2.requires, out2.transfers)
```

- **[SM-10]** An operation is a method of the step's context, `StepContext`, which `machine`
  gives to its body as a context parameter. On the JVM the context collects: a requirement and
  a transfer are added to it, a read takes a value of its `Env`, and `requireThat(false)` leaves
  the step, which `machine` returns as `None`. This is what the builder runs.
- **[SM-10a]** In SIR an operation is a call of a function known by its name, with the context
  as its first argument. The plugin compiles a step as it compiles any code: `StepContext` is a
  trait with an on-chain substitute (`@OnChainSubstitute`, as `CellContext` has), so a call of
  its method is a call of a function of `StepContextOps`. No macro rewrites the step, and
  dotty-cps-async is not used.
- **[SM-10b]** `machine(env) { ... }` is `env.runStep(context => ...)`, written inline. `Env`
  extends a trait, `StepRunner`, with a substitute too: on the JVM `runStep` makes the
  collecting context and runs the lines, and in SIR it is a call that the pass finds, and
  that marks a step.
- **[SM-11]** A pass over SIR, `ThreadStepContext`, removes the context. It is a function from
  SIR to SIR in `scalus-state-machine`, and the compiler does not know it. It runs on linked
  SIR, before the compiler's own passes, and the translation to Lean reads the SIR after it, so
  the script and the model are made of the same SIR ([SM-12]). After it the SIR has no effect
  but `Error`: what is asked for is a value, `Out`, passed from one line to the next in local
  values.
- **[SM-11f]** The compiler is taught to run passes it is given (2026-12-21): its options carry
  a list of functions from SIR to SIR, as they carry `uplcOptimizers` for UPLC, and
  `UplcPipeline` runs them at the head of its own. A machine is then compiled as any script
  is, with the options the module gives, and a script with no such pass pays nothing. This is
  a change of `scalus-core`, small and of use beyond machines. Built: `Options.sirPasses` and
  `SirPass`. A program compiled without its pass is refused where it is lowered, with the name
  of the pass (`RemovedByPass`), and gives no script. `Options` is a case class of a package
  under MiMa, and the new field has its three filters. The verifier reads the SIR after the
  passes (`Options.withSirPasses`).
- **[SM-11a]** What has an effect is told by the context. An expression has an effect where a
  context, or a function with an effect, is free in it. A function has one where it is given
  the context: so a step may call a function of the developer's with operations in it, written
  `def payAll(list: List[Transfer])(using StepContext): Unit`.
- **[SM-11g]** The context is not told by its type. A trait with a substitute has the type
  `Data` in SIR, so a variable of the context is like any other of this type. The pass follows
  it from where it is bound: the parameter of the function that `runStep` is given, then the
  parameter of a function that is given it. A context that is left after the pass, kept in
  data or returned, is refused ([SM-11d]).
- **[SM-11b]** The pass, with `out` the local value that is current:

  | Before | After |
  |---|---|
  | `machine(env)(ctx => body)` | `body` with `out0 = Out.empty`; then `Step(value, out.requires, out.transfers)` |
  | an operation that gives nothing back, `op(ctx, args)` | `val out2 = op(args, out)` |
  | a read, `observe(ctx, index)` | `observe(index, env)`, with no new `out` |
  | `requireThat(ctx, c)` | `if c then` the lines after it `else Error` |
  | a call of a function that is given the context, `f(args)(ctx)` | `val out2 = f2(args, out)`, with `f2` its second definition ([SM-11c]) |
  | a function with an effect | it takes `out` after its parameters, and returns the `out` after it |
  | a function with an effect that returns a value | the same, and it returns `Returned(value, out)` ([SM-11h]) |
  | `if` and `match` with an effect in a branch | the lines after it are a local function of its value and of `out`, which each branch calls; at the end of a step each branch has the end itself |
  | an expression with no effect | as it is |

  A value is paired with an `out` only where a function returns both. The lines after a branch
  take the two as two arguments.

  Where operations are inside one expression, as `f(observe(0), observe(1))`, the pass names
  them in SIR's order of evaluation first.
- **[SM-11c]** A function given to a function. In `list.foreach(t => transfer(t.to, t.amount))`
  the function given has an effect, and `foreach` has no context parameter. Linked SIR has the
  definition of `foreach`, and the pass makes a second one from it, in which this parameter is
  a function with an effect: each call of the parameter is threaded as [SM-11b] says, and so is
  the recursion. So no method of a collection is written twice, and none is known to the pass.
  A function that is given the context gets its second definition the same way, with that
  parameter left out. One second definition is made for a function and the places of what it
  is given, whatever the number of its calls. An argument passed by name is a function in SIR,
  and should be threaded the same way: not built, and not tried.
- **[SM-11h]** A function with an effect that returns a value (2026-12-29). It returns
  `Returned[A](value: A, out: Out)`, and the lines after its call take the two with a `match`.
  - *Which functions.* The definition tells, not the call: a function whose declared result is
    `Unit` returns only its `out`, and any other returns the pair. In
    `list.map(x => transfer(to, x))` the function has the result `Unit`, but `map` takes an
    `A => B`, so there it returns the pair.
  - *One pair for all types.* `Returned` has the representation `UplcConstrOnTypeVarRepr`: a native
    `constr` whose value is in the form that generic code uses. So the second definition of
    `map` makes and reads the pair with no knowledge of `B`. With `UplcConstr` the form of the
    value would depend on `B`, and the pair would be rebuilt where concrete code meets generic
    code. A pair written for one type costs 1.5% more to 3% less memory than this one.
  - *A call in the last place stays there.* A function that ends with the call of another returns
    that call as it is, so the recursion of `foldLeft` does not take its result apart to pair it
    again.
  - *No versions written by the developer*, as dotty-cps-async has with `AsyncShift` or a method
    `foreach_async`: the definition is in the linked SIR, and the second one is made from it.
  - *Not built:* versions of the library's functions, written once in the library and put in the
    place of the generated ones. They would gain little. Measured on a list of 20 with a transfer
    for each element: a generic `map` written for the pass costs 1% more memory than the
    generated one, and a generic `filter` 8% less.
  - *The order of the operations* is the one of the function's own definition, on the JVM too:
    the prelude's `map` and `filter` are a `foldRight`, so the last element is first.
- **[SM-11d]** Refused, with a message: a function with an effect that is stored in a value of
  a data type, returned from a function, or given to a builtin or to a function whose definition
  the SIR does not have. The pass cannot follow where such a function is called. Refused in
  the version that is built, and to be added: a read in a function outside the step, and an
  operation under `&&`, `||` or a lazy value.
- **[SM-11e]** A step that is rejected is `Error` in SIR. On chain it fails the script, which is
  what a validator does with a step it rejects, and no `Option` is built or matched at a line.
  The version that is built still makes one `Some` at the end of a step, so that `step` keeps
  its type for the code that calls it. The model
  takes `Error` as the translator to Lean reads it in any code; whether `step` in Lean is then
  a function to `Option` is open (question 13).
- **[SM-12]** The chain and the model are one SIR, the one after the pass. The JVM runs the
  Scala code with the collecting context ([SM-10]). So the operations have two implementations:
  the functions the pass calls, and the context's methods on the JVM. They are a line each, and
  are tested against each other: the compiled script is given the JVM's result and must accept
  it and no other, as the spike's tests do.
- **[SM-13]** `requireThat` is the operation that rejects. On the JVM a step that it rejects
  still returns, with `None`, and so does one whose read finds nothing.
- **[SM-13a]** It is not named `require`. `scala.Predef` and the prelude each have a `require`
  that throws, and a step that called one of them by mistake would compile. On the JVM the
  builder would then throw where it should return `None`. The collecting context catches only
  what an operation throws, so this is also what any other code that fails does, as `head` of an
  empty list.

**Why not a monad.** Two forms with a monad were built first (2026-12-17 to 2026-12-19), in
`scalus-state-machine`, both with dotty-cps-async's transform of the body to `flatMap`, `map`
and `pure`.

- **[SM-14]** Rejected: the monad kept in the SIR, as compiled functions. The effects are then
  values and the translator to Lean has a monad to map, but each line is a closure and builds a
  value, and the script costs from a half more to nearly twice ([SM-14b]). A method that takes
  a function with an operation needs a second form written by hand (`foreach_async`).
- **[SM-14a]** Rejected: the monad removed by a second pass of the macro, over Scala trees. It
  gave the local values this design has, but the macro had to know each form of control and
  each method that takes a function, and replaced the call of `foreach` by a loop written for
  it. SIR is the smaller language, and has the definitions of the library's functions.
- **[SM-14b]** The cost measured on the spike's two machines (2026-12-19). Each number is a
  whole test script, which also decodes its arguments and compares the result as data, so a
  step alone differs by more.

  | Script, action | Monad kept: memory, CPU | Monad removed: memory, CPU | The pass: memory, CPU |
  |---|---|---|---|
  | counter, size in bytes | 722 | 575 | 255 |
  | counter, `Increment` (no operation) | 23047, 8.3M | 13543, 5.3M | 14603, 5.8M |
  | counter, `Decrement` | 38640, 13.1M | 20292, 7.4M | 15504, 6.0M |
  | counter, `Reset` | 37833, 12.8M | 19885, 7.2M | 15497, 5.9M |
  | pool, size in bytes | 1382 | 1510 | 673 |
  | pool, `Deposit` | 90957, 31.8M | 56285, 21.3M | 39841, 15.7M |
  | pool, `PayAll` (a loop of two) | 95973, 31.0M | 57645, 19.5M | 38809, 13.1M |
  | pool, `Adjust` | 69202, 23.6M | 39750, 14.7M | 25534, 9.8M |

  The last column is the pass of [SM-11], measured 2026-12-21 on the same scripts and inputs.
  It costs least but for a step with no operation, where it is a tenth above the second
  column: `Out` is made at the start of every step.
- **[SM-14c]** Not taken now: a requirement checked on chain where it is written, with no
  record of it, as today's cells do. It would cost least. Only a transfer needs a value passed
  on, since two transfers to one receiver must be added before they are compared with the
  outputs. But the script and the model would then be two readings of the operations, and the
  mapping between them a statement to prove for each. To be weighed when the cost of the record
  is measured against today's cells (step 3).

**What is new against `UtxoFlow` and today's cells.** A cell's rules are calls on `CellContext`,
which on chain are checks of the transaction (`@OnChainSubstitute`) and off chain are steps of
the builder. The context here is the same idea with one change: on chain it is not the
transaction but the record of what is asked for, and a pass makes it a value.

### Requirements and reads

Proposed 2026-12-15, settled 2026-12-16 (plan §7, decision 14).

A line of a step is one of two kinds, told apart by what it gives back to the code.

- **A requirement** gives back nothing: `requireAuthorizedBy(bidder)`, `requireBefore(t)`,
  `transfer(prev, amount)`. The lines after it run the same whatever the transaction has. It is
  recorded in the `Step`.
- **A read** gives back a value that the lines after it use: `val price = observe(oracle)`. The
  value is in `Env`, an input of `step`.

| | A requirement | A read |
|---|---|---|
| the validator | checks that the transaction meets it | takes the value from the transaction |
| the builder | makes the transaction meet it | must have the value before it calls `step` |
| the model | part of the step's result | part of the step's input |

A requirement costs the builder nothing: it calls `step` and does what the result says. A read
does: its value comes before the call. So what may be read is what the builder can find first.

- **A fact on chain**, as an oracle's price or another contract's state, is read. The builder
  looks it up. `Env` holds such observations only.
- **A choice of whoever acts**, as who authorizes the step, when, and which variant of it, is
  never read. When the builder runs, no transaction exists to read it from. The action carries
  the choice, and the step requires what must hold of it:

```scala
case CloseBySeller => requireAuthorizedBy(s.seller); …      // and not: if isAuthorizedBy(s.seller) then … else …
case CloseByWinner => requireAuthorizedBy(winner); …
```

The caller of the builder picks the action. The builder runs `step` and learns who must sign.
The validator runs the same branch and checks it. In the model the branch is in the step's
input, and a proof can speak of it. Where the action should not grow in the redeemer for it, its
encoding reads the choice from the transaction ([SM-A2]).

Today's `OffChainCellContext` keeps the builder out of the same circle the same way: off chain
each rule is recorded, not tested.

**In the words of the machine.** A requirement and a read are named for what they mean, and an
encoding says how it realizes each ([SM-1b]):

| The machine | The encoding of a cell on Cardano |
|---|---|
| authorized by a key | the key's signature on the transaction |
| before a time, after a time | the end, the start of the validity range |
| a transfer of an amount to an address | an output that pays it |
| the next state | the outputs its encoding lays out, with their data and what they hold |
| an observation | a reference input, by its datum |

**In the model**, `Env` is part of the step's input, and any value: the model takes nothing of one
step's `Env` for the next one's. That allows more runs than the chain has, so a safety theorem
stays sound, and a theorem can assume of an observation only what is stated of it, as that an
oracle's datum is well formed. Whether a price is right is outside the machine.

Rejected: a read of a choice, with the caller of the builder giving its value (a second way to
pass the intention, beside the action); and a second reading of the operations, for planning
(the chain and the builder would run two programs, against [SM-12]).

To be designed with the first contract that needs one: what `Env` has of observations, and how a
step names what it observes so that the builder can find it (open question 9).

**`Value`.** An amount in a state and a transfer's amount are integers of lovelace here. Lean's model of UPLC has
no `Value` builtins until the pin moves (plan, M5), and a `Value` in `step` would put them into
the model. A machine of native tokens has each quantity it needs in its state, as the AMM's
claim has `held0` and `held1`.

## How a state is on chain

The machine does not say where its state lives. An encoding does, with two functions, as an
action's has ([below](#how-an-action-is-on-chain)).

```scala
trait StateEncoding[S] {
    def assemble(items: List[Item], tx: TxView): S     // a state, from outputs of the contract and what the transaction carries
    def layOut(s: S): List[Item]                       // the outputs that hold a state
}
```

- **[SM-E1]** `assemble` makes a `State` of the items a transaction consumes: of one datum, of a
  datum and what its output holds, of several outputs of several kinds. It may use what the
  transaction carries beside them, as a state too large for a datum that the datum has the hash
  of and the redeemer the whole.
- **[SM-E2]** On chain the shape assembles the state from the items the transaction spends, runs
  `step`, and assembles a state from the items the transaction makes: that state must be the
  step's `next`. So the validator uses `assemble` on both sides and never `layOut`.
- **[SM-E3]** The builder assembles the state from the outputs it finds on chain, runs `step`,
  and lays `next` out as the outputs of the transaction. The two functions must agree: what
  `layOut` makes, `assemble` reads back as the same state. The builder checks it of each
  transaction it builds, and a property test states it, as for an action ([SM-A3]). A safety
  proof does not need it ([SM-E2]).
- **[SM-E4]** Scalus has the usual encodings, and a contract may give its own.

| Encoding | The state is assembled from | Its thread | The origin |
|---|---|---|---|
| a beacon cell (`scalus-utxo-cell` today) | the datum of the one output that holds the cell's token | `ScalusProofs.Thread` | the mint policy checks `init`: a statement |
| a datum and a value (vesting) | the datum and the lovelace of the one output of the script the transaction spends | `ScalusProofs.Thread` | a premise of the theorem |
| items with a token (an order book, a batcher) | several outputs, of one kind or more ([the general model](#the-general-model-items-and-local-steps)) | a new one, of the outputs each transaction spends and makes | the mint policy runs the steps that make items |

The first two assemble a state from one item and fit the thread as it is. They come first. The
third is the general case (step 9).

## How an action is on chain

An action is a value of the machine, and what the caller of the builder asks for: the
intention. It says which branch of `step` to take. How it travels in a transaction is an
encoding too, of two functions.

```scala
trait ActionEncoding[A] {
    def decode(redeemer: Data, tx: TxView): A            // on chain: which action is this transaction?
    def encode(a: A): (Data, List[Requirement])          // off chain: this action, as a transaction's parts
}
```

- **[SM-A1]** By default the action is the redeemer, as in today's cells.
- **[SM-A2]** A contract may give its own encoding, to keep the redeemer small. `decode` may read
  the transaction: a close by the seller and a close by the winner can be told apart by who
  signed, with nothing in the redeemer. That reading is before the step, and `step` has none of
  it ([requirements and reads](#requirements-and-reads)).
- **[SM-A3]** The two functions must agree: a transaction built for `a` decodes to `a`. A close
  built for the winner that the seller signs too would decode as the seller's. The builder
  checks it of each transaction it builds, by `decode` on the result, and fails where the
  action differs. A property test states it of generated actions.
- **[SM-A4]** A safety proof needs no such agreement. The validator runs `step` on what `decode`
  returned, and the model's input is that value: `input : Context → I` of `Refines` is `decode`.

An intention may be more than an action: "bid a tenth above the highest bid" becomes
`Bid(bob, 11)` by code off chain, outside the machine
([what stays outside the step](protocol-steps.md#what-stays-outside-the-step)).

## The model in Lean

```lean
structure Step (S O : Type) where
  next : Option S                   -- none: the end
  out : O                           -- what the step asks for: the requirements and the transfers

structure Machine (S I O : Type) where
  init : S → Prop
  eval : S → I → Option (Step S O)  -- none: rejected

def Machine.step (M : Machine S I O) (s : S) (i : I) : Option S := (M.eval s i).bind (·.next)

/-- The states a machine reaches from the first state `s0`. -/
inductive Reach (M : Machine S I O) (s0 : S) : S → Prop
  | first : M.init s0 → Reach M s0 s0
  | next (s : S) (i : I) (s' : S) : Reach M s0 s → M.step s i = some s' → Reach M s0 s'

theorem invariant (M : Machine S I O) (inv : S → S → Prop)
    (first : ∀ s0, M.init s0 → inv s0 s0)
    (step : ∀ s0 s i s', M.init s0 → inv s0 s → M.step s i = some s' → inv s0 s') :
    ∀ s0 s, Reach M s0 s → inv s0 s
```

`S` is the `State`, `I` the action with `Env`, and `O` the requirements and the transfers. The invariant has the first
state as a parameter, as vesting's needs
([an invariant has the thread's first state as a parameter](multi-transaction.md#an-invariant-has-the-threads-first-state-as-a-parameter)).

- **[SM-5]** The model is `Machine`, Scalus's own structure, and not `Blaster.StateMachine`
  ([below](#blasters-state-machine)).
- **[SM-5a]** The model has two functions. `eval` is the Scala `step`, with its whole result, and
  the mapping and the refinement statement are of it. `step` is `eval` with only the state it
  leaves, and `Reach` and the invariants are of it. With one function of type `S → I → Option S`,
  the model would drop the requirements and the transfers, and take the end for a rejection: no mapping
  could tie it to the Scala function, and no guarantee of a transfer would reach a thread.
- **[SM-6]** The model's types are those `LeanTypes` writes of the Scala types ([ST-8]), and its
  `eval` has the argument order of the Scala `step` ([ST-5]).
- **[SM-7]** The invariant is proved by `invariant`, with its two goals of one step each, and no
  induction in either. Scalus writes the two from the function `invariant`, as statements of
  the language that statements are written in today, of states and actions and no script
  context. `inv` is the whole function, and `part` is one operand of its `&&` at the top:
  the verifier writes the two for each `part`, named by its place, so that a goal that fails
  names the property. The goals of all the parts together are the two goals of `inv`.

```scala
// first: a first state satisfies it
forAll((s0: S) => init(p, s0) ==>: part(s0, s0))
// step: a step keeps it, where the whole invariant held before
forAll((s0: S, s: S, a: A, env: Env) =>
    (init(p, s0) && inv(s0, s) && stepsTo(p, s, a, env, s1)) ==>: part(s0, s1))
```

- **[SM-7a]** The two are statements as any other (decided 2026-12-17). They are lowered and
  written into the workspace as Lean modules, each with its `statement` and its `proved`
  ([statements as Lean modules](lean-export.md#a-statement-as-a-lean-module)); `blaster-uplc`
  proves them over the compiled `step` and the compiled `invariant`, or a proof by hand does, checked
  by `lean-manual`. Nothing is written in Lean for an invariant, and no function is mapped.
- **[SM-7b]** The machine's `eval` in Lean is then the run of the compiled `step`, as the
  statements' lowering has it, and the theorem of every run takes the two `proved` as the
  hypotheses of `invariant`. A lemma gives them in that form from a statement in the form of
  its lowering: the lemma from a statement of
  [several transactions](multi-transaction.md#steps), step 4.
- **[SM-7c]** `#bmc` and `#kind` need the machine in Lean: a `step` that Lean can run from one
  depth to the next ([below](#blasters-state-machine)). There are two forms of it. The run of
  the compiled `step` is one, which the export gives with nothing more written: each depth is
  then a symbolic run of the CEK machine, and what that costs is to be measured. A `step` of
  Lean's own functions is the other, with `step` and `invariant` mapped to the compiled ones:
  its goals have no CEK machine in them, and it is also what a step with a loop needs, and an
  invariant that Blaster does not close over a symbolic run.

```lean
theorem auction_invariant : ∀ s0 s, Reach auction s0 s →
    s0.seller = s.seller ∧ s0.auctionEndTime = s.auctionEndTime :=
  invariant auction _ (by blaster) (by blaster)

theorem auction_seller_stays : ∀ s0 s, Reach auction s0 s → s0.seller = s.seller :=
  fun s0 s r => (auction_invariant s0 s r).1
```

The theorem of every state is one, of the whole invariant, and a property is a part of it.

- **[SM-7d]** A `step` of Lean's own functions is a translation of the SIR of the Scala `step`,
  and of the SIR of `invariant` (decided 2026-12-17). Nobody writes it by hand. The
  translator is the one of [function mappings](function-mappings.md#one-translator-for-both)
  (B2, and A3 for compiled code), which is designed and not built. From SIR and not from UPLC:
  SIR has the types, the case classes and the matches, which become Lean's `structure`s,
  `inductive`s and `match`, and a recursion that is a `def` with a measure; UPLC has none of
  them left, and a Lean function made of it would be the run of the CEK machine again. What
  the translator reads is the SIR after the pass of [SM-11]: local values and matches, with no
  monad and no effect but `Error`.
- **[SM-7e]** The translation is tied to the compiled code by a mapping, proved by `blaster-uplc`
  (A1): the Lean function equals the run of the compiled one. With it the translator is not
  trusted. Without it a theorem over the translation rests on the translator, and says so.

**Refinement and the two lemmas**, for the encodings that use `ScalusProofs.Thread`:

```lean
/-- An accepted transaction is a step of the machine, with its whole result: the state it leaves,
    or none, and what it owes, which the transaction meets. -/
def Refines (t : Thread.Steps Output Context) (M : Machine S I O)
    (decode : Output → S) (input : Context → I) (meets : Context → O → Prop) : Prop :=
  ∀ c, t.accepted c → ∃ r, M.eval (decode (t.ownInput c)) (input c) = some r ∧
    r.next = (t.continuing c).map decode ∧ meets c r.out

theorem thread_reaches (refines : Refines t M decode input meets)
    (h0 : M.init (decode o)) (h : Thread t o cs) :
    ∀ c ∈ cs, Reach M (decode o) (decode (t.ownInput c))

theorem thread_steps (refines : Refines t M decode input meets)
    (G : S → S → I → Step S O → Prop)
    (g : ∀ s0 s i r, Reach M s0 s → M.eval s i = some r → G s0 s i r)
    (h0 : M.init (decode o)) (h : Thread t o cs) :
    ∀ c ∈ cs, ∃ r, G (decode o) (decode (t.ownInput c)) (input c) r ∧
      r.next = (t.continuing c).map decode ∧ meets c r.out
```

`thread_reaches` is the simulation lemma: `Thread.invariant` with `Reach` as the invariant. With
`invariant` above, every invariant of the machine holds of the input of every transaction of
every thread from a first state of `init`.

`thread_steps` is for a guarantee of one step ([SM-4b]): what holds of every result of `eval` from
a state the machine reaches holds of every transaction of a thread, with what the transaction
meets of it. The last transaction is among them, which leaves no state: "at the close the seller
is paid" is such a guarantee. `G` may assume an invariant, through `Reach`.

`decode` is the encoding's `assemble`, of an output: the whole state, with what it has of the
output's value. The ledger's link says that the next transaction spends that output, so the state
a step leaves is the state the next step is given.

## The ties

| Scala | Lean | Tie | Rests on |
|---|---|---|---|
| `step`, compiled | `M.eval` | its run, as a statement's lowering has it ([SM-7b]); or a [function mapping](function-mappings.md) to a Lean function ([SM-7c]) | Lean's model of UPLC; with a mapping, Blaster and Z3 too |
| the validator | `Refines` | the refinement statement, of one script context | the same |
| the transactions of a thread | `Reach` | the simulation lemma | the kernel |
| `invariant`, compiled | the invariant | `invariant`, with its two goals as statements, by `blaster-uplc` or by hand | Blaster and Z3, or the kernel |
| a clause of `step` | a guarantee of `M.eval` | the contract of `step`, and `thread_steps` | Blaster and Z3, and the kernel |
| the builder | `M.eval` | the same source ([B1](function-mappings.md#b1-the-same-source-compiled-for-the-proof)) | the JVM agreeing with UPLC |

**The refinement statement** is the first decomposition statement of
[protocol steps](protocol-steps.md#the-ties), "the guard is necessary", for every action at once:

```scala
forAllData[ScriptContext](ctx =>
    succeeds(validator, ctx.toData) ==>:
        (step(params, assemble(consumed(ctx), ctx), decode(ctx), envOf(ctx)) match
            case Option.Some(r) => r.next === assembled(produced(ctx), ctx) && meets(ctx, r.requires, r.transfers)
            case Option.None    => false)
)
```

It is `Refines`, of the whole result: the state the transaction leaves or that it leaves none, the
requirements and the transfers.

The validator is generated, so the statement has one form for each encoding, and Scalus writes it.
It ranges over script contexts, the costly kind, and is proved with calls as unknowns: the
validator's call of `step` and the statement's are one call, and so one unknown, and the
statement is about the shape alone. It needs the contracts of the library's walks that the shape
uses, as the lookup of the own input and of the output it leaves (plan, M2). Where it holds of
`step` as an unknown, the shape's part could be proved once for the encoding and not for each
contract (open question 4).

**The second decomposition statement**, "the guard is sufficient", is what liveness needs: a step
the model takes is a transaction the validator accepts. It is not part of an invariant.

## Blaster's state machine

`Blaster.StateMachine α β` has `init : α → β`, `next : α → β → β`, `assumptions` and `invariants`
of an input and the state it gives. `#bmc` searches for a run that breaks the invariants, to a
depth. `#kind` proves them by k-induction. Both print a verdict and add nothing to Lean's
environment: no theorem can cite one.

It is not the model, for four reasons:

- `next` is total: a rejected step has no place in it.
- `init` is a function of the first input: a premise on the first state is not.
- `assumptions` see the new state only: that the step from the state before was accepted must be
  kept in the state.
- A verdict is no theorem.

An adapter, written once, gives a Blaster machine from a `Machine` and an invariant:

```lean
structure Run (S : Type) where (first cur : S)

def Machine.toBlaster (M : Machine S I) (inv : S → S → Prop) : StateMachine (S × I) (Run S) where
  init i := ⟨i.1, i.1⟩                      -- an input carries a candidate first state
  next i st := match M.step st.cur i.2 with
    | some s' => ⟨st.first, s'⟩
    | none => st                            -- rejected: the state stays
  assumptions _ st := M.init st.first
  invariants _ st := inv st.first st.cur
```

- **[SM-8]** `#bmc [M.toBlaster inv]` and `#kind [M.toBlaster inv]` are tools of search. `#bmc`
  gives a run from a first state that breaks an invariant, before a proof is tried. `#kind` at a
  depth above 1 says whether the invariant holds where its one-step goal fails, and so whether to
  look for a stronger one. No result rests on either.
- **[SM-9]** Scalus writes the two commands into the model's module, once, for the whole
  invariant.
- **[SM-9a]** They step a machine in Lean, in one of the two forms of [SM-7c]. The run of the
  compiled `step` is tried first, on the counter (step 4). Without either, the search is a
  counterexample of an invariant's step statement: one step from a state that satisfies the
  invariant, which may be a state no run reaches.

## What a theorem then says

For the auction, an invariant: "in every thread of the auction's cell from a first state the mint
policy accepted, the seller and the end time stay the same". And a guarantee
of a step: "no transaction of such a thread lowers the highest bid". Each rests on what the plan's G1 lists:
Blaster and Z3, for the refinement statement and for the invariant's two statements or the
step's contract; the call rule, for the refinement statement; Lean's model of UPLC; the kernel
for the two inductions; and the premises printed with it, the ledger's link among them. It is
about the programs compiled for the proof, not the published bytes, until M5. A theorem over a
`step` of Lean's own functions rests on its mapping too ([SM-7e]).

## What stays outside

- **Time.** A machine's step requires that it is before or after a time, and no step orders the
  times of two steps (fact 2). An invariant that speaks of a time needs that it holds at a later
  time too, a statement of its own, as vesting's `does_not_decrease`.
- **Liveness.** From a state, some step is accepted: `∃` over inputs, and the second decomposition
  statement.
- **Several machines in one transaction**, and a machine of several validators
  ([protocol steps](protocol-steps.md#what-stays-outside-the-step)).
- **Contention.** Two transactions that spend one state.
- **The cost of a step on chain.** A `Step` built and then checked costs more budget than checks
  written inline, as today's cells have them ([SM-14c]). To be measured against today's cells
  (step 3).

## Where it lives

Decided 2026-12-15 (plan §7, decision 13), in two stages.

1. **A module of its own, `scalus-state-machine`**, package `scalus.statemachine`: not published,
   and not under MiMa, while the design changes. `scalus-examples` depends on it, as it does on
   other modules that are not published, so the examples can be written as machines from the
   start. It takes from `scalus-utxo-cell` what it needs: the beacon cell's shape.
2. **Merged into the main API**, once the counter, the auction and vesting are machines and the
   design has stopped changing:

   | Part | Goes to |
   |---|---|
   | `StateMachine`, `Step`, the encodings of a state and of an action, the step's context and its operations, the encodings' shapes, and the pass of [SM-11] | `scalus-core` |
   | the encodings' builders | `scalus-cardano-ledger`, which has `TxBuilder` |
   | the Lean model, the refinement statement, the theorem of every thread | `scalus-verification` |

   `scalus-state-machine` and `scalus-utxo-cell` are then removed. Nothing outside
   `scalus-utxo-cell` uses it today.

The verification code uses `scalus-verification`, which knows nothing of machines. It is JVM
only, so until the merge that code is in the JVM part of `scalus-state-machine`, or in the tests
of the examples, as vesting's is.

Not `scalus-core` from the start: it is under MiMa, and the design is not settled. One change
of `scalus-core` comes before the merge: the passes the compiler is given ([SM-11f]). Not `scalus-utxo-cell`:
the name says how one encoding keeps a state, and the module is to go.

## What exists

- `ScalusProofs.Thread`: `Steps`, `Thread`, `invariant`, `property`.
- `scalus-utxo-cell`: `CellValidator`, `UtxoCellLib.transitionSpend` and `transitionMint` (the
  beacon cell's shape), `UtxoCellDef` (its builder), `UtxoCellTransition`, and the auction and
  the counter as examples.
- `LeanTypes`, calls as unknowns, contracts as premises, `forAllData[ScriptContext]`.
- A spike of this note's Lean (2026-12-15), not in the repository: `Machine`, `Reach`,
  `invariant`, `thread_reaches` over `ScalusProofs.Thread`, and `toBlaster`, built in Scalus's
  workspace; and, after a review, `eval` with `Step`, `Refines`, `thread_reaches` and
  `thread_steps`, whose only axiom is `propext`. On a counter of two actions, `#bmc` to depth 5
  and `#kind` to depth 3 take `[counter.toBlaster inv]` as written and pass, and `#bmc` on a wrong
  invariant gives a run of four steps. The counter's state is a `Nat`: what a state of a datum's
  type, with a result of requirements and transfers, costs is not known.
- A spike of the `machine` macro (2026-12-17), not in the repository (the branch of the closed
  pull request 554), in a module `scalus-state-machine`: a monad
  `StepM`, its operations as compiled functions, a macro over dotty-cps-async's transform, and
  `foreach_async`. It first removed the monad in a second pass of the macro, and keeps it since
  2026-12-19. Both forms are rejected ([SM-14], [SM-14a]). Two machines are its tests: a
  counter, and a pool made to have a branch in the middle of a step with and without a value, a
  read, and a transfer in a loop. For each, the macro's result gives the expected steps on the
  JVM, and the compiled script, given the JVM's result, accepts it and refuses another. The
  counter's result agrees with the same step written with the monad by hand. Its tests
  pass on the JVM and on JS.
- The pass (2026-12-21), in `scalus-state-machine`, with `Options.sirPasses` in `scalus-core`:
  `StepContext` and its collecting context, `machine`, and `ThreadStepContext`. Its tests are
  the two machines above, and steps with a function that is given the context and with a
  local function: for each, the script made with the pass accepts the JVM's result and
  refuses another, and a step the JVM rejects fails. They pass on the JVM and on JS. What it
  refuses is in [SM-11d], and what it costs in [SM-14b].

## Steps

0. **The API of the general model**, before any of it is built: `step` over a `State`, with the
   encodings of the state and of the action, so that a machine of one item and one of many are
   written with one API.
1. **The Lean library**: `ScalusProofs.Machine`, with `Machine`, `Step`, `Reach`, `invariant`,
   `Refines`, `thread_reaches`, `thread_steps` and `toBlaster`, and Blaster's counter as its
   test. Waits on nothing.
2. **A step in direct style**: the passes the compiler is given, in `scalus-core` ([SM-11f]);
   the step's context and its operations ([SM-10]); and the pass
   over SIR that removes the context ([SM-11]). A spike on the counter, and on a step
   with branches, a read and a loop: the step gives the same answers on the JVM and as UPLC.
   A spike with a monad is done (2026-12-17 to 2026-12-19, [what exists](#what-exists)), and
   the monad is rejected for its cost ([SM-14]). The pass is built on the same two machines,
   with the same tests (2026-12-21). Left: the forms it refuses ([SM-11d]).
3. **`step` without effects** in `scalus-state-machine`: `StateMachine`, `Step`, `StateEncoding`,
   `ActionEncoding`, and the beacon cell's shape and builder from a `Step`. The counter first,
   then **the auction as a machine**, and what its script costs against today's `AuctionCell`.
   Today's `CounterCell` and `AuctionCell` of `scalus-utxo-cell` stay until their module goes.
4. **The invariant's statements**: `invariant` in `StateMachine`; the two statements written by
   Scalus for each part of it ([SM-7]) and exported as statements are ([SM-7a]), proved on the
   counter and the auction; the contract of
   `step` for a guarantee of one step; and `#bmc` over the run of the compiled `step`, on the
   counter, to measure it ([SM-7c]).
5. **The refinement statement** of the beacon cell, written by Scalus, proved on the counter and
   the auction. Needs the contracts of the walks its shape uses (plan, M2).
6. **The theorem of every thread**, written by Scalus from the refinement statement and the
   invariant's statements, through the lemma from a statement (plan, M6, item 1), and the origin
   as a statement of the mint policy
   ([several transactions](multi-transaction.md#steps), step 6). Two controls. The auction
   without its check of the bid refutes the step's guarantee that the bid does not fall, by a
   step from a bid of 10 to one of 5, above the first bid of 2: a comparison with the first
   state would not see it ([SM-4c]). The auction whose bid may name a new seller refutes the
   invariant that the seller stays the same, by a counterexample of its step statement, or by a
   run that `#bmc` finds.
7. **Vesting as a machine**, in the encoding of a datum and a value, beside the proof by hand.
8. **A machine of Lean's own functions** ([SM-7c], [SM-7d]), where the run of the compiled
   `step` is too costly for `#bmc`, or a step has a loop: the types by `LeanTypes`, `step` and
   `invariant` translated from their SIR, with their mappings. Needs the translator
   (function mappings, steps 2 to 4) and `leanMapping` (plan, M7, item 4).
9. **A machine of many items** ([the general model](#the-general-model-items-and-local-steps)):
   the Lean library of bags, the chain's side for it, an encoding that checks a step once for
   the items it spends, and an order book or a batcher as the example.

## Open questions

1. **An operation inside a lambda.** Settled 2026-12-17, and changed 2026-12-19: the pass makes
   the form of the method it is given to from the method's definition ([SM-11c]) ([written in direct style](#written-in-direct-style)). A local
   function with operations in it takes the context, and is threaded ([SM-11a]).
2. **How an invariant's goals reach Lean.** Settled 2026-12-17: as statements of the existing
   language, exported to Lean as statements are ([SM-7a]). What `#bmc` needs beside them is in
   [SM-7c].
3. **Where a `step` of Lean's own functions comes from.** Settled 2026-12-17: from a translation
   of its SIR ([SM-7d]). Open: whether `#bmc` over the run of the compiled `step` is cheap
   enough that the translation is rarely needed for it.
4. **The shape proved once.** With `step` as an unknown, the refinement statement is about the
   encoding's shape and not about the contract. Whether it can be proved of every `step`, as a
   contract generic in a function is (plan, §7, decision 8).
5. **The end of a machine.** A step with `next = None` ends the thread, and `Reach` has no state
   after it. What holds at the end is a guarantee of the last step (`thread_steps`), as "at the
   close the seller is paid". Whether the model needs an ended state too, for an invariant that
   speaks of it.
6. **The cost in Blaster** of a state of a datum's type, and of a result with lists of requirements
   and transfers, in the invariant's goals and in `#bmc`.
7. **dotty-cps-async in `scalus-core`.** Settled 2026-12-19: not needed, as the pass of [SM-11]
   is over SIR. What the pass needs of `scalus-core` is that the compiler runs a pass it is
   given ([SM-11f], 2026-12-21).
8. **`UtxoFlow`** when `scalus-utxo-cell` goes. A flow is a machine whose state is its chunk and
   the variables the chunk captured, so it could be made over a machine.
9. **Observations** ([requirements and reads](#requirements-and-reads)). What `Env` has of them,
   how a step names what it observes so that the builder finds it, and what the model may assume
   of one from a step to the next.
10. **The cost on chain of requirements as a record.** The shape checks a list of requirements
    that `step` built, where today's cell checks each rule as it meets it. With the transfers, to
    be measured
    (step 3).
11. **An invariant of a bag.** `invariant` of the first state and the current one
    is of one item. For a bag: a function of every item, one of a total, and what else
    ([the general model](#the-general-model-items-and-local-steps)).
12. **`Machine` for a bag.** `BagStep` is a relation, as the choice of what is consumed is not a
    function of the state. Whether `Machine.eval` takes that choice in its input, or the bag has
    a structure of its own beside `Machine`, and what the adapter to Blaster gives then.
13. **A rejected step in Lean** ([SM-11e]). After the pass a step that is rejected is `Error`.
    The translator must read `Error` for any compiled code. Whether its reading gives the model
    a `step` to `Option`, as `Machine` has it, or a statement must say that the step does not
    fail, is to be settled with the translator (B2).
14. **The pass.** Settled by the version that is built (2026-12-21): the plugin leaves a call of
    an operation in SIR with the context as an argument ([SM-10a]); a branch gives its value
    and its `out` as two arguments of a local function, so no pair is made ([SM-11b]); and one
    second definition is made for a function and the places of what it is given ([SM-11c]).
    A function with an effect that returns a value returns a pair (2026-12-29, [SM-11h]).
    Open: the `Some` at the end of a step ([SM-11e]).
