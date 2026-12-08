# SIR type system – design

area: sir-types

Date: 2026-11-24. Status: design approved by the owner on 2026-11-24. Stage 0, the checker of
section 9, is built as a test tool.

*Implementation status:* the rules of sections 8 and 9 are built in stage 0. The rules of
section 12 are planned.

## 1. Overview

*Informative.* The Scalus plugin compiles Scala to SIR and stores a type on each SIR node. The
lowering reads these types to select the UPLC representation of each value, so a wrong type gives
wrong code. Today nothing checks the types. The only type relation is a unifier, in which a type
variable matches each type.

This design gives SIR a type system: System F with nominal datatypes, in which each instantiation
and each upcast is an explicit step. A checker implements it. The checker reads a term and its
declarations, and gives each check one of three verdicts: ok, implicit step or violation. An
implicit step is a step that the SIR of today leaves out, for example the type arguments of a
call.

The work has six stages. Stage 0 adds the checker as a test tool and changes no generated code.
Stage 1 makes each implicit step explicit. Stages 2 and 3 move the lowering and the plugin to the
explicit form. Stage 4 translates SIR to Lean, and stage 5 proves type soundness.

When a check fails, the checker reports the rule, the position and the two types. A violation
that the baseline does not list fails the test.

## 2. Goals and non-goals

*Informative.*

The problem: a hand-built ill-typed term can pass the lowering and return a value of the wrong
type (section 4). No plugin output is known to do so. But nothing would catch a defect of the
plugin or of a SIR pass that does.

Goals:

- One written definition of the SIR type system, for the checker, for the Lean translation and for
  the proof.
- A checker that rejects each of the 21 probes of section 9.6.
- A list of each place where the SIR of today is outside the type system, each with a reason.
- A migration in stages. Each existing contract keeps its script hash until a stage says
  otherwise.
- Type soundness as the property to prove: progress and preservation. The owner chose it over
  logical consistency.
- A base for the SIR → Lean translation, which the owner chose as the first Lean route.

Non-goals:

- Type-constructor variables (`F[_]`) and functions on types. The owner decided against them for
  now.
- Logical consistency. With `error` and a recursive let, each type has a term.
- A proof that the lowering is correct.
- A Scala → Lean translator that reads TASTy.
- A compiler option that runs the checker during a compilation. Stage 0 runs it in tests only.
- A fix of the unifier that the lowering uses, before stage 2. That unifier selects
  representations, so a fix can change generated code.
- A change of the `.sir` format before stage 3.

## 3. Stages

Each stage lands on its own, in this order. Stage 4 does not wait for stages 2 and 3. A first
version of it, for functions with no polymorphic call, can start on the SIR of today. This is
design reasoning, not a tested fact.

| Stage | Content | Generated code |
|---|---|---|
| 0 | The checker as a test tool: verdicts, baseline, measures | No change |
| 1 | Elaboration: each implicit step becomes explicit, inside scalus-core | No change; the guard is identical UPLC |
| 2 | The lowering reads the explicit form. Its unifier and the wildcard type go away | Can change; each changed script hash is listed |
| 3 | The plugin writes the explicit form. New version of the `.sir` format | No change expected |
| 4 | SIR → Lean translation (`lean-direct`) | None |
| 5 | Proof of type soundness in Lean | None |

This document makes stage 0 ready to build (section 9). Each later stage gets its steps in this
document when it starts (section 10).

## 4. Measured state

*Informative.* The source is `docs/internal/SIR_TYPE_SYSTEM_RESEARCH.md`, sections 2 and 3.

- `SIRChecker` accepts each of 21 hand-built ill-typed terms. The V3 lowering rejects 14. Four
  fail at evaluation. Three return a value: `if 1 then 10 else 20` returns `10`.
- A throwaway lint ran 50,708 checks on the plugin output of the corpus. 50,626 passed a strict
  rule plus two upcast rules. 82 did not: 68 cast intrinsics, 11 lower bounds, 3 known defects.
- These counts belong to the relation of that lint. It accepted an upcast under each type
  argument, and it computed no variance. The checker of this design gives other counts.
- Where that lint needed an upcast, in the main sources of scalus-core: `if` branches 145, `match`
  branches 70, constructor arguments 28, results of applications 19, module definitions 6,
  arguments 4.
- Each variable occurrence stores the type of its binder: 5,486 of 5,486 in the main sources of
  scalus-core. So the instantiation happens at the application: 1,441 of 6,764 applications apply
  a polymorphic function.
- No type annotation has a `∀` in an argument position or inside a type argument. No type
  variable is unbound.
- Constructors in the main sources of scalus-core: 123 have a parent with no type parameter, 7
  pass their own parameters, 4 pass `Nothing`, 2 drop or reorder parameters, and 0 refine the
  parent.
- Not measured: the declaration rules of section 8.2, variance, strict positivity, match coverage,
  and the cause of each upcast under a type argument.
- A known irregular declaration: `Varargs`. The declaration has no type parameter, and its
  constructor has one.
- The branch `claude/happy-feistel-0b2674` is not merged. It removes three debug traps from the
  constructors of SIR classes; one of them stopped the lint on one module. It also adds a test
  that compares the two builtin tables.
- A throwaway version of the probes and of the lint is in `docs/internal/local/sir-type-probe/`
  of the worktree of this design. That folder is not tracked.

Read in the code, not run:

- The plugin builds the stored type of a partial application from the types of the later
  arguments of the same argument list. So a mismatch of argument 2 or later shows at the result
  of the application before it, not at the argument.
- The stored parent of a constructor type is the `TypeLambda` of its declaration when the
  declaration has type parameters. It is not an instantiated parent.
- For a polymorphic definition whose body is not a lambda, the plugin puts a `∀` around the
  stored type of the body. The body is then a constructor application, or a cast that the plugin
  adds.
- The linker, not the plugin, puts the conversion functions into a term. It links no definition
  for them, and it stores an instance as their type.
- Two copies of one declaration can differ in the ids of their type variables.
- A linked term binds each definition by a let of the linker. The linker links no definition for
  the conversions of `PairList`, so their external variables stay without a binder.
- No test sees the whole corpus: scalus-examples has no dependency on the test sources of
  scalus-core.

Measured by the checker of stage 0, on 2026-12-12 with Scala 3.3.9. Scala 3.9.0 and Scala 3.10.1
give the same numbers. The two corpus tests print them: `CorpusTest` of scalus-core and
`TypeCheckerCorpusTest` of scalus-examples.

| Measure | scalus-core, main and test sources | scalus-examples, main sources |
|---|---|---|
| Modules | 187 (91 and 96) | 61 |
| Definitions | 1,201 | 282 |
| Implicit steps, `instantiation` | 2,275 | 296 |
| Implicit steps, `upcast` | 802 | 109 |
| Implicit steps, `depth` | 217 | 3 |
| Implicit steps, `partial` | 45 | 0 |
| Implicit steps, `forall-move` | 24 | 1 |
| Violations | 40 | 9 |
| Declarations | 149 | 85 |
| Matches | 738 | 66 |
| Unsafe casts in a listed module | 58 | 0 |

- Each violation has an entry with a reason in a baseline: the file
  `sir-types-baseline.txt` in the test resources of each of the two projects. Before
  `[sir-types.implicit.forall-move]`, the baselines had 74 violations. By cause:
  - 26: a polymorphic definition with no parameter, as `SortedMap.empty`. 3 are definitions and
    23 are uses. The definition has the type `∀A. Unit → T[A]`, its value has the type
    `∀A. Unit → ∀A. T[A]`, and a use stores `Unit → ∀A. T[A]`. No rule has an instance after an
    arrow. The lint accepted this form. Since 2026-12-10, `[sir-types.implicit.forall-move]`
    makes 25 of them implicit steps: 24 in scalus-core and 1 in scalus-examples. One stays in
    the baseline: the value of `List.unboxedNil` is `∀A. Unit → ∀A. List[Nothing]`, a forall
    move and a depth flow at once. So the baselines now have 49 violations, 40 and 9.
  - 11: a lower bound `[B >: A]`, in 9 methods: the 8 methods of the lint and `Option.contains`.
  - 10: a use of `typeProxyRepr`. Its definition has a second parameter for the representation.
    The plugin stores `* → T` at the use and writes that argument as an annotation. These are
    the 10 uses where the lint found another arity.
  - 9: an application that the plugin marks `fromData` or `toData`, in a module that is not
    linked. Its function part names a derived instance that has no definition. The lint did not
    count these.
  - 8: a cast after a type-test pattern, in the test sources.
  - 7: the declaration of a case class with type parameters. The declaration that the plugin
    makes at a constructor application has no type parameter, and its constructor has them:
    `AssocMap`, `SortedMap`, `Varargs` and three declarations of the test sources. `Varargs` is
    in the two baselines.
  - 3: two known defects in the test sources, `BrokenFib` and `ZeroArgMethodTestDefs`.
- No rule of section 9.3 reports a violation. The violations at an application are the lower
  bounds and the `ZeroArgMethodTestDefs` defect.
- Of the 220 depth flows, none passes a type parameter that is not covariant, and 10 pass the
  parameter of a function type.
- One type parameter is not covariant: the parameter of `Codec`, a declaration of the test
  sources. Each declaration is strictly positive.
- Each of the 804 matches has a wildcard case, or a case for each constructor of the declaration
  of its scrutinee type.
- A constructor application stores its parent type 582 times, not a constructor type: the
  `upcast` at `[sir-types.term.constr.type]`.
- The checker does not count its checks, so these counts have no total to compare with the
  50,708 checks of the lint.
- No SIR pass adds a violation to 15 linked programs: 12 programs of scalus-examples
  (`TypeCheckerPassTest`) and 3 programs of the test sources of scalus-core (`LinkedPassTest`).
  In the 12 example programs, `RemoveTraces` changes 2, `BooleanOptimizer` changes 8 and
  `StaticArgumentTransformation` changes 10. `EraseSpecifications` and
  `MutualRecursionElimination` change none of them. Each of the 3 other programs has a check
  that one pass has work: `MutualRecursionElimination`, `EraseSpecifications` or
  `RemoveTraces`.

## 5. Approaches

*Informative.*

### Decision: Use System F with nominal datatypes, without type-constructor variables

Status: Accepted
Area: sir-types
Context: SIR has no kinds, and the plugin rejects a parameter `F[_]`. The corpus has no use of one.
Options:
- ML core: closest to the code of today. It cannot type a polymorphic function as an argument, which the plugin accepts.
- System F with nominal datatypes: the part of the type system of Plutus IR that the corpus uses.
- System Fω with recursive types, as in Plutus IR: adds kinds and the normalization of types. Lean does not take its unrestricted recursive types.
- F<: or System FC: native subtyping, or GADT coercions. Both are more than the corpus needs.
Chosen: System F with nominal datatypes. The owner decided that `@Compile` source does not abstract over a type constructor for now.
Consequences: Adds the rules of sections 8.1 to 8.3. A later move to kinds adds the application of a type variable and changes no rule of section 8.5.

### Decision: Write each upcast as an explicit step

Status: Accepted
Area: sir-types
Context: Scala has subtyping. The lowering converts the representation of a value where an upcast changes it.
Options:
- Implicit subtyping in the rules: the checker and the lowering have to find each upcast again.
- An explicit upcast, valid only for a small relation: each upcast is visible to the lowering, to the Lean translation and to the proof.
Chosen: The explicit upcast. It is rule 4 of the core that the owner chose.
Consequences: Adds the rules of section 8.4 and `[sir-types.term.cast.upcast]`.

### Decision: Keep the upcast relation at the top of a type until stage 0 has numbers

Status: Proposed
Area: sir-types
Context: Scala accepts `List[Some[A]]` for `List[Option[A]]`. The lowering rejects one such case today. The lint did not compute variance and did not record the cause of these uses.
Options:
- Top only, with each use under a type argument reported as an implicit step of its own category.
- Depth by computed variance now: sound in an abstract semantics, but the lowering cannot convert each case.
Chosen: Top only, because the numbers that decide the other option do not exist yet.
Consequences: Adds `[sir-types.upcast.closed]`, `[sir-types.implicit.depth]` and `[sir-types.measure.depth-variance]`. Open question 1.

### Decision: Define instantiation as an explicit step, and infer it in stage 0

Status: Proposed
Area: sir-types
Context: The plugin drops the type arguments of a call. A SIR application has no place for them.
Options:
- Add a place for type arguments now: changes the SIR classes and the `.sir` format before any use.
- Infer the type arguments in the checker, and report each inference as an implicit step.
Chosen: Inference in stage 0. Stage 1 selects the encoding of the explicit form.
Consequences: Adds the rules of section 9.3 and `[sir-types.implicit.instantiation]`. Open question 3.

### Decision: A new node for a type argument

Status: Accepted (owner, 2026-12-14)
Area: sir-types
Context: SIR has no place for a type argument. The checker of stage 0 infers each one, and the lowering finds each one again with its unifier. Open question 3 asked for the encoding of the explicit form.
Options:
- A new node, `TypeApply(term, typeArguments)`: the System F form. The polymorphic type and the arguments are both in the term. Each pass and the lowering get a new case. The `.sir` format needs a new version when the plugin writes the node.
- The instance as the stored type of the term: no new node, but the polymorphic type is not in the term, and an argument that is not in the type cannot be found. The unifier stays.
- The arguments in the annotations of the term: no change of the format, but an annotation is optional, and a pass can drop it with no type error.
- A table beside the term: a term has no stable name, so each pass that moves or copies a term must update the table.
Chosen: The new node. In stage 1, the elaboration step makes the node in memory, inside scalus-core, and no `.sir` file has it. In stage 3, the plugin writes it, and the format gets its new version.
Consequences: Closes open question 3. Open question 4 waits until stage 3.

### Decision: No bounded quantification for a lower bound

Status: Proposed
Area: sir-types
Context: Eight prelude methods have a parameter `[B >: A]`. SIR drops the bound, so the body uses a value of type `A` at type `B`.
Options:
- Bounded quantification: a larger calculus and a larger proof, for eight methods.
- Substitution of the bound when the method is elaborated: needs an upcast under a type argument at the call.
- A change of the eight signatures.
Chosen: No bounded quantification. Stage 0 reports the uses as violations in the baseline. The choice between the other two options waits for open question 1.
Consequences: Open question 2.

### Decision: Type `fromData` and `toData` as functions with a type argument, under an assumption

Status: Proposed
Area: sir-types
Context: The plugin marks each application of a `FromData` or `ToData` conversion. The linker replaces the function part of a marked application by a conversion function. The lowering finds that application by name and gives the same UPLC term a new type.
Options:
- A new node class for a decoding boundary.
- The conversion functions have the polymorphic types `∀τ. Data → τ` and `∀τ. τ → Data`. The checker knows these two types.
Chosen: The functions with a type argument. No new node class is needed, and the boundary keeps its stated assumption.
Consequences: Adds `[sir-types.assume.data-shape]`, `[sir-types.prim.from-data]` and `[sir-types.prim.to-data]`.

### Decision: Give a match no coverage rule

Status: Proposed
Area: sir-types
Context: A Scala match can be `@unchecked`. The emitters of the lowering treat a missing case in more than one way, and not each emitter was read.
Options:
- A typing rule that requires a case for each constructor, or a wildcard.
- No rule: a match with no case for a value fails with `error`. The checker counts each match that has no full coverage.
Chosen: No rule, with the count.
Consequences: Adds `[sir-types.measure.coverage]`. Open question 6.

### Decision: Put the checker in the main sources of scalus-core and run it in tests only

Status: Proposed
Area: sir-types
Context: The tests of scalus-examples need the checker. Later stages call it from the compiler.
Options:
- Test sources of scalus-core: scalus-examples cannot use it.
- Main sources, in a package of its own that MiMa excludes: each test can use it, and it is free to change.
- A compiler option that runs it during a compilation: changes the behaviour of the product in stage 0.
Chosen: Main sources, and tests only.
Consequences: Adds `[sir-types.build.no-product-change]` and `[sir-types.build.not-in-plugin]`. The compiler option comes with stage 2.

### Decision: Keep a baseline of known violations and fail on each difference

Status: Proposed
Area: sir-types
Context: The SIR of today has violations that stage 0 cannot remove.
Options:
- Print the violations: a new one goes unseen.
- A baseline file: the test fails on a new violation, and on an entry that no violation matches.
Chosen: The baseline file.
Consequences: Adds the rules of section 9.5.

### Decision: Report strict positivity as a measure, not as a typing rule

Status: Proposed
Area: sir-types
Context: The Lean kernel rejects a datatype that is not strictly positive. Type soundness does not need the property.
Options:
- A typing rule: rejects code that compiles today.
- A measure for each declaration: the Lean translation reads it.
Chosen: The measure.
Consequences: Adds `[sir-types.measure.positivity]`. Open question 8.

## 6. Assumptions

- Each `Data` value that a conversion function decodes at a type `τ` is an encoding of a value of
  `τ`. Nothing in Scalus makes this true: the decoding on-chain is lazy and checks nothing. A
  statement about a validator that relies on it needs this assumption as a premise.
  `[sir-types.assume.data-shape]`
- Each builtin behaves as its type in the builtin table says. The builtin runtime makes this true,
  and the test of the two builtin tables checks the types. `[sir-types.assume.builtins]`
- Each unsafe cast in a listed module gives a value the type that it has. The authors of the
  listed modules make this true. `[sir-types.assume.unsafe-cast]`
- The lowering gives each well-typed term the meaning that this type system gives it. The tests of
  the lowering and the pinned script hashes support this; no proof exists.
  `[sir-types.assume.lowering]`
- The corpus shows each form that `@Compile` source has. Nothing makes this true: user code can
  have a form that the corpus does not have. `[sir-types.assume.corpus]`

## 7. Definitions

- **SIR**: the intermediate representation between the plugin and the lowering.
- **Term**: a SIR node with its parts.
- **Stored type**: the type in the `tp` field of a term.
- **Type of a term**: its stored type. A term with no stored type has the type that the table of
  section 8.5 gives it.
- **Declaration**: a `DataDecl`, a datatype with its constructors.
- **Constructor**: a `ConstrDecl`. A constructor of a sealed type belongs to a declaration. A
  plain case class, a tuple, the builtin pair and the builtin array are constructors whose type
  names no declaration.
- **Product declaration**: a declaration with one constructor that has the name of the
  declaration.
- **Datatype type**: `D[τ1, …, τn]` for a declaration `D`.
- **Constructor type**: `C[τ1, …, τn]` for a constructor `C`.
- **Stored parent** of a constructor type: the type in its `parent` field, when it has one.
- **Declaration form**: the type `∀α1 … αn. D[α1, …, αn]` of a declaration `D` with the type
  parameters `α1 … αn`.
- **Declaration of a constructor type**: the declaration that its stored parent names. The stored
  parent names it as a datatype type, or in the declaration form.
- **Parent type** of a constructor type with a stored parent: the datatype type of its
  declaration, with the parent type arguments of the constructor under its type arguments. A
  constructor type with no stored parent has no parent type.
- **Type abstraction**: a constructor application or a cast whose stored type is polymorphic.
  Its **body type** is that stored type without its outer `∀`.
- **Record type**: a constructor type, or a datatype type of a declaration with one constructor.
- **Field type**: the declared type of a field, with each type parameter of its constructor
  replaced by the type argument of the constructor type. Where the stored type or the body type
  of a constructor application is the parent type, the type arguments are those that give this
  parent type.
- **Pattern type**: the constructor type of the constructor of a pattern, with the type arguments
  of the pattern.
- **Polymorphic type**: `∀α1 … αn. τ`. **Monotype**: a type with no `∀`.
- **Instance** of `∀α1 … αn. τ`: `τ` with each `αi` replaced by a monotype.
- **Generalized form** of a type `∀α1 … αn. τ`: `τ`.
- **Binder of a type variable**: one of five. The `∀` of a type. The type parameters of a lambda.
  The outer `∀` of the type of a binding, for the value of that binding. The outer `∀` of the
  stored type of a type abstraction, for that term. The type parameters of a constructor, for
  its fields and its parent type arguments.
- **Flexible variable**: a type variable that the inference of section 9.3 can give a solution.
  Each other type variable is **rigid**.
- **Upcast**: a step from a type to a type that the relation of section 8.4 puts above it.
- **Fits**: an actual type fits an expected type in three cases. The two are equal. The actual
  type has an upcast to the expected type. The two are a depth flow.
- **Depth flow** from an actual type to an expected type: the two types are not equal, and the
  actual type has no upcast to the expected type. One of these cases holds.
  - Both are datatype types of one declaration, or constructor types of one constructor, and each
    type argument of the actual type fits its counterpart.
  - Both are function types. The result type of the actual type fits its counterpart. The
    parameter type of the expected type fits the parameter type of the actual type.
  - Both are polymorphic types, and their bodies are a depth flow after a renaming of the bound
    variables.
  - The actual type is a constructor type, and its parent type is a depth flow to the expected
    type.
- **Partial flow** from a result type `σ → ρ` to a stored type `σ' → ρ'`: the two types are not
  equal, and `σ'` fits `σ`. Also `ρ` equals `ρ'`, or is a partial flow to `ρ'`. It is the form
  that the plugin gives a partial application whose later argument needs an upcast.
- **Unsafe cast**: a cast that no upcast justifies. An application of a listed cast function is
  an unsafe cast from the type of its first argument to the stored type of the application.
- **Listed cast function**: `typeProxy` or `typeProxyRepr` of
  `scalus.compiler.intrinsics.IntrinsicHelpers`, when a listed module defines it.
- **Listed module**: a module of the package `scalus.compiler.intrinsics` that the checker gets
  as an input. A definition of a listed module is a definition of such a module. A let of the
  linker binds it only when the let has its name and its type. A name of the package alone does
  not make a listed module.
- **Conversion function**: `fromData` or `toData` of
  `scalus.uplc.builtin.internal.UniversalDataConversion`.
- **Builtin table**: `SIRBuiltins`, which gives the SIR type of each builtin.
- **Positive occurrence** of a type parameter in a field type: the path to it passes the left
  side of an arrow an even number of times. The path also passes only covariant parameters of
  datatype types.
- **Covariant parameter**: a type parameter of a declaration whose occurrences in the field types
  are all positive.
- **Strictly positive parameter**: a type parameter of a declaration that no field type has on
  the left side of an arrow, or in a type argument of a parameter that is not strictly positive.
- **Strictly positive declaration**: no field type has a bad occurrence of the declaration, or of
  a declaration that refers back to it. A bad occurrence is on the left side of an arrow, or in a
  type argument of a parameter that is not strictly positive. A covariant parameter is not
  enough: `Callback[A](f: (A → Integer) → Integer)` has a covariant `A`, and `T(c: Callback[T])`
  holds `(T → Integer) → Integer`, which the Lean kernel rejects. A review of 2026-12-12 found
  this.
- **Check**: one use of one rule on one term.
- **Equality rule**: a rule of the table of section 9.2. It requires that an actual type equals
  an expected type.
- **Instance rule**: one of the four equality rules that also accept an instance:
  `[sir-types.term.var.type]`, `[sir-types.term.external.type]`,
  `[sir-types.term.builtin.type]` and `[sir-types.term.apply.result]`. Each other equality rule
  is a **strict rule**.
- **Verdict**: ok, implicit step, or violation.
- **Finding**: the report of a check whose verdict is not ok.
- **Baseline**: a file of known violations. Each corpus test has one.
- **Corpus**: the modules that the plugin made in the main sources of scalus-core, in the test
  sources of scalus-core, and in the main sources of scalus-examples.
- **Corpus test**: a test that checks the modules of one part of the corpus. scalus-core has one,
  and scalus-examples has one.
- **Probe**: one of the 21 hand-built ill-typed terms of section 9.6.

## 8. The type system

*Informative.* A type has one of seven forms. The table gives the class that holds each form
today.

| Form | Notation | Class of today |
|---|---|---|
| Type variable | `α` | `TypeVar`; its identity is its name and its id |
| Primitive | `Integer`, `ByteString`, `String`, `Boolean`, `Unit`, the BLS types, `BuiltinValue` | the `Primitive` objects |
| Datatype type | `D[τ1, …, τn]` | `SumCaseClass` |
| Constructor type | `C[τ1, …, τn]` | `CaseClass` |
| Function type | `σ → τ` | `Fun` |
| Polymorphic type | `∀α1 … αn. τ` | `TypeLambda`, as the type of a term |
| Empty type | `Nothing` | `TypeNothing` |

`Data` and the builtin list are declarations, as today. `Annotated` and a filled `TypeProxy` are
not forms: the checker reads through them. The `TypeLambda` of a `DataDecl` is not a type of a
term. The representation of a value is not a part of its type; the `kind` of a type variable
belongs to the lowering.

A well-typed term is a term that each rule of this section accepts. Each rule names what the
checker accepts or reports. Where a rule fails only because the SIR of today leaves a step out,
section 9.2 gives the verdict implicit step.

### 8.1 Types

- The checker MUST read through each `Annotated` wrapper before it compares a type.
  `[sir-types.type.read-annotated]`
- The checker MUST read through each filled `TypeProxy` before it compares a type.
  `[sir-types.type.read-proxy]`
- The checker MUST report an unfilled `TypeProxy` as a violation. `[sir-types.type.proxy-filled]`
- The checker MUST report a datatype type whose number of type arguments differs from the number
  of type parameters of its declaration. `[sir-types.type.arity-datatype]`
- The checker MUST report a constructor type whose number of type arguments differs from the
  number of type parameters of its constructor. `[sir-types.type.arity-constructor]`
- The checker MUST report a type variable that no binder in scope binds.
  `[sir-types.type.var-bound]`
- The checker MUST report a `∀` inside a type argument. `[sir-types.type.forall-in-arg]`
- The checker MUST report `FreeUnificator`, except as the first parameter type of a listed cast
  function: in its declared type, at the parameter of the outer lambda of its value, and in the
  stored type of a variable that names it. `[sir-types.type.no-wildcard]`
- The checker MUST report `TypeNonCaseModule` as the type of a term. `[sir-types.type.no-module]`
- The checker MUST take the parent type of a constructor type from the parent type arguments of
  its constructor, not from its stored parent. `[sir-types.type.parent-from-decl]`
- The checker MUST report a stored parent that is neither the parent type nor the declaration
  form. `[sir-types.type.parent-form]`
- The checker MUST report a stored parent that names a declaration with no constructor of the
  name of the constructor of the type. `[sir-types.type.parent-member]`
- The checker MUST report a constructor type with no stored parent whose constructor belongs to a
  declaration that is not a product declaration. `[sir-types.type.parent-present]`

**Why:** `[sir-types.type.forall-in-arg]` keeps each instantiation predicative, which the Lean
translation needs. `[sir-types.type.no-wildcard]` removes the type that matches each type; the
listed cast functions are the one place where the SIR of today needs it. The stored parent is a
copy of what the declaration says, and the plugin stores it in the `∀` form for a declaration
with type parameters. So `[sir-types.type.parent-from-decl]` reads the declaration, and
`[sir-types.type.parent-form]` accepts the two forms that exist. Without
`[sir-types.type.parent-member]`, a constructor type that names another declaration as its parent
has an upcast to a datatype type of that declaration.

*Example, illustrative.* The plugin gives `Some[Integer]` the stored parent `∀A. Option[A]`. Its
parent type is `Option[Integer]`, from the parent type argument `A` of `Some`.

### 8.2 Declarations

- The checker MUST apply the rules of this section to each declaration that it meets in a term or
  in a type. `[sir-types.decl.each]`
- The checker MUST report the findings of one declaration once, under the name of the
  declaration. `[sir-types.decl.once]`
- The checker MUST compare two declarations after it reads through each `TypeProxy`.
  `[sir-types.decl.compare-unfolded]`
- The checker MUST compare two declarations up to a renaming of their type parameters.
  `[sir-types.decl.compare-renamed]`
- The checker MUST report two declarations that have one name and differ.
  `[sir-types.decl.unique]`
- The checker MUST report two constructors that have one name and differ, where a declaration, a
  constructor type or a constructor pattern holds each of them. `[sir-types.decl.constr-unique]`
- The checker MUST report a constructor name that two declarations with different names have.
  `[sir-types.decl.constr-owner]`
- The checker MUST report two constructors of one declaration that have one name.
  `[sir-types.decl.constr-distinct]`
- The checker MUST report two fields of one constructor that have one name.
  `[sir-types.decl.field-distinct]`
- The checker MUST report a type variable in a field type that is not a type parameter of its
  constructor. `[sir-types.decl.field-closed]`
- The checker MUST report a `∀` inside a field type. `[sir-types.decl.field-mono]`
- The checker MUST report a product declaration whose number of type parameters differs from that
  of its constructor. `[sir-types.decl.product-params]`
- The checker MUST report a constructor with the name of a tuple class (`scala.TupleN`) in a
  declaration that is not a product declaration. `[sir-types.decl.tuple-product]`

The next three rules are for a constructor of a declaration that is not a product declaration.

- The checker MUST report a constructor whose number of parent type arguments differs from the
  number of type parameters of its declaration. `[sir-types.decl.parent-arity]`
- The checker MUST report a parent type argument that is neither a type parameter of its
  constructor nor `Nothing`. `[sir-types.decl.parent-regular]`
- The checker MUST report a type parameter of a constructor that occurs in no parent type
  argument of that constructor. `[sir-types.decl.no-existential]`

**Why:** With `[sir-types.decl.unique]`, a name identifies a declaration, so two types compare by
name. `[sir-types.decl.constr-unique]` does the same for a constructor: a selection and a
pattern read the field types from the copy of the constructor that they hold.
`[sir-types.decl.constr-owner]` makes a constructor name identify its declaration: type equality
and `[sir-types.type.parent-member]` find a constructor by its name, but the lowering takes the tag
of a constructor from its index in the declaration of the `Constr` node. Without the rule,
`C` of `D1 = B | C` can flow to a match on `D2 = C | B`, which reads its tag as `B`. A review of
2026-12-09 found this term.
`[sir-types.decl.parent-regular]` and `[sir-types.decl.no-existential]` make the type
arguments of a pattern a function of the scrutinee type. A constructor outside these two rules
needs a refinement of types in each case of a match, which this type system does not have.
`[sir-types.decl.tuple-product]`: the plugin keeps a tuple out of each sum, and `SIRType` cannot
give a tuple constructor type a parent type. A review of 2026-12-12 found that the checker threw
on such a constructor and reported nothing.

*Example, illustrative.* The corpus has two copies of `List`. One prints the tail of `Cons` as a
proxy and the other as `List[A]`, and their type variables have different ids. They are equal by
`[sir-types.decl.compare-unfolded]` and `[sir-types.decl.compare-renamed]`.

### 8.3 Equality of types

- The checker MUST treat two types as equal only when they have the same form and equal parts.
  `[sir-types.eq.structural]`
- The checker MUST treat a type variable as equal to itself only. `[sir-types.eq.var]`
- The checker MUST treat two datatype types as equal only when their declarations have one name
  and their type arguments are equal. `[sir-types.eq.datatype]`
- The checker MUST treat two constructor types as equal only when their constructors have one
  name and their type arguments are equal. `[sir-types.eq.constructor]`
- The checker MUST treat two polymorphic types as equal when they are equal after a renaming of
  their bound variables. `[sir-types.eq.forall]`
- The checker MUST NOT use `SIRUnify` or `~=~`. `[sir-types.eq.no-unifier]`

**Why:** In `SIRUnify`, a type variable on each side matches each type, and a second match
replaces the first. Preservation fails for such a relation.

*Example, illustrative.*

| Type | Type | Equal |
|---|---|---|
| `∀A. A → A` | `∀B. B → B` | yes |
| `A` | `Integer` | no |
| `∀A. A → A` | `Integer → String` | no |
| `List[Integer]` | `List[String]` | no |
| `List[Integer]` in an `Annotated` wrapper | `List[Integer]` | yes |
| `Some[Integer]` | `Option[Integer]` | no; it is an upcast |

### 8.4 Upcast relation

- The checker MUST accept an upcast from `Nothing` to each type. `[sir-types.upcast.nothing]`
- The checker MUST accept an upcast from a constructor type to its parent type.
  `[sir-types.upcast.parent]`
- The checker MUST let a parent type argument `Nothing` of a constructor match each type in that
  upcast. `[sir-types.upcast.nothing-arg]`
- The checker MUST NOT accept another upcast. `[sir-types.upcast.closed]`

**Why:** A constructor with a parent type argument `Nothing` has no field of that parameter
(`[sir-types.decl.field-closed]`). So its values are values of the parent at each type argument.
`[sir-types.upcast.closed]` keeps the relation at the top of a type; open question 1 is about
depth.

*Example, illustrative.*

| From | To | Upcast |
|---|---|---|
| `Nothing` | `Integer` | yes, `[sir-types.upcast.nothing]` |
| `Some[Integer]` | `Option[Integer]` | yes, `[sir-types.upcast.parent]` |
| `Nil` | `List[Integer]` | yes, `[sir-types.upcast.nothing-arg]` |
| `Option[Integer]` | `Some[Integer]` | no |
| `List[Nothing]` | `List[Integer]` | no; it is a depth flow |
| `List[Some[Integer]]` | `List[Option[Integer]]` | no; it is a depth flow |
| `Cons[Nothing]` | `List[Integer]` | no; it is a depth flow through the parent type |
| `Integer → Nothing` | `Integer → Integer` | no; it is a depth flow |

### 8.5 Terms

The checker MUST give a term with no stored type the type of this table.
`[sir-types.term.type-of]`

| Term | Type |
|---|---|
| `Let` | the type of its body |
| `LamAbs` with no type parameter | `P → T`: the stored type of its parameter, the type of its body |
| `LamAbs` with the type parameters `α1 … αn` | `∀α1 … αn. P → T` |
| `And`, `Or`, `Not` | `Boolean` |
| `Error` | `Nothing` |
| `Decl` | the type of its term |

Variable (`Var`):

- The checker MUST report a variable that has no binder in scope. `[sir-types.term.var.bound]`
- The checker MUST accept a variable only when its stored type equals the type of its binder or
  is an instance of it. `[sir-types.term.var.type]`

External variable (`ExternalVar`):

- The checker MUST report an external variable that names no binder in scope, no definition of
  the given modules and no conversion function. `[sir-types.term.external.defined]`
- The checker MUST accept an external variable only when its stored type equals the type of its
  definition or is an instance of it. `[sir-types.term.external.type]`
- The checker MUST take the definition of an external variable from a binder in scope before a
  definition of the given modules. `[sir-types.term.external.binder-first]`

Constant (`Const`) and builtin (`Builtin`):

- The checker MUST accept a constant only when its stored type is the type of its builtin
  universe. `[sir-types.term.const.type]`
- The checker MUST accept a builtin only when its stored type equals its type in the builtin
  table or is an instance of it. `[sir-types.term.builtin.type]`

Lambda (`LamAbs`):

- The checker MUST bind the type parameters of a lambda in its parameter type and in its body.
  `[sir-types.term.lam.scope]`

Let (`Let`):

- The checker MUST bind each name of a let in the body of that let. `[sir-types.term.let.body]`
- The checker MUST bind each name of a recursive let in each value of that let.
  `[sir-types.term.let.rec]`
- The checker MUST bind each name of a non-recursive let in the later values of that let only.
  `[sir-types.term.let.seq]`
- The checker MUST bind the variables of the outer `∀` of a binding type in the value of that
  binding. `[sir-types.term.let.generalize]`
- The checker MUST accept a binding only when the type of its value equals the binding type or
  its generalized form. `[sir-types.term.let.value]`

Application (`Apply`):

- The checker MUST accept an application only when the type of its function part is a function
  type. `[sir-types.term.apply.function]`
- The checker MUST accept an application only when the type of its argument equals the parameter
  type. `[sir-types.term.apply.argument]`
- The checker MUST accept an application only when its stored type equals the result type or is
  an instance of it. `[sir-types.term.apply.result]`

Field selection (`Select`):

- The checker MUST accept a selection only when the type of its scrutinee is a record type.
  `[sir-types.term.select.scrutinee]`
- The checker MUST accept a selection only when the constructor of that record type has a field
  of the selected name. `[sir-types.term.select.field]`
- The checker MUST report a selection whose scrutinee type gives no type arguments to the
  constructor of its record type. `[sir-types.term.select.args]`
- The checker MUST accept a selection only when its stored type equals the field type.
  `[sir-types.term.select.type]`

Boolean operators, condition and error:

- The checker MUST accept `And`, `Or` or `Not` only when the type of each operand equals
  `Boolean`. `[sir-types.term.bool-op.operand]`
- The checker MUST accept an `IfThenElse` only when the type of its condition equals `Boolean`.
  `[sir-types.term.if.condition]`
- The checker MUST accept an `IfThenElse` only when the type of each branch equals its stored
  type. `[sir-types.term.if.branch]`
- The checker MUST accept an `Error` only when the type of its message equals `String`.
  `[sir-types.term.error.message]`

Constructor application (`Constr`):

- The checker MUST accept a constructor application only when its declaration has a constructor
  of its name. `[sir-types.term.constr.member]`
- The checker MUST accept a constructor application only when it has one argument for each field
  of its constructor. `[sir-types.term.constr.arity]`
- The checker MUST accept a constructor application only when its stored type or its body type is
  a constructor type of its constructor. `[sir-types.term.constr.type]`
- The checker MUST accept a constructor application only when the type of each argument equals
  its field type. `[sir-types.term.constr.argument]`

Match (`Match`):

- The checker MUST accept a constructor pattern only when its constructor is the constructor of
  the scrutinee type or belongs to its declaration. `[sir-types.term.match.member]`
- The checker MUST accept a constructor pattern only when it has one name for each field of its
  constructor. `[sir-types.term.match.pattern-arity]`
- The checker MUST accept a constructor pattern only when its pattern type equals the scrutinee
  type or has an upcast to it. `[sir-types.term.match.pattern-args]`
- The checker MUST give each name of a constructor pattern its field type, under the type
  arguments of the pattern. `[sir-types.term.match.binding]`
- The checker MUST accept a constant pattern only when the type of its constant equals the
  scrutinee type. `[sir-types.term.match.const]`
- The checker MUST accept a case only when the type of its body equals the stored type of the
  match. `[sir-types.term.match.branch]`

Cast (`Cast`):

- The checker MUST accept a cast whose source type equals its stored type or has an upcast to it.
  `[sir-types.term.cast.upcast]`
- The checker MUST accept a cast that is a type abstraction when its source type equals its body
  type or has an upcast to it. `[sir-types.term.cast.abstraction]`
- The checker MUST give a cast the verdict implicit step, category `depth`, when its source type
  and its stored type are a depth flow. `[sir-types.term.cast.depth]`
- The checker MUST classify each other cast as an unsafe cast. `[sir-types.term.cast.unsafe]`
- The checker MUST report an unsafe cast outside a listed module as a violation.
  `[sir-types.cast.listed-only]`

Type abstraction:

- The checker MUST bind the variables of the outer `∀` of the stored type of a type abstraction
  in that term. `[sir-types.term.abstraction.scope]`
- The checker MUST report each type variable that a binder binds and that is free in the type of
  a variable in scope. The binders are the type parameters of a lambda, the outer `∀` of a
  binding type or of a declared type, and the outer `∀` of the stored type of a type abstraction.
  `[sir-types.term.forall-fresh]`

**Why:** `[sir-types.term.let.seq]` is the scope that the lowering gives a non-recursive let
today. A cast is the explicit upcast of this type system. Each other cast is a part of the
trusted base, and `[sir-types.cast.listed-only]` keeps that base in the listed modules. A
definition is in a listed module only when that module is an input: a name of the package alone
would let each module trust itself. The
plugin writes a type abstraction for a polymorphic definition whose body is not a lambda: it puts
the `∀` around the stored type of the body.

`[sir-types.term.forall-fresh]` is the side condition of the `∀` introduction of System F.
Without it, `λ[A](x: A). let y: ∀A. A = x in y` has the type `∀A. A → T` for each type `T`. The
plugin binds the variables of a polymorphic definition twice, in its declared type and in its
lambda. No variable in scope has them in its type, so the rule accepts that form. A free variable
of a type in scope need not be bound in scope: a constructor pattern binds a field whose type has
a free variable, which `[sir-types.decl.field-closed]` reports under the declaration only. A
review of 2026-12-12 found that the checker compared only the variables bound in scope.

*Example, illustrative.* For `def empty[A]: List[A] = Nil`, the plugin stores a type of the form
`∀A. τ` on the constructor application of `Nil`. The body type is `τ`.

### 8.6 Listed functions

- The checker MUST treat an application of a listed cast function as an unsafe cast.
  `[sir-types.prim.cast-fn]`
- The checker MUST NOT apply the rules of an application to an application of a listed cast
  function. `[sir-types.prim.cast-fn-only]`

- The checker MUST give the conversion function `fromData` the type `∀τ. Data → τ`.
  `[sir-types.prim.from-data]`
- The checker MUST give the conversion function `toData` the type `∀τ. τ → Data`.
  `[sir-types.prim.to-data]`

**Why:** The linker puts a conversion function into a term as an external variable with an
instance as its stored type, and it links no definition for it. So the checker cannot read the
type from a definition. With the two rules, `[sir-types.term.external.type]` accepts the
instance. The lowering finds a conversion function by name and gives the same UPLC term a new
type, which is correct only under `[sir-types.assume.data-shape]`.

### 8.7 Modules

- The checker MUST accept a definition of a module only when the type of its value equals its
  declared type or its generalized form. `[sir-types.module.definition]`
- The checker MUST bind the variables of the outer `∀` of a declared type in the value of that
  definition. `[sir-types.module.generalize]`

## 9. Stage 0 – the checker

### 9.1 Overview, Who, Trigger, Structure

*Informative.* The checker walks a term. For each node it applies the rules of section 8, with
the scope of names and of type variables that the rules give. Each check gets a verdict. A
corpus test collects the findings of each module, compares the violations with its baseline, and
prints the measures. Stage 0 changes nothing that the compiler or the plugin does.

**Who:** a test. No other code calls the checker in stage 0.

**Trigger:** a test run. Stage 0 starts when master has the commits of the branch
`claude/happy-feistel-0b2674`.

**Structure:**

| Input | Type |
|---|---|
| A module, or a linked term | `Module`, `SIR` |
| The definitions that an external variable can name | name and type of each definition of the given modules |

| Output | Content |
|---|---|
| Findings | section 9.2 |
| Measures | section 9.4 |

**Checks enforced here:** the rules of section 8 and of sections 9.2 to 9.6.

**Checks delegated elsewhere:**

- The representation of each value: the lowering.
- Two cases for one constructor, and the position of a wildcard case: the lowering.
- The agreement of the builtin table with the type schemes of the builtin runtime: the test of
  the two builtin tables, which the branch of the trigger adds.
- The coverage of a match: no component. Section 9.4 only counts it.

Rules for the checker as a whole:

- The checker MUST terminate on each input, also on a declaration that contains itself.
  `[sir-types.check.terminates]`
- The builder MUST NOT change the behaviour of the compiler or of the plugin in stage 0.
  `[sir-types.build.no-product-change]`
- The builder MUST NOT add the checker to `copySharedFiles` in stage 0.
  `[sir-types.build.not-in-plugin]`

**Why:** A file of `copySharedFiles` is a source of the plugin. It then has to compile on each
Scala version of the build, and it cannot use a file outside that list. No stage before stage 3
needs the checker in the plugin.

### 9.2 Verdicts and findings

- The checker MUST give each check one verdict: ok, implicit step or violation.
  `[sir-types.verdict.one]`
- The checker MUST give the verdict implicit step, category `instantiation`, when the function
  part of an application has a polymorphic function type, `∀A. T → U`.
  `[sir-types.implicit.instantiation]`
- The checker MUST give a strict rule the verdict implicit step, category `instantiation`, when
  the expected type is an instance of the actual type. `[sir-types.implicit.instance]`
- The checker MUST give an equality rule the verdict implicit step, category `forall-move`, when
  the actual type and the expected type are a forall move. `[sir-types.implicit.forall-move]`
- The checker MUST give an equality rule the verdict implicit step, category `upcast`, when the
  actual type has an upcast to the expected type. `[sir-types.implicit.upcast]`
- The checker MUST give `[sir-types.term.apply.result]` the verdict implicit step, category
  `partial`, when the result type and the stored type are a partial flow.
  `[sir-types.implicit.partial]`
- The checker MUST give an equality rule the verdict implicit step, category `depth`, when the
  actual type and the expected type are a depth flow. `[sir-types.implicit.depth]`
- The checker MUST test the conditions of an equality rule in this order: equal, instance, forall
  move, upcast, partial flow, depth flow. `[sir-types.verdict.order]`
- The checker MUST give the verdict violation when a rule fails and no rule of this section gives
  an implicit step. `[sir-types.verdict.violation]`
- The checker MUST report each finding of its input, not only the first.
  `[sir-types.verdict.all]`
- The checker MUST put these parts in each finding: rule ID, verdict, category, name of the
  definition, source position, actual type, expected type. `[sir-types.finding.content]`

**Why:** `[sir-types.implicit.partial]` is for the form of plugin output that section 4
describes. The upcast belongs to a later argument, and stage 1 moves it there. Without this
category, each such upcast counts as a depth flow and changes the numbers of open question 1.
An instance rule gives an instance the verdict ok, because the stored instance is an explicit
type argument: it is one candidate of open question 3. At a strict rule, no term stores the
instance, so the instantiation is an implicit step.

A forall move is the step from `∀A. Unit → T[A]` to `Unit → ∀A. T[A]`, or back. The plugin
writes it at each polymorphic definition with no parameter, such as `AssocMap.empty`. The
lowering erases each `∀`, so the step changes no term. It is no instance: an instance of
`∀A. Unit → T[A]` is a function type, and `Unit → ∀A. T[A]` has a `∀` after the arrow. A `∀`
moves across an arrow only when the parameter type does not have its variable; else the move
captures that variable. The moved `∀` binds its variables in the order of their first
occurrence, so a move may also change that order. A forall move together with an instance, an
upcast or a depth flow is a violation. A file of flows pins each forall move, like a depth flow:
the step is sound, but a change of the plugin that adds one should not pass unseen.

The equality rules. This table is normative: it gives the actual type and the expected type of
each rule.

| Rule | Actual type | Expected type |
|---|---|---|
| `[sir-types.term.var.type]` | type of the binder | stored type |
| `[sir-types.term.external.type]` | type of the definition | stored type |
| `[sir-types.term.builtin.type]` | type in the builtin table | stored type |
| `[sir-types.term.let.value]` | type of the value | binding type |
| `[sir-types.module.definition]` | type of the value | declared type |
| `[sir-types.term.apply.argument]` | type of the argument | parameter type |
| `[sir-types.term.apply.result]` | result type | stored type |
| `[sir-types.term.select.type]` | field type | stored type |
| `[sir-types.term.bool-op.operand]` | type of the operand | `Boolean` |
| `[sir-types.term.if.condition]` | type of the condition | `Boolean` |
| `[sir-types.term.error.message]` | type of the message | `String` |
| `[sir-types.term.if.branch]` | type of the branch | stored type |
| `[sir-types.term.match.branch]` | type of the case body | stored type |
| `[sir-types.term.constr.argument]` | type of the argument | field type |
| `[sir-types.term.match.const]` | type of the constant | scrutinee type |

`[sir-types.term.constr.type]` is not in the table: it compares no two types. It takes the type
arguments of the constructor from the stored type or the body type, and it gives the implicit
upcast of `[sir-types.implicit.upcast]` when that type is the parent type.

*Example, illustrative.* The rule is `[sir-types.term.if.branch]`, and the stored type is
`Option[Integer]`.

| Type of the branch | Verdict |
|---|---|
| `Option[Integer]` | ok |
| `Some[Integer]` | implicit step, `upcast` |
| `Nothing` | implicit step, `upcast` |
| `Option[Nothing]` | implicit step, `depth` |
| `Option[String]` | violation |

### 9.3 Inference of type arguments

*Informative.* The function part of an application has the type `∀α1 … αn. σ → ρ`. The checker
finds a monotype for each `αi` by first-order unification, in which only a flexible variable gets
a solution. First it unifies `σ` with the type of the argument. Then it unifies `ρ` with the
stored type of the application, for each variable that has no solution yet. A variable that
still has no solution gets `Nothing`. Then the checker applies the rules of the application to
the instance.

The stored type of a partial application holds the types of the later arguments (section 4). So
the second step also takes solutions from those arguments.

- The checker MUST make the variables of the outer `∀` of the function part flexible.
  `[sir-types.infer.flexible]`
- The checker MUST instantiate a polymorphic actual type with new flexible variables when the
  expected type is not polymorphic. `[sir-types.infer.actual-instance]`
- The checker MUST NOT give a rigid variable a solution. `[sir-types.infer.rigid]`
- The checker MUST first unify the parameter type with the type of the argument.
  `[sir-types.infer.argument-first]`
- The checker MUST then unify the result type with the stored type of the application, for each
  flexible variable with no solution. `[sir-types.infer.result-second]`
- The checker MUST give each flexible variable one solution at most. `[sir-types.infer.once]`
- The checker MUST reject a solution that contains its own variable. `[sir-types.infer.occurs]`
- The checker MUST report a solution that contains a `∀`. `[sir-types.infer.mono]`
- The checker MUST unify a constructor type with a datatype type through the parent type of the
  constructor type. `[sir-types.infer.through-parent]`
- The checker MUST NOT take the solution `Nothing` for a flexible variable from a unification.
  `[sir-types.infer.nothing]`
- The checker MUST continue the unification after a pair of parts that does not unify.
  `[sir-types.infer.continue]`
- The checker MUST give a flexible variable with no solution after both steps the solution
  `Nothing`. `[sir-types.infer.default-nothing]`
- The checker MUST apply the rules of the application to the instance that the solutions give.
  `[sir-types.infer.apply-instance]`

**Why:** The order of `[sir-types.infer.argument-first]` and `[sir-types.infer.result-second]`
is the order that the throwaway lint measured. The next three rules are not in that lint. There,
a `Nothing` in the type of an argument gave the solution `Nothing`, and the result then differed
from the stored type. With `[sir-types.infer.nothing]`, a variable takes its solution from a part
that has information. `[sir-types.infer.default-nothing]` gives the type argument that scalac
gives such a call. `[sir-types.infer.continue]` leaves each mismatch to the rules of the
application, which give it a verdict. The effect of the three rules on the corpus is not
measured; step 5 of section 9.7 checks it.

*Example, illustrative.* `prepended` has the type `∀A. List[A] → A → List[A]`, and `isEmpty` has
the type `∀A. List[A] → Boolean`. `xs` has the type `List[Integer]`.

| Term | Stored type of the first application | Solution | Findings |
|---|---|---|---|
| `prepended xs 1` | `Integer → List[Integer]` | `A := Integer`, from the argument | `instantiation` |
| `prepended Nil 1`, where the argument has the constructor type `Nil` | `Integer → List[Integer]` | `A := Integer`, from the stored type | `instantiation`; `upcast` at the argument |
| `prepended ys 1`, with `ys: List[Nothing]` | `Integer → List[Integer]` | `A := Integer`, from the stored type | `instantiation`; `depth` at the argument |
| `prepended xs e`, where `e` is an `Error` | `Nothing → List[Integer]` | `A := Integer`, from the argument | `instantiation`; `partial` at the result of the first application |
| `prepended xs "a"` | `String → List[Integer]` | `A := Integer`, from the argument | `instantiation`; violation of `[sir-types.term.apply.result]` at the first application |
| `isEmpty Nil`, where the argument has the constructor type `Nil` | `Boolean` | `A := Nothing`, by `[sir-types.infer.default-nothing]` | `instantiation`; `upcast` at the argument |

### 9.4 Measures

- The checker MUST compute, for each type parameter of each declaration, whether it is covariant.
  `[sir-types.measure.variance]`
- The checker MUST report, with each depth flow and each partial flow, the path to each
  differing part. `[sir-types.measure.flow-path]`
- The checker MUST give the variance of each type parameter on such a path.
  `[sir-types.measure.depth-variance]`
- The checker MUST compute, for each declaration, whether it is strictly positive.
  `[sir-types.measure.positivity]`
- The checker MUST count each match that has no wildcard case, and that has no case or no case for
  a constructor of the declaration of its scrutinee type. `[sir-types.measure.coverage]`
- The checker MUST count each unsafe cast in a listed module. `[sir-types.measure.trusted-casts]`
- Each corpus test MUST print the number of findings for each rule, verdict and category.
  `[sir-types.measure.by-rule]`

A step of a path is a type parameter of a declaration, the parameter of a function type, or the
result of a function type.

*Example, illustrative.* `List[A]` has a covariant parameter. A declaration with the field
`f: A → Boolean` has a parameter `A` that is not covariant. A declaration `T` with the field
`f: T → Integer` is not strictly positive, and neither is `T` with the field `c: Callback[T]`.

### 9.5 Baseline

- Each corpus test MUST read its known violations from one file in the repository.
  `[sir-types.baseline.file]`
- The baseline MUST name each known violation by the name of its definition or declaration, its
  rule ID and its number of findings. `[sir-types.baseline.key]`
- The baseline MUST give a reason for each entry. `[sir-types.baseline.reason]`
- The baseline MUST NOT list an implicit step. `[sir-types.baseline.no-implicit]`
- A corpus test MUST fail on a violation that its baseline does not list.
  `[sir-types.baseline.new]`
- A corpus test MUST fail on a baseline entry that no violation matches.
  `[sir-types.baseline.stale]`

**Why:** A source position changes with each edit, so the key has none. An implicit step is the
normal form of the SIR of today; stage 1 removes it.

*Example, illustrative.* One entry of the baseline:

```
scalus.cardano.onchain.plutus.prelude.List$.contains | sir-types.term.apply.argument | 1 | lower bound [B >: A], open question 2
```

### 9.6 Tests

- A unit test MUST check that the checker reports a violation for each probe, with the rule of
  the table below. `[sir-types.test.probes]`
- A unit test MUST check one accepted term and one reported term for each rule of section 8.
  The accepted term MUST have no finding, or only the one implicit step that its row names.
  `[sir-types.test.rule-pair]`
- The corpus tests MUST check each module of the corpus. `[sir-types.test.corpus]`
- The corpus tests MUST also check the code of each validator that has no module: the test
  compiles the validator into a program and checks the body of the program. An object with no
  module that is no validator holds only declarations and `inline` members, whose code is in
  the programs that use them. Such a test MUST fail when an object with no module is missing
  from its lists. `[sir-types.test.corpus-validators]`
- Each corpus test MUST fail when a definition has a depth flow, a partial flow or a forall move
  that its file of flows does not list, or fewer than it lists. The file lists them by
  definition, rule and category. `[sir-types.test.flows-pinned]`
- A test MUST check a set of linked programs after the linker and after each SIR pass.
  `[sir-types.test.after-pass]`
- That test MUST fail when the linker gives, inside a linked definition, a violation, a depth
  flow, a partial flow or a forall move that the modules of the program do not have, or a SIR
  pass gives one that its input does not have. `[sir-types.test.pass-adds-none]`
- That test MUST fail when the body of a program, the part outside its linked definitions, has a
  violation, or has a declaration with a violation that the modules of the program do not have.
  It MUST pin the depth flows, the partial flows and the forall moves of the body
  as `[sir-types.test.flows-pinned]` does. `[sir-types.test.program-body]`
- That test MUST run the SIR passes of the lists that `UplcPipeline.run` runs
  (`UplcPipeline.sirPasses`) and that a simple backend runs in `lower`
  (`BaseSimpleLowering.sirPasses`), not a copy of them. It MUST also run the list of `lower`
  alone from the linked term, as a backend that a caller constructs directly does.
  `[sir-types.test.pipeline-list]`
- That test MUST fail when a pass of these lists changes none of its programs. A pass that is in
  both lists counts once for each list. `[sir-types.test.pass-has-work]`
- That test MUST give the checker the modules of the main sources of scalus-core as the given
  modules. `[sir-types.test.linked-modules]`

**Why:** The linker leaves some external variables with no binder in a linked term: the
conversions of `PairList`, which the lowering treats as no-ops. Their definitions are in the
modules of scalus-core, so `[sir-types.term.external.defined]` needs these modules.

**Why (flows pinned, pipeline list):** no baseline lists an implicit step, so a new depth flow,
which can hide an unsound cast, failed no test. A copy of the pass list does not fail when the
pipeline gets a new pass. Both came from a review of 2026-12-08. A review of 2026-12-09 found
four more gaps. A count of depth flows passes when one flow goes and another comes. A pass could
add a depth flow or a partial flow. `LetFloating` ran outside the list. A pass with no work in any
program could not fail.
A review of 2026-12-11 found that no file pinned a forall move, so a new one passed each test.
A review of 2026-12-12 found that the second `MutualRecursionElimination`, in `lower`, could not
fail: the work of the first one counted for it, and after the first one it has no work.

**Why (program body):** the plugin makes the body of a program where the program is compiled, so
no module has it, and the linker does not make it. For an object that extends a `Validator`
trait, the plugin leaves the module of the object empty: all the code of such a validator is in
the body of each program that compiles it. Before `[sir-types.test.corpus-validators]`, no corpus
test checked the code of the 19 such validators of scalus-examples. A review of 2026-12-12 found
that the test of the body dropped the findings of a declaration, which have the name of the
declaration, and that the validator of scalus-core with no module had no check.

Two findings are the same for `[sir-types.test.pass-adds-none]` when they have one rule, one
verdict, one category, one variable, types that are equal by `Types.equal`, and one position.
Two findings of a declaration are the same when they have one rule and one declaration name.
`show` prints a type variable with no id, so it is no key. The plugin makes a copy of a
declaration at each constructor application, with its own type variables, so the position and
the types of a finding of a declaration depend on the order of the walk. A definition of a module that the
linker makes a `let` is reported by `[sir-types.term.let.value]` in the linked term and by
`[sir-types.module.definition]` in the module; the compare reads the second as the first.

The probes. This table is normative for `[sir-types.test.probes]`. `A` and `B` are declarations
with different constructors. `P1` and `Q1` are product declarations with the same two fields in a
different order.

| # | Ill-typed term | Rule that reports it |
|---|---|---|
| P01 | `addInteger "a" 1` | `[sir-types.term.apply.argument]` |
| P02 | `appendString (addInteger 1 2) "x"`, where the inner application stores `String` | `[sir-types.term.apply.result]` |
| P03 | `if 1 then 10 else 20` | `[sir-types.term.if.condition]` |
| P04 | `addInteger (if false then 1 else "a") 1` | `[sir-types.term.if.branch]` |
| P05 | `let x: Integer = "a" in addInteger x 1` | `[sir-types.term.let.value]` |
| P06 | `(λ(x: String). addInteger x 1) "a"`, where the use of `x` stores `Integer` | `[sir-types.term.var.type]` |
| P07 | `addInteger c 1`, where `c` is the constant `"a"` with the stored type `Integer` | `[sir-types.term.const.type]` |
| P08 | `(λ[A](x: A). addInteger x 1) "s"` | `[sir-types.term.apply.argument]` |
| P09 | `let id: ∀A. A → A = λ[A](x: A). 1 in appendString (id "s") "x"` | `[sir-types.term.let.value]` |
| P10 | A match on a value of `A` with the constructors of `B` | `[sir-types.term.match.member]` |
| P11 | `let x: B = y in match x …`, where `y` is a constructor application of `A` | `[sir-types.term.let.value]` |
| P12 | A selection of a field that the constructor does not have | `[sir-types.term.select.field]` |
| P13 | `Cons(1)`, with one argument missing | `[sir-types.term.constr.arity]` |
| P14 | `Cons("a", Nil)` with the stored type `Cons[Integer]` | `[sir-types.term.constr.argument]` |
| P15 | `if c then 10 else 20`, where `c` is a cast of `1` to `Boolean` | `[sir-types.cast.listed-only]` |
| P16 | `1 2`, the application of a constant | `[sir-types.term.apply.function]` |
| P17 | `(λ(x: A). x x) (λ(y: Integer). y)`, where `A` is a type variable | `[sir-types.type.var-bound]` |
| P18 | `let x = "a" in addInteger x 1`, where the binding type is `FreeUnificator` | `[sir-types.type.no-wildcard]` |
| P19 | A variable with no binder | `[sir-types.term.var.bound]` |
| P20 | `(λ[T](x: T). match x { P → 100; Q → 200 }) y`, where the use of `x` stores `B` and `y` is a value of `A` | `[sir-types.term.var.type]` |
| P21 | `(λ[T](x: T). x.a) p`, where the use of `x` stores `Q1` and `p` is a value of `P1` | `[sir-types.term.var.type]` |

### 9.7 Steps

Each step is one commit on the branch of this work, except step 1. Each commit passes
`sbt quick`.

1. **Probes as failing tests.** Add the 21 probes as unit tests, against an entry point of the
   checker that reports nothing. Do not commit them alone: `sbt quick` runs the tests. They land
   in the commit of step 4.
   Check: the tests compile, and each of the 21 fails.
2. **Types.** Build sections 8.1, 8.3 and 8.4.
   Check: each row of the example tables of 8.3 and 8.4 is a test, and it passes.
3. **Declarations.** Build section 8.2 and the two declaration measures of 9.4.
   Check: four tests pass. The two copies of `List` are equal. A constructor with a type
   parameter that its parent does not have is reported. A parameter that is not covariant is
   found. A declaration that is not strictly positive is found.
4. **Terms.** Build sections 8.5 to 8.7, 9.2 and 9.3.
   Check: each probe test of step 1 passes with the rule of its row. Where another rule reports a
   probe first, change the row and say why in the commit. `[sir-types.test.rule-pair]` holds.
5. **Corpus run.** Add the corpus tests and the baseline.
   Check: when the corpus has more than 100 violations, stop and ask the owner before you write
   the baseline. When a rule of section 9.3 reports a violation on plugin output that the lint
   accepted, report it; do not change the rule to hide it. Then give each violation a baseline
   entry with a reason, and add the measures to section 4.
6. **Pass test.** Add the test of `[sir-types.test.after-pass]`, with at least five linked
   programs of scalus-examples.
   Check: no pass adds a violation. When one does, stop and ask: the pass or a rule has a defect.
7. **Build.** Add the MiMa wildcard filter for the package of the checker.
   Check: `sbt quick` passes, and the shared sources compile for JS and Native
   (`sbt "scalusJS/Test/compile; scalusNative/Test/compile"`).
8. **Report.** Add to each open question the numbers that stage 0 gives for it. Ask the owner to
   decide questions 1 and 2.

Stage 0 is done when these three things hold:

- Each probe is reported by a named rule.
- Each violation of the corpus is in a baseline, with a reason.
- No pass adds a violation.

### 9.8 Left to the builder

- The names of the package, the classes and the files. A suggestion for the package:
  `scalus.compiler.sir.typing`.
- The data structures of the checker, and the way a corpus test finds the modules. The lint
  found them by reflection on the JVM: each class whose name ends with `$` and that has a
  `sirModule` method.
- How the checker collects the declarations of its whole input before it reports.
  `[sir-types.decl.unique]` and `[sir-types.type.parent-present]` need them.
- The format of the baseline file, within the rules of section 9.5.
- The linked programs of step 6.
- `typeProxyRepr` has a second argument for the representation. The builder decides how the
  checker finds the full application for `[sir-types.prim.cast-fn]`.

## 10. Later stages

*Informative.* Each stage gets its rules and its steps here when it starts. Three guards bind
them already:

- The elaboration step MUST NOT change the UPLC that the compiler gives a program of the corpus.
  `[sir-types.elab.same-uplc]`
- The elaboration step MUST give a term for which the checker reports no implicit step.
  `[sir-types.elab.no-implicit]`
- A commit of stage 2 that changes a pinned script hash MUST name that hash and the cause in its
  message. `[sir-types.lowering.hash-list]`

| Stage | Starts when | Content | Done when |
|---|---|---|---|
| 1. Elaboration | Stage 0 is done, and open questions 1 and 2 are decided | A step in scalus-core that writes each type argument and each upcast into the term | The corpus has no implicit step, and the same UPLC |
| 2. Lowering | Stage 1 is done | The lowering reads the type arguments and the upcasts. `typeUnifyEnv`, the unifier and `FreeUnificator` go away. A compiler option runs the checker | The pinned hashes hold, or each change is listed |
| 3. Plugin and format | Stage 2 is done, and open question 4 is decided | The plugin writes the explicit form from the type arguments of scalac. A type names its declaration. `TypeProxy` goes away | A module of an older version is rejected with a message that says to compile again |
| 4. Lean translation | A first version, for functions with no polymorphic call: on the SIR of today (not tested). The other functions: stage 1 is done | The `lean-direct` translator of `docs/design/verification-overview.md`, section 6.3 | Lean accepts the output for the corpus; the Lean function and the script agree on sample inputs |
| 5. Proof | Stage 1 is done | A Lean definition of the rules of section 8 and of an evaluation relation for SIR | Progress and preservation are proved |

The aim of stage 5, as a statement: a closed term with no implicit step and no unsafe cast, whose
`Data` inputs meet `[sir-types.assume.data-shape]`, does not get stuck. It gives a value of its
type, or fails with `error`, or does not end.

Stage 3 changes files that the plugin compiles as its own copy. Such a change has to compile on
each Scala version of the build.

## 11. Open questions

*Informative.*

1. **Depth.** Does the upcast relation go under a type argument and an arrow? The candidate: yes,
   at a covariant parameter and at the result of a function, with the parameter of a function in
   the opposite direction. Stage 0 gives the numbers: each depth flow with its rule and the
   variance on its path (`[sir-types.measure.depth-variance]`). A partial flow is not a part of
   this question: it is an upcast of a later argument. Stage 0 does not say what the lowering
   does for each depth flow. Still open.
   Stage 0: the corpus has 220 depth flows. By rule: `match.branch` 81, `constr.argument` 54,
   `cast.depth` 34, `if.branch` 31, `apply.argument` 14, `module.definition` 5, `apply.result` 1.
   No path passes a type parameter that is not covariant. 10 flows pass the parameter of a
   function type. So the candidate accepts each depth flow of the corpus. The corpus also has 45
   partial flows.
2. **Lower bounds.** Eight prelude methods use `[B >: A]`. The candidates: substitute `A` by `B`
   when the method is elaborated, which needs depth at the call; or change the eight signatures.
   Still open; it waits for question 1.
   Stage 0: 11 violations in 9 methods, each in the baseline of scalus-core. The ninth method is
   `Option.contains`. The rules that report them: `apply.argument` 6, `match.branch` 2,
   `if.branch` 1, `constr.argument` 1, `apply.result` 1.
3. **Encoding of the explicit form.** Three candidates for a type argument. A new node. The
   instance, as the stored type of the term that gives the polymorphic value. A table beside the
   term. The lowering needs the polymorphic type and the instance. Decided on 2026-12-14: a new
   node. See "Decision: A new node for a type argument" in section 5.
   Stage 0: 2,571 applications have a polymorphic function part, 2,275 in scalus-core and 296 in
   scalus-examples. Each is an implicit `instantiation`. No strict rule has an implicit
   `instantiation`. The checker does not count the terms that store an instance.
4. **Version of the `.sir` format.** Is a new version, with a `SIRType` that is not binary
   compatible, acceptable in a minor release? Still open; the owner decides before stage 3.
   Stage 0 gives no number for this question.
5. **Polymorphic arguments and GADT-style bodies.** The plugin accepts a polymorphic function as
   an argument, and a body that scalac types by refinement. The rules type the first. The second
   needs an unsafe cast outside a listed module. Do both stay in `@Compile` source? Still open;
   the corpus has no use of either.
   Stage 0: no finding of `[sir-types.type.forall-in-arg]`, of `[sir-types.infer.mono]` and of
   `[sir-types.decl.parent-regular]`. The corpus has 9 unsafe casts outside a listed module, each
   in the test sources: the 8 casts of question 7 and one in `BrokenFib`. It has 58 unsafe casts
   in a listed module.
6. **Match coverage.** `[sir-types.measure.coverage]` gives the count. What does each emitter of
   the lowering do for a missing case? Still open.
   Stage 0: the count is 0. Each of the 804 matches of the corpus has a wildcard case, or a case
   for each constructor of the declaration of its scrutinee type. The plugin closes a match
   itself: for a sum with a constructor that has no case, it adds a wildcard case that fails. So
   this count cannot show a Scala match that is not exhaustive.
7. **Downcast after a type test.** The test sources have eight casts from a datatype type to a
   constructor type, after a pattern such as `case x: Done`. The candidate: the match binds the
   name at the constructor type, with no cast. Still open; stage 0 lists them in the baseline.
   Stage 0: the 8 casts are 2 entries of the baseline of scalus-core, with 4 findings each:
   `EqBudgetStatus$.eqDirectFieldAccess` and `TestStatus$.eqDirectFieldAccess`.
8. **Strict positivity.** `[sir-types.measure.positivity]` gives the count. What does the Lean
   translation do with a declaration that is not strictly positive? Still open; stage 4 decides.
   Stage 0: the count is 0. Each declaration of the corpus is strictly positive. One type
   parameter is not covariant: the parameter of `Codec`, a declaration of the test sources.
9. **Irregular declarations.** `Varargs` breaks `[sir-types.decl.product-params]`, and two
   constructors drop or reorder parameters. Does each one get a fix or a baseline entry? Still
   open; step 5 of section 9.7 lists them.
   Stage 0: 6 declarations break `[sir-types.decl.product-params]`: `AssocMap`, `SortedMap`,
   `Varargs` and `Parts3`, `Split`, `Taken` of `SortCandidates` in the test sources. Each is a
   case class with type parameters. The declaration that the plugin makes at a constructor
   application has no type parameter, and its constructor has them. Each has a baseline entry.
   No constructor breaks `[sir-types.decl.parent-arity]`, `[sir-types.decl.parent-regular]` or
   `[sir-types.decl.no-existential]`: the checker accepts a constructor that reorders
   parameters.
10. **The checker in the plugin.** Does the plugin run the checker on its own output in stage 3?
    Then the checker joins the files that the plugin compiles. Still open.
    Stage 0 gives no number for this question.
11. **Polymorphic definitions with no parameter.** Raised by stage 0. For `def empty[A, B]`, the
    plugin gives the definition the type `∀A B. Unit → T[A, B]`. The type of its value is
    `∀A B. Unit → ∀A B. T[A, B]`, and a use stores `Unit → ∀A B. T[A, B]`. No rule has an
    instance after an arrow, so the corpus had 26 violations: 3 definitions and 23 uses. The
    lint accepted this form. The candidates: the plugin stores one form in the three places; or
    a rule accepts an instance after an arrow. `[sir-types.implicit.forall-move]` makes 25 of
    them forall moves, which the files of flows pin. The baseline lists the one left,
    `List.unboxedNil`. Still open.
12. **Function parts that the plugin writes with another type.** Raised by stage 0. Two forms.
    A use of `typeProxyRepr` stores `* → T`, and its definition has a second parameter: 10
    violations of `[sir-types.term.external.type]`, each in a listed module.
    `[sir-types.prim.cast-fn-only]` turns off the rules of the application, not this rule. In a
    module that is not linked, the function part of an application that the plugin marks
    `fromData` or `toData` can name a derived instance with no definition: 9 violations of
    `[sir-types.term.external.defined]`. The candidate for each form: the checker reads such a
    function part as the listed function. Still open; the baselines list the 19.
13. **Rules that stage 0 found missing.** Raised by stage 0. No rule says that the constructor of
    a constructor type is a constructor of the declaration that its stored parent names. No rule
    compares the copy of a constructor in a constructor type, or in a pattern, with the
    constructor of the declaration. No rule says what a second binder of a type variable in
    scope does; the checker reads the two as one variable. Stage 0 did not measure the three
    cases. Still open.
