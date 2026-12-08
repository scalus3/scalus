# SIR type system – research

Date: 2026-11-23. Status: research report. No product code was changed. The owner's answers of
the same day are in section 8, and section 6.1 gives what they add.

Scope: which type system SIR has today, where SIR is type-checked, and which type system to
migrate to. The probe sources and the raw logs are local and untracked, in
`docs/internal/local/sir-type-probe/`.

Path legend:

- `sir/` = `scalus-core/shared/src/main/scala/scalus/compiler/sir/`
- `plugin/` = `scalus-plugin/src/main/scala/scalus/compiler/plugin/`

Tags: **[run]** = a probe was run and the output is in the logs. **[read]** = the cited lines were
read. **[survey]** = reported by a read-only survey of the code, not re-read for this report.

## 1. Verdict

1. **SIR is not type-checked by construction.** No standalone checker exists. `SIRChecker` only
   checks that each `TypeProxy` is filled. The lowering rejects many ill-typed terms (14 of 21
   probes), but as a side effect of its work on representations. No check runs after the linker or
   after a SIR pass.
2. **Plugin output is almost always well typed in practice.** scalac checked the source, and the
   plugin copies the scalac types. A throwaway lint ran 50,708 checks on the plugin output of
   three corpora. 50,626 pass a strict rule plus two subtyping rules (`Nothing <: T`, constructor
   `<:` its sum type), which the lint also accepts under a type constructor. The other 82 need a
   hole of the current system. The lint has limits (section 9), so this number is evidence and not a proof.
3. **The holes are real but no plugin output is known to reach them.** Hand-built terms can pass
   the lowering and return a value of the wrong type (P20, P21 in section 3.1). The risk is a
   defect in the plugin or in a pass that nothing would catch. The lint found one known open
   plugin bug in the test sources.
4. **SIR does not fit System Fω.** It has no kinds and no type-level application, so it is below
   Fω. It also has things that are in no System F: implicit instantiation, a wildcard type,
   subtyping, and type variables that match all types.
5. **The type relation is a unifier, not an equality.** Each type variable on each side can become
   any type. By analogy, this is the "consistency" relation of gradual typing with each type
   variable in the role of the dynamic type, and with no runtime check.
6. **Recommendation:** System F with nominal datatypes and explicit coercions. This is the
   first-order fragment of the type system of Plutus IR (System Fωμ). Section 6 gives it, and
   section 7 gives the stages. Two design points stay open: covariance in type arguments and lower
   bounds (section 8).

## 2. What exists today

### 2.1 The type language

`sir/SIRType.scala` [read, whole file].

| Construct | Meaning | Problem |
|---|---|---|
| `Integer`, `ByteString`, `String`, `Boolean`, `Unit`, BLS types, `BuiltinValue` | Builtin base types | None |
| `SumCaseClass(decl, typeArgs)` | A sealed type, by declaration | The declaration object is inside each type node. Two types are equal when the names are equal (`deepDeclCheck` is never set, `SIRUnify.scala:1214, 1267`) |
| `CaseClass(constrDecl, typeArgs, parent)` | A case class, or one case of a sealed type | A case is a subtype of its parent only in "upcasting" mode |
| `Fun(in, out)` | Function type | None |
| `TypeVar(name, optId, kind)` | Type variable | No scope. `kind` (`Transparent`, `Unwrapped`, `Fixed`) is a representation policy, and equality ignores it (`:339-367`) |
| `TypeLambda(params, body)` | Two meanings: `∀` on a function type (`SIR.scala:375-378`) and a type-level `λ` on a declaration (`SIR.scala:141-143`) | One node for two concepts. `typeApply` reduces the second at once (`:991`), so a type operator must never stay in a type |
| `FreeUnificator` | Unifies with all types | Made from Scala `Any` and from wildcard bounds (`plugin/SIRTyper.scala:228, 379`) |
| `TypeNothing` | Bottom type | A subtype of all types only in "upcasting" mode |
| `TypeProxy(ref)` | A mutable reference that closes a cycle in a recursive type | An implementation detail that is visible as a type. Its `hashCode` breaks the case-class contract (audit T10) |
| `TypeNonCaseModule(name)` | A package or a companion object | The V3 lowering has no generator for it (`???`) [survey] |
| `Annotated(tp, annotations)` | A type with a representation hint (`@UplcRepr`) | The unifier removes it; the lowering reads it again |

There is no kind, and no node for the application of a type constructor variable. A type
constructor is always a declared name with all its arguments.

### 2.2 The term language

`sir/SIR.scala` [read, whole file].

- The nodes `Var`, `ExternalVar`, `Apply`, `Select`, `Const`, `IfThenElse`, `Builtin`, `Constr`,
  `Match` and `Cast` store their type in a `tp` field. Nothing computes it again.
- There is no type application node. `LamAbs.typeParams` binds type variables, but `Apply` has no
  type arguments. Each instantiation is inferred by unification.
- A comment in `Apply` says the stored type must become computed: "TODO: make tp computable, not
  stored" (`SIR.scala:391`).

### 2.3 The type relation

`sir/SIRUnify.scala` [read, whole file]. The operator `~=~` is "the two types unify".

| Property | Evidence |
|---|---|
| A type variable on each side unifies with any type. There is no rigid variable. | `:502-507` [read]; `A ~=~ Int` is `true` [run] |
| A second fill of a variable overwrites the first, with no comparison. | `:502-507` [read]; `[A] =>> A -> A ~=~ Int -> String` is `true` [run] |
| There is no occurs check. | `A ~=~ List[A]` is `true` [run]; audit T11 |
| `TypeLambda` is removed on each side. A function becomes polymorphic for free. | `:705-724` [read]; `Int -> Int ~=~ [A] =>> A -> A` is `true` [run] |
| `FreeUnificator` unifies with all types, also inside type arguments. | `:725-728` [read]; `List[Int] ~=~ List[*]` is `true` [run] |
| The least upper bound of two unrelated types is `FreeUnificator`. | `SIRType.scala:1366-1372` [read]; `leastUpperBound(Integer, String)` is `*` [run] |
| Two different declarations with one name are equal. | `:1264-1267` [read]; [run] |
| The "upcasting" mode accepts a case for its parent and the parent for the case. | `:590-675` [read] |
| A cycle is handled by "assume success on a second visit". | `:417-422`, with the comment "Too optimistics ?" [read] |

### 2.4 Where the types come from

- Almost every `tp` is the scalac type of the tree, mapped by `SIRTyper`. The plugin never
  computes the type of an application from the type of the function [survey]. The type of an
  `Apply` is the scalac type of the `Apply` tree (`plugin/SIRCompiler.scala:2700`) [read].
- The plugin gets the type arguments of each call from scalac, converts them to SIR types, and
  drops them (`plugin/SIRCompiler.scala:2642, 3457-3461, 3658-3671`) [read].
- The mapping loses information: `Any` and wildcard bounds become `FreeUnificator`; an opaque type
  becomes its alias; bounds and variance are not recorded; an intersection type keeps one
  component (`plugin/SIRTyper.scala:222-380`) [read].
- The plugin does one unification check: the body of a definition against the declared result
  type. On failure it wraps the body in `SIR.Cast` and reports nothing
  (`plugin/SIRCompiler.scala:1681-1693`) [read].
- `asInstanceOf` is removed and no `Cast` is made (`plugin/SIRCompiler.scala:3364-3369`) [read].
- Two builders make `DataDecl`s: `SIRTyper` for types and `SIRCompiler.makeDataDecl` for
  `SIR.Constr.data`. They use different rules for the parent [survey].

### 2.5 Where a type error can be caught

| Stage | Check | Evidence |
|---|---|---|
| scalac | The Scala source | – |
| Plugin | All proxies filled. Definition body against declared result; a mismatch gives a silent `Cast` | `plugin/SIRTyper.scala:202-204`; `plugin/SIRCompiler.scala:1681-1693` [read] |
| Module decode | `SIRChecker`: all proxies filled. Two call sites | `sir/SIRToExpr.scala:114, 146` [read] |
| Linker | Lookup by name. The type at the reference is never compared with the type of the definition. Declarations with one name: the last one wins | `sir/linking/SIRLinker.scala` [survey] |
| SIR passes | None | `sir/lowering/UplcPipeline.scala:54-59` [read] |
| Lowering | `maybeUpcast` (unify, then `subtypeSeq`, then throw); `calculateApplyType`; a missing representation conversion | `sir/lowering/LoweredValue.scala:106` [read]; other sites [survey] |
| UPLC | None. UPLC is untyped | – |

Details of the lowering [survey, with the quoted lines read]:

- It checks the types of the lowered values, not the `tp` fields. `Var.tp` is not compared with
  the type at the binder: `// TODO: check types are correct` (`sir/lowering/Lowering.scala:173`).
- `LamAbs.typeParams` are dropped: "TODO: add type params to context ... type params are assumed
  implicitly" (`Lowering.scala:277-278`).
- The condition of an `if` is not checked to be `Boolean` (`Lowering.scala:457-460`).
- `Const.tp` and `Builtin.tp` are trusted.
- Inferred instantiations are kept in one mutable environment for the whole lowering
  (`lctx.typeUnifyEnv`). It is not scoped by lambda, and bindings stay after a call. A comment
  names the result a "Heisenbug pattern" (`sir/lowering/LoweringContext.scala:224-229`).
- The lowering repairs types that the plugin left open: "The Scala SIR plugin doesn't always
  substitute output type parameters into Apply.tp" (`Lowering.scala:978-981`).

No test asserts that an ill-typed SIR term is rejected, and no test asserts that a pass keeps
types [survey].

### 2.6 What the types are used for

The types select the generated UPLC: the representation of each value (`Data`, native `Constr`,
builtin list or pair), the conversions between representations, equality, the order of match
branches and the intrinsic to call [survey]. A wrong type on a correct term can thus change the
generated code. `TypeVarKind` and `Annotated` put representation data into the types.

## 3. Evidence

### 3.1 Ill-typed SIR, built by hand [run]

Each term went through `SIRChecker`, the V3 lowering and the CEK machine. `SIRChecker` accepted
all 21 terms.

| # | Ill-typed term | Result |
|---|---|---|
| P01 | `addInteger "a" 1` | Lowering rejects |
| P02 | `appendString (addInteger 1 2 : String) "x"` – stored `Apply.tp` is wrong | Lowering rejects |
| P03 | `if 1 then 10 else 20` | **Lowers, returns `10`** |
| P04 | `addInteger (if false then 1 else "a") 1` | Lowering rejects |
| P05 | `let x: Integer = "a" in addInteger x 1` | Lowering rejects |
| P06 | `(λ(x: String). addInteger (x: Integer) 1) "a"` | Lowering rejects |
| P07 | `addInteger (Const(String "a") : Integer) 1` – `Const.tp` is wrong | Lowers, evaluation fails |
| P08 | `(λ[A](x: A). addInteger x 1) "s"` – a type variable used as `Integer` | Lowers, evaluation fails |
| P09 | `let id: [A] =>> A -> A = λ[A](x: A). 1 in appendString (id "s") "x"` | Lowers, evaluation fails |
| P10 | Match on a value of `A` with the constructors of `B` | Lowering rejects |
| P11 | `let x: B = A.Y in match x ...` | Lowering rejects |
| P12 | Select of a field that does not exist | Lowering rejects |
| P13 | `Cons(1)` – one argument is missing | Lowering rejects |
| P14 | `Cons("a", Nil) : List[Int]` | Lowering rejects |
| P15 | `if (1 as Boolean) then 10 else 20` – a `Cast` | Lowers, evaluation fails |
| P16 | `1 2` – application of a non-function | Lowering rejects |
| P17 | `(λ(x: A). x x) (λ(y: Integer). y)` | Lowering rejects |
| P18 | `let x: * = "a" in addInteger x 1` | Lowering rejects, with an internal representation error |
| P19 | Unbound variable | Lowering rejects |
| P20 | `(λ[T](x: T). match (x: B) { P → 100; Q → 200 }) A.Y` | **Lowers, returns `200`** |
| P21 | `(λ[T](x: T). (x: Q1).a) P1(a = 1, b = 2)`, where `Q1` has the fields `(b, a)` | **Lowers, returns `2`** |

Totals: 14 rejected by the lowering, 4 fail at evaluation, 3 return a value. The 7 terms that pass
the lowering use a type variable, a condition, a constant or a cast. All 21 terms are hand-built.
The plugin cannot emit most of them.

### 3.2 A strict rule on real plugin output [run]

A throwaway lint applied a strict rule to each node: type equality up to renaming of bound
variables, rigid type variables, instantiation of a polymorphic function by one-sided unification
with an occurs check. When a check failed, the lint tried relaxations in a fixed order.

Corpora, all modules that the plugin made:

| Corpus | Modules | Definitions | Nodes |
|---|---|---|---|
| scalus-core, main sources (prelude, ledger API, intrinsics) | 91 | 740 | 22,701 |
| scalus-examples, main sources (validators) | 61 | 281 | 4,252 |
| scalus-core, test sources (regression cases) | 96 | 459 | 11,476 |

| Smallest rule that accepts the check | core main | examples | core tests |
|---|---|---|---|
| Strict | 29,517 | 5,456 | 15,095 |
| + `Nothing <: T` | 220 | 100 | 142 |
| + constructor `<:` its sum type | 52 | 0 | 44 |
| + `FreeUnificator` | 58 | 0 | 0 |
| + a type variable as a wildcard | 11 | 0 | 1 |
| No rule, also not the current unifier | 10 | 0 | 2 |
| **Total checks** | **29,868** | **5,556** | **15,284** |

The two subtyping tiers also accept the rule under a type constructor (`List[Nothing]` for
`List[A]`). Where each rule is used, in checks and in explicit `Cast` nodes:

| Use of subtyping | core main | examples | core tests |
|---|---|---|---|
| `Nothing <: T` at the top of a type | 80 | 102 | 64 |
| `Nothing <: T` under a type constructor | 166 | 3 | 87 |
| Constructor `<:` sum at the top of a type | 200 | 10 | 172 |
| Constructor `<:` sum under a type constructor | 0 | 0 | 10 |

Where the 82 exceptions come from:

- 68 (core main): the intrinsics `IntrinsicHelpers.typeProxy` and `typeProxyRepr`, with the type
  `[V] =>> * -> V`. They are casts (`scalus-core/.../compiler/intrinsics/Intrinsics.scala:15-23`).
  At 10 of the sites the type at the reference has a different arity from the definition.
- 11 (core main): lower-bounded type parameters in the prelude, `[B >: A]`: `List.contains`,
  `appended`, `appendedAll`, `indexOfOption`, `deleteFirst`, `distinct`, `Option.getOrElse`,
  `Option.orElse`. SIR drops the bound, so `A` and `B` are unrelated variables inside the method
  body.
- 2 (core tests): `ZeroArgMethodTestDefs.callsZeroArg` applies a `ByteString` to `Unit`. This is a
  known open plugin bug; its test is `ignore`d ("zero-arg methods in @Compile objects produce
  incorrect SIR", `ZeroArgMethodLoweringTest.scala:33-36`).
- 1 (core tests): `BrokenFib.fib` has an as-pattern variable (`case r @ Cons(...)`) with the type
  `[A] =>> List[A]`. A type constructor is the type of a value.

Features of the 39,854 type annotations:

| Feature | core main | examples | core tests |
|---|---|---|---|
| `TypeLambda` at the root (prenex `∀`) | 7.4% | 6.5% | 7.2% |
| `TypeLambda` after an arrow (`A -> ∀B. ...`) | 0.53% | 0.27% | 0.44% |
| `TypeLambda` in an argument position (rank 2) | 0 | 0 | 0 |
| `TypeLambda` inside a type argument (impredicative) | 0 | 0 | 0 |
| Type variable with no binder in scope | 0 | 0 | 0 |
| `FreeUnificator` | 0.26% | 0 | 0 |
| `TypeNothing` | 0.92% | 0.07% | 1.14% |
| `Annotated` | 1.65% | 0 | 0 |

Other counts:

- 21% of the `Apply` nodes in core main (1,441 of 6,764) apply a polymorphic function. These are
  the sites where a type application node is missing.
- `Cast` nodes: 350 in total. 336 are upcasts, 5 are identities, 8 are downcasts after a type-test
  pattern (`case x: Done`, test sources only), 1 comes from the `BrokenFib` case.
- The type arguments of each constructor pattern agree with the scrutinee type in all 1,502
  patterns that the lint checked. One more pattern hit the debug trap of section 3.6, item 9.
- Constructors in core main: 123 have a parent with no type parameter; 7 pass their own parameters
  to the parent; 4 pass `Nothing` (the `Nil` shape); 2 drop or reorder parameters; 0 refine the
  parent like a GADT. The other corpora have the same shape and also 0 GADT-like constructors.
- 2 declaration names (`List`, `PairList`) have two copies with a different structure. The copies
  differ in the position of the `TypeProxy` only.

### 3.3 Scala features and the SIR they give [run]

| Scala source | Result |
|---|---|
| `def idF[F[_], A](x: F[A])` | The plugin rejects it: "unsupported type: Any AppliedType F[A]". Higher-kinded parameters do not exist in SIR |
| `xs: List[?]` | The plugin rejects it, with a stack trace |
| `def twice(f: [A] => A => A)` | Accepted and lowered. The type is rank 2: `([A] =>> A -> A) -> Int` |
| GADT-style `eval[A](e: Expr[A]): A` | Accepted and lowered. The plugin adds the casts `Int -> A` and `Boolean -> A` and reports nothing |
| `o.asInstanceOf[Option.Some[BigInt]].value` | The plugin drops the cast. The lowering then rejects the select |
| `xs.prepended(o)` with `xs: List[Some[BigInt]]`, `o: Option[BigInt]` | Valid Scala (covariance). The lowering rejects it: "Unsupported conversion ... from DataConstr to ProdDataConstr" |

The last row shows that a constructor type and its sum type can have different representations.
An upcast is thus not always free, and an upcast under a type constructor needs a conversion of
each element.

### 3.4 SIR passes [run]

Five linked programs were linted after each pass: `EraseSpecifications`, `BooleanOptimizer`,
`MutualRecursionElimination`, `StaticArgumentTransformation`. No pass added a failure. This is a
small sample. No pass validates its output [survey].

### 3.5 Builtin types [run]

- Builtin types are in two hand-written tables: `sir/SIRBuiltins.scala` and the `TypeScheme`s in
  `scalus-core/.../uplc/Builtin.scala`. Nothing compares them.
- Compared mechanically: 89 of 101 agree. 1 differs: the scheme of `MkNilPairData` is
  `Unit -> pair data data` (`Builtin.scala:763`), but the builtin returns a list of pairs.
- The converter `SIRType.fromUplcTypeScheme` has no caller and throws for the other 11 builtins.
  It applies a type constructor with `calculateApplyType`, which is for functions
  (`SIRType.scala:1349-1350`). This is the double meaning of `TypeLambda` in practice.

### 3.6 Defects found on the way

1. `SIRUnify` overwrites the first fill of a type variable (`SIRUnify.scala:502-507`).
2. `SIRUnify` has no occurs check (audit T11, still open).
3. The lowering accepts a non-Boolean `if` condition (P03).
4. `SIRType.Fun.show` prints the body of a polymorphic argument in place of the result type
   (`SIRType.scala:266-267`).
5. `SIRType.fromUplcTypeScheme` throws for 11 builtins (dead code).
6. The `TypeScheme` of `MkNilPairData` has the wrong result type.
7. The plugin drops `asInstanceOf` and adds a silent `Cast` for a GADT-style body.
8. The lowering rejects a covariant widening that Scala accepts (section 3.3, last row).
9. Debug traps are left in the constructors of `SIRType.CaseClass`, `SIR.Let` and `SIR.Cast`
   (`SIRType.scala:221-236`, `SIR.scala:359-363, 512-520`). One of them stopped the lint on a
   regression module.

Defects 1 and 2 are in the unifier that the lowering uses to select representations. A fix can
change generated code, so it needs the guard of section 7.

State on 2026-11-23: defects 4, 5, 6 and 9 are fixed on the branch `claude/happy-feistel-0b2674`
(4 commits, each with a test, not merged) [read]. The test of defect 5 compares the two builtin
tables of section 3.5 for each builtin, with a structural comparison and no list of exceptions.

## 4. What SIR needs that plain System F does not have

| Need | Uses in the three corpora | Treatment |
|---|---|---|
| A bottom type at the top of a type (`fail` or `throw` as a branch) | 246 | `error` with a type annotation, as in typed Plutus Core, or an explicit coercion from `Nothing` |
| Constructor type to its sum type, at the top of a type | 382, of which 336 are explicit `Cast` nodes today | An explicit upcast node. The lowering converts the representation where it differs |
| `Nothing` as a type argument: `Nil: List[Nothing]`, `None: Option[Nothing]` | 256 | A constructor takes the type arguments of its datatype (`Nil[A]`). The elaboration needs the expected type |
| Constructor type as a type argument: `List[Some[A]]` for `List[Option[A]]` | 10, test sources only | Open (section 8) |
| Lower bounds `[B >: A]` | 11 checks, in 8 prelude methods | Open (section 8) |
| Casts in intrinsics | 68 | An explicit, trusted cast node, allowed in listed modules only |
| `fromData` | Each validator | Its own node: a decoding boundary with a stated assumption |
| Downcast after a type-test pattern | 8, test sources only | The match binds the variable at the constructor type; no cast |
| Representation of values | 1.65% of annotations in core main, and `TypeVarKind` | A separate layer in the lowering, not part of type equality |

Not needed today: kinds above first order, type-level `λ`, rank above 1, impredicative
instantiation, GADTs.

## 5. Candidate systems

| Need | ML core (HM) | System F + datatypes | Fωμ (Plutus IR) | F<: | FC (GHC Core) |
|---|---|---|---|---|---|
| Prenex polymorphism | yes | yes | yes | yes | yes |
| `∀` after an arrow, rank 2 | no | yes | yes | yes | yes |
| Nominal recursive datatypes | yes | yes | yes | add-on | yes |
| Higher-kinded parameters | no | no | yes | Fω<: only | yes |
| Subtyping (bottom, constructor, covariance) | no | explicit coercions | explicit coercions | native | coercions |
| GADT refinement | no | unsafe cast | unsafe cast | no | native |
| Check is syntax-directed, no unification | no (inference) | yes | yes, with type normalization | no for full F<: | yes |
| Mechanized metatheory to use | many | a fragment of Fωμ | Agda, by IOG | POPLmark | large |
| Direct embedding in Lean | yes | yes for rank 1 | needs universe care | no | no |

- **ML core** is the closest to the current code (inference by unification). It cannot type the
  rank-2 values that the plugin accepts, and an IR must be checked, not inferred.
- **F<:** has native subtyping. But the lowering must insert a representation conversion at each
  subsumption (section 3.3), so an implicit rule is a cost for a compiler IR. Its metatheory is
  also the hardest of the five.
- **FC** gives GADTs and safe newtype coercions. The corpora have no GADT and 68 cast sites. FC is
  too much for that.
- **Fωμ** is the type system of the Plutus tool chain and has a mechanized metatheory. It adds
  kinds, type-level functions and type normalization. Scalus has no use for them today, because
  the plugin rejects higher-kinded parameters.
- **System F with nominal datatypes** is the part of Fωμ that the corpora use. A later move to Fω
  adds kinds and type application and changes nothing else.

## 6. Recommended target

System F with nominal datatypes and explicit coercions.

```
kinds   κ ::= ★ | κ → κ                  first order only for now: arities of type constructors
types   τ ::= α | B | T τ̄ | τ → τ | ∀α. τ
        T  = a declared datatype, a declared constructor type, or list / pair / array
terms   e ::= x | λ(x: τ). e | e e | Λα. e | e [τ]
            | let / letrec with type annotations
            | C [τ̄] (ē) | match e { C x̄ → e ... } : τ | e.field
            | const | builtin | if | error [τ]
            | upcast(e, τ) | fromData [τ] (e) | unsafeCast(e, τ)
```

Rules, in words:

1. **Equality of types is equality up to renaming of bound variables.** No unification, no
   wildcard. A type variable is equal only to itself.
2. **Instantiation is explicit**: `e [τ]`. The plugin has the type arguments from scalac. A type
   argument has no `∀` inside (predicative).
3. **A datatype is a name plus arguments.** One environment holds the declarations. Recursion goes
   through the name. `TypeProxy` and the embedded declaration copies go away.
4. **`upcast(e, τ)` is the only subsumption.** The checker accepts it for two cases: a constructor
   type to its parent, and `Nothing` to any type. Both apply at the top of the type only. The
   lowering converts the representation where it differs.
5. **`fromData [τ]` is a decoding boundary.** Its result has the type `τ` under the assumption that
   the input `Data` has the shape of `τ`. Today the decoding is lazy and checks nothing.
6. **`unsafeCast` is the trusted base.** It covers `typeProxy`, `typeProxyRepr` and a GADT-style
   body. A build can list or forbid it.
7. **Builtin types come from one table**, generated from the UPLC `TypeScheme`s.
8. **Representation is not part of the type.** The lowering has its own judgment "value of type
   `τ` in representation `ρ`". A representation policy belongs to the binder of a type parameter,
   not to each occurrence of the variable. With explicit instantiation the lowering knows each
   type argument at the call site, so `typeUnifyEnv` goes away.

What this gives:

- **A checker** of a few hundred lines, linear in the size of the term, with no unification. It can
  run after the plugin, after the linker and after each pass.
- **A soundness statement** that can be proved: a well-typed term with no `unsafeCast`, whose
  `fromData` inputs have the declared shape, does not get stuck. It returns a value, fails by
  `error` or runs out of budget. Progress and preservation for this calculus are textbook results.
  System Fωμ has a mechanized proof in Agda by IOG, and the compilation of datatypes and recursion
  to Fωμ is published (see Sources).
- **A base for the `lean-direct` translation** of `docs/design/verification-overview.md`: a
  datatype becomes an `inductive`, and a rank-1 `∀` becomes an implicit Lean argument or a set of
  monomorphic instances (section 6.1). The aim: a term that the checker accepts gives Lean code
  that Lean accepts. Lean then checks that code again, which is evidence and not a proof.

What it does not give:

- **Logical consistency.** With `error` and `letrec` each type has a term, as in Haskell and in
  Plutus Core. Consistency is a property of Lean, not of SIR. The Lean translation must model
  failure and non-termination explicitly; the verification document lists termination as open.
- **A proof that the lowering is correct.** That is a separate and much larger theorem. The
  soundness statement needs an evaluation relation for SIR, which does not exist today.

### 6.1 The Lean route: what it adds

The owner chose SIR → Lean as the first Lean route (section 8, question 3). This is the
`lean-direct` tactic of `docs/design/verification-overview.md` §6.3, planned for its phase 2 and
not built.

Built today [read, `docs/design/verification-details/lean-types.md`]: `LeanTypes` writes a Lean
`structure` or `inductive` for a Scala type, with its `Data` encoding. The output is monomorphic
(`Option_Integer`, `List_TxOut`) and passes no function as an argument, because of Blaster. A type
that contains itself, and a part that is a function, stay `Data`.

What a translator of terms needs from the type system:

| Need | Why | In the target of section 6 |
|---|---|---|
| The type arguments of each call | A monomorphic output needs them to select the instance (`Option_Integer`). A polymorphic output needs them where Lean cannot infer an implicit argument | Rule 2. Today the plugin drops them |
| Explicit coercions | Lean has no subtyping and no constructor types. `upcast` to a parent becomes an injection function; `Nothing` to `τ` becomes the failure value | Rule 4 |
| Strictly positive datatypes | The Lean kernel rejects a datatype that has itself to the left of an arrow in a field [run]. Fωμ accepts it as a recursive type | New rule: the checker tests each declaration. Not measured on the corpora; the lint must count it |
| Predicative instantiation | A type argument with a `∀` inside does not fit a Lean parameter of sort `Type` [run] | Rule 2 |
| The decoding boundary | The script reads `Data`; a statement is about typed values | Rule 5. Open: the on-chain `fromData` is lazy and checks nothing, and the `T.fromData` of `LeanTypes` returns `none` for a wrong shape. They are not the same function. A theorem over typed values does not cover a malformed datum that the script accepts (overview §10, question 8) |
| A model of `error` and of `letrec` | A Lean function is total | Not part of the type system. See below |

Failure and recursion. §6.3 plans `Option` or `Except` for a generated function, and lists the
termination argument as an open question. A candidate is Lean's `partial_fixpoint`: the
definition needs no termination proof, and Lean gives its equation as a theorem. The four Lean
workspaces of Scalus pin Lean 4.24.0 [read]. These shapes, written by hand, were run on that
version [run]:

| Definition | Result |
|---|---|
| `gcd` on `Int`, tail-recursive, result `Option Int` | Accepted. `gcd 12 18` gives `some 6` |
| A function that calls itself for ever, result `Option Int` | Accepted. "It returns `none`" is a proved theorem (`loop_none`) |
| A sum and a list `map`, not tail-recursive, result `Option` | Accepted |
| Two mutually recursive functions, result `Option` | Accepted |
| A recursive call inside a lambda that goes to another generated function (`Lst.mapO`) | Rejected: Lean cannot prove that the call is monotone |
| The same shape with Lean's own `List.mapM` | Accepted |
| The sum with result `Except String Int` | Rejected: no `MonoBind` instance |
| The sum with result `Int` | Rejected |
| `gcd` with result `Int`, or `Except`, tail-recursive | Accepted |
| `gcd` with result `Int`, without `partial_fixpoint` | Rejected: Lean asks for a termination proof |

What this shows, and what it does not:

- **`Option` is a candidate, not a result.** It took each shape that was tried but one. `none` is
  the value for `error` and for a function that does not return.
- **Recursion through a generated higher-order function is not taken as it is.** Lean needs a
  monotonicity lemma for that function (attribute `partial_fixpoint_monotone`; Lean has such
  lemmas for its own `List.mapM`), or the prelude function must map to a Lean function that has
  one. Neither was tried.
- **The form that the Lean kernel takes is the form that the existing design avoids for Blaster.**
  The accepted forms that are not tail-recursive use `bind`, and the list `map` takes a function
  argument. `LeanTypes` avoids both (`lean-types.md`: "No function is passed as an argument").
  Blaster on a `partial_fixpoint` definition was not tried. Its sources and its README do not
  mention `partial_fixpoint` (checkout of 2026-08-25), and the recursive functions in its README
  are structural.
- A structurally recursive function can stay a plain total function.

Effect on the choice of system: the Lean route supports the first-order core of section 6. Of
the features that full Fωμ adds, Lean does not take unrestricted recursive types. It takes
higher-kinded parameters (`F : Type → Type`).

Effect on the order of work [design reasoning, not tested]: the translator needs stage 1 for a
call of a polymorphic function. It needs nothing from stages 2 and 3. A first version for
functions with no polymorphic call can start on the SIR of today.

Limits of the route:

- **The proof is about the Lean function, not about the script.** The translation is trusted
  (overview §7). A declared mapping proved by `blaster-uplc` closes the gap for one function, on
  the domain of that proof (overview §6.3).
- **The Lean check is partial.** The parts that stay `Data` have no Lean type.
- **The output can be hard to read** [not measured]. A SIR pattern is flat (one constructor and
  its variable names), so a nested Scala pattern becomes nested matches, and SIR names are full
  names.
- A later TASTy → Lean route is not judged here. The owner's work on a Lean backend in the Scala 3
  compiler was not read for this report.

## 7. Migration stages

Each stage is useful alone.

| Stage | Change | Guard |
|---|---|---|
| 0. Lint | A strict checker with its own type relation. The known relaxations are counted exceptions. It runs in tests on the prelude, on the examples and after each pass. It changes no product code | None needed: no generated code changes |
| 1. Elaborate | One step makes instantiations and upcasts explicit. First inside scalus-core, by one principled unifier, with no change of the `.sir` format. The lint exceptions go to zero | UPLC output identical on the corpus |
| 2. Lowering | The lowering reads the explicit instantiations. `typeUnifyEnv`, the wildcard unifier and `FreeUnificator` go away. The unifier defects 1 and 2 of section 3.6 end here | Pinned script hashes and ExUnits |
| 3. Format | The plugin writes the explicit form from the scalac type arguments. Types refer to declarations by name. `TypeProxy` goes away. New `SIRVersion` | Old modules are rejected with "recompile" |
| 4. Lean translation | The `lean-direct` translator (section 6.1). Functions with no polymorphic call can start on the SIR of today; the others need stage 1. Stages 2 and 3 are not needed | Lean accepts the output for the corpus; the Lean function and the script agree on sample inputs |
| 5. Proof | A Lean definition of the typing rules and of an evaluation relation for SIR; progress and preservation | – |

Constraints:

- `scalus.compiler.sir` is a mixed MiMa package. A change of `SIRType` or `SIR` needs per-symbol
  filters or a major version.
- `.sir` modules are versioned by `SIRVersion`. Stage 3 breaks the format.
- The types select the generated code. Stages 1–3 must keep script hashes; a corpus test with
  byte-identical output is the guard.
- The plugin compiles its own copy of 25 files of scalus-core (`copySharedFiles`, `build.sbt:438`),
  with `SIR.scala`, `SIRType.scala`, `SIRUnify.scala` and `SIRBuiltins.scala` among them [read]. A
  change of one of these files is a change of the plugin. It must compile on each Scala version
  of the cross build, it cannot use a core file outside that list, and code in a constructor runs
  when user code compiles. A checker that the plugin runs must be in that list.

## 8. Open questions

For the owner:

1. "Consistency": type soundness (progress and preservation), or logical consistency?
   **Answered 2026-11-23: type soundness.**
2. Must `@Compile` source be able to abstract over a type constructor, as in
   `trait Functor[F[_]]`? The first wording of this question said "on-chain code", which was
   wrong: UPLC is untyped, and the question is about the Scala source that the plugin compiles.
   Today the plugin rejects such a parameter, and `SIRType` has no form for a type variable
   applied to arguments. If yes, the target needs kinds above first order.
   **Answered 2026-11-24: no. The target is the System F core of section 6.**
3. Lean: is the route SIR → Lean (`lean-direct`), or Scala → Lean inside the Scala 3 compiler?
   **Answered 2026-11-23: SIR → Lean first. TASTy → Lean is a later exploration, not decided.**
   Section 6.1 gives what this adds.
4. Is a new `SIRVersion` with a binary-incompatible `SIRType` acceptable in a minor release?
5. Must rank-2 function values (`[A] => A => A`) and GADT-style matches stay supported on-chain?

Open design points:

6. **Covariance under a type constructor.** Scala accepts `List[Some[A]]` for `List[Option[A]]`.
   The representations differ, so the conversion must map the elements, and today the lowering
   rejects the case. Options: reject it in the plugin with a clear message, or insert a map. The
   corpora have 10 uses, all in test sources.
7. **Lower bounds `[B >: A]`.** The 11 mismatches are inside the bodies of 8 prelude methods, where
   a value of type `A` is used at type `B`. Options: record the bound on the type parameter and
   allow an upcast from `A` to `B`; or type the method with one parameter and widen the receiver
   at the call site, which needs point 6; or change the 8 signatures. Not decided here.

## 9. Method and limits

- Read in full: `SIRType.scala`, `SIR.scala`, `SIRUnify.scala`, and the type mapping of
  `SIRTyper.scala`. Three read-only surveys covered the plugin, the lowering and the passes; this
  report marks their unverified claims as [survey].
- The lint is a throwaway of about 450 lines with its own unifier. It checks: variables against
  their binders (pattern variables included), applications, let bindings, constructor arguments,
  selects, conditions, branches, constants, builtins, and the type arguments of patterns. It does
  not check the content of declarations, exhaustiveness, or the definitions inside the lowering's
  support modules. Its two subtyping tiers accept the rule under a type constructor too.
- The corpora are the prelude, the ledger API, the intrinsics, the examples and the test sources
  of scalus-core. User code can use features that they do not have (rank 2, GADT-style matches).
- The claims about Plutus IR and its Agda metatheory come from the papers and the repository
  listed below. These statements are from memory and were not checked again: the typed `error` of
  Plutus Core; the Lean row of the table in section 5; the remarks on GHC Core, F<: and POPLmark.
- The Lean statements of section 6.1 marked [run] were checked with Lean 4.24.0 and no packages,
  on three throwaway files in `docs/internal/local/sir-type-probe/lean/` (`Shape.lean`,
  `Rejected.lean`, `Fixpoint.lean`). The files are written by hand. Not checked: a translation of
  real SIR, Blaster on these definitions, a monotonicity lemma for a generated higher-order
  function, and the strict positivity of the declarations in the corpora.
- The split of the last stage into "Lean translation" and "Proof" (section 7) is a proposal of
  this report, made after the owner's answer to question 3.
- The earlier audit (`docs/internal/local/UPLC_CORRECTNESS_AUDIT.md`, findings T1–T12) fixed
  type-variable defects one by one. This report is about the design that makes such defects
  possible.

## Sources

- Chapman, Kireev, Nester, Wadler. "System F in Agda, for Fun and Profit". MPC 2019.
  https://homepages.inf.ed.ac.uk/wadler/papers/mpc-2019/system-f-in-agda.pdf
- Peyton Jones, Gkoumas, Kireev, MacKenzie, Nester, Wadler. "Unraveling Recursion: Compiling an IR
  with Recursion to System F". MPC 2019.
  https://homepages.inf.ed.ac.uk/wadler/papers/mpc-2019/unraveling.pdf
- `plutus-metatheory`, the mechanized metatheory of Plutus Core in Agda.
  https://github.com/IntersectMBO/plutus/tree/master/plutus-metatheory
