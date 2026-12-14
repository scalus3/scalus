import ScalusProofs.BigStep

/-!
# What a derivation says of its parts

`ScalusProofs.BigStep` builds a derivation `Big sv g v` forward, rule by rule (`big_step`). A
premise that a program returned gives one too (`ScalusProofs.BigStep.big_of_returns`), and a
proof reads from it what its parts computed: `big_inv` inverts it, as far as what it runs is
known, and stops where a value it was not given decides the rule, as at the application of a
closure whose body is any term, or at a `case` of what that application returned.

Such a `case` is of a value of any kind, as the closure returns any. `asBool` is what of it a
`case` of two branches takes as a Boolean: of a value it computed, `case2_inv` says which branch
ran, where neither branch computes a function, which the value's fields would be applied to.

This module is under `ScalusProofs/Proofs`, as `BigOfRun` is, and not in `ScalusProofs.BigStep`:
the hash of the library (`LeanWorkspace.environment`) leaves it out, so no check's kept result
changes with it. A proof by hand of the library's own that imports it, as `FindUnique`, hashes it
with its own sources (`LeanManual.proofSources`), so its kept result changes with it. A proof of
another workspace that imports it does not: `LeanManual` hashes the modules under that workspace's
own `Proofs`, and not the library's (verification plan, M2 item 4).

Its declarations are in a namespace of their own, `ScalusProofs.Proofs.Inversion`, so that a name
that `ScalusProofs.BigStep` declares later does not clash with one of them where it is declared.
Where both namespaces are open, as in `FindUnique`, such a name is ambiguous, and is written with
its namespace there.
-/

namespace ScalusProofs.Proofs.Inversion

open PlutusCore.Default (BuiltinSemanticsVariant)
open PlutusCore.UPLC.Term
open PlutusCore.UPLC.CekValue
open PlutusCore.UPLC.CekMachine
open PlutusCore.UPLC.Builtins
open ScalusProofs.BigStep

/-! ## The tactic -/

open Lean Meta Elab Tactic

/-- Whether `e` is, up to unfolding of definitions, a constructor applied, or a literal. -/
def isKnown (e : Expr) : MetaM Bool := do
  let e ← whnfD e
  if e.isLit then return true
  match e.getAppFn with
  | .const n _ => return (← getEnv).isConstructor n
  | _ => return false

/-- Whether a derivation `Big sv g v` is inverted with no split that a value not known would
    make: what `g` runs is known as far as its rule. -/
def invertible (g : Expr) : MetaM Bool := do
  let g ← whnfR g
  let args := g.getAppArgs
  match g.getAppFn.constName? with
  | some ``Goal.eval => isKnown args[1]!
  | some ``Goal.applyAll => isKnown args[1]!
  | some ``Goal.args => isKnown args[4]!
  -- No rule forces a closure: its derivation is closed whatever its body. A closure applied is
  -- inverted where its body is known, so the application of a closure that is any, as a
  -- predicate's, stays as it is.
  | some ``Goal.force => do
    let f ← whnfD args[0]!
    match f.getAppFn.constName? with
    | some ``CekValue.VBuiltin => isKnown f.getAppArgs[2]!
    | some _ => isKnown f
    | none => return false
  | some ``Goal.apply =>
    let f ← whnfD args[0]!
    match f.getAppFn.constName? with
    | some ``CekValue.VLam => isKnown f.getAppArgs[0]!
    | some ``CekValue.VBuiltin => isKnown f.getAppArgs[2]!
    | some _ => isKnown f
    | none => return false
  | some ``Goal.case =>
    let sc ← whnfD args[2]!
    match sc.getAppFn.constName? with
    | some ``CekValue.VCon =>
      let c ← whnfD sc.getAppArgs[0]!
      match c.getAppFn.constName? with
      | some ``Const.Bool | some ``Const.ConstList | some ``Const.ConstDataList
      | some ``Const.ConstPairDataList => isKnown c.getAppArgs[0]!
      | some ``Const.Integer => do
        let n ← whnfD c.getAppArgs[0]!
        if n.isLit then return true
        match n.getAppFn.constName? with
        | some ``Int.ofNat | some ``Int.negSucc => isKnown n.getAppArgs[0]!
        | _ => return false
      | some _ => isKnown c
      | none => return false
    | some ``CekValue.VConstr => isKnown sc.getAppArgs[0]!
    | some _ => isKnown sc
    | none => return false
  | _ => return false

/-- The first hypothesis `Big _ g _` of the goal that `invertible` takes. -/
def findInvertible (goal : MVarId) : MetaM (Option FVarId) := goal.withContext do
  for d in (← getLCtx) do
    if d.isImplementationDetail then continue
    let ty ← instantiateMVars d.type
    if ty.isAppOfArity ``Big 3 then
      if ← invertible ty.getAppArgs[1]! then return some d.fvarId
  return none

/-- A side condition `lhs = rhs` of a rule, with its `lhs` computed to an `Option`'s constructor
    where it comes to one: the branch a `case` of a program's list takes, `Ms[i]?`, which `simp`
    does not unfold, and a builtin's result on values known, `unIData [I n]`. What the
    constructor holds is not computed further: a branch is a part of the program's term as it is,
    and a builtin's value is computed where a rule or a `case` needs it, and no further. A number
    or a Boolean of no variable, as the number of a `case`'s branches, `Ms.length = 2`, is computed
    in full, to a literal `simp` decides: its list may be behind a definition `simp` does not
    unfold. -/
def reduceSide (g : MVarId) (h : FVarId) : MetaM MVarId := g.withContext do
  let ty ← instantiateMVars (← h.getType)
  match ty.eq? with
  | some (α, lhs, rhs) =>
    if lhs.hasMVar then return g
    let lhs' ← whnfD lhs
    if lhs'.isAppOf ``Option.some || lhs'.isAppOf ``Option.none then
      g.replaceLocalDeclDefEq h (← mkEq lhs' rhs)
    else if !lhs.hasFVar && (α.isConstOf ``Nat || α.isConstOf ``Bool) then
      g.replaceLocalDeclDefEq h (← mkEq (← reduce lhs) rhs)
    else return g
  | none => return g

/-- Whether `e` is a variable that a rule's inversion introduced: its name is inaccessible. -/
def isIntroduced (e : Expr) : MetaM Bool := do
  if !e.isFVar then return false
  return (← e.fvarId!.getDecl).userName.hasMacroScopes

/-- Substitutes variables by the equations of side conditions: a variable the inversions
    introduced, by what it equals, and a variable the goal names, by a value that is no variable,
    as what a derivation computes. A variable the goal names is not replaced by another. -/
partial def substIntroduced (g : MVarId) (done : Bool := false) : MetaM (MVarId × Bool) :=
  g.withContext do
  for d in (← getLCtx) do
    if d.isImplementationDetail || !d.userName.hasMacroScopes then continue
    let ty ← instantiateMVars d.type
    let some (_, a, b) := ty.eq? | continue
    if b.isFVar && !a.containsFVar b.fvarId! && ((← isIntroduced b) || !a.isFVar) then
      -- `subst` replaces the right side, where it is a variable.
      return ← substIntroduced (← subst g d.fvarId) true
    if a.isFVar && !b.containsFVar a.fvarId! && ((← isIntroduced a) || !b.isFVar) then
      let r ← g.replace d.fvarId (← mkEqSymm (mkFVar d.fvarId)) (← mkEq b a)
      return ← substIntroduced (← subst r.mvarId r.fvarId) true
  return (g, done)

/-- The side conditions of the goal: its hypotheses the inversions introduced that are equations,
    and not derivations. -/
def sideConditions (g : MVarId) : MetaM (Array FVarId) := g.withContext do
  let mut out := #[]
  for d in (← getLCtx) do
    if d.isImplementationDetail || !d.userName.hasMacroScopes then continue
    let ty ← instantiateMVars d.type
    if ty.isAppOfArity ``Big 3 then continue
    if ty.isEq then out := out.push d.fvarId
  return out

end ScalusProofs.Proofs.Inversion

/-- `big_inv [h₁, …]` inverts the derivations of the main goal's hypotheses as far as what they
    run is known: each rule's parts become hypotheses of their own. Its side conditions are
    simplified, with the lemmas `hᵢ`: an environment's value is read, with a hypothesis of the
    environment where it is past what the environment lists, a builtin's result is computed, where
    its arguments are known, and a branch of a `case` is taken. It stops at a part not known, as
    the body of a closure that is any, at a `case` of a value not known, and at a builtin's result
    on values not known; a goal with no derivation left, as of `error`, is closed. The goals it
    leaves take the main goal's place; the other goals stay as they are. It fails where it changes
    nothing: no derivation was inverted, and no side condition simplified. -/
syntax "big_inv" (" [" term,* "]")? : tactic

open Lean Meta Elab Tactic ScalusProofs.BigStep ScalusProofs.Proofs.Inversion in
elab_rules : tactic
  | `(tactic| big_inv $[ [$ts,*]]?) => do
    let extra : Array Term := (ts.map (·.getElems)).getD #[]
    let lemmas ← extra.mapM fun t => `(Lean.Parser.Tactic.simpLemma| $t:term)
    -- A condition of values not known yet, as a builtin's result on a value a closure computed,
    -- does not simplify, and its goal stays as it is: `simp` does not fail for it. A condition of
    -- literals that differ, as `3 = 2` of a `case` of three branches where a rule takes two, is
    -- false, and its goal is closed (`Nat.reduceEqDiff`, `Bool.false_eq_true`).
    let simpStx ← `(tactic| simp -failIfUnchanged only [List.get?Internal, List.length_cons,
        List.length_nil, Option.some.injEq, PlutusCore.UPLC.CekValue.CekValue.VCon.injEq,
        PlutusCore.UPLC.Term.Const.Bool.injEq, PlutusCore.UPLC.Term.Const.Integer.injEq,
        PlutusCore.UPLC.Term.Const.Data.injEq, Nat.reduceAdd, Nat.reduceEqDiff,
        Bool.false_eq_true, beq_self_eq_true, Bool.or_true, Bool.true_or,
        List.getElem?_cons_zero, List.getElem?_cons_succ,
        PlutusCore.UPLC.CekMachine.caseBranch,
        PlutusCore.UPLC.BuiltinFunctions.Evaluate.evaluateBuiltinFunction, $lemmas,*])
    -- The side conditions of a rule are simplified, and not its derivations: a derivation holds
    -- the terms it runs, which are large, and the conditions decide the values.
    let cleanup (g : MVarId) (fields : Array Expr) : TacticM (List MVarId × Bool) := do
      let conds ← g.withContext do
        fields.filterMapM fun e => do
          if !e.isFVar then return none
          let some d := (← getLCtx).find? e.fvarId! | return none
          let ty ← instantiateMVars d.type
          if ty.isAppOfArity ``Big 3 then return none
          if (← isProp ty) then return some e.fvarId! else return none
      if conds.isEmpty then return ([g], false)
      let mut g := g
      for h in conds do
        g ← reduceSide g h
      setGoals [g]
      let { ctx, simprocs, .. } ← withMainContext <| mkSimpContext simpStx (eraseLocal := false)
      match ← simpGoal g ctx simprocs (fvarIdsToSimp := conds) (simplifyTarget := false) with
      | (none, _) => return ([], true)
      | (some (_, g'), _) => let (g'', s) ← substIntroduced g'; return ([g''], s)
    -- Inverts while a derivation is invertible.
    let rec go (fuel : Nat) : TacticM Unit := do
      if fuel = 0 then
        throwError "big_inv: still inverting after 100000 rounds; a loop over values known?"
      let gs ← getUnsolvedGoals
      let mut out : List MVarId := []
      let mut progress := false
      for g in gs do
        match ← findInvertible g with
        | some h =>
          progress := true
          let subs ← g.cases h
          for s in subs do
            out := out ++ (← cleanup s.mvarId s.fields).1
        | none => out := out ++ [g]
      setGoals out
      if progress then go (fuel - 1)
    -- The side conditions of earlier inversions, whose values a later one decided, are
    -- simplified again, which may decide a value a derivation runs on.
    let rec again (fuel : Nat) : TacticM Unit := do
      if fuel = 0 then throwError "big_inv: still simplifying after 1000 rounds"
      go 100000
      let mut out : List MVarId := []
      let mut changed := false
      for g in ← getUnsolvedGoals do
        let (gs, c) ← cleanup g ((← sideConditions g).map mkFVar)
        out := out ++ gs
        changed := changed || c
      setGoals out
      if changed then again (fuel - 1)
    -- Of the main goal only: `go` and `again` work on every goal they are given.
    let main ← getMainGoal
    let rest := (← getGoals).drop 1
    setGoals [main]
    again 1000
    -- Every change assigns the goal: a case split, a simplified condition, a substitution.
    unless ← main.isAssigned do
      throwError "big_inv: no derivation to invert, and no side condition to simplify"
    setGoals ((← getGoals) ++ rest)

namespace ScalusProofs.Proofs.Inversion

open PlutusCore.Default (BuiltinSemanticsVariant)
open PlutusCore.UPLC.Term
open PlutusCore.UPLC.CekValue
open PlutusCore.UPLC.CekMachine
open PlutusCore.UPLC.Builtins
open ScalusProofs.BigStep

/-! ## A `case` of two branches on a value of any kind -/

/-- The Boolean a `case` of two branches takes a value for, where its fields, if any, are not
    applied: the first branch of `false`, `constr 0 []` and `0`, the second of `true`,
    `constr 1 []`, `1` and an empty list. -/
def asBool : CekValue → Option Bool
  | .VCon (.Bool b) => some b
  | .VCon (.Integer n) => if n = 0 then some false else if n = 1 then some true else none
  | .VConstr 0 [] => some false
  | .VConstr 1 [] => some true
  | .VCon (.ConstList []) => some true
  | .VCon (.ConstDataList []) => some true
  | .VCon (.ConstPairDataList []) => some true
  | _ => none

/-- What `M` computes in `ρ`, where it computes, is a constant: no function, so nothing is
    applied to it. -/
def IsConst (sv : BuiltinSemanticsVariant) (ρ : Environment) (M : Term) : Prop :=
  ∀ f, Big sv (.eval ρ M) f → ∃ c, f = .VCon c

/-- A constant is applied to nothing. -/
theorem not_apply_con {sv : BuiltinSemanticsVariant} {c : Const} {a w : CekValue} :
    ¬ Big sv (.apply (.VCon c) a) w := by
  intro h; cases h

/-- A constant term computes a constant. -/
theorem isConst_const {sv : BuiltinSemanticsVariant} {ρ : Environment} {c : Const} :
    IsConst sv ρ (.Const c) := by
  intro f h; cases h; exact ⟨c, rfl⟩

/-- The branch of `caseBranch` of two branches: the first of `0`, the second of `1`. -/
theorem caseBranch_two {A B mi : Term} {n : Int} (h : caseBranch [A, B] n = some mi) :
    (n = 0 ∧ mi = A) ∨ (n = 1 ∧ mi = B) := by
  simp only [caseBranch, List.foldr] at h
  by_cases h0 : n = 0
  · simp [h0] at h; exact Or.inl ⟨h0, h.symm⟩
  · by_cases h1 : n - 1 = 0
    · simp [h0, h1] at h; exact Or.inr ⟨by omega, h.symm⟩
    · simp [h0, h1] at h

/-- A `case` of two branches that compute constants, on a value it computed of: the value is a
    Boolean, as `asBool` takes it, and the branch it picks computed what the `case` did. -/
theorem case2_inv {sv : BuiltinSemanticsVariant} {ρ : Environment} {A B : Term} {r v : CekValue}
    (hA : IsConst sv ρ A) (hB : IsConst sv ρ B) (h : Big sv (.case ρ [A, B] r) v) :
    ∃ b, asBool r = some b ∧ Big sv (.eval ρ (bif b then B else A)) v := by
  cases h with
  | caseConstr hmi hM hall =>
    rename_i i Vs mi f
    match i, hmi, Vs, hall with
    | 0, hmi, [], hall =>
      cases hall; simp [List.get?Internal] at hmi; subst hmi; exact ⟨false, rfl, hM⟩
    | 1, hmi, [], hall =>
      cases hall; simp [List.get?Internal] at hmi; subst hmi; exact ⟨true, rfl, hM⟩
    | 0, hmi, _ :: _, hall =>
      simp [List.get?Internal] at hmi; subst hmi
      obtain ⟨c, rfl⟩ := hA _ hM
      cases hall with | applyCons hfa _ => exact absurd hfa not_apply_con
    | 1, hmi, _ :: _, hall =>
      simp [List.get?Internal] at hmi; subst hmi
      obtain ⟨c, rfl⟩ := hB _ hM
      cases hall with | applyCons hfa _ => exact absurd hfa not_apply_con
    | i + 2, hmi, _, _ => simp [List.get?Internal] at hmi
  | caseInteger hmi hM =>
    rename_i n mi
    rcases caseBranch_two hmi with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩
    · exact ⟨false, by simp [asBool], hM⟩
    · exact ⟨true, by simp [asBool], hM⟩
  | caseTrue _ hmi hM =>
    simp [List.get?Internal] at hmi; subst hmi; exact ⟨true, rfl, hM⟩
  | caseFalse _ hmi hM =>
    simp [List.get?Internal] at hmi; subst hmi; exact ⟨false, rfl, hM⟩
  | caseUnit hl _ _ => simp at hl
  | casePair hl _ _ _ => simp at hl
  | casePairData hl _ _ _ => simp at hl
  | caseListCons _ hmi hM hall =>
    simp [List.get?Internal] at hmi; subst hmi
    obtain ⟨c, rfl⟩ := hA _ hM
    cases hall with | applyCons hfa _ => exact absurd hfa not_apply_con
  | caseListNil _ hmi hM =>
    simp [List.get?Internal] at hmi; subst hmi; exact ⟨true, rfl, hM⟩
  | caseDataCons _ hmi hM hall =>
    simp at hmi; subst hmi
    obtain ⟨c, rfl⟩ := hA _ hM
    cases hall with | applyCons hfa _ => exact absurd hfa not_apply_con
  | caseDataNil _ hmi hM =>
    simp [List.get?Internal] at hmi; subst hmi; exact ⟨true, rfl, hM⟩
  | casePairDataCons _ hmi hM hall =>
    simp [List.get?Internal] at hmi; subst hmi
    obtain ⟨c, rfl⟩ := hA _ hM
    cases hall with | applyCons hfa _ => exact absurd hfa not_apply_con
  | casePairDataNil _ hmi hM =>
    simp [List.get?Internal] at hmi; subst hmi; exact ⟨true, rfl, hM⟩

/-- A `case` of two branches that compute constants computes a constant. -/
theorem case2_const {sv : BuiltinSemanticsVariant} {ρ : Environment} {A B : Term} {r : CekValue}
    (hA : IsConst sv ρ A) (hB : IsConst sv ρ B) :
    ∀ v, Big sv (.case ρ [A, B] r) v → ∃ c, v = .VCon c := by
  intro v h
  obtain ⟨b, _, h⟩ := case2_inv hA hB h
  cases b
  · exact hA _ h
  · exact hB _ h

/-- A `case` of two branches, on a value `asBool` takes as `b`, computes what its branch of `b`
    does. -/
theorem case2_of_asBool {sv : BuiltinSemanticsVariant} {ρ : Environment} {A B : Term}
    {r v : CekValue} {b : Bool} (hr : asBool r = some b)
    (h : Big sv (.eval ρ (bif b then B else A)) v) : Big sv (.case ρ [A, B] r) v := by
  match r, hr with
  | .VCon (.Bool b'), hr =>
    simp only [asBool, Option.some.injEq] at hr; subst hr
    cases b'
    · exact Big.caseFalse rfl rfl h
    · exact Big.caseTrue rfl rfl h
  | .VCon (.Integer n), hr =>
    by_cases h0 : n = 0
    · subst h0; simp [asBool] at hr; subst hr; exact Big.caseInteger rfl h
    · by_cases h1 : n = 1
      · subst h1; simp [asBool] at hr; subst hr; exact Big.caseInteger rfl h
      · simp [asBool, h0, h1] at hr
  | .VConstr 0 [], hr =>
    simp only [asBool, Option.some.injEq] at hr; subst hr
    exact Big.caseConstr rfl h Big.applyNil
  | .VConstr 1 [], hr =>
    simp only [asBool, Option.some.injEq] at hr; subst hr
    exact Big.caseConstr rfl h Big.applyNil
  | .VCon (.ConstList []), hr =>
    simp only [asBool, Option.some.injEq] at hr; subst hr
    exact Big.caseListNil rfl rfl h
  | .VCon (.ConstDataList []), hr =>
    simp only [asBool, Option.some.injEq] at hr; subst hr
    exact Big.caseDataNil rfl rfl h
  | .VCon (.ConstPairDataList []), hr =>
    simp only [asBool, Option.some.injEq] at hr; subst hr
    exact Big.casePairDataNil rfl rfl h

end ScalusProofs.Proofs.Inversion
