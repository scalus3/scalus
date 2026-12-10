import ScalusProofs.BigStep

/-! # From a run to a derivation

    The converse of `Big.run`: where the machine, from where a part starts on no stack, comes to a
    value, the part computes it (`Big.of_reaches`). So a program that returns, or halts, has a
    derivation of what it computes (`big_of_returns`, `big_of_succeeds`), and a proof reads from it
    what the program's parts computed, by cases on the rules, as the example below does. Where a
    statement's premise is that a program returns, as `count(predicate) == 1` is, so it reads that
    each application of the predicate returned a value, of a closure whose code no proof knows.

    A part computes one value (`Big.unique`), and does not both compute one and fail
    (`Big.not_fails`): the same closure applied to the same value computes the same in every
    program that applies it.

    The proof: a run over a stack `k` is the run over none, with `k` under its frames, until it
    returns a value on no stack, and from there the run from that value returned to `k`
    (`stepN_over`, `split_run`). So the run of a part's first part is its own, and the rest of the
    run is shorter; by induction over twice the steps, and one more for a part that goes on after
    its first part has computed (`Goal.rank`), as that first part may take all its steps.

    It is a module of `ScalusProofs/Proofs`, and not part of `ScalusProofs.BigStep`: no check imports
    it, so the hash of the library, which every kept result rests on, does not change with it. -/

namespace ScalusProofs.BigStep

open PlutusCore.Default (BuiltinSemanticsVariant)
open PlutusCore.UPLC.Term
open PlutusCore.UPLC.CekMachine
open PlutusCore.UPLC.CekValue
open PlutusCore.UPLC.Builtins
open PlutusCore.UPLC.BuiltinFunctions.Evaluate (evaluateBuiltinFunction)
open ScalusProofs.Run
open ScalusProofs.Runs

/-- `S` over the stack `k`: its frames on top of `k`'s. A state with no stack is as it is. -/
def over (k : Stack) : State → State
  | .Eval s ρ t => .Eval (s ++ k) ρ t
  | .Return s v => .Return (s ++ k) v
  | S => S

/-- The frames that apply a value to `Vs`, over `s` and then `k`. -/
theorem folding_append (Vs : List CekValue) (s k : Stack) :
    step.folding Vs s ++ k = step.folding Vs (s ++ k) := by
  induction Vs with
  | nil => rfl
  | cons V Vs ih => simp [step.folding, ih]

theorem evalBuiltin_over (sv : BuiltinSemanticsVariant) (s k : Stack) (b : BuiltinFun)
    (Vs : List CekValue) :
    evalBuiltin sv (s ++ k) b Vs = over k (evalBuiltin sv s b Vs) := by
  unfold evalBuiltin
  split <;> rfl

/-- A step from a term does not look at the stack below it. -/
theorem step_over_eval (sv : BuiltinSemanticsVariant) (s k : Stack) (ρ : Environment) (t : Term) :
    step sv (.Eval (s ++ k) ρ t) = over k (step sv (.Eval s ρ t)) := by
  cases t with
  | Var i => simp only [step]; split <;> rfl
  | Constr i Ts => cases Ts <;> rfl
  | _ => rfl

/-- A step from a value returned to a frame does not look at the stack below that frame. -/
theorem step_over_return (sv : BuiltinSemanticsVariant) (x : Frame) (s k : Stack) (V : CekValue) :
    step sv (.Return (x :: (s ++ k)) V) = over k (step sv (.Return (x :: s) V)) := by
  cases x with
  | ForceFrame =>
    cases V with
    | VBuiltin b Vs η =>
      cases η with
      | One a => cases a <;> simp [step, evalBuiltin_over, over]
      | More a η => cases a <;> rfl
    | _ => rfl
  | LeftApplicationToTerm M ρ => rfl
  | LeftApplicationToValue A =>
    cases V with
    | VBuiltin b Vs η =>
      cases η with
      | One a => cases a <;> simp [step, evalBuiltin_over, over]
      | More a η => cases a <;> rfl
    | _ => rfl
  | RightApplicationOfValue F =>
    cases F with
    | VBuiltin b Vs η =>
      cases η with
      | One a => cases a <;> simp [step, evalBuiltin_over, over]
      | More a η => cases a <;> rfl
    | _ => rfl
  | ConstructorArgument i Vs Ts ρ => cases Ts <;> rfl
  | CaseScrutinee Ms ρ =>
    cases V with
    | VConstr i Vs =>
      cases h : List.get?Internal Ms i <;> simp only [step, h] <;> simp [over, folding_append]
    | VCon c =>
      cases c <;> simp only [step] <;> (repeat' split) <;> simp_all [over, folding_append]
    | _ => rfl

/-! ## A run over a stack -/

/-- A run that fails returns nothing. -/
theorem stepN_error {sv : BuiltinSemanticsVariant} {n : Nat} {s : Stack} {v : CekValue} :
    stepN sv .Error n ≠ .Return s v := by
  rw [stepN_of_terminal sv _ (Or.inr (Or.inl rfl))]
  exact State.noConfusion

/-- A run that halted returns nothing more. -/
theorem stepN_halt_ne {sv : BuiltinSemanticsVariant} {n : Nat} {V : CekValue} {s : Stack}
    {v : CekValue} : stepN sv (.Halt V) n ≠ .Return s v := by
  rw [stepN_of_terminal sv _ (Or.inl ⟨V, rfl⟩)]
  exact State.noConfusion

/-- A run from a value on no stack returns that value: it halts after it. -/
theorem ret_nil {sv : BuiltinSemanticsVariant} {n : Nat} {V v : CekValue}
    (h : stepN sv (.Return [] V) n = .Return [] v) : V = v := by
  cases n with
  | zero => cases h; rfl
  | succ n => exact absurd h stepN_halt_ne

/-- The run of `S` over `k`: it is `S`'s own over `k`, until `S`'s returns a value on no stack,
    `v`, from where it is the run from `v` returned to `k`. -/
theorem stepN_over (sv : BuiltinSemanticsVariant) (k : Stack) :
    ∀ (n : Nat) (S T : State), stepN sv (over k S) n = T →
      (∃ m ≤ n, ∃ v, stepN sv S m = .Return [] v ∧ stepN sv (.Return k v) (n - m) = T) ∨
        T = over k (stepN sv S n) := by
  intro n
  induction n with
  | zero => intro S T h; exact Or.inr h.symm
  | succ n ih =>
    intro S T h
    have going : ∀ S, step sv (over k S) = over k (step sv S) →
        stepN sv (over k S) (n + 1) = T →
        (∃ m ≤ n + 1, ∃ v, stepN sv S m = .Return [] v ∧
          stepN sv (.Return k v) (n + 1 - m) = T) ∨ T = over k (stepN sv S (n + 1)) := by
      intro S hs h
      have h : stepN sv (over k (step sv S)) n = T := by rw [← hs]; exact h
      rcases ih _ _ h with ⟨m, hm, v, h₁, h₂⟩ | h'
      · exact Or.inl ⟨m + 1, by omega, v, h₁, by rw [Nat.add_sub_add_right]; exact h₂⟩
      · exact Or.inr h'
    cases S with
    | Eval s ρ t => exact going _ (step_over_eval sv s k ρ t) h
    | Return s V =>
      cases s with
      | nil => exact Or.inl ⟨0, Nat.zero_le _, V, rfl, by simpa [over] using h⟩
      | cons x s => exact going _ (step_over_return sv x s k V) h
    | Halt V =>
      right
      rw [← h]
      simp only [over, stepN_of_terminal sv _ (Or.inl ⟨V, rfl⟩)]
    | Error =>
      right
      rw [← h]
      simp only [over, stepN_of_terminal sv _ (Or.inr (Or.inl rfl))]
    | BudgetExhausted =>
      right
      rw [← h]
      simp only [over, stepN_of_terminal sv _ (Or.inr (Or.inr rfl))]

/-- A state over `k` is a value on no stack only where `k` is empty. -/
theorem over_eq_return_nil {k : Stack} {S : State} {v : CekValue} (h : over k S = .Return [] v) :
    k = [] ∧ S = .Return [] v := by
  cases S with
  | Return s w =>
    simp only [over, State.Return.injEq, List.append_eq_nil_iff] at h
    obtain ⟨⟨rfl, rfl⟩, rfl⟩ := h
    exact ⟨rfl, rfl⟩
  | _ => simp [over] at h

/-- A run over `k` that returns a value on no stack: `S`'s own run returned a value first, in
    `m` of its steps, and the run from it returned to `k` comes to the end in the rest. -/
theorem split_run {sv : BuiltinSemanticsVariant} {k : Stack} {n : Nat} {S : State} {v : CekValue}
    (h : stepN sv (over k S) n = .Return [] v) :
    ∃ m ≤ n, ∃ w, stepN sv S m = .Return [] w ∧ stepN sv (.Return k w) (n - m) = .Return [] v := by
  rcases stepN_over sv k n S _ h with h' | h'
  · exact h'
  · obtain ⟨rfl, hS⟩ := over_eq_return_nil h'.symm
    exact ⟨n, Nat.le_refl _, v, hS, by rw [Nat.sub_self]; rfl⟩

/-! ## From a run to a derivation -/

/-- A part whose run goes on, after its first part has computed, to the next argument or value:
    its first part's run may take all its steps. -/
def Goal.rank : Goal → Nat
  | .applyAll _ _ => 1
  | .args _ _ _ _ _ => 1
  | _ => 0

/-- `big_of_stepN_lt` below `N`: what the machine computes in `n` steps from where `g` starts
    on no stack, with `2 * n + g.rank < N`, `g` computes. The hypothesis of each part's step
    below, for the shorter runs of its own parts. -/
abbrev BigBelow (sv : BuiltinSemanticsVariant) (N : Nat) : Prop :=
  ∀ n (g : Goal) v, 2 * n + g.rank < N → stepN sv (g.start []) n = .Return [] v → Big sv g v

/-- A term computes what its run comes to: a value at once, and of parts what the rule of the
    term makes of what their runs, each shorter, come to. -/
theorem big_of_stepN_eval {sv : BuiltinSemanticsVariant} {N n : Nat} {ρ : Environment} {t : Term}
    {v : CekValue} (ih : BigBelow sv N) (hlt : 2 * n + (Goal.eval ρ t).rank < N + 1)
    (h : stepN sv ((Goal.eval ρ t).start []) n = .Return [] v) : Big sv (Goal.eval ρ t) v := by
  simp only [Goal.rank] at hlt
  cases n with
  | zero => cases t <;> simp [Goal.start, stepN] at h
  | succ n =>
    have h : stepN sv (step sv (.Eval [] ρ t)) n = .Return [] v := h
    cases t with
    | Var i =>
      cases hv : List.get?Internal ρ i with
      | none =>
        simp only [step, hv] at h
        exact absurd h stepN_error
      | some V =>
        simp only [step, hv] at h
        obtain rfl := ret_nil h
        exact Big.var hv
    | Const c => obtain rfl := ret_nil h; exact Big.const
    | Lam M => obtain rfl := ret_nil h; exact Big.lam
    | Delay M => obtain rfl := ret_nil h; exact Big.delay
    | Builtin b => obtain rfl := ret_nil h; exact Big.builtin
    | Error => exact absurd h stepN_error
    | Force M =>
      have h : stepN sv (over [.ForceFrame] (.Eval [] ρ M)) n = .Return [] v := h
      obtain ⟨m, hm, f, h₁, h₂⟩ := split_run h
      exact Big.force (ih m (.eval ρ M) f (by simp only [Goal.rank]; omega) h₁)
        (ih (n - m) (.force f) v (by simp only [Goal.rank]; omega) h₂)
    | Apply M N =>
      have h : stepN sv (over [.LeftApplicationToTerm N ρ] (.Eval [] ρ M)) n = .Return [] v := h
      obtain ⟨m, hm, f, h₁, h₂⟩ := split_run h
      obtain ⟨r, hr⟩ : ∃ r, n - m = r + 1 := by
        cases hnm : n - m with
        | zero => rw [hnm] at h₂; simp [stepN] at h₂
        | succ r => exact ⟨r, rfl⟩
      rw [hr] at h₂
      have h₂ : stepN sv (over [.RightApplicationOfValue f] (.Eval [] ρ N)) r = .Return [] v := h₂
      obtain ⟨m', hm', a, h₃, h₄⟩ := split_run h₂
      obtain ⟨r', hr'⟩ : ∃ r', r - m' = r' + 1 := by
        cases hrm : r - m' with
        | zero => rw [hrm] at h₄; simp [stepN] at h₄
        | succ r' => exact ⟨r', rfl⟩
      rw [hr'] at h₄
      have h₄ : stepN sv (step sv (.Return [.RightApplicationOfValue f] a)) r' = .Return [] v := h₄
      rw [step_right_application] at h₄
      exact Big.app (ih m (.eval ρ M) f (by simp only [Goal.rank]; omega) h₁)
        (ih m' (.eval ρ N) a (by simp only [Goal.rank]; omega) h₃)
        (ih (r' + 1) (.apply f a) v (by simp only [Goal.rank]; omega) h₄)
    | Constr i Ts =>
      cases Ts with
      | nil => obtain rfl := ret_nil h; exact Big.constrNil
      | cons M Ms =>
        exact Big.constr (ih n (.args i [] ρ M Ms) v (by simp only [Goal.rank]; omega) h)
    | Case N Ms =>
      have h : stepN sv (over [.CaseScrutinee Ms ρ] (.Eval [] ρ N)) n = .Return [] v := h
      obtain ⟨m, hm, sc, h₁, h₂⟩ := split_run h
      exact Big.case (ih m (.eval ρ N) sc (by simp only [Goal.rank]; omega) h₁)
        (ih (n - m) (.case ρ Ms sc) v (by simp only [Goal.rank]; omega) h₂)

/-- A value applied to a value: a lambda's body, run on the argument, or a builtin's result,
    or the builtin waiting for more. -/
theorem big_of_stepN_apply {sv : BuiltinSemanticsVariant} {N n : Nat} {f a : CekValue}
    {v : CekValue} (ih : BigBelow sv N) (hlt : 2 * n + (Goal.apply f a).rank < N + 1)
    (h : stepN sv ((Goal.apply f a).start []) n = .Return [] v) : Big sv (Goal.apply f a) v := by
  simp only [Goal.rank] at hlt
  cases n with
  | zero => simp [Goal.start, stepN] at h
  | succ n =>
    have h : stepN sv (step sv (.Return [.LeftApplicationToValue a] f)) n = .Return [] v := h
    cases f with
    | VLam M ρ =>
      exact Big.applyLam (ih n (.eval (a :: ρ) M) v (by simp only [Goal.rank]; omega) h)
    | VBuiltin b Vs η =>
      cases η with
      | One x =>
        cases x with
        | ArgV =>
          cases hb : evaluateBuiltinFunction sv b (a :: Vs) with
          | none =>
            simp only [step, evalBuiltin, hb] at h
            exact absurd h stepN_error
          | some V =>
            simp only [step, evalBuiltin, hb] at h
            obtain rfl := ret_nil h
            exact Big.applyBuiltin hb
        | ArgQ => exact absurd h stepN_error
      | More x η =>
        cases x with
        | ArgV => obtain rfl := ret_nil h; exact Big.applyPartial
        | ArgQ => exact absurd h stepN_error
    | VCon c => exact absurd h stepN_error
    | VDelay M ρ => exact absurd h stepN_error
    | VConstr i Vs => exact absurd h stepN_error

/-- A value applied to values in turn: the first application's run, then the rest's. -/
theorem big_of_stepN_applyAll {sv : BuiltinSemanticsVariant} {N n : Nat} {f : CekValue}
    {as : List CekValue} {v : CekValue} (ih : BigBelow sv N)
    (hlt : 2 * n + (Goal.applyAll f as).rank < N + 1)
    (h : stepN sv ((Goal.applyAll f as).start []) n = .Return [] v) :
    Big sv (Goal.applyAll f as) v := by
  simp only [Goal.rank] at hlt
  cases as with
  | nil => obtain rfl := ret_nil h; exact Big.applyNil
  | cons a as =>
    have h : stepN sv (over (step.folding as []) (.Return [.LeftApplicationToValue a] f)) n =
        .Return [] v := h
    obtain ⟨m, hm, g, h₁, h₂⟩ := split_run h
    have hm₀ : m ≠ 0 := by rintro rfl; simp [stepN] at h₁
    exact Big.applyCons (ih m (.apply f a) g (by simp only [Goal.rank]; omega) h₁)
      (ih (n - m) (.applyAll g as) v (by simp only [Goal.rank]; omega) h₂)

/-- A value forced: a delayed term's run, or a builtin's result, or the builtin waiting for
    more. -/
theorem big_of_stepN_force {sv : BuiltinSemanticsVariant} {N n : Nat} {f : CekValue} {v : CekValue}
    (ih : BigBelow sv N) (hlt : 2 * n + (Goal.force f).rank < N + 1)
    (h : stepN sv ((Goal.force f).start []) n = .Return [] v) : Big sv (Goal.force f) v := by
  simp only [Goal.rank] at hlt
  cases n with
  | zero => simp [Goal.start, stepN] at h
  | succ n =>
    have h : stepN sv (step sv (.Return [.ForceFrame] f)) n = .Return [] v := h
    cases f with
    | VDelay M ρ =>
      exact Big.forceDelay (ih n (.eval ρ M) v (by simp only [Goal.rank]; omega) h)
    | VBuiltin b Vs η =>
      cases η with
      | One x =>
        cases x with
        | ArgQ =>
          cases hb : evaluateBuiltinFunction sv b Vs with
          | none =>
            simp only [step, evalBuiltin, hb] at h
            exact absurd h stepN_error
          | some V =>
            simp only [step, evalBuiltin, hb] at h
            obtain rfl := ret_nil h
            exact Big.forceBuiltin hb
        | ArgV => exact absurd h stepN_error
      | More x η =>
        cases x with
        | ArgQ => obtain rfl := ret_nil h; exact Big.forcePartial
        | ArgV => exact absurd h stepN_error
    | VCon c => exact absurd h stepN_error
    | VLam M ρ => exact absurd h stepN_error
    | VConstr i Vs => exact absurd h stepN_error

/-- A case on a constant, after its first step: the branch the constant picks, run, applied to
    the constant's parts where it has some. -/
theorem big_of_stepN_caseCon {sv : BuiltinSemanticsVariant} {N n : Nat} {ρ : Environment}
    {Ms : List Term} {c : Const} {v : CekValue} (ih : BigBelow sv N) (hlt : 2 * (n + 1) < N + 1)
    (h : stepN sv (step sv (.Return [.CaseScrutinee Ms ρ] (.VCon c))) n = .Return [] v) :
    Big sv (.case ρ Ms (.VCon c)) v := by
  cases c with
  | Integer k =>
    cases hmi : caseBranch Ms k with
    | none =>
      simp only [step, hmi] at h
      exact absurd h stepN_error
    | some mi =>
      simp only [step, hmi] at h
      exact Big.caseInteger hmi (ih n (.eval ρ mi) v (by simp only [Goal.rank]; omega) h)
  | Bool b =>
    cases b with
    | true =>
      cases hl : (Ms.length == 2) with
      | false =>
        simp only [step, hl, Bool.false_eq_true, ↓reduceIte] at h
        exact absurd h stepN_error
      | true =>
        cases hmi : List.get?Internal Ms 1 with
        | none =>
          simp only [step, hl, hmi, ↓reduceIte] at h
          exact absurd h stepN_error
        | some mi =>
          simp only [step, hl, hmi, ↓reduceIte] at h
          exact Big.caseTrue (beq_iff_eq.mp hl) hmi
            (ih n (.eval ρ mi) v (by simp only [Goal.rank]; omega) h)
    | false =>
      cases hl : (Ms.length == 1 || Ms.length == 2) with
      | false =>
        simp only [step, hl, Bool.false_eq_true, ↓reduceIte] at h
        exact absurd h stepN_error
      | true =>
        cases hmi : List.get?Internal Ms 0 with
        | none =>
          simp only [step, hl, hmi, Bool.false_eq_true, ↓reduceIte] at h
          exact absurd h stepN_error
        | some mi =>
          simp only [step, hl, hmi, Bool.false_eq_true, ↓reduceIte] at h
          exact Big.caseFalse hl hmi (ih n (.eval ρ mi) v (by simp only [Goal.rank]; omega) h)
  | Unit =>
    cases hl : (Ms.length == 1) with
    | false =>
      simp only [step, hl, Bool.false_eq_true, ↓reduceIte] at h
      exact absurd h stepN_error
    | true =>
      cases hmi : Ms[0]? with
      | none =>
        simp only [step, hl, hmi, ↓reduceIte] at h
        exact absurd h stepN_error
      | some mi =>
        simp only [step, hl, hmi, ↓reduceIte] at h
        exact Big.caseUnit (beq_iff_eq.mp hl) hmi
          (ih n (.eval ρ mi) v (by simp only [Goal.rank]; omega) h)
  | Pair p =>
    cases hl : (Ms.length == 1) with
    | false =>
      simp only [step, hl, Bool.false_eq_true, ↓reduceIte] at h
      exact absurd h stepN_error
    | true =>
      cases hmi : List.get?Internal Ms 0 with
      | none =>
        simp only [step, hl, hmi, ↓reduceIte] at h
        exact absurd h stepN_error
      | some mi =>
        simp only [step, hl, hmi, ↓reduceIte] at h
        have h : stepN sv (over (step.folding [.VCon p.1, .VCon p.2] []) (.Eval [] ρ mi)) n =
            .Return [] v := h
        obtain ⟨m, hm, f, h₁, h₂⟩ := split_run h
        exact Big.casePair (beq_iff_eq.mp hl) hmi
          (ih m (.eval ρ mi) f (by simp only [Goal.rank]; omega) h₁)
          (ih (n - m) (.applyAll f _) v (by simp only [Goal.rank]; omega) h₂)
  | PairData p =>
    cases hl : (Ms.length == 1) with
    | false =>
      simp only [step, hl, Bool.false_eq_true, ↓reduceIte] at h
      exact absurd h stepN_error
    | true =>
      cases hmi : List.get?Internal Ms 0 with
      | none =>
        simp only [step, hl, hmi, ↓reduceIte] at h
        exact absurd h stepN_error
      | some mi =>
        simp only [step, hl, hmi, ↓reduceIte] at h
        have h : stepN sv (over (step.folding [.VCon (.Data p.1), .VCon (.Data p.2)] [])
            (.Eval [] ρ mi)) n = .Return [] v := h
        obtain ⟨m, hm, f, h₁, h₂⟩ := split_run h
        exact Big.casePairData (beq_iff_eq.mp hl) hmi
          (ih m (.eval ρ mi) f (by simp only [Goal.rank]; omega) h₁)
          (ih (n - m) (.applyAll f _) v (by simp only [Goal.rank]; omega) h₂)
  | ConstList l =>
    cases l with
    | cons c cs =>
      cases hl : (Ms.length == 1 || Ms.length == 2) with
      | false =>
        simp only [step, hl, Bool.false_eq_true, ↓reduceIte] at h
        exact absurd h stepN_error
      | true =>
        cases hmi : List.get?Internal Ms 0 with
        | none =>
          simp only [step, hl, hmi, ↓reduceIte] at h
          exact absurd h stepN_error
        | some mi =>
          simp only [step, hl, hmi, ↓reduceIte] at h
          have h : stepN sv (over (step.folding [.VCon c, .VCon (.ConstList cs)] [])
              (.Eval [] ρ mi)) n = .Return [] v := h
          obtain ⟨m, hm, f, h₁, h₂⟩ := split_run h
          exact Big.caseListCons hl hmi
            (ih m (.eval ρ mi) f (by simp only [Goal.rank]; omega) h₁)
            (ih (n - m) (.applyAll f _) v (by simp only [Goal.rank]; omega) h₂)
    | nil =>
      cases hl : (Ms.length == 2) with
      | false =>
        simp only [step, hl, Bool.false_eq_true, ↓reduceIte] at h
        exact absurd h stepN_error
      | true =>
        cases hmi : List.get?Internal Ms 1 with
        | none =>
          simp only [step, hl, hmi, ↓reduceIte] at h
          exact absurd h stepN_error
        | some mi =>
          simp only [step, hl, hmi, ↓reduceIte] at h
          exact Big.caseListNil (beq_iff_eq.mp hl) hmi
            (ih n (.eval ρ mi) v (by simp only [Goal.rank]; omega) h)
  | ConstDataList l =>
    cases l with
    | cons c cs =>
      cases hl : (Ms.length == 1 || Ms.length == 2) with
      | false =>
        simp only [step, hl, Bool.false_eq_true, ↓reduceIte] at h
        exact absurd h stepN_error
      | true =>
        cases hmi : Ms[0]? with
        | none =>
          simp only [step, hl, hmi, ↓reduceIte] at h
          exact absurd h stepN_error
        | some mi =>
          simp only [step, hl, hmi, ↓reduceIte] at h
          have h : stepN sv (over (step.folding [.VCon (.Data c), .VCon (.ConstDataList cs)] [])
              (.Eval [] ρ mi)) n = .Return [] v := h
          obtain ⟨m, hm, f, h₁, h₂⟩ := split_run h
          exact Big.caseDataCons hl hmi
            (ih m (.eval ρ mi) f (by simp only [Goal.rank]; omega) h₁)
            (ih (n - m) (.applyAll f _) v (by simp only [Goal.rank]; omega) h₂)
    | nil =>
      cases hl : (Ms.length == 2) with
      | false =>
        simp only [step, hl, Bool.false_eq_true, ↓reduceIte] at h
        exact absurd h stepN_error
      | true =>
        cases hmi : List.get?Internal Ms 1 with
        | none =>
          simp only [step, hl, hmi, ↓reduceIte] at h
          exact absurd h stepN_error
        | some mi =>
          simp only [step, hl, hmi, ↓reduceIte] at h
          exact Big.caseDataNil (beq_iff_eq.mp hl) hmi
            (ih n (.eval ρ mi) v (by simp only [Goal.rank]; omega) h)
  | ConstPairDataList l =>
    cases l with
    | cons c cs =>
      cases hl : (Ms.length == 1 || Ms.length == 2) with
      | false =>
        simp only [step, hl, Bool.false_eq_true, ↓reduceIte] at h
        exact absurd h stepN_error
      | true =>
        cases hmi : List.get?Internal Ms 0 with
        | none =>
          simp only [step, hl, hmi, ↓reduceIte] at h
          exact absurd h stepN_error
        | some mi =>
          simp only [step, hl, hmi, ↓reduceIte] at h
          have h : stepN sv (over (step.folding [.VCon (.PairData c),
              .VCon (.ConstPairDataList cs)] []) (.Eval [] ρ mi)) n = .Return [] v := h
          obtain ⟨m, hm, f, h₁, h₂⟩ := split_run h
          exact Big.casePairDataCons hl hmi
            (ih m (.eval ρ mi) f (by simp only [Goal.rank]; omega) h₁)
            (ih (n - m) (.applyAll f _) v (by simp only [Goal.rank]; omega) h₂)
    | nil =>
      cases hl : (Ms.length == 2) with
      | false =>
        simp only [step, hl, Bool.false_eq_true, ↓reduceIte] at h
        exact absurd h stepN_error
      | true =>
        cases hmi : List.get?Internal Ms 1 with
        | none =>
          simp only [step, hl, hmi, ↓reduceIte] at h
          exact absurd h stepN_error
        | some mi =>
          simp only [step, hl, hmi, ↓reduceIte] at h
          exact Big.casePairDataNil (beq_iff_eq.mp hl) hmi
            (ih n (.eval ρ mi) v (by simp only [Goal.rank]; omega) h)
  | _ => exact absurd h stepN_error

/-- A case on a value: on a constructor, its branch applied to its fields; on a constant,
    `big_of_stepN_caseCon`. -/
theorem big_of_stepN_case {sv : BuiltinSemanticsVariant} {N n : Nat} {ρ : Environment}
    {Ms : List Term} {sc : CekValue} {v : CekValue} (ih : BigBelow sv N)
    (hlt : 2 * n + (Goal.case ρ Ms sc).rank < N + 1)
    (h : stepN sv ((Goal.case ρ Ms sc).start []) n = .Return [] v) :
    Big sv (Goal.case ρ Ms sc) v := by
  simp only [Goal.rank] at hlt
  cases n with
  | zero => simp [Goal.start, stepN] at h
  | succ n =>
    have h : stepN sv (step sv (.Return [.CaseScrutinee Ms ρ] sc)) n = .Return [] v := h
    cases sc with
    | VConstr i Vs =>
      cases hmi : List.get?Internal Ms i with
      | none =>
        simp only [step, hmi] at h
        exact absurd h stepN_error
      | some mi =>
        simp only [step, hmi] at h
        have h : stepN sv (over (step.folding Vs []) (.Eval [] ρ mi)) n = .Return [] v := h
        obtain ⟨m, hm, f, h₁, h₂⟩ := split_run h
        exact Big.caseConstr hmi (ih m (.eval ρ mi) f (by simp only [Goal.rank]; omega) h₁)
          (ih (n - m) (.applyAll f Vs) v (by simp only [Goal.rank]; omega) h₂)
    | VCon c => exact big_of_stepN_caseCon ih (by omega) h
    | VDelay M ρ' => exact absurd h stepN_error
    | VLam M ρ' => exact absurd h stepN_error
    | VBuiltin b Vs η => exact absurd h stepN_error

/-- A constructor's arguments: the next one's run, then the rest's, or the constructed value
    after the last. -/
theorem big_of_stepN_args {sv : BuiltinSemanticsVariant} {N n : Nat} {i : Nat} {acc : List CekValue}
    {ρ : Environment} {M : Term} {Ms : List Term} {v : CekValue} (ih : BigBelow sv N)
    (hlt : 2 * n + (Goal.args i acc ρ M Ms).rank < N + 1)
    (h : stepN sv ((Goal.args i acc ρ M Ms).start []) n = .Return [] v) :
    Big sv (Goal.args i acc ρ M Ms) v := by
  simp only [Goal.rank] at hlt
  have h : stepN sv (over [.ConstructorArgument i acc Ms ρ] (.Eval [] ρ M)) n = .Return [] v := h
  obtain ⟨m, hm, x, h₁, h₂⟩ := split_run h
  obtain ⟨r, hr⟩ : ∃ r, n - m = r + 1 := by
    cases hnm : n - m with
    | zero => rw [hnm] at h₂; simp [stepN] at h₂
    | succ r => exact ⟨r, rfl⟩
  rw [hr] at h₂
  cases Ms with
  | nil =>
    have h₂ : stepN sv (.Return [] (.VConstr i (List.reverse (x :: acc)))) r = .Return [] v := h₂
    obtain rfl := ret_nil h₂
    exact Big.argsLast (ih m (.eval ρ M) x (by simp only [Goal.rank]; omega) h₁)
  | cons M' Ms =>
    have h₂ : stepN sv ((Goal.args i (x :: acc) ρ M' Ms).start []) r = .Return [] v := h₂
    exact Big.argsNext (ih m (.eval ρ M) x (by simp only [Goal.rank]; omega) h₁)
      (ih r (.args i (x :: acc) ρ M' Ms) v (by simp only [Goal.rank]; omega) h₂)

/-- What the machine computes from where `g` starts on no stack, `g` computes: by induction over
    twice the steps of the run, and one more for a part of `rank` 1, each part's step in a lemma of
    its own above. -/
theorem big_of_stepN_lt (sv : BuiltinSemanticsVariant) :
    ∀ N n (g : Goal) v, 2 * n + g.rank < N → stepN sv (g.start []) n = .Return [] v →
      Big sv g v := by
  intro N
  induction N with
  | zero => intro n g v hlt; omega
  | succ N ih =>
    intro n g v hlt h
    cases g with
    | eval ρ t => exact big_of_stepN_eval ih hlt h
    | apply f a => exact big_of_stepN_apply ih hlt h
    | applyAll f as => exact big_of_stepN_applyAll ih hlt h
    | force f => exact big_of_stepN_force ih hlt h
    | case ρ Ms sc => exact big_of_stepN_case ih hlt h
    | args i acc ρ M Ms => exact big_of_stepN_args ih hlt h

/-- The converse of `Big.run`, on no stack: where the machine, from where `g` starts, comes to `v`,
    `g` computes `v`. -/
theorem Big.of_reaches {sv : BuiltinSemanticsVariant} {g : Goal} {v : CekValue}
    (h : Reaches sv (g.start []) (.Return [] v)) : Big sv g v := by
  obtain ⟨n, hn⟩ := h
  exact big_of_stepN_lt sv _ n g v (Nat.lt_succ_self _) hn

/-! ## Programs -/

/-- Only a value returned on no stack halts. -/
theorem step_ne_halt (sv : BuiltinSemanticsVariant) (S : State) (h₁ : ∀ V, S ≠ .Return [] V)
    (h₂ : ∀ V, S ≠ .Halt V) (W : CekValue) : step sv S ≠ .Halt W := by
  cases S with
  | Eval s ρ t =>
    cases t with
    | Var i => simp only [step]; split <;> simp
    | Constr i Ts => cases Ts <;> simp [step]
    | _ => simp [step]
  | Return s V =>
    cases s with
    | nil => exact absurd rfl (h₁ V)
    | cons x s =>
      cases x <;> cases V <;> simp only [step, evalBuiltin] <;> (repeat' split) <;> simp_all
  | Halt V => exact absurd rfl (h₂ V)
  | Error => simp [step]
  | BudgetExhausted => simp [step]

/-- A run that halts with `W` returned it on no stack first. -/
theorem stepN_halt (sv : BuiltinSemanticsVariant) :
    ∀ n (S : State) W, (∀ V, S ≠ .Halt V) → stepN sv S n = .Halt W →
      ∃ m, stepN sv S m = .Return [] W := by
  intro n
  induction n with
  | zero => intro S W hS h; exact absurd h (hS W)
  | succ n ih =>
    intro S W hS h
    by_cases hR : ∃ V, S = .Return [] V
    · obtain ⟨V, rfl⟩ := hR
      have h : stepN sv (.Halt V) n = .Halt W := h
      rw [stepN_of_terminal sv _ (Or.inl ⟨V, rfl⟩)] at h
      cases h
      exact ⟨0, rfl⟩
    · have hR : ∀ V, S ≠ .Return [] V := fun V hV => hR ⟨V, hV⟩
      obtain ⟨m, hm⟩ := ih (step sv S) W (step_ne_halt sv S hR hS) h
      exact ⟨m + 1, hm⟩

/-- A run that halted with a Boolean, as `returns` reads it. -/
theorem halt_of_fromFrameToBool {S : State} {b : Bool} (h : fromFrameToBool S = some b) :
    S = .Halt (.VCon (.Bool b)) := by
  unfold fromFrameToBool at h
  split at h
  · cases h; rfl
  · cases h

/-- A run that halted, as `succeeds` reads it. -/
theorem halt_of_halted {S : State} (h : halted S = true) : ∃ V, S = .Halt V := by
  unfold halted at h
  split at h
  · exact ⟨_, rfl⟩
  · cases h

/-- What the run of a program on `args` halts with, the program computes. -/
theorem big_of_halt {body : Term} {args : List Term} {n : Nat} {W : CekValue}
    (h : stepN default (.Eval [] [] (applyParams body args)) n = .Halt W) :
    Big default (.eval [] (applyParams body args)) W := by
  obtain ⟨m, hm⟩ := stepN_halt default n _ W (fun V h => State.noConfusion h) h
  exact Big.of_reaches ⟨m, hm⟩

/-- A program that returns the Boolean `b` on `args` computes it: the converse of
    `returns_of_big`. -/
theorem big_of_returns {ver : Version} {body : Term} {args : List Term} {b : Bool}
    (h : returns (.Program ver body) args b) :
    Big default (.eval [] (applyParams body args)) (.VCon (.Bool b)) := by
  obtain ⟨n, hn⟩ := h
  simp only [runProgramFor, runFor_eq_stepN, initialState] at hn
  exact big_of_halt (halt_of_fromFrameToBool hn)

/-- A program that halts on `args` computes a value: the converse of `succeeds_of_big`. -/
theorem big_of_succeeds {ver : Version} {body : Term} {args : List Term}
    (h : succeeds (.Program ver body) args) :
    ∃ v, Big default (.eval [] (applyParams body args)) v := by
  obtain ⟨n, hn⟩ := h
  simp only [runProgramFor, runFor_eq_stepN, initialState] at hn
  obtain ⟨W, hW⟩ := halt_of_halted hn
  exact ⟨W, big_of_halt hW⟩

/-! ## One result -/

/-- A part computes one value: the machine's run from where it starts is one. -/
theorem Big.unique {sv : BuiltinSemanticsVariant} {g : Goal} {v w : CekValue}
    (h₁ : Big sv g v) (h₂ : Big sv g w) : v = w := by
  obtain ⟨n, hn⟩ := h₁.run []
  obtain ⟨m, hm⟩ := h₂.run []
  rcases Nat.le_total n m with hle | hle
  · have h : stepN sv (.Return [] v) (m - n) = .Return [] w := by
      rw [← hn, ← stepN_add, Nat.add_sub_cancel' hle]
      exact hm
    exact ret_nil h
  · have h : stepN sv (.Return [] w) (n - m) = .Return [] v := by
      rw [← hm, ← stepN_add, Nat.add_sub_cancel' hle]
      exact hn
    exact (ret_nil h).symm

/-- A part that computes a value does not fail. -/
theorem Big.not_fails {sv : BuiltinSemanticsVariant} {g : Goal} {v : CekValue}
    (h : Big sv g v) (hf : Fails sv g) : False := by
  obtain ⟨n, hn⟩ := h.run []
  obtain ⟨m, hm⟩ := hf.run []
  rcases Nat.le_total n m with hle | hle
  · have h : stepN sv (.Return [] v) (m - n) = .Error := by
      rw [← hn, ← stepN_add, Nat.add_sub_cancel' hle]
      exact hm
    cases hk : m - n with
    | zero => rw [hk] at h; cases h
    | succ k =>
      rw [hk] at h
      have h : stepN sv (.Halt v) k = .Error := h
      rw [stepN_of_terminal sv _ (Or.inl ⟨v, rfl⟩)] at h
      cases h
  · have h : stepN sv .Error (n - m) = .Return [] v := by
      rw [← hm, ← stepN_add, Nat.add_sub_cancel' hle]
      exact hn
    exact stepN_error h

section Examples

/-- Of every closure: where the program `λ f. f 1`, given the closure, returns the Boolean `b`, the
    closure applied to `1` computes `b`. -/
example (ver : Version) (body : Term) (b : Bool)
    (h : returns (.Program ver (.Lam (.Apply (.Var 0) (.Const (.Integer 1))))) [.Lam body] b) :
    Big default (.apply (.VLam body []) (.VCon (.Integer 1))) (.VCon (.Bool b)) := by
  have h := big_of_returns h
  simp only [applyParams] at h
  cases h with
  | app hM hN hA =>
    cases hM
    cases hN
    cases hA with
    | applyLam hB =>
      cases hB with
      | app hF hA hR =>
        cases hF with
        | var hv =>
          cases hv
          cases hA
          exact hR

end Examples

end ScalusProofs.BigStep
