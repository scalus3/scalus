import ScalusProofs.Generated.list_find_unique_or_fail_stated_contract_holds
import ScalusProofs.Proofs.BigOfRun
import ScalusProofs.Proofs.Inversion

/-!
# The contract of `List.findUniqueOrFail`

`List.findUniqueOrFail(predicate, message)` is to state its contract in its code: it returns where
the predicate holds of exactly one element (`Spec.returnsWhen(self.count(predicate) == 1)`), and
what it returns is that element (`.ensuring(found => predicate(found) &&
self.count(predicate) == 1)`). Its statement, `list.find_unique_or_fail.stated_contract_holds` of
`ListProofsTest`, states it around a call, of a list of `Data`, as an element of a list is `Data`
whatever its type, and the library's `findUniqueOrElse` is compiled once. It is of every list of
`Data` and every closure: the predicate is `Term.Lam body` for every `body`, and the runs are of any
number of steps. The loops' lemmas are of any value as the predicate. `find_unique_contract` proves it, by hand, on Lean's own axioms.

The proof is of the statement's programs as Scalus compiled them: `Leaf1`, the lookup (it
succeeds); `Leaf2`, the predicate holds of what it returns, and of one element; `Leaf3`, the
predicate holds of one element (`count`); `Leaf4`, the lookup returns. `Leaf0`, the precondition,
is `true`.

A closure applied to an element computes any value, or none. `Pred pV x b` says it computed one
that a `case` of two branches takes as `b` (`asBool`): `true` and `false`, and the values of other
kinds that a `case` takes so. Each loop reads the predicate's value with such a `case`, and the
loops agree on what the predicate computes of an element, as a part computes one value
(`Big.unique`). In four parts:

- `count`, a `foldLeft`, applies the predicate to every element, and counts those it holds of
  (`CountIs`): where its run returns, each application computed a value it reads (`count_inv`),
  and of such values it returns their count (`count_fwd`).
- `forall` of the negated predicate, after the first match: where it returns `true`, the predicate
  holds of no element (`forall_inv`), and of such elements it returns `true` (`forall_fwd`).
- The lookup's loop, `go`: where it returns, it returned an element the predicate holds of, of
  none before it and none after it (`go_inv`), and of such a list it returns that element
  (`go_fwd`).
- The two parts of the contract. Where the lookup succeeds, the list is so, and so the predicate
  holds of what it returns, and of one element, and `Leaf2` returns true. Where `count` returns 1,
  the list is so, and the lookup returns.

Where Scalus compiles `findUniqueOrElse`, `forall` or `count` to other programs, the statement's
module changes, and this proof is to be made again: the paths are of these programs.
-/

namespace ScalusProofs.Proofs.FindUnique

open PlutusCore.UPLC.Term
open PlutusCore.UPLC.CekValue
open PlutusCore.UPLC.CekMachine
open PlutusCore.UPLC.Builtins
open PlutusCore.Data (Data)
open ScalusProofs.BigStep

/-! ## The programs -/

/-- The lookup: `Leaf1`. -/
def leaf1Body : Term :=
  match ScalusProofs_Generated_list_find_unique_or_fail_stated_contract_holds_leaf1.script with
  | .Program _ b => b

/-- The postcondition: the predicate holds of what the lookup returns, and of one element. -/
def leaf2Body : Term :=
  match ScalusProofs_Generated_list_find_unique_or_fail_stated_contract_holds_leaf2.script with
  | .Program _ b => b

/-- The condition of `returnsWhen`: the predicate holds of one element. -/
def leaf3Body : Term :=
  match ScalusProofs_Generated_list_find_unique_or_fail_stated_contract_holds_leaf3.script with
  | .Program _ b => b

/-- The lookup returns. -/
def leaf4Body : Term :=
  match ScalusProofs_Generated_list_find_unique_or_fail_stated_contract_holds_leaf4.script with
  | .Program _ b => b

/-- The lookup's loop, `go`, after itself: `λ list. case list [cons, nil]`. -/
def goBody : Term := subterm leaf1Body [1, 0, 0, 0, 0, 0, 1, 0]

def goMs : List Term := match goBody with
  | .Lam (.Case _ Ms) => Ms
  | _ => []

/-- `forall`'s loop, after itself: `λ self. case self [cons, nil]`. -/
def forallBody : Term := subterm leaf1Body [1, 0, 0, 0, 0, 0, 1, 0, 0, 1, 0, 0, 2, 0, 0, 1, 0]

def forallMs : List Term := match forallBody with
  | .Lam (.Case _ Ms) => Ms
  | _ => []

/-- `count`'s loop, `foldLeft`, after itself: `λ self init. case self [cons, nil]`. -/
def flBody : Term := subterm leaf3Body [0, 0, 0, 1, 1, 0, 0, 0]

def countMs : List Term := match flBody with
  | .Lam (.Lam (.Case _ Ms)) => Ms
  | _ => []

/-! ## What the predicate computes of an element -/

/-- The predicate `pV`, applied to the element `x`, computes a value a `case` takes as `b`. -/
def Pred (pV : CekValue) (x : Data) (b : Bool) : Prop :=
  ∃ r, Big default (.apply pV (.VCon (.Data x))) r ∧ asBool r = some b

/-- The predicate computes one value of an element. -/
theorem Pred.unique {pV : CekValue} {x : Data} {b b' : Bool} (h₁ : Pred pV x b)
    (h₂ : Pred pV x b') : b = b' := by
  obtain ⟨r, hr, hb⟩ := h₁
  obtain ⟨r', hr', hb'⟩ := h₂
  obtain rfl := Big.unique hr hr'
  rw [hb] at hb'
  exact Option.some.inj hb'

/-- The predicate holds of no element of `L`. -/
def AllFalse (pV : CekValue) (L : List Data) : Prop := ∀ y ∈ L, Pred pV y false

theorem AllFalse.nil {pV : CekValue} : AllFalse pV [] := by
  intro y hy; simp at hy

theorem AllFalse.cons {pV : CekValue} {y : Data} {t : List Data} (hy : Pred pV y false)
    (ht : AllFalse pV t) : AllFalse pV (y :: t) := by
  intro z hz
  rcases List.mem_cons.mp hz with rfl | hz
  · exact hy
  · exact ht z hz

/-- `k` elements of `L` are of the predicate, which computes, of each, a value a `case` takes. -/
inductive CountIs (pV : CekValue) : List Data → Nat → Prop
  | nil : CountIs pV [] 0
  | cons {x : Data} {t : List Data} {b : Bool} {k : Nat} :
      Pred pV x b → CountIs pV t k → CountIs pV (x :: t) (b.toNat + k)

theorem CountIs.of_allFalse {pV : CekValue} :
    ∀ {L : List Data}, AllFalse pV L → CountIs pV L 0
  | [], _ => .nil
  | y :: t, h => by
    have := CountIs.cons (h y List.mem_cons_self)
      (CountIs.of_allFalse (fun z (hz : z ∈ t) => h z (List.mem_cons_of_mem _ hz)))
    simpa using this

theorem CountIs.allFalse {pV : CekValue} {L : List Data} {k : Nat} (h : CountIs pV L k)
    (hk : k = 0) : AllFalse pV L := by
  induction h with
  | nil => exact AllFalse.nil
  | @cons x t b k hx _ ih =>
    cases b
    · exact AllFalse.cons hx (ih (by simpa using hk))
    · simp at hk

/-- The predicate holds of exactly one element: the list is the elements before it, of none, the
    element, and those after it, of none. -/
theorem CountIs.one {pV : CekValue} {L : List Data} {k : Nat} (h : CountIs pV L k) (hk : k = 1) :
    ∃ pre x post, L = pre ++ x :: post ∧ AllFalse pV pre ∧ Pred pV x true ∧ AllFalse pV post := by
  induction h with
  | nil => simp at hk
  | @cons y t b k hy ht ih =>
    cases b with
    | true =>
      exact ⟨[], y, t, rfl, AllFalse.nil, hy, ht.allFalse (by simp at hk; omega)⟩
    | false =>
      obtain ⟨pre, x, post, rfl, hpre, hx, hpost⟩ := ih (by simpa using hk)
      exact ⟨y :: pre, x, post, rfl, AllFalse.cons hy hpre, hx, hpost⟩

theorem CountIs.of_one {pV : CekValue} {x : Data} (pre post : List Data) (hpre : AllFalse pV pre)
    (hx : Pred pV x true) (hpost : AllFalse pV post) : CountIs pV (pre ++ x :: post) 1 := by
  induction pre with
  | nil =>
    have := CountIs.cons hx (CountIs.of_allFalse hpost)
    simpa using this
  | cons y pre ih =>
    have := CountIs.cons (hpre y List.mem_cons_self)
      (ih (fun z (hz : z ∈ pre) => hpre z (List.mem_cons_of_mem _ hz)))
    simpa using this

/-! ## `count` -/

/-- The environment of `count`'s loop: the accumulator, the list, the loop itself, and the
    predicate, first of the environment of the loop's closure. -/
def countEnv (n : Int) (L : List Data) (pV : CekValue) (ρ : Environment) : Environment :=
  .VCon (.Data (.I n)) :: .VCon (.ConstDataList L) :: .VLam flBody (pV :: ρ) :: pV :: ρ

/-- Of elements the predicate computes values of, `count` from `n` returns `n` and their count. -/
theorem count_fwd (pV : CekValue) (ρ : Environment) :
    ∀ {L : List Data} {k : Nat}, CountIs pV L k → ∀ n : Int,
      Big default (.case (countEnv n L pV ρ) countMs (.VCon (.ConstDataList L)))
        (.VCon (.Data (.I (n + k)))) := by
  intro L k h
  induction h with
  | nil =>
    intro n
    simp only [countEnv]
    rw [show n + ((0 : Nat) : Int) = n by simp]
    big_step
  | @cons x t b k hx _ ih =>
    intro n
    obtain ⟨r, hr, hb⟩ := hx
    cases b with
    | false =>
      have ih' := ih n
      simp only [countEnv] at ih' ⊢
      rw [show n + ((false.toNat + k : Nat) : Int) = n + k by simp]
      big_step [hr, case2_of_asBool hb, ih']
    | true =>
      have ih' := ih (n + 1)
      simp only [countEnv] at ih' ⊢
      have e : n + ((true.toNat + k : Nat) : Int) = n + 1 + k := by simp; omega
      rw [e]
      big_step [hr, case2_of_asBool hb, ih']

/-- Where `count` from `n` returns, the predicate computed a value of each element, and it returned
    `n` and their count. -/
theorem count_inv (pV : CekValue) (ρ : Environment) :
    ∀ (L : List Data) (n : Int) (w : CekValue),
      Big default (.case (countEnv n L pV ρ) countMs (.VCon (.ConstDataList L))) w →
      ∃ k, CountIs pV L k ∧ w = .VCon (.Data (.I (n + k))) := by
  intro L
  induction L with
  | nil =>
    intro n w h
    simp only [countEnv] at h
    big_inv
    exact ⟨0, .nil, by simp⟩
  | cons x t ih =>
    intro n w h
    simp only [countEnv] at h
    big_inv
    have hc := ‹Big default (Goal.case _ [Term.Var 1, _] _) _›
    obtain ⟨b, hb, hbr⟩ := case2_inv
      (by intro f hf; big_inv; exact ⟨_, rfl⟩) (by intro f hf; big_inv; exact ⟨_, rfl⟩) hc
    have hr := ‹Big default (Goal.apply pV (CekValue.VCon (Const.Data x))) _›
    cases b with
    | false =>
      simp only [cond_false] at hbr
      big_inv [PlutusCore.UPLC.BuiltinFunctions.Data.iData]
      obtain ⟨k, hk, rfl⟩ := ih n w ‹_›
      exact ⟨false.toNat + k, .cons ⟨_, hr, hb⟩ hk, by simp⟩
    | true =>
      simp only [cond_true] at hbr
      big_inv [PlutusCore.UPLC.BuiltinFunctions.Data.iData]
      obtain ⟨k, hk, rfl⟩ := ih _ w ‹_›
      refine ⟨true.toNat + k, .cons ⟨_, hr, hb⟩ hk, ?_⟩
      -- The accumulator is `addInteger n 1`, which is `n + 1`.
      have e : (n + 1 + k : Int) = n + ((true.toNat + k : Nat) : Int) := by simp; omega
      exact congrArg (fun i => CekValue.VCon (.Data (.I i))) e

/-! ## `forall`, of the negated predicate -/

/-- The environment of `forall`'s loop, in the lookup's: the list, the loop itself, and the
    lookup's loop's environment, the tail, the element, the list, the loop, `orElse` and the
    predicate. -/
def forallEnv (L : List Data) (t0 x0 l0 g0 : CekValue) (ρe : Environment) (pV : CekValue)
    (ρ : Environment) : Environment :=
  .VCon (.ConstDataList L) ::
    .VLam forallBody (t0 :: x0 :: l0 :: g0 :: .VLam .Error ρe :: pV :: ρ) ::
    t0 :: x0 :: l0 :: g0 :: .VLam .Error ρe :: pV :: ρ

/-- Of elements the predicate holds of none of, `forall` of its negation returns `true`. -/
theorem forall_fwd (t0 x0 l0 g0 : CekValue) (ρe : Environment) (pV : CekValue) (ρ : Environment) :
    ∀ L : List Data, AllFalse pV L →
      Big default (.case (forallEnv L t0 x0 l0 g0 ρe pV ρ) forallMs (.VCon (.ConstDataList L)))
        (.VCon (.Bool true)) := by
  intro L
  induction L with
  | nil => intro _; simp only [forallEnv]; big_step
  | cons y t ih =>
    intro h
    obtain ⟨r, hr, hb⟩ := h y (by simp)
    have ih' := ih (fun z hz => h z (by simp [hz]))
    simp only [forallEnv] at ih' ⊢
    big_step [hr, case2_of_asBool hb, ih']

/-- Where `forall` of the negated predicate returns `true`, the predicate holds of no element. -/
theorem forall_inv (t0 x0 l0 g0 : CekValue) (ρe : Environment) (pV : CekValue) (ρ : Environment) :
    ∀ (L : List Data) (s : CekValue),
      Big default (.case (forallEnv L t0 x0 l0 g0 ρe pV ρ) forallMs (.VCon (.ConstDataList L))) s →
      asBool s = some true → AllFalse pV L := by
  intro L
  induction L with
  | nil => intro _ _ _; exact AllFalse.nil
  | cons y t ih =>
    intro s h hs
    simp only [forallEnv] at h
    big_inv
    have hc := ‹Big default (Goal.case _ [Term.Const (Const.Bool true), _] _) _›
    obtain ⟨b, hb, hbr⟩ := case2_inv isConst_const isConst_const hc
    have hr := ‹Big default (Goal.apply pV (CekValue.VCon (Const.Data y))) _›
    cases b with
    | false =>
      simp only [cond_false] at hbr
      big_inv
      exact AllFalse.cons ⟨_, hr, hb⟩ (ih s ‹_› hs)
    | true =>
      simp only [cond_true] at hbr
      big_inv
      simp [asBool] at hs

/-! ## The lookup's loop -/

/-- The environment of the lookup's loop: the list, the loop itself, `orElse` and the predicate,
    first of the environment of the loop's closure. -/
def goEnv (L : List Data) (ρe : Environment) (pV : CekValue) (ρ : Environment) : Environment :=
  .VCon (.ConstDataList L) :: .VLam goBody (.VLam .Error ρe :: pV :: ρ) :: .VLam .Error ρe :: pV :: ρ

/-- Of a list of elements the predicate holds of none of, an element it holds of, and elements
    it holds of none of, the lookup returns that element. -/
theorem go_fwd (ρe : Environment) (pV : CekValue) (ρ : Environment) {x : Data} (post : List Data)
    (hx : Pred pV x true) (hpost : AllFalse pV post) :
    ∀ pre : List Data, AllFalse pV pre →
      Big default (.case (goEnv (pre ++ x :: post) ρe pV ρ) goMs
        (.VCon (.ConstDataList (pre ++ x :: post)))) (.VCon (.Data x)) := by
  intro pre
  induction pre with
  | nil =>
    intro _
    obtain ⟨r, hr, hb⟩ := hx
    have hf := forall_fwd (.VCon (.ConstDataList post)) (.VCon (.Data x))
      (.VCon (.ConstDataList (x :: post))) (.VLam goBody (.VLam .Error ρe :: pV :: ρ)) ρe pV ρ
      post hpost
    simp only [goEnv, forallEnv, List.nil_append] at hf ⊢
    big_step [hr, case2_of_asBool hb, hf]
  | cons y pre ih =>
    intro h
    obtain ⟨r, hr, hb⟩ := h y (by simp)
    have ih' := ih (fun z hz => h z (by simp [hz]))
    simp only [goEnv, List.cons_append] at ih' ⊢
    big_step [hr, case2_of_asBool hb, ih']

/-- Where the lookup returns, the predicate holds of what it returns, of none of the elements
    before it, and of none after it. -/
theorem go_inv (ρe : Environment) (pV : CekValue) (ρ : Environment) :
    ∀ (L : List Data) (w : CekValue),
      Big default (.case (goEnv L ρe pV ρ) goMs (.VCon (.ConstDataList L))) w →
      ∃ pre x post, L = pre ++ x :: post ∧ AllFalse pV pre ∧ Pred pV x true ∧
        AllFalse pV post ∧ w = .VCon (.Data x) := by
  intro L
  induction L with
  | nil => intro w h; simp only [goEnv] at h; big_inv
  | cons y t ih =>
    intro w h
    simp only [goEnv] at h
    big_inv
    have hr := ‹Big default (Goal.apply pV (CekValue.VCon (Const.Data y))) _›
    have hc := ‹Big default (Goal.case _ [Term.Apply (Term.Apply (Term.Var 3) (Term.Var 3)) _, _] _) w›
    -- The branch that goes on computes what the loop does on the tail, an element; the branch
    -- of the first match computes the element, or fails.
    obtain ⟨b, hb, hbr⟩ := case2_inv
      (by
        intro f hf
        big_inv
        obtain ⟨_, _, _, _, _, _, _, rfl⟩ := ih f (by simpa only [goEnv] using ‹_›)
        exact ⟨_, rfl⟩)
      (by
        intro f hf
        big_inv
        have hout := ‹Big default (Goal.case _ [Term.Apply (Term.Var 4) (Term.Const .Unit), Term.Var 1] _) f›
        exact case2_const (by intro f hf; big_inv) (by intro f hf; big_inv; exact ⟨_, rfl⟩) f hout)
      hc
    cases b with
    | false =>
      simp only [cond_false] at hbr
      big_inv
      obtain ⟨pre, x, post, rfl, hpre, hx, hpost, rfl⟩ := ih w (by simpa only [goEnv] using ‹_›)
      exact ⟨y :: pre, x, post, rfl, AllFalse.cons ⟨_, hr, hb⟩ hpre, hx, hpost, rfl⟩
    | true =>
      simp only [cond_true] at hbr
      big_inv
      have hout := ‹Big default (Goal.case _ [Term.Apply (Term.Var 4) (Term.Const .Unit), Term.Var 1] _) w›
      obtain ⟨b', hs, hbr'⟩ := case2_inv (by intro f hf; big_inv)
        (by intro f hf; big_inv; exact ⟨_, rfl⟩) hout
      cases b' with
      | false => simp only [cond_false] at hbr'; big_inv
      | true =>
        simp only [cond_true] at hbr'
        big_inv
        have hpost := forall_inv _ _ _ _ ρe pV ρ t _ (by simpa only [forallEnv] using ‹_›) hs
        exact ⟨[], y, t, rfl, AllFalse.nil, ⟨_, hr, hb⟩, hpost, rfl⟩

/-! ## The statement's programs -/

open ScalusProofs.Generated.list_find_unique_or_fail_stated_contract_holds

/-- Where the lookup succeeds, the list is of one element the predicate holds of. -/
theorem leaf1_inv (L : List Data) (body : Term) (v : CekValue)
    (h : Big default (.eval [] (applyParams leaf1Body (arguments1 L body))) v) :
    ∃ pre x post, L = pre ++ x :: post ∧ AllFalse (.VLam body []) pre ∧
      Pred (.VLam body []) x true ∧ AllFalse (.VLam body []) post := by
  simp only [arguments1, applyParams] at h
  big_inv
  obtain ⟨pre, x, post, hL, hpre, hx, hpost, _⟩ :=
    go_inv _ _ _ L _ (by simpa only [goEnv] using ‹_›)
  exact ⟨pre, x, post, hL, hpre, hx, hpost⟩

/-- Where the predicate holds of exactly one element, `count` returns 1. -/
theorem leaf3_inv (L : List Data) (body : Term)
    (h : Big default (.eval [] (applyParams leaf3Body (arguments3 L body))) (.VCon (.Bool true))) :
    CountIs (.VLam body []) L 1 := by
  simp only [arguments3, applyParams] at h
  big_inv
  obtain ⟨k, hk, rfl⟩ := count_inv _ _ L 0 _ (by simpa only [countEnv] using ‹_›)
  big_inv
  -- `count` returned `k`, and `equalsInteger k 1` is true.
  have he : ((0 + (k : Int)) == 1) = true :=
    ‹PlutusCore.Integer.equalsInteger (0 + (k : Int)) 1 = true›
  obtain rfl : k = 1 := by have := beq_iff_eq.mp he; omega
  exact hk

/-- Of a list of one element the predicate holds of, the predicate holds of what the lookup
    returns, and `count` returns 1. -/
theorem leaf2_big (body : Term) (pre post : List Data) {x : Data}
    (hpre : AllFalse (.VLam body []) pre) (hx : Pred (.VLam body []) x true)
    (hpost : AllFalse (.VLam body []) post) :
    Big default (.eval [] (applyParams leaf2Body (arguments2 (pre ++ x :: post) body)))
      (.VCon (.Bool true)) := by
  have hc := CountIs.of_one pre post hpre hx hpost
  have hg := go_fwd [.VLam body [], .VCon (.ConstDataList (pre ++ x :: post))] (.VLam body [])
    [.VCon (.ConstDataList (pre ++ x :: post))] post hx hpost pre hpre
  obtain ⟨r, hr, hb⟩ := hx
  simp only [goEnv] at hg
  simp only [arguments2, applyParams]
  big_step [hg, hr, case2_of_asBool hb, count_fwd (.VLam body []) _ hc 0]

/-- Of a list of one element the predicate holds of, the lookup returns. -/
theorem leaf4_big (body : Term) (pre post : List Data) {x : Data}
    (hpre : AllFalse (.VLam body []) pre) (hx : Pred (.VLam body []) x true)
    (hpost : AllFalse (.VLam body []) post) :
    Big default (.eval [] (applyParams leaf4Body (arguments4 (pre ++ x :: post) body)))
      (.VCon (.Bool true)) := by
  have hg := go_fwd [.VLam body [], .VCon (.ConstDataList (pre ++ x :: post))] (.VLam body [])
    [.VCon (.ConstDataList (pre ++ x :: post))] post hx hpost pre hpre
  simp only [goEnv] at hg
  simp only [arguments4, applyParams]
  big_step [hg]

/-! ## The contract -/

theorem find_unique_contract : statement := by
  intro x0 x1 _hpre
  refine ⟨fun hs => ?_, fun h3 => ?_⟩
  · -- The lookup succeeded: the list is of one element the predicate holds of.
    obtain ⟨v, hv⟩ := big_of_succeeds hs
    obtain ⟨pre, x, post, rfl, hpre, hx, hpost⟩ := leaf1_inv x0 x1 v hv
    exact returns_of_big (leaf2_big x1 pre post hpre hx hpost)
  · -- `count` returned 1: the list is of one element the predicate holds of.
    obtain ⟨pre, x, post, rfl, hpre, hx, hpost⟩ := (leaf3_inv x0 x1 (big_of_returns h3)).one rfl
    exact returns_of_big (leaf4_big x1 pre post hpre hx hpost)

end ScalusProofs.Proofs.FindUnique
