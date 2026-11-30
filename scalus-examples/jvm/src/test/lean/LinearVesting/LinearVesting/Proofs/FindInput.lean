import LinearVesting.Generated.tx_info_find_input_or_fail_stated_contract_holds
import ScalusProofs.BigStep

/-!
# The contract of `TxInfo.findInputOrFail`

`TxInfo.findInputOrFail(outRef, message)` states its contract in its code: it returns where an
input of the transaction spends `outRef` (`Spec.returnsWhen(self.inputs.exists(_.outRef ===
outRef))`), and the input it returns spends `outRef`, compared by its fields
(`.ensuring(input => input.outRef.id.hash === outRef.id.hash && input.outRef.idx ===
outRef.idx)`). Its statement, `tx_info.find_input_or_fail.stated_contract_holds` of
`VestingVerificationTest`, is of every transaction of the type, every reference, and runs of any
number of steps. `find_input_contract` proves it, by hand, on Lean's own axioms: the lookup walks
the inputs up to the one it looks for, so no budget bounds its run.

The proof is of the statement's programs as Scalus compiled them: `Leaf1`, the lookup (it
succeeds); `Leaf2`, the input it returns spends the reference, its id's bytes and its index those
looked up; `Leaf3`, an input spends the reference (`exists`); `Leaf4`, the lookup returns.
`Leaf0`, the precondition, is `true`. In four parts:

- The type's predicate on the transaction gives its shape, `Constr 0 (List L :: rest)`, each of
  `L` an input, `Constr 0 [outRef, resolved]` (`all_inputs`).
- What the lookup's loop computes, with `ScalusProofs.BigStep`: where an input spends the
  reference, the fields of the first that does (`loop_found`), whose reference is the one looked up
  (`found_spec`); where none does, it fails (`loop_fails`, with `ScalusProofs.BigStep.Fails`).
- What the loop of `exists`, `List.find`, computes: the first input that spends the reference, or
  none (`find_loop`).
- The two parts of the contract. Where the lookup succeeds, an input spends the reference, as
  otherwise it fails (`not_succeeds_of_fails`); the reference of the first is the one looked up
  (`equalsData`), so its fields are, and `Leaf2` returns true. Where `Leaf3` returns true, an
  input spends the reference, as otherwise it returns false and a run has one result
  (`returns_of_big_eq`); then the lookup returns, and `Leaf4` returns true.

Where Scalus compiles `findInputOrFail` or `exists` to other programs, the statement's module
changes, and this proof is to be made again: the paths are of these programs.
-/

namespace LinearVesting.Proofs.FindInput

open PlutusCore.UPLC.Term
open PlutusCore.UPLC.CekValue
open PlutusCore.UPLC.CekMachine
open PlutusCore.UPLC.Builtins
open PlutusCore.Data (Data)
open ScalusProofs.BigStep

/-! ## The programs -/

/-- The lookup: `Leaf1`. -/
def leaf1Body : Term :=
  match LinearVesting_Generated_tx_info_find_input_or_fail_stated_contract_holds_leaf1.script with
  | .Program _ b => b

/-- The postcondition: the input the lookup returns spends the reference, by its fields. -/
def leaf2Body : Term :=
  match LinearVesting_Generated_tx_info_find_input_or_fail_stated_contract_holds_leaf2.script with
  | .Program _ b => b

/-- The condition of `returnsWhen`: an input spends the reference. -/
def leaf3Body : Term :=
  match LinearVesting_Generated_tx_info_find_input_or_fail_stated_contract_holds_leaf3.script with
  | .Program _ b => b

/-- The lookup returns. -/
def leaf4Body : Term :=
  match LinearVesting_Generated_tx_info_find_input_or_fail_stated_contract_holds_leaf4.script with
  | .Program _ b => b

/-- The builtins the programs bind, as values. -/
def hlV : CekValue := .VBuiltin .HeadList [] (.One .ArgV)
def spV : CekValue := .VBuiltin .SndPair [] (.One .ArgV)
def mcV : CekValue := .VBuiltin .MkCons [] (.More .ArgV (.One .ArgV))

/-- The arguments of the statement's programs: the transaction's `Data` and the reference's
    fields. -/
def args (L rest : List Data) (id : PlutusCore.ByteString.ByteString) (idx : Int) : List Term :=
  [.Const (.Data (.Constr 0 (.List L :: rest))), .Const (.ByteString id), .Const (.Integer idx)]

/-- The reference, as the program makes it of its fields. -/
def refData (id : PlutusCore.ByteString.ByteString) (idx : Int) : Data := .Constr 0 [.B id, .I idx]

/-! ## The inputs of a transaction -/

/-- An input of a transaction: `Constr 0 [outRef, resolved]`. -/
def isInput (x : Data) : Prop := ∃ o r, x = .Constr 0 [o, r]

open LinearVesting.Generated.tx_info_find_input_or_fail_stated_contract_holds in
/-- The type's predicate on the inputs says each is an input. -/
theorem all_inputs : ∀ L : List Data, scalusAll_1df7d724063a7feb L = true → ∀ x ∈ L, isInput x
  | [], _ => by simp
  | x :: rest, h => by
    unfold scalusAll_1df7d724063a7feb at h
    obtain ⟨hx, hr⟩ := Bool.and_eq_true_iff.mp h
    intro y hy
    rcases List.mem_cons.mp hy with rfl | hy
    · cases y with
      | Constr t fs =>
        by_cases ht : t = 0
        · subst ht
          match fs, hx with
          | [a, b], _ => exact ⟨a, b, rfl⟩
          | [], hx => simp at hx
          | [_], hx => simp at hx
          | _ :: _ :: _ :: _, hx => simp at hx
        · simp [ht] at hx
      | _ => simp at hx
    · exact all_inputs rest hr y hy

/-- The reference an input spends. -/
def outRefOf : Data → Data
  | .Constr _ (o :: _) => o
  | _ => .I 0

def fieldsOf : Data → List Data
  | .Constr _ fs => fs
  | _ => []

/-- The fields of the first input that spends `R`. -/
def found (R : Data) : List Data → List Data
  | [] => []
  | x :: t => if PlutusCore.Data.equalsData (outRefOf x) R then fieldsOf x else found R t

/-- Where an input spends `R`, the fields of the first are `[o, r]`, `o` its reference. -/
theorem found_spec (R : Data) :
    ∀ L : List Data, (∀ x ∈ L, isInput x) →
      L.any (fun x => PlutusCore.Data.equalsData (outRefOf x) R) = true →
      ∃ o r, found R L = [o, r] ∧ PlutusCore.Data.equalsData o R = true := by
  intro L
  induction L with
  | nil => intro _ h; simp at h
  | cons x t ih =>
    intro hl hany
    obtain ⟨o, r, rfl⟩ := hl x (by simp)
    cases hm : PlutusCore.Data.equalsData o R
    · have hany' : t.any (fun x => PlutusCore.Data.equalsData (outRefOf x) R) = true := by
        simpa [outRefOf, hm] using hany
      obtain ⟨o', r', h, ho⟩ := ih (fun y hy => hl y (by simp [hy])) hany'
      exact ⟨o', r', by simp [found, outRefOf, hm, h], ho⟩
    · exact ⟨o, r, by simp [found, outRefOf, fieldsOf, hm], hm⟩

/-- The first input that spends `R`, as `Option`'s `Data`. -/
def firstOpt (R : Data) : List Data → Data
  | [] => .Constr 1 []
  | x :: t => if PlutusCore.Data.equalsData (outRefOf x) R then .Constr 0 [x] else firstOpt R t

theorem firstOpt_none (R : Data) :
    ∀ L : List Data, L.any (fun x => PlutusCore.Data.equalsData (outRefOf x) R) = false →
      firstOpt R L = .Constr 1 [] := by
  intro L
  induction L with
  | nil => intro _; rfl
  | cons x t ih =>
    intro h
    simp only [List.any_cons, Bool.or_eq_false_iff] at h
    simp [firstOpt, h.1, ih h.2]

/-! ## The lookup's loop -/

/-- The loop's function, `λ go. (λ ref inputs. …) (constrData 0 ref)`. -/
def goBody : Term := subterm leaf1Body [1,0,0,0,0,0,0,0,1,0]

/-- The loop's body, after the list of inputs. -/
def loopBody : Term := subterm leaf1Body [1,0,0,0,0,0,0,0,1,0,0,0,0]

def goV (ρ : Environment) : CekValue := .VLam goBody ρ

/-- The environment of the loop's function: the reference's and the transaction's fields. -/
def loopEnv (L rest : List Data) (id : PlutusCore.ByteString.ByteString) (idx : Int) : Environment :=
  [.VCon (.ConstDataList [.B id, .I idx]), .VCon (.ConstDataList (.List L :: rest)), spV, hlV]

/-- Where an input spends the reference, the loop returns the fields of the first that does. -/
theorem loop_found (ρ : Environment) (rf : List Data)
    (hr : ρ.get?Internal 0 = some (.VCon (.ConstDataList rf)))
    (hsp : ρ.get?Internal 2 = some spV)
    (hhl : ρ.get?Internal 3 = some hlV) :
    ∀ L : List Data, (∀ x ∈ L, isInput x) →
      L.any (fun x => PlutusCore.Data.equalsData (outRefOf x) (.Constr 0 rf)) = true →
      Big default (.eval (.VCon (.ConstDataList L) :: .VCon (.Data (.Constr 0 rf)) :: goV ρ :: ρ)
        loopBody) (.VCon (.ConstDataList (found (.Constr 0 rf) L))) := by
  intro L
  induction L with
  | nil => intro _ h; simp at h
  | cons x t ih =>
    intro hl hany
    obtain ⟨o, r, rfl⟩ := hl x (by simp)
    cases hm : PlutusCore.Data.equalsData o (.Constr 0 rf)
    · have ht : ∀ y ∈ t, isInput y := fun y hy => hl y (by simp [hy])
      have hany' : t.any (fun x => PlutusCore.Data.equalsData (outRefOf x) (.Constr 0 rf)) = true := by
        simpa [outRefOf, hm] using hany
      have ih' := ih ht hany'
      simp only [found, outRefOf, hm, Bool.false_eq_true, ↓reduceIte]
      big_step [Big.case_bool hm, ih']
    · simp only [found, outRefOf, fieldsOf, hm, ↓reduceIte]
      big_step [Big.case_bool hm]

theorem fails_case_bool {sv : PlutusCore.Default.BuiltinSemanticsVariant} {ρ : Environment}
    {Ms : List Term} {b b' : Bool} (h : b = b') (hb : Fails sv (.case ρ Ms (.VCon (.Bool b')))) :
    Fails sv (.case ρ Ms (.VCon (.Bool b))) := h ▸ hb

/-- Where no input spends the reference, the loop fails. -/
theorem loop_fails (ρ : Environment) (rf : List Data)
    (hr : ρ.get?Internal 0 = some (.VCon (.ConstDataList rf)))
    (hsp : ρ.get?Internal 2 = some spV)
    (hhl : ρ.get?Internal 3 = some hlV) :
    ∀ L : List Data, (∀ x ∈ L, isInput x) →
      L.any (fun x => PlutusCore.Data.equalsData (outRefOf x) (.Constr 0 rf)) = false →
      Fails default (.eval (.VCon (.ConstDataList L) :: .VCon (.Data (.Constr 0 rf)) :: goV ρ :: ρ)
        loopBody) := by
  intro L
  induction L with
  | nil =>
    intro _ _
    apply Fails.caseBranch
    · big_step
    · exact Fails.caseEval (Vs := []) (fun s => rfl) Fails.error
  | cons x t ih =>
    intro hl hany
    obtain ⟨o, r, rfl⟩ := hl x (by simp)
    have hm : PlutusCore.Data.equalsData o (.Constr 0 rf) = false := by
      simp only [List.any_cons, outRefOf, Bool.or_eq_false_iff] at hany
      exact hany.1
    have ht : ∀ y ∈ t, isInput y := fun y hy => hl y (by simp [hy])
    have hany' : t.any (fun x => PlutusCore.Data.equalsData (outRefOf x) (.Constr 0 rf)) = false := by
      simp only [List.any_cons, outRefOf, Bool.or_eq_false_iff] at hany
      exact hany.2
    have ih' := ih ht hany'
    apply Fails.caseBranch
    · big_step
    apply Fails.caseApply (fun s => rfl)
    · big_step
    apply Fails.applyNext
    · big_step
    apply Fails.applyHere
    apply Fails.applyEval (fun s => rfl)
    apply Fails.appRight
    · big_step
    apply Fails.appRight
    · big_step
    apply Fails.caseBranch
    · big_step
    apply fails_case_bool hm
    apply Fails.caseEval (Vs := []) (fun s => rfl)
    apply Fails.appRight
    · big_step
    apply Fails.appApply
    · big_step
    · big_step
    apply Fails.applyEval (fun s => rfl)
    exact ih'

/-! ## `exists` -/

/-- `List.find`'s loop, after the list. -/
def findBody : Term := subterm leaf3Body [1,0,0,0,0,0,0,0,0,0,0,0,0,0,0,1,1,0,1,0,0]

def frV (ρ : Environment) : CekValue := .VLam (.Lam findBody) ρ

/-- `List.find` returns the first element its predicate holds of, or none. -/
theorem find_loop (ρ : Environment) (R : Data) (pred : CekValue)
    (hp : ρ.get?Internal 0 = some pred)
    (hmc : ρ.get?Internal 7 = some mcV)
    (hpred : ∀ x, isInput x → Big default (.apply pred (.VCon (.Data x)))
      (.VCon (.Bool (PlutusCore.Data.equalsData (outRefOf x) R)))) :
    ∀ L : List Data, (∀ x ∈ L, isInput x) →
      Big default (.eval (.VCon (.ConstDataList L) :: frV ρ :: ρ) findBody)
        (.VCon (.Data (firstOpt R L))) := by
  intro L
  induction L with
  | nil => intro _; big_step
  | cons x t ih =>
    intro hl
    have hx := hpred x (hl x (by simp))
    have ih' := ih (fun y hy => hl y (by simp [hy]))
    cases hm : PlutusCore.Data.equalsData (outRefOf x) R
    · simp only [firstOpt, hm, Bool.false_eq_true, ↓reduceIte]
      big_step [hx, Big.case_bool hm, ih']
    · simp only [firstOpt, hm, ↓reduceIte]
      big_step [hx, Big.case_bool hm]

/-- The environment of `exists` in `Leaf3`, the reference's id and index and the transaction. -/
def env3 (L rest : List Data) (id : PlutusCore.ByteString.ByteString) (idx : Int) : Environment :=
  [.VCon (.Integer idx), .VCon (.Data (.B id)), .VCon (.ByteString id),
    .VCon (.Data (.Constr 0 (.List L :: rest))), spV, mcV, hlV]

/-- `exists`' predicate: whether an input spends the reference. -/
def predBody : Term := subterm leaf3Body [1,0,0,0,0,0,0,0,0,1,0,0,0]

def predV (L rest : List Data) (id : PlutusCore.ByteString.ByteString) (idx : Int) : CekValue :=
  .VLam predBody (.VCon (.Data (refData id idx)) :: env3 L rest id idx)

/-! ## The statement's programs -/

/-- Where no input spends the reference, the lookup fails. -/
theorem leaf1_fails (L rest : List Data) (id : PlutusCore.ByteString.ByteString) (idx : Int)
    (hl : ∀ x ∈ L, isInput x)
    (hany : L.any (fun x => PlutusCore.Data.equalsData (outRefOf x) (refData id idx)) = false) :
    Fails default (.eval [] (applyParams leaf1Body (args L rest id idx))) := by
  have hf := loop_fails (loopEnv L rest id idx) [.B id, .I idx] rfl rfl rfl L hl hany
  apply Fails.appApply
  · big_step
  · big_step
  apply Fails.applyEval (fun s => rfl)
  apply Fails.appApply
  · big_step
  · big_step
  apply Fails.applyEval (fun s => rfl)
  apply Fails.appApply
  · big_step
  · big_step
  apply Fails.applyEval (fun s => rfl)
  exact hf

/-- Where an input spends the reference, the input the lookup returns spends it. -/
theorem leaf2_big (L rest : List Data) (id : PlutusCore.ByteString.ByteString) (idx : Int)
    (hl : ∀ x ∈ L, isInput x)
    (hany : L.any (fun x => PlutusCore.Data.equalsData (outRefOf x) (refData id idx)) = true) :
    Big default (.eval [] (applyParams leaf2Body (args L rest id idx))) (.VCon (.Bool true)) := by
  have hf := loop_found (loopEnv L rest id idx) [.B id, .I idx] rfl rfl rfl L hl hany
  obtain ⟨o, r, hfound, ho⟩ := found_spec (refData id idx) L hl hany
  have hor : o = refData id idx := by simpa [PlutusCore.Data.equalsData] using ho
  subst hor
  rw [show (Data.Constr 0 [.B id, .I idx]) = refData id idx from rfl, hfound] at hf
  -- The reference is compared by its fields: the id's bytes, then the index.
  have hb : PlutusCore.ByteString.equalsByteString id id = true := by
    simp [PlutusCore.ByteString.equalsByteString]
  have hi : PlutusCore.Integer.equalsInteger idx idx = true := by
    simp [PlutusCore.Integer.equalsInteger]
  have h : Big default (.eval [] (applyParams leaf2Body (args L rest id idx)))
      (.VCon (.Bool (PlutusCore.Integer.equalsInteger idx idx))) := by
    big_step [hf, Big.case_bool hb]
  rwa [hi] at h

/-- Where no input spends the reference, `exists` returns false. -/
theorem leaf3_false (L rest : List Data) (id : PlutusCore.ByteString.ByteString) (idx : Int)
    (hl : ∀ x ∈ L, isInput x)
    (hany : L.any (fun x => PlutusCore.Data.equalsData (outRefOf x) (refData id idx)) = false) :
    Big default (.eval [] (applyParams leaf3Body (args L rest id idx))) (.VCon (.Bool false)) := by
  have hpred : ∀ x, isInput x → Big default (.apply (predV L rest id idx) (.VCon (.Data x)))
      (.VCon (.Bool (PlutusCore.Data.equalsData (outRefOf x) (refData id idx)))) := by
    rintro x ⟨o, r, rfl⟩
    big_step
  have hfind := find_loop (predV L rest id idx :: .VCon (.ConstDataList L) :: env3 L rest id idx)
    (refData id idx) (predV L rest id idx) rfl rfl hpred L hl
  rw [firstOpt_none _ L hany] at hfind
  big_step [hfind]

/-- Where an input spends the reference, the lookup returns. -/
theorem leaf4_big (L rest : List Data) (id : PlutusCore.ByteString.ByteString) (idx : Int)
    (hl : ∀ x ∈ L, isInput x)
    (hany : L.any (fun x => PlutusCore.Data.equalsData (outRefOf x) (refData id idx)) = true) :
    Big default (.eval [] (applyParams leaf4Body (args L rest id idx))) (.VCon (.Bool true)) := by
  have hf := loop_found (loopEnv L rest id idx) [.B id, .I idx] rfl rfl rfl L hl hany
  big_step [hf]

/-! ## The contract -/

theorem and_left {a b : Bool} (h : (a && b) = true) : a = true := (Bool.and_eq_true_iff.mp h).1

open LinearVesting.Generated.tx_info_find_input_or_fail_stated_contract_holds in
theorem find_input_contract : statement := by
  intro x0 h0 x1 x2 _hpre
  -- The transaction is `Constr 0 (List L :: rest)`, and the type's predicate holds of `L`: the
  -- first of the sixteen conjuncts of the predicate on its fields.
  obtain ⟨L, rest, rfl, hL⟩ : ∃ L rest, x0 = .Constr 0 (.List L :: rest) ∧
      scalusAll_1df7d724063a7feb L = true := by
    cases x0 with
    | Constr t fs =>
      by_cases ht : t = 0
      · subst ht
        dsimp only at h0
        split at h0
        · split at h0
          · rename_i f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15
            repeat (replace h0 := and_left h0)
            cases f0 with
            | List xs => exact ⟨xs, _, rfl, h0⟩
            | _ => simp at h0
          · simp at h0
        · simp at h0
      · simp [ht] at h0
    | _ => simp at h0
  have hl := all_inputs L hL
  refine ⟨fun hs => ?_, fun he => ?_⟩
  · cases hany : L.any (fun x => PlutusCore.Data.equalsData (outRefOf x) (refData x1 x2))
    · exact absurd hs (not_succeeds_of_fails (leaf1_fails L rest x1 x2 hl hany))
    · exact returns_of_big (leaf2_big L rest x1 x2 hl hany)
  · cases hany : L.any (fun x => PlutusCore.Data.equalsData (outRefOf x) (refData x1 x2))
    · have := returns_of_big_eq (leaf3_false L rest x1 x2 hl hany) he
      simp at this
    · exact returns_of_big (leaf4_big L rest x1 x2 hl hany)

end LinearVesting.Proofs.FindInput
