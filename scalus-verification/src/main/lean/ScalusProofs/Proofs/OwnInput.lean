import ScalusProofs.Generated.ledger_spending_own_input_is_found
import ScalusProofs.BigStep
import ScalusProofs.Proofs.Encoding

/-!
# On a valid spending context, the own input is found

The statement `ledger.spending.own_input_is_found` of `LedgerProofsTest`: of every script context
the ledger gives a script (`validScriptContext`, of CardanoLedgerApi's typed context, whose `Data`
the program takes), where it is of spending a reference, `TxInfo.findInputOrFail` of that
reference returns the input that spends it, compared by its fields as the lookup's contract
compares it; of another purpose it says nothing. `own_input_is_found` proves it, by hand, on Lean's
own axioms, of runs of any number of steps, and any contract can cite it: the lookup is the
library's, and so is its own input.

- The ledger's rule (`resolves_of_valid`, `resolveInput_mem`): of a valid context of spending
  `ref`, `validScriptInfo` resolves `ref` among the inputs, to an input whose reference is `ref`.
- The `Data` the program reads: CardanoLedgerApi's encoding of the context, whose transaction's
  first field is the list of its inputs' encodings (`txInfo_toData`, with
  `ScalusProofs.Generated.Types.inputsToListData`).
- The program, with `ScalusProofs.BigStep`: the lookup's loop returns the fields of the first
  input that spends the reference (`loop_found`, by induction over the inputs, `found_spec`), whose
  reference is the one looked up, so its fields are; of another purpose the program reads the
  purpose's tag and returns (`other_big`).

Where Scalus compiles the lookup or the statement to other programs, the statement's module
changes, and this proof is to be made again: the paths and the environment are of this program.
-/

namespace ScalusProofs.Proofs.OwnInput

open PlutusCore.UPLC.Term
open PlutusCore.UPLC.CekValue
open PlutusCore.UPLC.CekMachine
open PlutusCore.UPLC.Builtins
open PlutusCore.Data (Data)
open ScalusProofs.BigStep

/-! ## The program -/

def leaf0Body : Term :=
  match ScalusProofs_Generated_ledger_spending_own_input_is_found_leaf0.script with
  | .Program _ b => b

def hlV : CekValue := .VBuiltin .HeadList [] (.One .ArgV)
def spV : CekValue := .VBuiltin .SndPair [] (.One .ArgV)

/-- The loop's function, `λ go. λ inputs. …`, after its first parameter. -/
def goBody : Term := subterm leaf0Body [1,0,0,0,0,0,0,0,0,2,0,0,1,1,1,1,0,1,0]

/-- The loop's body, after the list of inputs. -/
def loopBody : Term := subterm leaf0Body [1,0,0,0,0,0,0,0,0,2,0,0,1,1,1,1,0,1,0,0]

def goV (ρ : Environment) : CekValue := .VLam goBody ρ

/-! ## The inputs, as `Data` -/

/-- The reference an input spends: its first field. -/
def outRefOf : Data → Data
  | .Constr _ (o :: _) => o
  | _ => .I 0

def fieldsOf : Data → List Data
  | .Constr _ fs => fs
  | _ => []

/-- An input of a transaction: `Constr 0 [outRef, resolved]`. -/
def isInput (x : Data) : Prop := ∃ o r, x = .Constr 0 [o, r]

/-- The fields of the first input that spends `R`. -/
def found (R : Data) : List Data → List Data
  | [] => []
  | x :: t => if PlutusCore.Data.equalsData (outRefOf x) R then fieldsOf x else found R t

/-- Where an input spends `R`, the loop returns the fields of the first that does. -/
theorem loop_found (ρ : Environment) (R : Data)
    (hr : ρ.get?Internal 0 = some (.VCon (.Data R)))
    (hsp : ρ.get?Internal 5 = some spV)
    (hhl : ρ.get?Internal 6 = some hlV) :
    ∀ L : List Data, (∀ x ∈ L, isInput x) →
      L.any (fun x => PlutusCore.Data.equalsData (outRefOf x) R) = true →
      Big default (.eval (.VCon (.ConstDataList L) :: goV ρ :: ρ) loopBody)
        (.VCon (.ConstDataList (found R L))) := by
  intro L
  induction L with
  | nil => intro _ h; simp at h
  | cons x t ih =>
    intro hl hany
    obtain ⟨o, r, rfl⟩ := hl x (by simp)
    cases hm : PlutusCore.Data.equalsData o R
    · have ht : ∀ y ∈ t, isInput y := fun y hy => hl y (by simp [hy])
      have hany' : t.any (fun x => PlutusCore.Data.equalsData (outRefOf x) R) = true := by
        simpa [outRefOf, hm] using hany
      have ih' := ih ht hany'
      simp only [found, outRefOf, hm, Bool.false_eq_true, ↓reduceIte]
      big_step [Big.case_bool hm, ih']
    · simp only [found, outRefOf, fieldsOf, hm, ↓reduceIte]
      big_step [Big.case_bool hm]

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

/-! ## The ledger's rules -/

open CardanoLedgerApi.IsData.Class (IsData)
open CardanoLedgerApi.V3.Contexts (ScriptContext TxInfo TxInInfo ScriptInfo resolveInput
  validScriptContext validScriptInfo)

/-- What `resolveInput` finds is an input, of the reference looked up. -/
theorem resolveInput_mem (ref : CardanoLedgerApi.V3.Tx.TxOutRef) :
    ∀ (ins : List TxInInfo) (tin : TxInInfo), resolveInput ref ins = some tin →
      tin ∈ ins ∧ tin.txInInfoOutRef = ref
  | [], tin, h => by
    change (none : Option TxInInfo) = some tin at h
    simp at h
  | x :: t, tin, h => by
    change (if x.txInInfoOutRef == ref then some x else resolveInput ref t) = some tin at h
    split at h
    · rename_i hx
      simp at h; subst h
      exact ⟨by simp, by simpa using hx⟩
    · have := resolveInput_mem ref t tin h
      exact ⟨by simp [this.1], this.2⟩

/-- Of a valid context of spending `ref`, the ledger resolves `ref` among the inputs. -/
theorem resolves_of_valid (t : TxInfo) (red : Data) (ref : CardanoLedgerApi.V3.Tx.TxOutRef)
    (d : Option Data) (hv : validScriptContext ⟨t, red, .SpendingScript ref d⟩ = true) :
    ∃ tin, resolveInput ref t.txInfoInputs = some tin := by
  simp only [validScriptContext, Bool.and_eq_true] at hv
  obtain ⟨hi, _⟩ := hv
  simp only [validScriptInfo, Bool.and_eq_true] at hi
  obtain ⟨_, hp⟩ := hi
  cases h : resolveInput ref t.txInfoInputs with
  | none => simp [h] at hp
  | some tin => exact ⟨tin, rfl⟩

/-- A transaction's inputs are the first field of its `Data`. -/
theorem txInfo_toData (t : TxInfo) :
    ∃ rest, IsData.toData t = Data.Constr 0 (Data.List (t.txInfoInputs.map IsData.toData) :: rest) := by
  have hi : IsData.toData t.txInfoInputs = Data.List (t.txInfoInputs.map IsData.toData) := by
    show Data.List (CardanoLedgerApi.V3.Contexts.txInfoInputsToListData _) = _
    rw [ScalusProofs.Generated.Types.inputsToListData]
  obtain ⟨rest, hr⟩ : ∃ rest, IsData.toData t = Data.Constr 0 (IsData.toData t.txInfoInputs :: rest) :=
    ⟨_, rfl⟩
  exact ⟨rest, by rw [hr, hi]⟩

/-! ## The statement -/

/-- The `Data` of a context of spending `ref`, as the program reads it. -/
def spendingData (L rest : List Data) (red : Data) (id : PlutusCore.ByteString.ByteString)
    (idx : Int) (dd : Data) : Data :=
  Data.Constr 0 [Data.Constr 0 (Data.List L :: rest), red,
    Data.Constr 1 [Data.Constr 0 [Data.B id, Data.I idx], dd]]

def tlV : CekValue := .VBuiltin .TailList [] (.One .ArgV)

/-- The environment of the loop's function: the spent reference, the purpose and the fields of the
    context, the context, and the builtins the program binds. -/
def loopEnv (L rest : List Data) (red : Data) (id : PlutusCore.ByteString.ByteString) (idx : Int)
    (dd : Data) : Environment :=
  [.VCon (.Data (Data.Constr 0 [Data.B id, Data.I idx])),
    .VCon (Const.Pair (Const.Integer 1,
      Const.ConstDataList [Data.Constr 0 [Data.B id, Data.I idx], dd])),
    .VCon (PlutusCore.Pair.sndPair (Const.Integer 0, Const.ConstDataList
      [Data.Constr 0 (Data.List L :: rest), red, Data.Constr 1 [Data.Constr 0 [Data.B id, Data.I idx], dd]])),
    .VCon (.Data (spendingData L rest red id idx dd)), tlV, spV, hlV]

/-- Of a context of spending a reference that an input spends, the program returns true: the lookup
    finds that input, and its reference's fields are the spent one's. -/
theorem spending_big (L rest : List Data) (red : Data) (id : PlutusCore.ByteString.ByteString)
    (idx : Int) (dd : Data) (hl : ∀ x ∈ L, isInput x)
    (hany : L.any (fun x => PlutusCore.Data.equalsData (outRefOf x)
      (Data.Constr 0 [Data.B id, Data.I idx])) = true) :
    Big default (.eval [] (applyParams leaf0Body [.Const (.Data (spendingData L rest red id idx dd))]))
      (.VCon (.Bool true)) := by
  have hf := loop_found (loopEnv L rest red id idx dd) (Data.Constr 0 [Data.B id, Data.I idx])
    rfl rfl rfl L hl hany
  obtain ⟨o, r, hfound, ho⟩ := found_spec _ L hl hany
  have hor : o = Data.Constr 0 [Data.B id, Data.I idx] := by
    simpa [PlutusCore.Data.equalsData] using ho
  subst hor
  rw [hfound] at hf
  have hb : PlutusCore.ByteString.equalsByteString id id = true := by
    simp [PlutusCore.ByteString.equalsByteString]
  have hi : PlutusCore.Integer.equalsInteger idx idx = true := by
    simp [PlutusCore.Integer.equalsInteger]
  have h : Big default
      (.eval [] (applyParams leaf0Body [.Const (.Data (spendingData L rest red id idx dd))]))
      (.VCon (.Bool (PlutusCore.Integer.equalsInteger idx idx))) := by
    big_step [hf, Big.case_bool hb]
  rwa [hi] at h

/-- Of a context of another purpose than spending, the program returns true: it reads the tag of
    the purpose, and no more. -/
theorem other_big (txd red : Data) (k : Int) (fs : List Data)
    (hk : k = 0 ∨ k = 2 ∨ k = 3 ∨ k = 4 ∨ k = 5) :
    Big default (.eval [] (applyParams leaf0Body [.Const (.Data (Data.Constr 0 [txd, red, Data.Constr k fs]))]))
      (.VCon (.Bool true)) := by
  rcases hk with rfl | rfl | rfl | rfl | rfl <;> big_step

open ScalusProofs.Generated.ledger_spending_own_input_is_found in
/-- On every valid context of spending, `TxInfo.findInputOrFail` of the spent reference returns the
    input that spends it: the ledger resolves the reference among the inputs (`validScriptInfo`). -/
theorem own_input_is_found : statement := by
  intro c hv
  obtain ⟨t, red, si⟩ := c
  obtain ⟨rest, hrest⟩ := txInfo_toData t
  cases si with
  | SpendingScript ref d =>
    obtain ⟨tin, htin⟩ := resolves_of_valid t red ref d hv
    obtain ⟨hmem, href⟩ := resolveInput_mem ref t.txInfoInputs tin htin
    have hl : ∀ x ∈ t.txInfoInputs.map IsData.toData, isInput x := by
      intro x hx
      obtain ⟨y, _, rfl⟩ := List.mem_map.mp hx
      exact ⟨_, _, rfl⟩
    have hany : (t.txInfoInputs.map IsData.toData).any (fun x => PlutusCore.Data.equalsData
        (outRefOf x) (Data.Constr 0 [Data.B ref.txOutRefId, Data.I ref.txOutRefIdx])) = true := by
      rw [List.any_map, List.any_eq_true]
      refine ⟨tin, hmem, ?_⟩
      show PlutusCore.Data.equalsData (IsData.toData tin.txInInfoOutRef) _ = true
      rw [href]
      simp [PlutusCore.Data.equalsData]
      rfl
    have hargs : arguments0 ⟨t, red, .SpendingScript ref d⟩ =
        [.Const (.Data (spendingData (t.txInfoInputs.map IsData.toData) rest red ref.txOutRefId
          ref.txOutRefIdx (IsData.toData d)))] := by
      show [Term.Const (Const.Data (Data.Constr 0 [IsData.toData t, red,
        Data.Constr 1 [IsData.toData ref, IsData.toData d]]))] = _
      rw [hrest]; rfl
    rw [hargs]
    exact returns_of_big (spending_big _ rest red _ _ _ hl hany)
  | MintingScript cs =>
    exact returns_of_big (other_big (IsData.toData t) red 0 _ (by simp))
  | RewardingScript cred =>
    exact returns_of_big (other_big (IsData.toData t) red 2 _ (by simp))
  | CertifyingScript n cert =>
    exact returns_of_big (other_big (IsData.toData t) red 3 _ (by simp))
  | VotingScript v =>
    exact returns_of_big (other_big (IsData.toData t) red 4 _ (by simp))
  | ProposingScript n p =>
    exact returns_of_big (other_big (IsData.toData t) red 5 _ (by simp))

end ScalusProofs.Proofs.OwnInput
