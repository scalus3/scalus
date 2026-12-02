import ScalusProofs.Generated.Types
import CardanoLedgerApi.V3

/-! # Scalus encodes the ledger's values as CardanoLedgerApi does

Scalus's Lean types of the ledger's Scala types (`ScalusProofs.Generated.Types`, written from the
Scala sources) and IOG's CardanoLedgerApi each have a `Data` encoding of a script context and its
parts: Scalus's is what its compiled code reads, CardanoLedgerApi's is what its ledger rules, as
`validScriptContext`, are stated of. Of each type here:

- `toClab` maps Scalus's value to CardanoLedgerApi's, and the two encode it alike
  (`toData_toClab`);
- Scalus reads exactly the encodings of the values `toClab` gives (`fromData_clab_iff`);
- Scalus reads a `Data` only as the value it encodes (`fromData_eq_some`).

So a `Data` that Scalus's code reads as `x` is CardanoLedgerApi's encoding of `x.toClab`, and what
CardanoLedgerApi proves of that value holds of it. The converse is narrower: a fact proved of
Scalus's values, as of those that meet `wellFormed`, is of CardanoLedgerApi's values that Scalus
reads, and says nothing of the others.

A proof by hand, under `ScalusProofs/Proofs`: it is no part of the library's default target, which
every check builds, nor of the hash every kept result rests on (`lake build ScalusProofsProofs`).

The types are those of a transaction's inputs, the path of `findOwnInput`: `TxOutRef`, `TxOut`
and what it is made of, `TxInInfo` and the list of inputs. CardanoLedgerApi keeps a `Value` as its
`Data` pairs, so Scalus reads fewer of its values: those whose pairs are a map of maps of bytes to
integers. -/

namespace ScalusProofs.Generated.Types

open PlutusCore.Data (Data)
open PlutusCore.ByteString (ByteString)
open PlutusCore.Integer (Integer)
open CardanoLedgerApi.IsData.Class (IsData)

/-! ## TxId -/

def TxId.toClab (x : TxId) : CardanoLedgerApi.V3.Tx.TxId := x.hash

theorem TxId.toData_toClab (x : TxId) : IsData.toData x.toClab = x.toData := rfl

theorem TxId.fromData_toData (x : TxId) : TxId.fromData x.toData = some x := by
  cases x; rfl

theorem TxId.eq_of_fromData (c : CardanoLedgerApi.V3.Tx.TxId) (x : TxId)
    (h : TxId.fromData (IsData.toData c) = some x) : c = x.toClab := by
  change TxId.fromData (Data.B c) = some x at h
  simp [TxId.fromData, scalusBytes?] at h
  subst h; rfl

/-! ## TxOutRef -/

def TxOutRef.toClab (x : TxOutRef) : CardanoLedgerApi.V3.Tx.TxOutRef := ⟨x.id.toClab, x.idx⟩

theorem TxOutRef.toData_toClab (x : TxOutRef) : IsData.toData x.toClab = x.toData := rfl

theorem TxOutRef.fromData_toData (x : TxOutRef) : TxOutRef.fromData x.toData = some x := by
  cases x; simp [TxOutRef.fromData, TxOutRef.toData, TxId.fromData_toData, scalusInteger?]

theorem TxOutRef.eq_of_fromData (c : CardanoLedgerApi.V3.Tx.TxOutRef) (x : TxOutRef)
    (h : TxOutRef.fromData (IsData.toData c) = some x) : c = x.toClab := by
  obtain ⟨tid, idx⟩ := c
  change TxOutRef.fromData (Data.Constr 0 [Data.B tid, Data.I idx]) = some x at h
  simp [TxOutRef.fromData, TxId.fromData, scalusBytes?, scalusInteger?] at h
  subst h; rfl

/-! ## PubKeyHash -/

def PubKeyHash.toClab (x : PubKeyHash) : CardanoLedgerApi.V1.Credential.PubKeyHash := x.hash

theorem PubKeyHash.toData_toClab (x : PubKeyHash) : IsData.toData x.toClab = x.toData := rfl

theorem PubKeyHash.fromData_toData (x : PubKeyHash) : PubKeyHash.fromData x.toData = some x := by
  cases x; rfl

theorem PubKeyHash.eq_of_fromData (c : CardanoLedgerApi.V1.Credential.PubKeyHash) (x : PubKeyHash)
    (h : PubKeyHash.fromData (IsData.toData c) = some x) : c = x.toClab := by
  change PubKeyHash.fromData (Data.B c) = some x at h
  simp [PubKeyHash.fromData, scalusBytes?] at h
  subst h; rfl

/-! ## Credential -/

def Credential.toClab : Credential → CardanoLedgerApi.V1.Credential.Credential
  | .PubKeyCredential h => .PubKeyCredential h.toClab
  | .ScriptCredential h => .ScriptCredential h

theorem Credential.toData_toClab (x : Credential) : IsData.toData x.toClab = x.toData := by
  cases x <;> rfl

theorem Credential.fromData_toData (x : Credential) : Credential.fromData x.toData = some x := by
  cases x <;> simp [Credential.fromData, Credential.toData, PubKeyHash.fromData_toData, scalusBytes?]

theorem Credential.eq_of_fromData (c : CardanoLedgerApi.V1.Credential.Credential) (x : Credential)
    (h : Credential.fromData (IsData.toData c) = some x) : c = x.toClab := by
  cases c with
  | PubKeyCredential pk =>
    change Credential.fromData (Data.Constr 0 [Data.B pk]) = some x at h
    simp [Credential.fromData, PubKeyHash.fromData, scalusBytes?] at h
    subst h; rfl
  | ScriptCredential sh =>
    change Credential.fromData (Data.Constr 1 [Data.B sh]) = some x at h
    simp [Credential.fromData, scalusBytes?] at h
    subst h; rfl

/-! ## StakingCredential -/

def StakingCredential.toClab : StakingCredential → CardanoLedgerApi.V1.Credential.StakingCredential
  | .StakingHash c => .StakingHash c.toClab
  | .StakingPtr a b c => .StakingPtr a b c

theorem StakingCredential.toData_toClab (x : StakingCredential) :
    IsData.toData x.toClab = x.toData := by
  cases x with
  | StakingHash c =>
    show Data.Constr 0 [IsData.toData c.toClab] = _
    rw [Credential.toData_toClab]; rfl
  | StakingPtr => rfl

theorem StakingCredential.fromData_toData (x : StakingCredential) :
    StakingCredential.fromData x.toData = some x := by
  cases x <;> simp [StakingCredential.fromData, StakingCredential.toData,
    Credential.fromData_toData, scalusInteger?]

theorem StakingCredential.eq_of_fromData (c : CardanoLedgerApi.V1.Credential.StakingCredential)
    (x : StakingCredential) (h : StakingCredential.fromData (IsData.toData c) = some x) :
    c = x.toClab := by
  cases c with
  | StakingHash cred =>
    change StakingCredential.fromData (Data.Constr 0 [IsData.toData cred]) = some x at h
    simp only [StakingCredential.fromData] at h
    cases hc : Credential.fromData (IsData.toData cred) with
    | none => simp [hc] at h
    | some v =>
      simp [hc] at h
      subst h
      simp [StakingCredential.toClab, Credential.eq_of_fromData cred v hc]
  | StakingPtr a b d =>
    change StakingCredential.fromData (Data.Constr 1 [Data.I a, Data.I b, Data.I d]) = some x at h
    simp [StakingCredential.fromData, scalusInteger?] at h
    subst h; rfl

/-! ## Option StakingCredential -/

def Option_StakingCredential.toClab :
    Option_StakingCredential → Option CardanoLedgerApi.V1.Credential.StakingCredential
  | .Some v => some v.toClab
  | .None => none

theorem Option_StakingCredential.toData_toClab (x : Option_StakingCredential) :
    IsData.toData x.toClab = x.toData := by
  cases x with
  | Some v =>
    show Data.Constr 0 [IsData.toData v.toClab] = _
    rw [StakingCredential.toData_toClab]; rfl
  | None => rfl

theorem Option_StakingCredential.fromData_toData (x : Option_StakingCredential) :
    Option_StakingCredential.fromData x.toData = some x := by
  cases x <;> simp [Option_StakingCredential.fromData, Option_StakingCredential.toData,
    StakingCredential.fromData_toData]

theorem Option_StakingCredential.eq_of_fromData
    (c : Option CardanoLedgerApi.V1.Credential.StakingCredential) (x : Option_StakingCredential)
    (h : Option_StakingCredential.fromData (IsData.toData c) = some x) : c = x.toClab := by
  cases c with
  | none =>
    change Option_StakingCredential.fromData (Data.Constr 1 []) = some x at h
    simp [Option_StakingCredential.fromData] at h
    subst h; rfl
  | some v =>
    change Option_StakingCredential.fromData (Data.Constr 0 [IsData.toData v]) = some x at h
    simp only [Option_StakingCredential.fromData] at h
    cases hv : StakingCredential.fromData (IsData.toData v) with
    | none => simp [hv] at h
    | some w =>
      simp [hv] at h
      subst h
      simp [Option_StakingCredential.toClab, StakingCredential.eq_of_fromData v w hv]

/-! ## Address -/

def Address.toClab (x : Address) : CardanoLedgerApi.V1.Address.Address :=
  ⟨x.credential.toClab, x.stakingCredential.toClab⟩

theorem Address.toData_toClab (x : Address) : IsData.toData x.toClab = x.toData := by
  show Data.Constr 0 [IsData.toData x.credential.toClab, IsData.toData x.stakingCredential.toClab] = _
  rw [Credential.toData_toClab, Option_StakingCredential.toData_toClab]; rfl

theorem Address.fromData_toData (x : Address) : Address.fromData x.toData = some x := by
  cases x
  simp [Address.fromData, Address.toData, Credential.fromData_toData,
    Option_StakingCredential.fromData_toData]

theorem Address.eq_of_fromData (c : CardanoLedgerApi.V1.Address.Address) (x : Address)
    (h : Address.fromData (IsData.toData c) = some x) : c = x.toClab := by
  obtain ⟨cred, staking⟩ := c
  change Address.fromData (Data.Constr 0 [IsData.toData cred, IsData.toData staking]) = some x at h
  simp only [Address.fromData] at h
  cases hc : Credential.fromData (IsData.toData cred) with
  | none => simp [hc] at h
  | some vc =>
    cases hs : Option_StakingCredential.fromData (IsData.toData staking) with
    | none => simp [hc, hs] at h
    | some vs =>
      simp [hc, hs] at h
      subst h
      simp [Address.toClab, Credential.eq_of_fromData cred vc hc,
        Option_StakingCredential.eq_of_fromData staking vs hs]

/-! ## OutputDatum -/

def OutputDatum.toClab : OutputDatum → CardanoLedgerApi.V2.Tx.OutputDatum
  | .NoOutputDatum => .NoOutputDatum
  | .OutputDatumHash h => .OutputDatumHash h
  | .OutputDatum' d => .OutputDatum d

theorem OutputDatum.toData_toClab (x : OutputDatum) : IsData.toData x.toClab = x.toData := by
  cases x <;> rfl

theorem OutputDatum.fromData_toData (x : OutputDatum) : OutputDatum.fromData x.toData = some x := by
  cases x <;> simp [OutputDatum.fromData, OutputDatum.toData, scalusBytes?]

theorem OutputDatum.eq_of_fromData (c : CardanoLedgerApi.V2.Tx.OutputDatum) (x : OutputDatum)
    (h : OutputDatum.fromData (IsData.toData c) = some x) : c = x.toClab := by
  cases c with
  | NoOutputDatum =>
    change OutputDatum.fromData (Data.Constr 0 []) = some x at h
    simp [OutputDatum.fromData] at h
    subst h; rfl
  | OutputDatumHash dh =>
    change OutputDatum.fromData (Data.Constr 1 [Data.B dh]) = some x at h
    simp [OutputDatum.fromData, scalusBytes?] at h
    subst h; rfl
  | OutputDatum d =>
    change OutputDatum.fromData (Data.Constr 2 [d]) = some x at h
    simp [OutputDatum.fromData] at h
    subst h; rfl

/-! ## Option ByteString, the reference script's hash -/

def Option_ByteString.toClab : Option_ByteString → Option CardanoLedgerApi.V1.Scripts.ScriptHash
  | .Some v => some v
  | .None => none

theorem Option_ByteString.toData_toClab (x : Option_ByteString) :
    IsData.toData x.toClab = x.toData := by
  cases x <;> rfl

theorem Option_ByteString.fromData_toData (x : Option_ByteString) :
    Option_ByteString.fromData x.toData = some x := by
  cases x <;> simp [Option_ByteString.fromData, Option_ByteString.toData, scalusBytes?]

theorem Option_ByteString.eq_of_fromData (c : Option CardanoLedgerApi.V1.Scripts.ScriptHash)
    (x : Option_ByteString) (h : Option_ByteString.fromData (IsData.toData c) = some x) :
    c = x.toClab := by
  cases c with
  | none =>
    change Option_ByteString.fromData (Data.Constr 1 []) = some x at h
    simp [Option_ByteString.fromData] at h
    subst h; rfl
  | some v =>
    change Option_ByteString.fromData (Data.Constr 0 [Data.B v]) = some x at h
    simp [Option_ByteString.fromData, scalusBytes?] at h
    subst h; rfl

/-! ## Value: a map of maps, which CardanoLedgerApi keeps as its `Data` pairs -/

theorem SortedMap_ByteString_Integer.fromData_toData (m : List (ByteString × Integer)) :
    SortedMap_ByteString_Integer.fromData (SortedMap_ByteString_Integer.toData m) = some m := by
  induction m with
  | nil => rfl
  | cons p t ih =>
    obtain ⟨k, v⟩ := p
    simp [SortedMap_ByteString_Integer.fromData, SortedMap_ByteString_Integer.toData,
      scalusBytes?, scalusInteger?, ih]

theorem SortedMap_ByteString_Integer.toData_of_fromData (ps : List (Data × Data))
    (m : List (ByteString × Integer)) (h : SortedMap_ByteString_Integer.fromData ps = some m) :
    SortedMap_ByteString_Integer.toData m = ps := by
  induction ps generalizing m with
  | nil =>
    simp [SortedMap_ByteString_Integer.fromData] at h
    subst h; rfl
  | cons p t ih =>
    obtain ⟨dk, dv⟩ := p
    simp only [SortedMap_ByteString_Integer.fromData] at h
    cases dk <;> simp [scalusBytes?] at h
    cases dv <;> simp [scalusInteger?] at h
    cases hr : SortedMap_ByteString_Integer.fromData t with
    | none => simp [hr] at h
    | some rest =>
      simp [hr] at h
      subst h
      simp [SortedMap_ByteString_Integer.toData, ih rest hr]

theorem SortedMap_ByteString_SortedMap_ByteString_Integer.fromData_toData
    (m : List (ByteString × List (ByteString × Integer))) :
    SortedMap_ByteString_SortedMap_ByteString_Integer.fromData
      (SortedMap_ByteString_SortedMap_ByteString_Integer.toData m) = some m := by
  induction m with
  | nil => rfl
  | cons p t ih =>
    obtain ⟨k, v⟩ := p
    simp [SortedMap_ByteString_SortedMap_ByteString_Integer.fromData,
      SortedMap_ByteString_SortedMap_ByteString_Integer.toData, scalusBytes?,
      SortedMap_ByteString_Integer.fromData_toData, ih]

theorem SortedMap_ByteString_SortedMap_ByteString_Integer.toData_of_fromData
    (ps : List (Data × Data)) (m : List (ByteString × List (ByteString × Integer)))
    (h : SortedMap_ByteString_SortedMap_ByteString_Integer.fromData ps = some m) :
    SortedMap_ByteString_SortedMap_ByteString_Integer.toData m = ps := by
  induction ps generalizing m with
  | nil =>
    simp [SortedMap_ByteString_SortedMap_ByteString_Integer.fromData] at h
    subst h; rfl
  | cons p t ih =>
    obtain ⟨dk, dv⟩ := p
    simp only [SortedMap_ByteString_SortedMap_ByteString_Integer.fromData] at h
    cases dk <;> simp [scalusBytes?] at h
    cases dv <;> simp at h
    rename_i inner
    cases hi : SortedMap_ByteString_Integer.fromData inner with
    | none => simp [hi] at h
    | some vi =>
      cases hr : SortedMap_ByteString_SortedMap_ByteString_Integer.fromData t with
      | none => simp [hi, hr] at h
      | some rest =>
        simp [hi, hr] at h
        subst h
        simp [SortedMap_ByteString_SortedMap_ByteString_Integer.toData, ih rest hr,
          SortedMap_ByteString_Integer.toData_of_fromData inner vi hi]

def Value.toClab (x : Value) : CardanoLedgerApi.V1.Value.Value :=
  SortedMap_ByteString_SortedMap_ByteString_Integer.toData x.toSortedMap

theorem Value.toData_toClab (x : Value) : IsData.toData x.toClab = x.toData := rfl

theorem Value.fromData_toData (x : Value) : Value.fromData x.toData = some x := by
  cases x
  simp [Value.fromData, Value.toData,
    SortedMap_ByteString_SortedMap_ByteString_Integer.fromData_toData]

theorem Value.eq_of_fromData (c : CardanoLedgerApi.V1.Value.Value) (x : Value)
    (h : Value.fromData (IsData.toData c) = some x) : c = x.toClab := by
  change Value.fromData (Data.Map c) = some x at h
  simp only [Value.fromData] at h
  cases hm : SortedMap_ByteString_SortedMap_ByteString_Integer.fromData c with
  | none => simp [hm] at h
  | some m =>
    simp [hm] at h
    subst h
    exact (SortedMap_ByteString_SortedMap_ByteString_Integer.toData_of_fromData c m hm).symm

/-! ## TxOut -/

def TxOut.toClab (x : TxOut) : CardanoLedgerApi.V2.Tx.TxOut :=
  ⟨x.address.toClab, x.value.toClab, x.datum.toClab, x.referenceScript.toClab⟩

theorem TxOut.toData_toClab (x : TxOut) : IsData.toData x.toClab = x.toData := by
  show Data.Constr 0 [IsData.toData x.address.toClab, IsData.toData x.value.toClab,
    IsData.toData x.datum.toClab, IsData.toData x.referenceScript.toClab] = _
  rw [Address.toData_toClab, Value.toData_toClab, OutputDatum.toData_toClab,
    Option_ByteString.toData_toClab]; rfl

theorem TxOut.fromData_toData (x : TxOut) : TxOut.fromData x.toData = some x := by
  cases x
  simp [TxOut.fromData, TxOut.toData, Address.fromData_toData, Value.fromData_toData,
    OutputDatum.fromData_toData, Option_ByteString.fromData_toData]

theorem TxOut.eq_of_fromData (c : CardanoLedgerApi.V2.Tx.TxOut) (x : TxOut)
    (h : TxOut.fromData (IsData.toData c) = some x) : c = x.toClab := by
  obtain ⟨a, v, d, r⟩ := c
  change TxOut.fromData (Data.Constr 0 [IsData.toData a, IsData.toData v, IsData.toData d,
    IsData.toData r]) = some x at h
  simp only [TxOut.fromData] at h
  cases ha : Address.fromData (IsData.toData a) with
  | none => simp [ha] at h
  | some va =>
  cases hv : Value.fromData (IsData.toData v) with
  | none => simp [ha, hv] at h
  | some vv =>
  cases hd : OutputDatum.fromData (IsData.toData d) with
  | none => simp [ha, hv, hd] at h
  | some vd =>
  cases hr : Option_ByteString.fromData (IsData.toData r) with
  | none => simp [ha, hv, hd, hr] at h
  | some vr =>
    simp [ha, hv, hd, hr] at h
    subst h
    simp [TxOut.toClab, Address.eq_of_fromData a va ha, Value.eq_of_fromData v vv hv,
      OutputDatum.eq_of_fromData d vd hd, Option_ByteString.eq_of_fromData r vr hr]

/-! ## TxInInfo -/

def TxInInfo.toClab (x : TxInInfo) : CardanoLedgerApi.V3.Contexts.TxInInfo :=
  ⟨x.outRef.toClab, x.resolved.toClab⟩

theorem TxInInfo.toData_toClab (x : TxInInfo) : IsData.toData x.toClab = x.toData := by
  show Data.Constr 0 [IsData.toData x.outRef.toClab, IsData.toData x.resolved.toClab] = _
  rw [TxOutRef.toData_toClab, TxOut.toData_toClab]; rfl

theorem TxInInfo.fromData_toData (x : TxInInfo) : TxInInfo.fromData x.toData = some x := by
  cases x
  simp [TxInInfo.fromData, TxInInfo.toData, TxOutRef.fromData_toData, TxOut.fromData_toData]

theorem TxInInfo.eq_of_fromData (c : CardanoLedgerApi.V3.Contexts.TxInInfo) (x : TxInInfo)
    (h : TxInInfo.fromData (IsData.toData c) = some x) : c = x.toClab := by
  obtain ⟨r, o⟩ := c
  change TxInInfo.fromData (Data.Constr 0 [IsData.toData r, IsData.toData o]) = some x at h
  simp only [TxInInfo.fromData] at h
  cases hr : TxOutRef.fromData (IsData.toData r) with
  | none => simp [hr] at h
  | some vr =>
  cases ho : TxOut.fromData (IsData.toData o) with
  | none => simp [hr, ho] at h
  | some vo =>
    simp [hr, ho] at h
    subst h
    simp [TxInInfo.toClab, TxOutRef.eq_of_fromData r vr hr, TxOut.eq_of_fromData o vo ho]

/-! ## The inputs of a transaction -/

theorem inputsToListData (cs : List CardanoLedgerApi.V3.Contexts.TxInInfo) :
    CardanoLedgerApi.V3.Contexts.txInfoInputsToListData cs = cs.map IsData.toData := by
  induction cs with
  | nil => rfl
  | cons c t ih =>
    show IsData.toData c :: CardanoLedgerApi.V3.Contexts.txInfoInputsToListData t = _
    rw [ih]; rfl

/-- The encodings of the inputs' images are Scalus's encodings of the inputs. -/
theorem List_TxInInfo.map_toData_toClab (xs : List TxInInfo) :
    (xs.map TxInInfo.toClab).map IsData.toData = List_TxInInfo.toData xs := by
  induction xs with
  | nil => rfl
  | cons x t ih => simp [List_TxInInfo.toData, TxInInfo.toData_toClab, ← ih]

theorem List_TxInInfo.toData_toClab (xs : List TxInInfo) :
    IsData.toData (xs.map TxInInfo.toClab) = Data.List (List_TxInInfo.toData xs) := by
  show Data.List (CardanoLedgerApi.V3.Contexts.txInfoInputsToListData _) = _
  rw [inputsToListData, List_TxInInfo.map_toData_toClab]

theorem List_TxInInfo.fromData_toData (xs : List TxInInfo) :
    List_TxInInfo.fromData (List_TxInInfo.toData xs) = some xs := by
  induction xs with
  | nil => rfl
  | cons x t ih => simp [List_TxInInfo.fromData, List_TxInInfo.toData, TxInInfo.fromData_toData, ih]

theorem List_TxInInfo.eq_of_fromData (cs : List CardanoLedgerApi.V3.Contexts.TxInInfo)
    (xs : List TxInInfo) (h : List_TxInInfo.fromData (cs.map IsData.toData) = some xs) :
    cs = xs.map TxInInfo.toClab := by
  induction cs generalizing xs with
  | nil =>
    simp [List_TxInInfo.fromData] at h
    subst h; rfl
  | cons c t ih =>
    simp only [List.map_cons, List_TxInInfo.fromData] at h
    cases hc : TxInInfo.fromData (IsData.toData c) with
    | none => simp [hc] at h
    | some v =>
    cases ht : List_TxInInfo.fromData (t.map IsData.toData) with
    | none => simp [hc, ht] at h
    | some vs =>
      simp [hc, ht] at h
      subst h
      simp [TxInInfo.eq_of_fromData c v hc, ih vs ht]

/-! ## The equivalence

Of each type: Scalus reads CardanoLedgerApi's encoding of a value `c` as `x` exactly where `c` is
`x.toClab`, and `x.toClab` is encoded as Scalus encodes `x` (`toData_toClab`). So the values of
CardanoLedgerApi that Scalus can read are the images of Scalus's values, one each, and the two
libraries give each the same `Data`. -/

/-- The equivalence of a type, of its three parts: CardanoLedgerApi's values that Scalus reads are
    images (`eq`), which are encoded as Scalus encodes (`enc`), and Scalus reads its own encodings
    back (`round`). -/
theorem clab_iff_of {C T : Type} [IsData C] {fromData : Data → Option T} {toData : T → Data}
    {toClab : T → C} (eq : ∀ c x, fromData (IsData.toData c) = some x → c = toClab x)
    (enc : ∀ x, IsData.toData (toClab x) = toData x) (round : ∀ x, fromData (toData x) = some x)
    (c : C) (x : T) : fromData (IsData.toData c) = some x ↔ c = toClab x :=
  ⟨eq c x, by rintro rfl; rw [enc, round]⟩

theorem TxId.fromData_clab_iff (c : CardanoLedgerApi.V3.Tx.TxId) (x : TxId) :
    TxId.fromData (IsData.toData c) = some x ↔ c = x.toClab :=
  clab_iff_of TxId.eq_of_fromData TxId.toData_toClab TxId.fromData_toData c x

theorem TxOutRef.fromData_clab_iff (c : CardanoLedgerApi.V3.Tx.TxOutRef) (x : TxOutRef) :
    TxOutRef.fromData (IsData.toData c) = some x ↔ c = x.toClab :=
  clab_iff_of TxOutRef.eq_of_fromData TxOutRef.toData_toClab TxOutRef.fromData_toData c x

theorem PubKeyHash.fromData_clab_iff (c : CardanoLedgerApi.V1.Credential.PubKeyHash) (x : PubKeyHash) :
    PubKeyHash.fromData (IsData.toData c) = some x ↔ c = x.toClab :=
  clab_iff_of PubKeyHash.eq_of_fromData PubKeyHash.toData_toClab PubKeyHash.fromData_toData c x

theorem Credential.fromData_clab_iff (c : CardanoLedgerApi.V1.Credential.Credential) (x : Credential) :
    Credential.fromData (IsData.toData c) = some x ↔ c = x.toClab :=
  clab_iff_of Credential.eq_of_fromData Credential.toData_toClab Credential.fromData_toData c x

theorem StakingCredential.fromData_clab_iff (c : CardanoLedgerApi.V1.Credential.StakingCredential) (x : StakingCredential) :
    StakingCredential.fromData (IsData.toData c) = some x ↔ c = x.toClab :=
  clab_iff_of StakingCredential.eq_of_fromData StakingCredential.toData_toClab StakingCredential.fromData_toData c x

theorem Option_StakingCredential.fromData_clab_iff (c : Option CardanoLedgerApi.V1.Credential.StakingCredential) (x : Option_StakingCredential) :
    Option_StakingCredential.fromData (IsData.toData c) = some x ↔ c = x.toClab :=
  clab_iff_of Option_StakingCredential.eq_of_fromData Option_StakingCredential.toData_toClab Option_StakingCredential.fromData_toData c x

theorem Address.fromData_clab_iff (c : CardanoLedgerApi.V1.Address.Address) (x : Address) :
    Address.fromData (IsData.toData c) = some x ↔ c = x.toClab :=
  clab_iff_of Address.eq_of_fromData Address.toData_toClab Address.fromData_toData c x

theorem Value.fromData_clab_iff (c : CardanoLedgerApi.V1.Value.Value) (x : Value) :
    Value.fromData (IsData.toData c) = some x ↔ c = x.toClab :=
  clab_iff_of Value.eq_of_fromData Value.toData_toClab Value.fromData_toData c x

theorem OutputDatum.fromData_clab_iff (c : CardanoLedgerApi.V2.Tx.OutputDatum) (x : OutputDatum) :
    OutputDatum.fromData (IsData.toData c) = some x ↔ c = x.toClab :=
  clab_iff_of OutputDatum.eq_of_fromData OutputDatum.toData_toClab OutputDatum.fromData_toData c x

theorem Option_ByteString.fromData_clab_iff (c : Option CardanoLedgerApi.V1.Scripts.ScriptHash) (x : Option_ByteString) :
    Option_ByteString.fromData (IsData.toData c) = some x ↔ c = x.toClab :=
  clab_iff_of Option_ByteString.eq_of_fromData Option_ByteString.toData_toClab Option_ByteString.fromData_toData c x

theorem TxOut.fromData_clab_iff (c : CardanoLedgerApi.V2.Tx.TxOut) (x : TxOut) :
    TxOut.fromData (IsData.toData c) = some x ↔ c = x.toClab :=
  clab_iff_of TxOut.eq_of_fromData TxOut.toData_toClab TxOut.fromData_toData c x

theorem TxInInfo.fromData_clab_iff (c : CardanoLedgerApi.V3.Contexts.TxInInfo) (x : TxInInfo) :
    TxInInfo.fromData (IsData.toData c) = some x ↔ c = x.toClab :=
  clab_iff_of TxInInfo.eq_of_fromData TxInInfo.toData_toClab TxInInfo.fromData_toData c x

theorem List_TxInInfo.fromData_clab_iff (cs : List CardanoLedgerApi.V3.Contexts.TxInInfo)
    (xs : List TxInInfo) :
    List_TxInInfo.fromData (cs.map IsData.toData) = some xs ↔ cs = xs.map TxInInfo.toClab := by
  refine ⟨List_TxInInfo.eq_of_fromData cs xs, ?_⟩
  rintro rfl
  rw [List_TxInInfo.map_toData_toClab, List_TxInInfo.fromData_toData]

/-! ## Scalus reads a `Data` only as the value it encodes

Of each type, `T.fromData d = some x ↔ d = x.toData`: Scalus's decoders read exact shapes. So a
`Data` Scalus reads as `x` is `x.toData`, which is CardanoLedgerApi's encoding of `x.toClab`
(`toData_toClab`), with no premise of the ledger's. -/

@[simp] theorem scalusBytes?_eq_some {d : Data} {b : ByteString} :
    scalusBytes? d = some b ↔ d = Data.B b := by
  cases d <;> simp [scalusBytes?, eq_comm]

@[simp] theorem scalusInteger?_eq_some {d : Data} {i : Integer} :
    scalusInteger? d = some i ↔ d = Data.I i := by
  cases d <;> simp [scalusInteger?, eq_comm]

/-- `T.fromData d = some x → d = x.toData`, of the decoder `T.fromData`: its cases are split, and
    in each that decodes, a field's decoding is its encoding by the field's `fromData_eq_some`. -/
macro "canonical " decoder:ident : tactic => `(tactic| (
  intro h; unfold $decoder:ident at h; repeat' split at h
  all_goals (first | (simp only [Option.some.injEq] at h; subst h; simp_all; try rfl) | simp_all)))

@[simp] theorem TxId.fromData_eq_some {d : Data} {x : TxId} :
    TxId.fromData d = some x ↔ d = x.toData :=
  ⟨by canonical TxId.fromData, by rintro rfl; exact TxId.fromData_toData x⟩

@[simp] theorem TxOutRef.fromData_eq_some {d : Data} {x : TxOutRef} :
    TxOutRef.fromData d = some x ↔ d = x.toData :=
  ⟨by canonical TxOutRef.fromData, by rintro rfl; exact TxOutRef.fromData_toData x⟩

@[simp] theorem PubKeyHash.fromData_eq_some {d : Data} {x : PubKeyHash} :
    PubKeyHash.fromData d = some x ↔ d = x.toData :=
  ⟨by canonical PubKeyHash.fromData, by rintro rfl; exact PubKeyHash.fromData_toData x⟩

@[simp] theorem Credential.fromData_eq_some {d : Data} {x : Credential} :
    Credential.fromData d = some x ↔ d = x.toData :=
  ⟨by canonical Credential.fromData, by rintro rfl; exact Credential.fromData_toData x⟩

@[simp] theorem StakingCredential.fromData_eq_some {d : Data} {x : StakingCredential} :
    StakingCredential.fromData d = some x ↔ d = x.toData :=
  ⟨by canonical StakingCredential.fromData, by rintro rfl; exact StakingCredential.fromData_toData x⟩

@[simp] theorem Option_StakingCredential.fromData_eq_some {d : Data} {x : Option_StakingCredential} :
    Option_StakingCredential.fromData d = some x ↔ d = x.toData :=
  ⟨by canonical Option_StakingCredential.fromData,
    by rintro rfl; exact Option_StakingCredential.fromData_toData x⟩

@[simp] theorem Address.fromData_eq_some {d : Data} {x : Address} :
    Address.fromData d = some x ↔ d = x.toData :=
  ⟨by canonical Address.fromData, by rintro rfl; exact Address.fromData_toData x⟩

@[simp] theorem SortedMap_ByteString_Integer.fromData_eq_some {ps : List (Data × Data)}
    {m : List (ByteString × Integer)} :
    SortedMap_ByteString_Integer.fromData ps = some m ↔ ps = SortedMap_ByteString_Integer.toData m :=
  ⟨fun h => (SortedMap_ByteString_Integer.toData_of_fromData ps m h).symm,
    by rintro rfl; exact SortedMap_ByteString_Integer.fromData_toData m⟩

@[simp] theorem SortedMap_ByteString_SortedMap_ByteString_Integer.fromData_eq_some
    {ps : List (Data × Data)} {m : List (ByteString × List (ByteString × Integer))} :
    SortedMap_ByteString_SortedMap_ByteString_Integer.fromData ps = some m ↔
      ps = SortedMap_ByteString_SortedMap_ByteString_Integer.toData m :=
  ⟨fun h => (SortedMap_ByteString_SortedMap_ByteString_Integer.toData_of_fromData ps m h).symm,
    by rintro rfl; exact SortedMap_ByteString_SortedMap_ByteString_Integer.fromData_toData m⟩

@[simp] theorem Value.fromData_eq_some {d : Data} {x : Value} :
    Value.fromData d = some x ↔ d = x.toData := by
  refine ⟨fun h => ?_, by rintro rfl; exact Value.fromData_toData x⟩
  cases d with
  | Map ps =>
    simp only [Value.fromData] at h
    cases hm : SortedMap_ByteString_SortedMap_ByteString_Integer.fromData ps with
    | none => simp [hm] at h
    | some m =>
      simp only [hm, Option.some.injEq] at h
      subst h
      rw [← SortedMap_ByteString_SortedMap_ByteString_Integer.toData_of_fromData ps m hm]; rfl
  | _ => simp [Value.fromData] at h

@[simp] theorem OutputDatum.fromData_eq_some {d : Data} {x : OutputDatum} :
    OutputDatum.fromData d = some x ↔ d = x.toData :=
  ⟨by canonical OutputDatum.fromData, by rintro rfl; exact OutputDatum.fromData_toData x⟩

@[simp] theorem Option_ByteString.fromData_eq_some {d : Data} {x : Option_ByteString} :
    Option_ByteString.fromData d = some x ↔ d = x.toData :=
  ⟨by canonical Option_ByteString.fromData, by rintro rfl; exact Option_ByteString.fromData_toData x⟩

@[simp] theorem TxOut.fromData_eq_some {d : Data} {x : TxOut} :
    TxOut.fromData d = some x ↔ d = x.toData :=
  ⟨by canonical TxOut.fromData, by rintro rfl; exact TxOut.fromData_toData x⟩

@[simp] theorem TxInInfo.fromData_eq_some {d : Data} {x : TxInInfo} :
    TxInInfo.fromData d = some x ↔ d = x.toData :=
  ⟨by canonical TxInInfo.fromData, by rintro rfl; exact TxInInfo.fromData_toData x⟩

@[simp] theorem List_TxInInfo.fromData_eq_some {ds : List Data} {xs : List TxInInfo} :
    List_TxInInfo.fromData ds = some xs ↔ ds = List_TxInInfo.toData xs := by
  refine ⟨fun h => ?_, by rintro rfl; exact List_TxInInfo.fromData_toData xs⟩
  induction ds generalizing xs with
  | nil => simp [List_TxInInfo.fromData] at h; subst h; rfl
  | cons d t ih =>
    unfold List_TxInInfo.fromData at h; repeat' split at h
    all_goals
      first
      | (simp only [Option.some.injEq] at h; subst h; simp_all [List_TxInInfo.toData])
      | simp_all

end ScalusProofs.Generated.Types
