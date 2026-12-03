# List-encoded case classes

Plutus V4 encodes many ledger records as a Data `List` instead of a `Constr`. Scalus encodes every
record as `Constr`, both in the lowering and in the derived `ToData`/`FromData`. This note describes
the encoding and what Scalus needs to support it. The V4 script context, and so guard scripts
([03-guard-scripts.md](03-guard-scripts.md)), depend on it.

Baseline: plutus `86ff345133` (2026-10-14), `plutus-ledger-api` 1.71.0.0.

## The encoding

A record with fields `f1 … fn` is normally encoded as `Constr 0 [toData f1, …, toData fn]`. Its
list-encoded form drops the tag:

```
Constr 0 [toData f1, …, toData fn]   -- normal record
List     [toData f1, …, toData fn]   -- list-encoded record
```

- Only the outer wrapper changes. Each field keeps the encoding of its own type, recursively: a
  list-encoded field is a `List`, a sum type or `Maybe` is still a `Constr`, an integer is still `I`.
- Only single-constructor types can use it, because without a tag nothing tells constructors apart.
- Field order is declaration order, so it is part of the wire format.

Example: a V4 `TxInInfo` whose output has a key-hash address, no stake account, no datum and no
reference script.

```
List [                                   -- TxInInfo        (list-encoded)
  List [B #txid, I 0],                   --   TxOutRef      (list-encoded)
  List [                                 --   TxOut         (list-encoded)
    List [Constr 0 [B #pkh],             --     Address     (list-encoded): PubKeyCredential
          Constr 1 []],                  --                 stake AccountId = Nothing
    Map [(B "", Map [(B "", I 2000000)])],  --  Value
    Constr 0 [],                         --     NoOutputDatum
    Constr 1 []                          --     reference script = Nothing
  ]
]
```

Plutus declares it in two ways:

- `makeIsDataAsList` (`PlutusTx/IsData/TH.hs`) and `makeIsDataSchemaAsList`
  (`PlutusTx/Blueprint/TH.hs`) derive it for a type.
  `mkListCreateExpr` conses `toBuiltinData` of each field onto `mkNilData` and wraps the list with
  `mkList`. The `Constr` form builds the same list and wraps it with `mkConstr`.
- `ListEncoded`, a newtype wrapper (`PlutusLedgerApi/V4/Internal.hs`), reuses a type that is already
  encoded as `Constr 0 fs`: `toBuiltinData` keeps only `List fs`, and `fromBuiltinData` rebuilds
  `Constr 0 fs` before decoding. V4 uses it to re-encode V3 types, for example
  `newtype TxOutRef = TxOutRefValue V3.TxOutRef deriving … via ListEncoded V3.TxOutRef`.

The list form is smaller, because there is no CBOR tag 121, and it is cheaper to take apart with
plain builtins: `unListData` replaces `unConstrData` followed by `sndPair`.

## Builtin-level facts

- A `Data.List` of `Data.Constr` is valid in every Plutus version. V3 `txInfoInputs` is already a
  `List` of `Constr` records.
- A builtin `list(t)` holds builtin-typed constants only. There is no list of SOP (`constr`)
  values; Scalus rejects `SumBuiltinList(UplcConstr)` (`compiler/UplcRepresentation.scala`).
- List encoding adds no restriction here. The field list of a `Constr` record is also a builtin
  `list(data)`, because `mkConstr :: integer -> list(data) -> data`. A field held as SOP must be
  converted to `Data` before going into either list, and the lowering already does this for
  `Constr` records.
- A nested builtin list such as `list(list(data))` is a valid type: the conformance test
  `builtin/semantics/listOfList` evaluates a `(con (list (list integer)) …)` constant. The
  lowering does not need one: a nested record stays one `data` element and is opened only when the
  code reads it.

## Which V4 types use it

| Mechanism | Types |
|---|---|
| `makeIsDataSchemaAsList` | `ScriptContext`, `TxInfo`, `TxInInfo`, `TxOut`, `Address`, `POSIXTimeRange`, `TopTxInfo`, `TopTxInfoSimplified` |
| `ListEncoded` | `TxOutRef`, `GovernanceActionId`, `ProtocolVersion`, `Constitution`, `Committee`, `ProposalProcedure`, `Rational`, `AssetClass` |
| still `Constr` | sum types: `ScriptInfo`, `ScriptPurpose`, `TxCert`, `GovernanceAction`, `AccountBalanceInterval`, `Credential`, `OutputDatum`, `Maybe`, … |
| newtype, encoded as the wrapped type | `AccountId` (a `Credential`), `AccountBalanceIntervals` (a `Map`) |

`Constitution` has a single field, so its list form is a one-element list:
`List [Constr 0 [B #hash]]` or `List [Constr 1 []]`.

## Scalus today

- **In-UPLC representation.** `ProductCaseEmitter.defaultRepresentation` is `ProdDataList`: a
  builtin `list(data)` of the fields.
- **Data representation.** `ProductCaseEmitter.defaultDataRepresentation` and
  `defaultTypeVarReperesentation` are `ProdDataConstr`. Every record is a `Constr` when it is held
  as `Data`, passed through a type variable, or stored in a `List`, `Map` or `Option`.
- **`PackedDataList` already exists** (`LoweredValueRepresentation.scala`, a `list(data)` packed
  into `Data` with `listData`). `ProductCaseEmitter` converts between it and `ProdDataList` with
  `listData` / `unListData`, and `ProdDataListOps` covers it for field access and matching.
- **`@UplcRepr` is the existing type-level hook** (`compiler/annotations.scala`). The plugin stores
  it under `"uplcRepr"` in `AnnotationsDecl.data` of the SIR declaration, and
  `SirTypeUplcGenerator` maps the name to an emitter. `AssocMap` and `SortedMap` use
  `@UplcRepr(UplcRepresentation.PackedDataMap)`, a type-level Data representation.
- **Derivation dispatches on the same annotation.** `ToData.derived`, `FromData.derived` and
  `PlutusDataSchema.derived` read it with `UplcReprMacroUtils.getUplcRepr`, and stop with
  `@UplcRepr(...) is not supported by ToData.derived` for a value they do not know.
  `UplcConstr` keeps the `Constr` Data encoding.

So the work is mostly selecting `PackedDataList` as the Data representation of a marked type, and
teaching the three derivations the list form.

## Design

### Marker

Two options:

**A. A new `UplcRepresentation` case**, for example `ProductCaseDataList`, mapped in
`SirTypeUplcGenerator` to a `ProductCaseEmitter` variant whose Data representation is
`PackedDataList`. It reuses the annotation, the plugin path and the derivation dispatch as they are.

**B. A separate annotation**, for example `@DataEncoding(DataEncoding.List)`, independent of
`@UplcRepr`.

`@UplcRepr` mixes two things today: the in-UPLC representation, which is an optimisation choice,
and in some cases (`PackedDataMap`) the Data encoding, which is a wire-format fact. List encoding is
a wire-format fact fixed by the Plutus ledger API. With option A, a V4 record could not also be
`@UplcRepr(UplcConstr)`, because one annotation would have to say both.

Recommendation: B for the user-facing surface. Implement it first for the default product
generator only, and reject at compile time a type that combines it with another `@UplcRepr`, until
that combination is implemented. The plugin needs a small change to store the new key, for example
`"dataEncoding" -> "List"`.

Compile-time checks:

- Reject the marker on an enum, a sealed trait, or a case class that is a constructor of a sum
  type. The sum's `Constr` tag is what identifies such a case.
- Allow it on a case class with no fields. Its list form is `List []`, as in Plutus.

### Lowering

- For a marked type, `defaultDataRepresentation` and `defaultTypeVarReperesentation` return
  `PackedDataList` instead of `ProdDataConstr`. The second one matters as much as the first: it is
  the form an element has inside `List[TxInInfo]`, `Option[TopTxInfo]` or a `Map` value.
- `defaultRepresentation` stays `ProdDataList`. Conversion between the two is `listData` /
  `unListData`, which `ProductCaseEmitter` already emits.
- Field access, construction and matching go through `ProdDataListOps`, which already covers
  `PackedDataList`.
- Audit the places that assume "a product held as `Data` is a `Constr`". Search for
  `ProdDataConstr` outside `ProductCaseEmitter`, including the lifting of compile-time constants
  to `Data`, upcasts in `SumDispatch`, and `DataConstrEmitter`.

### Derivation

- `ToData.derived`: for a marked type, `Data.List(fields.map(toData))`.
- `FromData.derived`: accept only `Data.List` with exactly as many elements as fields, and fail
  with a clear error otherwise.
- `PlutusDataSchema.derived`: a `list` schema with one `items` entry per field, the CIP-57 tuple
  form that Plutus's `SchemaListTuple` produces. `PlutusDataSchema` already has
  `items: Option[List[PlutusDataSchema]]`.
- `ListEncoded` has no direct Scala counterpart: Scalus can mark the V4 case class itself. If a V4
  type must share fields with its V3 version, declare a separate case class; don't wrap the V3 one.

### Scope

Nothing here is V4-specific. `Data.List` exists since Plutus V1, so a user can mark their own
records at any Plutus version, for example to make datums smaller.

## Tests

- Golden Data values for every V4 type in the table, from plutus
  `plutus-ledger-api/test/Spec/V4/Encoding.hs` and
  `plutus-tx-plugin/test-ledger-api/Spec/V4/Encoding.hs`.
- `ToData` / `FromData` round trips, including wrong arity and a `Constr` given where a `List` is
  expected.
- On-chain field access, construction and matching for a marked type, for V3 and V4 targets:
  - a marked type nested in a marked type;
  - a marked type in `List`, `Option`, `Map` and a type variable;
  - equality between two values of a marked type.
- `PlutusDataSchema` output for a marked type.
- A budget comparison between the `Constr` and list forms of the same record.
