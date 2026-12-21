module

public import AppFrame.Repository.Mergeable.Contract

public import Lean.Data.Json
public import AppFrame.Sql
public import AppFrame.Repository.Present
public import AppFrame.Repository.Plan
public import AppFrame.Schema.Core
public import AppFrame.Validation.Core

namespace AppFrame.Repository.Mergeable

open AppFrame.Sql (Backend ColumnStorage DefaultResolver DefaultSpec PlanError SqlRow SqlValue TableSchema emptyDefaultResolver)
open AppFrame.Repository (Statement WritePlan)

/-- Typeclass associating a `DbTable` model `M` on backend `b` with its generated `Merge` contract,
its `Mergeable.Key b M` (`M.PK`) and `Mergeable.Result b M` (`M.PKV` for versioned models,
`M.PK` for unversioned models), JSON/Schema/Validation instances, and SQL encoding/decoding. -/
public class Mergeable (b : Backend) (M : Type) where
  entityName : String
  table : TableSchema
  defaultResolver : DefaultResolver := emptyDefaultResolver
  pkColumns : List (String × Except String ColumnStorage)
  separateWriteGuardColumns : List (String × Except String ColumnStorage)
  versionColumn : Option String
  mergeColumns : List MergeColumnSpec
  Merge : Type
  Key : Type
  Result : Type
  mergeFromJson : Lean.FromJson Merge
  mergeToJson : Lean.ToJson Merge
  mergeValidatable : AppFrame.Validation.Validatable Merge
  mergeSchema : AppFrame.Schema.Schema Merge
  keyToJson : Lean.ToJson Key
  keyFromJson : Lean.FromJson Key
  keySchema : AppFrame.Schema.Schema Key
  keyBeq : BEq Key
  keyToString : Key → String
  resultToJson : Lean.ToJson Result
  resultFromJson : Lean.FromJson Result
  resultSchema : AppFrame.Schema.Schema Result
  resultBeq : BEq Result
  toMerge : M → Merge
  extractKey : Merge → Key
  extractKeyFromResult : Result → Key
  extractKeyFromRow : M → Option Key
  extractWriteGuardJson? : Merge → String → Option Lean.Json
  encodePk : Merge → Except String (Array SqlValue)
  encodeSeparateWriteGuards : Merge → Except String (Array SqlValue)
  encodeVersion? : Merge → Except String (Option SqlValue)
  encodeMergeCells : Merge → Except String (Array (Option SqlValue))
  decodeResult : SqlRow → Except String Result
  decodeRow : SqlRow → Except String M

public instance {b : Backend} {M : Type} [Mergeable b M] : Lean.FromJson (Mergeable.Merge b M) :=
  Mergeable.mergeFromJson

public instance {b : Backend} {M : Type} [Mergeable b M] : Lean.ToJson (Mergeable.Merge b M) :=
  Mergeable.mergeToJson

public instance {b : Backend} {M : Type} [Mergeable b M] : AppFrame.Validation.Validatable (Mergeable.Merge b M) :=
  Mergeable.mergeValidatable

public instance {b : Backend} {M : Type} [Mergeable b M] : AppFrame.Schema.Schema (Mergeable.Merge b M) :=
  Mergeable.mergeSchema

public instance {b : Backend} {M : Type} [Mergeable b M] : Lean.ToJson (Mergeable.Key b M) :=
  Mergeable.keyToJson

public instance {b : Backend} {M : Type} [Mergeable b M] : Lean.FromJson (Mergeable.Key b M) :=
  Mergeable.keyFromJson

public instance {b : Backend} {M : Type} [Mergeable b M] : AppFrame.Schema.Schema (Mergeable.Key b M) :=
  Mergeable.keySchema

public instance {b : Backend} {M : Type} [Mergeable b M] : BEq (Mergeable.Key b M) :=
  Mergeable.keyBeq

public instance {b : Backend} {M : Type} [Mergeable b M] : Lean.ToJson (Mergeable.Result b M) :=
  Mergeable.resultToJson

public instance {b : Backend} {M : Type} [Mergeable b M] : Lean.FromJson (Mergeable.Result b M) :=
  Mergeable.resultFromJson

public instance {b : Backend} {M : Type} [Mergeable b M] : AppFrame.Schema.Schema (Mergeable.Result b M) :=
  Mergeable.resultSchema

public instance {b : Backend} {M : Type} [Mergeable b M] : BEq (Mergeable.Result b M) :=
  Mergeable.resultBeq

public instance (priority := low) {b : Backend} {M : Type} [Mergeable b M] : Coe M (Mergeable.Merge b M) where
  coe := Mergeable.toMerge

/-- Validate batch preconditions (non-empty, `maxBatchSize`, and no duplicate keys in the request). -/
public def checkBatchPreconditions {b : Backend} {M : Type} [Mergeable b M]
    (merges : Array (Mergeable.Merge b M)) (limits : MergeLimits := {}) :
    Except MergeError Unit := do
  if merges.isEmpty then
    throw .emptyBatch
  if merges.size > limits.maxBatchSize then
    throw (.batchTooLarge merges.size limits.maxBatchSize)
  let mut seen : Array (Mergeable.Key b M) := #[]
  for item in merges do
    let k := Mergeable.extractKey (b := b) (M := M) item
    if seen.contains k then
      throw (.duplicateKey (Mergeable.keyToString (b := b) (M := M) k))
    seen := seen.push k

/-- Schema for a merge column that accepts `null` (nullable columns, defaulted columns, and
optional `version`): unwraps a top-level `.exactOptional` / `.optional` / `.nullable` wrapper
before adding `.nullable`. -/
public def nullableMergeSchema {α : Type} [AppFrame.Schema.Schema α] :
    AppFrame.Schema.SchemaExpr :=
  match AppFrame.Schema.Schema.schema α with
  | .exactOptional inner | .optional inner | .nullable inner => .nullable inner
  | other => .nullable other

/-- Decode a nullable optional field (`Option T`, `DeletedAt`, or `Option Version`) from JSON:
omitted or `null` yields `defaultVal`; any other value decodes via `FromJson`. -/
public def decodeNullableOptField {α : Type} [Lean.FromJson α]
    (j : Lean.Json) (key : String) (defaultVal : α) : Except String α :=
  match j.getObjVal? key with
  | .error _ => .ok defaultVal
  | .ok .null => .ok defaultVal
  | .ok v => Lean.fromJson? v

/-- Decode a non-nullable field with a Lean default from JSON:
omitted yields `defaultVal`; explicit `null` is rejected. -/
public def decodeDefaultedField {α : Type} [Lean.FromJson α]
    (j : Lean.Json) (key : String) (defaultVal : α) : Except String α :=
  match j.getObjVal? key with
  | .error _ => .ok defaultVal
  | .ok .null => .error s!"field '{key}' must not be null"
  | .ok v => Lean.fromJson? v

/-- Decode a required non-nullable field from JSON:
omitted or explicit `null` is rejected. -/
public def decodeRequiredField {α : Type} [Lean.FromJson α]
    (j : Lean.Json) (key : String) : Except String α :=
  match j.getObjVal? key with
  | .error _ => .error s!"missing required field '{key}'"
  | .ok .null => .error s!"field '{key}' must not be null"
  | .ok v => Lean.fromJson? v

end AppFrame.Repository.Mergeable
