module

public import AppFrame.Repository.Patchable.Contract

public import Lean.Data.Json
public import AppFrame.Sql
public import AppFrame.Repository.Present
public import AppFrame.Repository.Plan
public import AppFrame.Schema.Core
public import AppFrame.Validation.Core

namespace AppFrame.Repository.Patchable

open AppFrame.Sql (Backend ColumnStorage DefaultResolver DefaultSpec PlanError SqlRow SqlValue TableSchema emptyDefaultResolver)
open AppFrame.Repository (Statement WritePlan)

/-- Typeclass associating a `DbTable` model `M` on backend `b` with its generated `Patch` contract,
its `Patchable.Key b M` (`M.PK`) and `Patchable.Result b M` (`M.PKV` for versioned models,
`M.PK` for unversioned models), JSON/Schema/Validation instances, and SQL encoding/decoding. -/
public class Patchable (b : Backend) (M : Type) where
  entityName : String
  table : TableSchema
  defaultResolver : DefaultResolver := emptyDefaultResolver
  pkColumns : List (String × Except String ColumnStorage)
  writeGuardColumns : List (String × Except String ColumnStorage)
  versionColumn : Option String
  patchColumns : List PatchColumnSpec
  Patch : Type
  Key : Type
  Result : Type
  patchFromJson : Lean.FromJson Patch
  patchToJson : Lean.ToJson Patch
  patchValidatable : AppFrame.Validation.Validatable Patch
  patchSchema : AppFrame.Schema.Schema Patch
  keyToJson : Lean.ToJson Key
  keyFromJson : Lean.FromJson Key
  keySchema : AppFrame.Schema.Schema Key
  keyBeq : BEq Key
  keyToString : Key → String
  resultToJson : Lean.ToJson Result
  resultFromJson : Lean.FromJson Result
  resultSchema : AppFrame.Schema.Schema Result
  resultBeq : BEq Result
  extractKey : Patch → Key
  extractKeyFromResult : Result → Key
  extractKeyFromRow : M → Option Key
  extractWriteGuardJson? : Patch → String → Option Lean.Json
  encodePk : Patch → Except String (Array SqlValue)
  encodeWriteGuards : Patch → Except String (Array (Option SqlValue))
  encodeVersion? : Patch → Except String (Option SqlValue)
  encodePatchCells : Patch → Except String (Array (Option SqlValue))
  decodeResult : SqlRow → Except String Result
  decodeRow : SqlRow → Except String M

public instance {b : Backend} {M : Type} [Patchable b M] : Lean.FromJson (Patchable.Patch b M) :=
  Patchable.patchFromJson

public instance {b : Backend} {M : Type} [Patchable b M] : Lean.ToJson (Patchable.Patch b M) :=
  Patchable.patchToJson

public instance {b : Backend} {M : Type} [Patchable b M] : AppFrame.Validation.Validatable (Patchable.Patch b M) :=
  Patchable.patchValidatable

public instance {b : Backend} {M : Type} [Patchable b M] : AppFrame.Schema.Schema (Patchable.Patch b M) :=
  Patchable.patchSchema

public instance {b : Backend} {M : Type} [Patchable b M] : Lean.ToJson (Patchable.Key b M) :=
  Patchable.keyToJson

public instance {b : Backend} {M : Type} [Patchable b M] : Lean.FromJson (Patchable.Key b M) :=
  Patchable.keyFromJson

public instance {b : Backend} {M : Type} [Patchable b M] : AppFrame.Schema.Schema (Patchable.Key b M) :=
  Patchable.keySchema

public instance {b : Backend} {M : Type} [Patchable b M] : BEq (Patchable.Key b M) :=
  Patchable.keyBeq

public instance {b : Backend} {M : Type} [Patchable b M] : Lean.ToJson (Patchable.Result b M) :=
  Patchable.resultToJson

public instance {b : Backend} {M : Type} [Patchable b M] : Lean.FromJson (Patchable.Result b M) :=
  Patchable.resultFromJson

public instance {b : Backend} {M : Type} [Patchable b M] : AppFrame.Schema.Schema (Patchable.Result b M) :=
  Patchable.resultSchema

public instance {b : Backend} {M : Type} [Patchable b M] : BEq (Patchable.Result b M) :=
  Patchable.resultBeq

/-- Validate batch preconditions (non-empty, `maxBatchSize`, no duplicate keys, no empty patches). -/
public def checkBatchPreconditions {b : Backend} {M : Type} [Patchable b M]
    (patches : Array (Patchable.Patch b M)) (limits : PatchLimits := {}) :
    Except PatchError Unit := do
  if patches.isEmpty then
    throw .emptyBatch
  if patches.size > limits.maxBatchSize then
    throw (.batchTooLarge patches.size limits.maxBatchSize)
  let mut seen : Array (Patchable.Key b M) := #[]
  for patch in patches do
    let k := Patchable.extractKey (b := b) (M := M) patch
    if seen.contains k then
      throw (.duplicateKey (Patchable.keyToString (b := b) (M := M) k))
    seen := seen.push k
    let cells ← (Patchable.encodePatchCells (b := b) (M := M) patch).mapError PatchError.sqlError
    if !cells.any Option.isSome then
      throw (.emptyPatch (Patchable.keyToString (b := b) (M := M) k))

/-- Schema for a nullable patch column (`Present (Option T)` / `Present DeletedAt`):
renders as `nullable(inner)` inside an optional object field (`isOpt := true`), so Zod emits
`z.exactOptional(<inner>.nullable())` — omission means unchanged and `null` clears to SQL `NULL`. -/
public def nullablePatchSchema {α : Type} [AppFrame.Schema.Schema α] :
    AppFrame.Schema.SchemaExpr :=
  match AppFrame.Schema.Schema.schema α with
  | .exactOptional inner | .optional inner | .nullable inner => .nullable inner
  | other => .nullable other

/-- Decode a required non-nullable field from JSON:
omitted or explicit `null` is rejected. -/
public def decodeRequiredField {α : Type} [Lean.FromJson α]
    (j : Lean.Json) (key : String) : Except String α :=
  match j.getObjVal? key with
  | .error _ => .error s!"missing required field '{key}'"
  | .ok .null => .error s!"field '{key}' must not be null"
  | .ok v => Lean.fromJson? v

/-- Decode an optional nullable field from JSON:
omitted or explicit `null` returns `defaultVal`. -/
public def decodeNullableOptField {α : Type} [Lean.FromJson α]
    (j : Lean.Json) (key : String) (defaultVal : α) : Except String α :=
  match j.getObjVal? key with
  | .error _ | .ok .null => .ok defaultVal
  | .ok v => Lean.fromJson? v

end AppFrame.Repository.Patchable
