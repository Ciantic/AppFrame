module

public import AppFrame.Repository.Patchable.Contract

public import Lean.Data.Json
public import AppFrame.Sql
public import AppFrame.Repository.Present
public import AppFrame.Repository.Plan
public import AppFrame.Schema.Core
public import AppFrame.Validation.Core

namespace AppFrame.Repository.Patchable

open AppFrame.Sql (DefaultResolver DefaultSpec PlanError SqlRow SqlTypeKind SqlValue TableSchema emptyDefaultResolver)
open AppFrame.Repository (Statement WritePlan)

/-- Typeclass associating a `DbTable` model `M` with its generated `Patch` contract,
its `Patchable.Key M` (`M.PK`) and `Patchable.Result M` (`M.PKV` for versioned models,
`M.PK` for unversioned models), JSON/Schema/Validation instances, and SQL encoding/decoding. -/
public class Patchable (M : Type) where
  entityName : String
  table : TableSchema
  defaultResolver : DefaultResolver := emptyDefaultResolver
  pkColumns : List (String × SqlTypeKind)
  writeGuardColumns : List (String × SqlTypeKind)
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
  encodePk : Patch → Array SqlValue
  encodeWriteGuards : Patch → Array (Option SqlValue)
  encodeVersion? : Patch → Option SqlValue
  encodePatchCells : Patch → Array (Option SqlValue)
  decodeResult : SqlRow → Except String Result
  decodeRow : SqlRow → Except String M

public instance {M : Type} [Patchable M] : Lean.FromJson (Patchable.Patch M) :=
  Patchable.patchFromJson

public instance {M : Type} [Patchable M] : Lean.ToJson (Patchable.Patch M) :=
  Patchable.patchToJson

public instance {M : Type} [Patchable M] : AppFrame.Validation.Validatable (Patchable.Patch M) :=
  Patchable.patchValidatable

public instance {M : Type} [Patchable M] : AppFrame.Schema.Schema (Patchable.Patch M) :=
  Patchable.patchSchema

public instance {M : Type} [Patchable M] : Lean.ToJson (Patchable.Key M) :=
  Patchable.keyToJson

public instance {M : Type} [Patchable M] : Lean.FromJson (Patchable.Key M) :=
  Patchable.keyFromJson

public instance {M : Type} [Patchable M] : AppFrame.Schema.Schema (Patchable.Key M) :=
  Patchable.keySchema

public instance {M : Type} [Patchable M] : BEq (Patchable.Key M) :=
  Patchable.keyBeq

public instance {M : Type} [Patchable M] : Lean.ToJson (Patchable.Result M) :=
  Patchable.resultToJson

public instance {M : Type} [Patchable M] : Lean.FromJson (Patchable.Result M) :=
  Patchable.resultFromJson

public instance {M : Type} [Patchable M] : AppFrame.Schema.Schema (Patchable.Result M) :=
  Patchable.resultSchema

public instance {M : Type} [Patchable M] : BEq (Patchable.Result M) :=
  Patchable.resultBeq

/-- Validate batch preconditions (non-empty, `maxBatchSize`, no duplicate keys, no empty patches). -/
public def checkBatchPreconditions {M : Type} [Patchable M]
    (patches : Array (Patchable.Patch M)) (limits : PatchLimits := {}) :
    Except PatchError Unit := do
  if patches.isEmpty then
    throw .emptyBatch
  if patches.size > limits.maxBatchSize then
    throw (.batchTooLarge patches.size limits.maxBatchSize)
  let mut seen : Array (Patchable.Key M) := #[]
  for patch in patches do
    let k := Patchable.extractKey (M := M) patch
    if seen.contains k then
      throw (.duplicateKey (Patchable.keyToString (M := M) k))
    seen := seen.push k
    let cells := Patchable.encodePatchCells (M := M) patch
    if !cells.any Option.isSome then
      throw (.emptyPatch (Patchable.keyToString (M := M) k))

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
