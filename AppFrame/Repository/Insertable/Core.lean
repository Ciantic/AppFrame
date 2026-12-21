module

public import AppFrame.Repository.Insertable.Contract

public import Lean.Data.Json
public import AppFrame.Sql
public import AppFrame.Repository.Present
public import AppFrame.Repository.Plan
public import AppFrame.Schema.Core
public import AppFrame.Validation.Core

namespace AppFrame.Repository.Insertable

open AppFrame.Sql (Backend DefaultResolver DefaultSpec PlanError SqlRow SqlValue TableSchema emptyDefaultResolver)
open AppFrame.Repository (Statement WritePlan)

/-- Typeclass associating a `DbTable` model `M` on backend `b` with its generated `Insert` contract,
its `Insertable.Key M` (the `M.PK` structure derived by `deriving DbKeys`), JSON/Schema/Validation
instances, and SQL row encoding/decoding. -/
public class Insertable (b : Backend) (M : Type) where
  entityName : String
  table : TableSchema
  defaultResolver : DefaultResolver := emptyDefaultResolver
  insertColumns : List InsertColumnSpec
  Insert : Type
  Key : Type
  insertFromJson : Lean.FromJson Insert
  insertToJson : Lean.ToJson Insert
  insertValidatable : AppFrame.Validation.Validatable Insert
  insertSchema : AppFrame.Schema.Schema Insert
  keyToJson : Lean.ToJson Key
  keyFromJson : Lean.FromJson Key
  keySchema : AppFrame.Schema.Schema Key
  keyBeq : BEq Key
  keyToString : Key → String
  toInsert : M → Insert
  extractKey? : Insert → Option Key
  extractWriteGuardJson? : Insert → String → Option Lean.Json
  encodeRow : Insert → Except String (Array (Option SqlValue))
  decodeKey : SqlRow → Except String Key
  decodeRow : SqlRow → Except String M

public instance {b : Backend} {M : Type} [Insertable b M] : Lean.FromJson (Insertable.Insert b M) :=
  Insertable.insertFromJson

public instance {b : Backend} {M : Type} [Insertable b M] : Lean.ToJson (Insertable.Insert b M) :=
  Insertable.insertToJson

public instance {b : Backend} {M : Type} [Insertable b M] : AppFrame.Validation.Validatable (Insertable.Insert b M) :=
  Insertable.insertValidatable

public instance {b : Backend} {M : Type} [Insertable b M] : AppFrame.Schema.Schema (Insertable.Insert b M) :=
  Insertable.insertSchema

public instance {b : Backend} {M : Type} [Insertable b M] : Lean.ToJson (Insertable.Key b M) :=
  Insertable.keyToJson

public instance {b : Backend} {M : Type} [Insertable b M] : Lean.FromJson (Insertable.Key b M) :=
  Insertable.keyFromJson

public instance {b : Backend} {M : Type} [Insertable b M] : AppFrame.Schema.Schema (Insertable.Key b M) :=
  Insertable.keySchema

public instance {b : Backend} {M : Type} [Insertable b M] : BEq (Insertable.Key b M) :=
  Insertable.keyBeq

public instance (priority := low) {b : Backend} {M : Type} [Insertable b M] : Coe M (Insertable.Insert b M) where
  coe := Insertable.toInsert

/-- Validate batch preconditions (non-empty, `maxBatchSize`, and no duplicate supplied keys). -/
public def checkBatchPreconditions {b : Backend} {M : Type} [Insertable b M]
    (rows : Array (Insertable.Insert b M)) (limits : InsertLimits := {}) :
    Except InsertError Unit := do
  if rows.isEmpty then
    throw .emptyBatch
  if rows.size > limits.maxBatchSize then
    throw (.batchTooLarge rows.size limits.maxBatchSize)
  let mut seen : Array (Insertable.Key b M) := #[]
  for row in rows do
    if let some k := Insertable.extractKey? (b := b) (M := M) row then
      if seen.contains k then
        throw (.duplicateKey (Insertable.keyToString (b := b) (M := M) k))
      seen := seen.push k

/-- Schema for an insert column that accepts `null`: omission requests the default
(and for nullable columns, explicit `null` binds SQL `NULL`; for defaulted non-nullable
columns, explicit `null` also requests the default). -/
public def nullableInsertSchema {α : Type} [AppFrame.Schema.Schema α] :
    AppFrame.Schema.SchemaExpr :=
  match AppFrame.Schema.Schema.schema α with
  | .exactOptional inner | .optional inner | .nullable inner => .nullable inner
  | other => .nullable other

/-- Decode a nullable optional field without a default (`Option T`, `DeletedAt`)
from JSON: omitted or `null` yields `defaultVal`; any other value decodes via `FromJson`. -/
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

end AppFrame.Repository.Insertable
