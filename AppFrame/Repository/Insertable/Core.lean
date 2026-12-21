module

public import Lean.Data.Json
public import AppFrame.Sql
public import AppFrame.Repository.Present
public import AppFrame.Repository.Plan
public import AppFrame.Schema.Core
public import AppFrame.Validation.Core

namespace AppFrame.Repository.Insertable

open AppFrame.Sql (DefaultResolver DefaultSpec PlanError SqlRow SqlTypeKind SqlValue TableSchema emptyDefaultResolver)
open AppFrame.Repository (Statement WritePlan)

/-- Safety bounds applied to batch inserts. -/
public structure InsertLimits where
  maxBatchSize : Nat := 1000
  deriving Repr, BEq

/-- Typed errors raised by insert planning, validation, default generation, or database constraints. -/
public inductive InsertError where
  | emptyBatch
  | batchTooLarge (actual : Nat) (max : Nat)
  | duplicateKey (detail : String)
  | conflict (detail : String)
  | foreignKeyViolation (detail : String)
  | planError (err : PlanError)
  | defaultGenerationFailed (model : String) (field : String) (rowIndex : Nat) (detail : String)
  | busy (detail : String)
  | sqlError (message : String)
  deriving Repr, BEq

namespace InsertError

public def toString : InsertError → String
  | .emptyBatch => "Insert request must contain at least one record."
  | .batchTooLarge actual max =>
    s!"Insert batch size {actual} exceeds maximum allowed {max}."
  | .duplicateKey detail => s!"Duplicate key in insert request: {detail}"
  | .conflict detail => s!"Insert conflict: {detail}"
  | .foreignKeyViolation detail => s!"Foreign key violation: {detail}"
  | .planError err => err.toString
  | .defaultGenerationFailed model field rowIndex detail =>
    s!"Default generation failed for {model}.{field} at row {rowIndex}: {detail}"
  | .busy detail => s!"Database busy during insert: {detail}"
  | .sqlError message => s!"Insert SQL error: {message}"

public instance : ToString InsertError where
  toString := InsertError.toString

end InsertError

/-- A validated, target-tagged insert plan that can be inspected or printed before execution. -/
public structure InsertPlan (α : Type) where
  plan : WritePlan α

/-- All compiled statements in the insert plan. -/
public def InsertPlan.statements {α : Type} (p : InsertPlan α) : List Statement :=
  p.plan.statements

/-- The SQL of the first statement in the insert plan (empty if none). -/
public def InsertPlan.sql {α : Type} (p : InsertPlan α) : String :=
  (p.statements.head?.map (·.sql)).getD ""

/-- The constant bound parameters of the first statement in the insert plan. -/
public def InsertPlan.params {α : Type} (p : InsertPlan α) : Array SqlValue :=
  (p.statements.head?.map Statement.constParams).getD #[]

/-- Format the plan's target, slots, SQL, and bound parameters for inspection. -/
public def InsertPlan.format {α : Type} (p : InsertPlan α) : String :=
  p.plan.format

public instance {α : Type} : ToString (InsertPlan α) where
  toString := InsertPlan.format

public def InsertPlan.map {α β : Type} (f : α → β) (p : InsertPlan α) : InsertPlan β :=
  { plan := p.plan.map f }

public instance : Functor InsertPlan where
  map := InsertPlan.map

public instance : LawfulFunctor InsertPlan where
  map_const := rfl
  id_map p := by
    cases p with
    | mk wp =>
      exact congrArg InsertPlan.mk (id_map wp)
  comp_map g h p := by
    cases p with
    | mk wp =>
      exact congrArg InsertPlan.mk (comp_map g h wp)

/-- Metadata describing a column included in `INSERT` statements for a model. -/
public structure InsertColumnSpec where
  name : String
  sqlType : SqlTypeKind
  colIndex : Nat := 0
  nullable : Bool := false
  primaryKey : Bool := false
  isWriteGuard : Bool := false
  defaultSpec : Option DefaultSpec := none
  deriving Repr, BEq

namespace InsertColumnSpec

public def hasDefault (c : InsertColumnSpec) : Bool :=
  c.defaultSpec.isSome

end InsertColumnSpec

/-- Typeclass associating a `DbTable` model `M` with its generated `Insert` contract,
its `Insertable.Key M` (the `M.PK` structure derived by `deriving DbKeys`), JSON/Schema/Validation
instances, and SQL row encoding/decoding. -/
public class Insertable (M : Type) where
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
  encodeRow : Insert → Array (Option SqlValue)
  decodeKey : SqlRow → Except String Key
  decodeRow : SqlRow → Except String M

public instance {M : Type} [Insertable M] : Lean.FromJson (Insertable.Insert M) :=
  Insertable.insertFromJson

public instance {M : Type} [Insertable M] : Lean.ToJson (Insertable.Insert M) :=
  Insertable.insertToJson

public instance {M : Type} [Insertable M] : AppFrame.Validation.Validatable (Insertable.Insert M) :=
  Insertable.insertValidatable

public instance {M : Type} [Insertable M] : AppFrame.Schema.Schema (Insertable.Insert M) :=
  Insertable.insertSchema

public instance {M : Type} [Insertable M] : Lean.ToJson (Insertable.Key M) :=
  Insertable.keyToJson

public instance {M : Type} [Insertable M] : Lean.FromJson (Insertable.Key M) :=
  Insertable.keyFromJson

public instance {M : Type} [Insertable M] : AppFrame.Schema.Schema (Insertable.Key M) :=
  Insertable.keySchema

public instance {M : Type} [Insertable M] : BEq (Insertable.Key M) :=
  Insertable.keyBeq

public instance (priority := low) {M : Type} [Insertable M] : Coe M (Insertable.Insert M) where
  coe := Insertable.toInsert

/-- Validate batch preconditions (non-empty, `maxBatchSize`, and no duplicate supplied keys). -/
public def checkBatchPreconditions {M : Type} [Insertable M]
    (rows : Array (Insertable.Insert M)) (limits : InsertLimits := {}) :
    Except InsertError Unit := do
  if rows.isEmpty then
    throw .emptyBatch
  if rows.size > limits.maxBatchSize then
    throw (.batchTooLarge rows.size limits.maxBatchSize)
  let mut seen : Array (Insertable.Key M) := #[]
  for row in rows do
    if let some k := Insertable.extractKey? (M := M) row then
      if seen.contains k then
        throw (.duplicateKey (Insertable.keyToString (M := M) k))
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
