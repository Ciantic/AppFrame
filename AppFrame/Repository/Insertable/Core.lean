module

public import Lean.Data.Json
public import AppFrame.Postgres
public import AppFrame.Repository.Present
public import AppFrame.Schema.Core
public import AppFrame.Validation.Core

namespace AppFrame.Repository.Insertable

open AppFrame.Postgres (PgTypeKind SqlRow SqlValue TableSchema)

/-- Safety bounds applied to batch inserts. -/
public structure InsertLimits where
  maxBatchSize : Nat := 1000
  deriving Repr, BEq

/-- Typed errors raised by insert planning, validation, or PostgreSQL constraint checks. -/
public inductive InsertError where
  | emptyBatch
  | batchTooLarge (actual : Nat) (max : Nat)
  | duplicateKey (detail : String)
  | conflict (detail : String)
  | foreignKeyViolation (detail : String)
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
  | .sqlError message => s!"Insert SQL error: {message}"

public instance : ToString InsertError where
  toString := InsertError.toString

end InsertError

/-- Rendered parameterized PostgreSQL `INSERT` statement. -/
public structure InsertRenderedSql where
  sql : String
  params : Array SqlValue := #[]
  deriving Repr, BEq

/-- A validated, SQL-rendered insert plan that can be inspected or printed before execution. -/
public structure InsertPlan (α : Type) where
  rendered : InsertRenderedSql
  decodeRows : Array SqlRow → Except String (Array α)

/-- The rendered SQL string for the insert plan. -/
public def InsertPlan.sql {α : Type} (plan : InsertPlan α) : String :=
  plan.rendered.sql

/-- The bound `$1, $2, ...` parameters for the insert plan. -/
public def InsertPlan.params {α : Type} (plan : InsertPlan α) : Array SqlValue :=
  plan.rendered.params

/-- Format the plan's SQL and bound parameters for inspection. -/
public def InsertPlan.format {α : Type} (plan : InsertPlan α) : String :=
  let lines : List String := [
    s!"SQL:\n  {plan.rendered.sql}",
    s!"Params ({plan.rendered.params.size}): {plan.rendered.params.map reprStr |>.toList}"
  ]
  "\n" |>.intercalate lines

public instance {α : Type} : ToString (InsertPlan α) where
  toString := InsertPlan.format

public def InsertPlan.map {α β : Type} (f : α → β) (plan : InsertPlan α) : InsertPlan β := {
  rendered := plan.rendered
  decodeRows := fun rows => (·.map f) <$> plan.decodeRows rows
}

public instance : Functor InsertPlan where
  map := InsertPlan.map

public instance : LawfulFunctor InsertPlan where
  map_const := rfl
  id_map plan := by
    cases plan
    show InsertPlan.map id _ = _
    unfold InsertPlan.map
    congr 1
    funext rows
    change (Array.map id) <$> _ = _
    simp
  comp_map g h plan := by
    cases plan
    show InsertPlan.map (h ∘ g) _ = InsertPlan.map h (InsertPlan.map g _)
    unfold InsertPlan.map
    congr 1
    funext rows
    change (Array.map (h ∘ g)) <$> _ = (Array.map h) <$> ((Array.map g) <$> _)
    rw [← comp_map]
    congr 1
    funext arr
    simp [Array.map_map]

/-- Metadata describing a column included in `INSERT` statements for a model. -/
public structure InsertColumnSpec where
  name : String
  pgType : PgTypeKind
  nullable : Bool := false
  primaryKey : Bool := false
  isOwnerTenant : Bool := false
  hasDefaultSql : Bool := false
  defaultSql : Option String := none
  deriving Repr, BEq

/-- Typeclass associating a `DbTable` model `M` with its generated `Insert` contract,
its `Insertable.Key M` (the `M.PK` structure derived by `deriving DbKeys`), JSON/Schema/Validation
instances, and SQL row encoding/decoding. -/
public class Insertable (M : Type) where
  entityName : String
  table : TableSchema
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
  extractOwnerTenantJson? : Insert → Option Lean.Json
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

/-- Whether an `Insertable` model has an owner-tenant column (`tenantId` or `ownerTenantId` with `PgTenantKey`). -/
public inductive InsertOwnershipScope where
  | global
  | tenant
  deriving Repr, BEq, DecidableEq

/-- Type-level ownership scope of an `Insertable` model, emitted by `deriving DbInsertable`. -/
public class InsertOwnership (M : Type) (scope : outParam InsertOwnershipScope) where

public instance (priority := low) {M : Type} [Insertable M] : Coe M (Insertable.Insert M) where
  coe := Insertable.toInsert

/-- Schema for an insert column that accepts `null`: omission emits SQL `DEFAULT`
(and for nullable columns, explicit `null` binds SQL `NULL`; for DB-defaulted non-nullable
columns, explicit `null` also emits `DEFAULT`).

Unwraps a top-level `.exactOptional` / `.optional` / `.nullable` wrapper (such as `Option α`)
before adding `.nullable`, so `Option α` renders as `T | null` rather than a nested optional or
duplicate nullable while named wrappers like `DeletedAt` keep their `.named` reference. -/
public def nullableInsertSchema {α : Type} [AppFrame.Schema.Schema α] :
    AppFrame.Schema.SchemaExpr :=
  match AppFrame.Schema.Schema.schema α with
  | .exactOptional inner | .optional inner | .nullable inner => .nullable inner
  | other => .nullable other

/-- Decode a nullable optional field without a PostgreSQL `DEFAULT` (`Option T`, `DeletedAt`)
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
