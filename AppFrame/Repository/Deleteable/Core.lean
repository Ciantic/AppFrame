module

public import Lean.Data.Json
public import AppFrame.Postgres
public import AppFrame.Schema.Core
public import AppFrame.Validation.Core

namespace AppFrame.Repository.Deleteable

open AppFrame.Postgres (PgTypeKind SqlRow SqlValue TableSchema)

/-- Safety bounds applied to batch deletes. -/
public structure DeleteLimits where
  maxBatchSize : Nat := 1000
  deriving Repr, BEq

/-- Typed errors raised by delete planning, preconditions, concurrency checks, or PostgreSQL constraints. -/
public inductive DeleteError where
  | emptyBatch
  | batchTooLarge (actual : Nat) (max : Nat)
  | duplicateKey (detail : String)
  | notFound (detail : String)
  | versionConflict (detail : String)
  | foreignKeyViolation (detail : String)
  | sqlError (message : String)
  deriving Repr, BEq

namespace DeleteError

public def toString : DeleteError → String
  | .emptyBatch => "Delete request must contain at least one record."
  | .batchTooLarge actual max =>
    s!"Delete batch size {actual} exceeds maximum allowed {max}."
  | .duplicateKey detail => s!"Duplicate key in delete request: {detail}"
  | .notFound detail => s!"Delete target not found: {detail}"
  | .versionConflict detail => s!"Version conflict while deleting: {detail}"
  | .foreignKeyViolation detail => s!"Foreign key violation: {detail}"
  | .sqlError message => s!"Delete SQL error: {message}"

public instance : ToString DeleteError where
  toString := DeleteError.toString

end DeleteError

/-- Rendered parameterized PostgreSQL `DELETE` (or diagnostic `SELECT`) statement. -/
public structure DeleteRenderedSql where
  sql : String
  params : Array SqlValue := #[]
  deriving Repr, BEq

/-- A validated, SQL-rendered delete plan that can be inspected or printed before execution. -/
public structure DeletePlan (α : Type) where
  rendered : DeleteRenderedSql
  expectedKeys : Array String
  decodeRowWithKey : SqlRow → Except String (String × α)
  diagnoseMissing? : Array String → Option DeleteRenderedSql

/-- The rendered SQL string for the delete plan. -/
public def DeletePlan.sql {α : Type} (plan : DeletePlan α) : String :=
  plan.rendered.sql

/-- The bound `$1, $2, ...` parameters for the delete plan. -/
public def DeletePlan.params {α : Type} (plan : DeletePlan α) : Array SqlValue :=
  plan.rendered.params

/-- Format the plan's SQL and bound parameters for inspection. -/
public def DeletePlan.format {α : Type} (plan : DeletePlan α) : String :=
  let lines : List String := [
    s!"SQL:\n  {plan.rendered.sql}",
    s!"Params ({plan.rendered.params.size}): {plan.rendered.params.map reprStr |>.toList}"
  ]
  "\n" |>.intercalate lines

public instance {α : Type} : ToString (DeletePlan α) where
  toString := DeletePlan.format

public def DeletePlan.map {α β : Type} (f : α → β) (plan : DeletePlan α) : DeletePlan β := {
  rendered := plan.rendered
  expectedKeys := plan.expectedKeys
  decodeRowWithKey := fun row => do
    let (k, v) ← plan.decodeRowWithKey row
    return (k, f v)
  diagnoseMissing? := plan.diagnoseMissing?
}

public instance : Functor DeletePlan where
  map := DeletePlan.map

public instance : LawfulFunctor DeletePlan where
  map_const := rfl
  id_map plan := by
    cases plan
    show DeletePlan.map id _ = _
    unfold DeletePlan.map
    congr 1
    funext row
    simp
  comp_map g h plan := by
    cases plan
    show DeletePlan.map (h ∘ g) _ = DeletePlan.map h (DeletePlan.map g _)
    unfold DeletePlan.map
    congr 1
    funext row
    simp

/-- Typeclass associating a `DbTable` model `M` with its derived delete identifier
(`M.Delete`, aliasing `M.PK` / `M.PKV` / `M.PKT` / `M.PKTV`), its `Deleteable.Key M` (`M.PK`),
JSON/Schema/Validation instances, and SQL encoding/decoding. -/
public class Deleteable (M : Type) where
  entityName : String
  table : TableSchema
  pkColumns : List (String × PgTypeKind)
  identityColumns : List (String × PgTypeKind)
  versionColumn : Option String
  Delete : Type
  Key : Type
  deleteFromJson : Lean.FromJson Delete
  deleteToJson : Lean.ToJson Delete
  deleteValidatable : AppFrame.Validation.Validatable Delete
  deleteSchema : AppFrame.Schema.Schema Delete
  keyToJson : Lean.ToJson Key
  keyFromJson : Lean.FromJson Key
  keySchema : AppFrame.Schema.Schema Key
  keyBeq : BEq Key
  keyToString : Key → String
  extractKey : Delete → Key
  extractKeyFromRow : M → Option Key
  extractOwnerTenantJson? : Delete → Option Lean.Json
  encodeIdentity : Delete → Array SqlValue
  encodeVersion? : Delete → Option SqlValue
  decodeKey : SqlRow → Except String Key
  decodeRow : SqlRow → Except String M

public instance {M : Type} [Deleteable M] : Lean.FromJson (Deleteable.Delete M) :=
  Deleteable.deleteFromJson

public instance {M : Type} [Deleteable M] : Lean.ToJson (Deleteable.Delete M) :=
  Deleteable.deleteToJson

public instance {M : Type} [Deleteable M] : AppFrame.Validation.Validatable (Deleteable.Delete M) :=
  Deleteable.deleteValidatable

public instance {M : Type} [Deleteable M] : AppFrame.Schema.Schema (Deleteable.Delete M) :=
  Deleteable.deleteSchema

public instance {M : Type} [Deleteable M] : Lean.ToJson (Deleteable.Key M) :=
  Deleteable.keyToJson

public instance {M : Type} [Deleteable M] : Lean.FromJson (Deleteable.Key M) :=
  Deleteable.keyFromJson

public instance {M : Type} [Deleteable M] : AppFrame.Schema.Schema (Deleteable.Key M) :=
  Deleteable.keySchema

public instance {M : Type} [Deleteable M] : BEq (Deleteable.Key M) :=
  Deleteable.keyBeq

/-- Whether a `Deleteable` model has an owner-tenant column (`tenantId` or `ownerTenantId` with `PgTenantKey`). -/
public inductive DeleteOwnershipScope where
  | global
  | tenant
  deriving Repr, BEq, DecidableEq

/-- Type-level ownership scope of a `Deleteable` model, emitted by `deriving DbDeleteable`. -/
public class DeleteOwnership (M : Type) (scope : outParam DeleteOwnershipScope) where

end AppFrame.Repository.Deleteable
