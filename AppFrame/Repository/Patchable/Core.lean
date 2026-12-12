module

public import Lean.Data.Json
public import AppFrame.Postgres
public import AppFrame.Repository.Present
public import AppFrame.Schema.Core
public import AppFrame.Validation.Core

namespace AppFrame.Repository.Patchable

open AppFrame.Postgres (PgTypeKind SqlRow SqlValue TableSchema)

/-- Safety bounds applied to batch patches. -/
public structure PatchLimits where
  maxBatchSize : Nat := 1000
  deriving Repr, BEq

/-- Typed errors raised by patch planning, validation, concurrency checks, or PostgreSQL constraints. -/
public inductive PatchError where
  | emptyBatch
  | batchTooLarge (actual : Nat) (max : Nat)
  | duplicateKey (detail : String)
  | emptyPatch (detail : String)
  | notFound (detail : String)
  | versionConflict (detail : String)
  | conflict (detail : String)
  | foreignKeyViolation (detail : String)
  | sqlError (message : String)
  deriving Repr, BEq

namespace PatchError

public def toString : PatchError → String
  | .emptyBatch => "Patch request must contain at least one record."
  | .batchTooLarge actual max =>
    s!"Patch batch size {actual} exceeds maximum allowed {max}."
  | .duplicateKey detail => s!"Duplicate key in patch request: {detail}"
  | .emptyPatch detail => s!"Patch record for {detail} has no fields to update."
  | .notFound detail => s!"Patch target not found: {detail}"
  | .versionConflict detail => s!"Version conflict while patching: {detail}"
  | .conflict detail => s!"Patch conflict: {detail}"
  | .foreignKeyViolation detail => s!"Foreign key violation: {detail}"
  | .sqlError message => s!"Patch SQL error: {message}"

public instance : ToString PatchError where
  toString := PatchError.toString

end PatchError

/-- Rendered parameterized PostgreSQL `UPDATE` (or diagnostic `SELECT`) statement. -/
public structure PatchRenderedSql where
  sql : String
  params : Array SqlValue := #[]
  deriving Repr, BEq

/-- A validated, SQL-rendered patch plan that can be inspected or printed before execution. -/
public structure PatchPlan (α : Type) where
  rendered : PatchRenderedSql
  expectedKeys : Array String
  decodeRowWithKey : SqlRow → Except String (String × α)
  diagnoseMissing? : Array String → Option PatchRenderedSql

/-- The rendered SQL string for the patch plan. -/
public def PatchPlan.sql {α : Type} (plan : PatchPlan α) : String :=
  plan.rendered.sql

/-- The bound `$1, $2, ...` parameters for the patch plan. -/
public def PatchPlan.params {α : Type} (plan : PatchPlan α) : Array SqlValue :=
  plan.rendered.params

/-- Format the plan's SQL and bound parameters for inspection. -/
public def PatchPlan.format {α : Type} (plan : PatchPlan α) : String :=
  let lines : List String := [
    s!"SQL:\n  {plan.rendered.sql}",
    s!"Params ({plan.rendered.params.size}): {plan.rendered.params.map reprStr |>.toList}"
  ]
  "\n" |>.intercalate lines

public instance {α : Type} : ToString (PatchPlan α) where
  toString := PatchPlan.format

public def PatchPlan.map {α β : Type} (f : α → β) (plan : PatchPlan α) : PatchPlan β := {
  rendered := plan.rendered
  expectedKeys := plan.expectedKeys
  decodeRowWithKey := fun row => do
    let (k, v) ← plan.decodeRowWithKey row
    return (k, f v)
  diagnoseMissing? := plan.diagnoseMissing?
}

public instance : Functor PatchPlan where
  map := PatchPlan.map

public instance : LawfulFunctor PatchPlan where
  map_const := rfl
  id_map plan := by
    cases plan
    show PatchPlan.map id _ = _
    unfold PatchPlan.map
    congr 1
    funext row
    simp
  comp_map g h plan := by
    cases plan
    show PatchPlan.map (h ∘ g) _ = PatchPlan.map h (PatchPlan.map g _)
    unfold PatchPlan.map
    congr 1
    funext row
    simp

/-- Metadata describing a patchable column included in `UPDATE` statements for a model. -/
public structure PatchColumnSpec where
  name : String
  pgType : PgTypeKind
  nullable : Bool := false
  isUpdatedAt : Bool := false
  updatedAtDefaultSql : Option String := none
  deriving Repr, BEq

/-- Typeclass associating a `DbTable` model `M` with its generated `Patch` contract,
its `Patchable.Key M` (`M.PK`) and `Patchable.Result M` (`M.PKV` for versioned models,
`M.PK` for unversioned models), JSON/Schema/Validation instances, and SQL encoding/decoding. -/
public class Patchable (M : Type) where
  entityName : String
  table : TableSchema
  pkColumns : List (String × PgTypeKind)
  identityColumns : List (String × PgTypeKind)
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
  extractOwnerTenantJson? : Patch → Option Lean.Json
  encodeIdentity : Patch → Array SqlValue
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

/-- Whether a `Patchable` model has an owner-tenant column (`tenantId` or `ownerTenantId` with `PgTenantKey`). -/
public inductive PatchOwnershipScope where
  | global
  | tenant
  deriving Repr, BEq, DecidableEq

/-- Type-level ownership scope of a `Patchable` model, emitted by `deriving DbPatchable`. -/
public class PatchOwnership (M : Type) (scope : outParam PatchOwnershipScope) where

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
