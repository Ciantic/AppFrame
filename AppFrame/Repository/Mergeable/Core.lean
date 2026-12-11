module

public import Lean.Data.Json
public import AppFrame.Postgres
public import AppFrame.Repository.Present
public import AppFrame.Schema.Core
public import AppFrame.Validation.Core

namespace AppFrame.Repository.Mergeable

open AppFrame.Postgres (PgTypeKind SqlRow SqlValue TableSchema)

/-- Action reported by PostgreSQL `merge_action()` for each merged row. -/
public inductive MergeAction where
  | inserted
  | updated
  deriving Repr, BEq, DecidableEq, Hashable, Inhabited

namespace MergeAction

public def toString : MergeAction → String
  | .inserted => "inserted"
  | .updated => "updated"

public def fromString? : String → Except String MergeAction
  | "inserted" => .ok .inserted
  | "updated" => .ok .updated
  | other => .error s!"Invalid MergeAction '{other}', expected 'inserted' or 'updated'."

public def fromSqlString : String → Except String MergeAction
  | "INSERT" => .ok .inserted
  | "UPDATE" => .ok .updated
  | other => .error s!"Unexpected PostgreSQL merge_action() value '{other}'."

public instance : ToString MergeAction where
  toString := MergeAction.toString

public instance : Lean.ToJson MergeAction where
  toJson a := Lean.Json.str a.toString

public instance : Lean.FromJson MergeAction where
  fromJson? j := do
    let s ← Lean.fromJson? (α := String) j
    fromString? s

public instance : AppFrame.Schema.Schema MergeAction where
  schema := AppFrame.Schema.SchemaExpr.named "MergeAction"
    (AppFrame.Schema.SchemaExpr.enum #["inserted", "updated"])

end MergeAction

/-- Per-row outcome of a `MERGE` statement: whether the row was inserted or updated,
paired with the decoded key/version (`M.PK` / `M.PKV`) or full model `M`. -/
public structure MergeOutcome (α : Type) where
  action : MergeAction
  value : α
  deriving Repr, BEq, Inhabited

public def MergeOutcome.map {α β : Type} (f : α → β) (o : MergeOutcome α) : MergeOutcome β :=
  { action := o.action, value := f o.value }

public instance : Functor MergeOutcome where
  map := MergeOutcome.map

public instance {α : Type} [Lean.ToJson α] : Lean.ToJson (MergeOutcome α) where
  toJson o := Lean.Json.mkObj [
    ("action", Lean.toJson o.action),
    ("value", Lean.toJson o.value)
  ]

public instance {α : Type} [Lean.FromJson α] : Lean.FromJson (MergeOutcome α) where
  fromJson? j := do
    let action ← j.getObjValAs? MergeAction "action"
    let value ← j.getObjValAs? α "value"
    return { action, value }

public instance {α : Type} [AppFrame.Schema.Schema α] : AppFrame.Schema.Schema (MergeOutcome α) where
  schema := AppFrame.Schema.SchemaExpr.object #[
    ("action", AppFrame.Schema.Schema.schema MergeAction, false),
    ("value", AppFrame.Schema.Schema.schema α, false)
  ] none

/-- Safety bounds applied to batch merges. -/
public structure MergeLimits where
  maxBatchSize : Nat := 1000
  deriving Repr, BEq

/-- Typed errors raised by merge planning, validation, concurrency checks, or PostgreSQL constraints. -/
public inductive MergeError where
  | emptyBatch
  | batchTooLarge (actual : Nat) (max : Nat)
  | duplicateKey (detail : String)
  | notFound (detail : String)
  | versionConflict (detail : String)
  | conflict (detail : String)
  | foreignKeyViolation (detail : String)
  | sqlError (message : String)
  deriving Repr, BEq

namespace MergeError

public def toString : MergeError → String
  | .emptyBatch => "Merge request must contain at least one record."
  | .batchTooLarge actual max =>
    s!"Merge batch size {actual} exceeds maximum allowed {max}."
  | .duplicateKey detail => s!"Duplicate key in merge request: {detail}"
  | .notFound detail => s!"Merge target not found: {detail}"
  | .versionConflict detail => s!"Version conflict while merging: {detail}"
  | .conflict detail => s!"Merge conflict: {detail}"
  | .foreignKeyViolation detail => s!"Foreign key violation: {detail}"
  | .sqlError message => s!"Merge SQL error: {message}"

public instance : ToString MergeError where
  toString := MergeError.toString

end MergeError

/-- Rendered parameterized PostgreSQL `MERGE` (or diagnostic `SELECT`) statement. -/
public structure MergeRenderedSql where
  sql : String
  params : Array SqlValue := #[]
  deriving Repr, BEq

/-- A validated, SQL-rendered merge plan that can be inspected or printed before execution. -/
public structure MergePlan (α : Type) where
  rendered : MergeRenderedSql
  expectedKeys : Array String
  decodeRowWithKey : SqlRow → Except String (String × MergeOutcome α)
  diagnoseMissing? : Array String → Option MergeRenderedSql

/-- The rendered SQL string for the merge plan. -/
public def MergePlan.sql {α : Type} (plan : MergePlan α) : String :=
  plan.rendered.sql

/-- The bound `$1, $2, ...` parameters for the merge plan. -/
public def MergePlan.params {α : Type} (plan : MergePlan α) : Array SqlValue :=
  plan.rendered.params

/-- Format the plan's SQL and bound parameters for inspection. -/
public def MergePlan.format {α : Type} (plan : MergePlan α) : String :=
  let lines : List String := [
    s!"SQL:\n  {plan.rendered.sql}",
    s!"Params ({plan.rendered.params.size}): {plan.rendered.params.map reprStr |>.toList}"
  ]
  "\n" |>.intercalate lines

public instance {α : Type} : ToString (MergePlan α) where
  toString := MergePlan.format

public def MergePlan.map {α β : Type} (f : α → β) (plan : MergePlan α) : MergePlan β := {
  rendered := plan.rendered
  expectedKeys := plan.expectedKeys
  decodeRowWithKey := fun row => do
    let (k, o) ← plan.decodeRowWithKey row
    return (k, o.map f)
  diagnoseMissing? := plan.diagnoseMissing?
}

public instance : Functor MergePlan where
  map := MergePlan.map

public instance : LawfulFunctor MergePlan where
  map_const := rfl
  id_map plan := by
    cases plan
    show MergePlan.map id _ = _
    unfold MergePlan.map
    congr 1
    funext row
    simp [MergeOutcome.map]
  comp_map g h plan := by
    cases plan
    show MergePlan.map (h ∘ g) _ = MergePlan.map h (MergePlan.map g _)
    unfold MergePlan.map
    congr 1
    funext row
    simp [MergeOutcome.map]

/-- Metadata describing a non-key, non-tenant, non-version column included in `MERGE` statements. -/
public structure MergeColumnSpec where
  name : String
  pgType : PgTypeKind
  nullable : Bool := false
  isCreatedAt : Bool := false
  isUpdatedAt : Bool := false
  hasDefaultSql : Bool := false
  defaultSql : Option String := none
  deriving Repr, BEq

/-- Typeclass associating a `DbTable` model `M` with its generated `Merge` contract,
its `Mergeable.Key M` (`M.PK`) and `Mergeable.Result M` (`M.PKV` for versioned models,
`M.PK` for unversioned models), JSON/Schema/Validation instances, and SQL encoding/decoding. -/
public class Mergeable (M : Type) where
  entityName : String
  table : TableSchema
  pkColumns : List (String × PgTypeKind)
  ownerTenantColumn : Option (String × PgTypeKind)
  ownerTenantInPk : Bool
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
  extractOwnerTenantJson? : Merge → Option Lean.Json
  encodePk : Merge → Array SqlValue
  encodeOwnerTenant? : Merge → Option SqlValue
  encodeVersion? : Merge → Option SqlValue
  encodeMergeCells : Merge → Array (Option SqlValue)
  decodeResult : SqlRow → Except String Result
  decodeRow : SqlRow → Except String M

public instance {M : Type} [Mergeable M] : Lean.FromJson (Mergeable.Merge M) :=
  Mergeable.mergeFromJson

public instance {M : Type} [Mergeable M] : Lean.ToJson (Mergeable.Merge M) :=
  Mergeable.mergeToJson

public instance {M : Type} [Mergeable M] : AppFrame.Validation.Validatable (Mergeable.Merge M) :=
  Mergeable.mergeValidatable

public instance {M : Type} [Mergeable M] : AppFrame.Schema.Schema (Mergeable.Merge M) :=
  Mergeable.mergeSchema

public instance {M : Type} [Mergeable M] : Lean.ToJson (Mergeable.Key M) :=
  Mergeable.keyToJson

public instance {M : Type} [Mergeable M] : Lean.FromJson (Mergeable.Key M) :=
  Mergeable.keyFromJson

public instance {M : Type} [Mergeable M] : AppFrame.Schema.Schema (Mergeable.Key M) :=
  Mergeable.keySchema

public instance {M : Type} [Mergeable M] : BEq (Mergeable.Key M) :=
  Mergeable.keyBeq

public instance {M : Type} [Mergeable M] : Lean.ToJson (Mergeable.Result M) :=
  Mergeable.resultToJson

public instance {M : Type} [Mergeable M] : Lean.FromJson (Mergeable.Result M) :=
  Mergeable.resultFromJson

public instance {M : Type} [Mergeable M] : AppFrame.Schema.Schema (Mergeable.Result M) :=
  Mergeable.resultSchema

public instance {M : Type} [Mergeable M] : BEq (Mergeable.Result M) :=
  Mergeable.resultBeq

/-- Whether a `Mergeable` model has an owner-tenant column (`tenantId` or `ownerTenantId` with `PgTenantKey`). -/
public inductive MergeOwnershipScope where
  | global
  | tenant
  deriving Repr, BEq, DecidableEq

/-- Type-level ownership scope of a `Mergeable` model, emitted by `deriving DbMergeable`. -/
public class MergeOwnership (M : Type) (scope : outParam MergeOwnershipScope) where

public instance (priority := low) {M : Type} [Mergeable M] : Coe M (Mergeable.Merge M) where
  coe := Mergeable.toMerge

/-- Schema for a merge column that accepts `null` (nullable columns, DB-defaulted columns, and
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
