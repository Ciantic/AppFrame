module

public import Lean.Data.Json
public import AppFrame.Sql
public import AppFrame.Repository.Present
public import AppFrame.Repository.Plan
public import AppFrame.Schema.Core
public import AppFrame.Validation.Core

namespace AppFrame.Repository.Mergeable

open AppFrame.Sql (DefaultResolver DefaultSpec PlanError SqlRow SqlTypeKind SqlValue TableSchema emptyDefaultResolver)
open AppFrame.Repository (Statement WritePlan)

/-- Synthetic column alias used for `merge_action()` / branch action tagging. -/
public def mergeActionCol : String := "_mergeAction"

/-- Action reported for each merged row. -/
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
  | other => .error s!"Unexpected merge action value '{other}'."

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

/-- Typed errors raised by merge planning, validation, concurrency checks, default generation, or database constraints. -/
public inductive MergeError where
  | emptyBatch
  | batchTooLarge (actual : Nat) (max : Nat)
  | duplicateKey (detail : String)
  | notFound (detail : String)
  | versionConflict (detail : String)
  | conflict (detail : String)
  | foreignKeyViolation (detail : String)
  | planError (err : PlanError)
  | defaultGenerationFailed (model : String) (field : String) (rowIndex : Nat) (detail : String)
  | busy (detail : String)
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
  | .planError err => err.toString
  | .defaultGenerationFailed model field rowIndex detail =>
    s!"Default generation failed for {model}.{field} at row {rowIndex}: {detail}"
  | .busy detail => s!"Database busy during merge: {detail}"
  | .sqlError message => s!"Merge SQL error: {message}"

public instance : ToString MergeError where
  toString := MergeError.toString

end MergeError

/-- A validated, target-tagged merge plan that can be inspected or printed before execution. -/
public structure MergePlan (α : Type) where
  plan : WritePlan (MergeOutcome α)

/-- All compiled statements in the merge plan. -/
public def MergePlan.statements {α : Type} (p : MergePlan α) : List Statement :=
  p.plan.statements

/-- The SQL of the first statement in the merge plan (empty if none). -/
public def MergePlan.sql {α : Type} (p : MergePlan α) : String :=
  (p.statements.head?.map (·.sql)).getD ""

/-- The constant bound parameters of the first statement in the merge plan. -/
public def MergePlan.params {α : Type} (p : MergePlan α) : Array SqlValue :=
  (p.statements.head?.map Statement.constParams).getD #[]

/-- Format the plan's target, slots, SQL, and bound parameters for inspection. -/
public def MergePlan.format {α : Type} (p : MergePlan α) : String :=
  p.plan.format

public instance {α : Type} : ToString (MergePlan α) where
  toString := MergePlan.format

public def MergePlan.map {α β : Type} (f : α → β) (p : MergePlan α) : MergePlan β :=
  { plan := p.plan.map (MergeOutcome.map f) }

public instance : Functor MergePlan where
  map := MergePlan.map

public instance : LawfulFunctor MergePlan where
  map_const := rfl
  id_map {α} p := by
    cases p with
    | mk wp =>
      have h : MergeOutcome.map (id : α → α) = id := by
        funext o; cases o; rfl
      show MergePlan.mk (WritePlan.map (MergeOutcome.map id) wp) = MergePlan.mk wp
      rw [h]
      exact congrArg MergePlan.mk (id_map wp)
  comp_map g h p := by
    cases p with
    | mk wp =>
      have hc : MergeOutcome.map (h ∘ g) = MergeOutcome.map h ∘ MergeOutcome.map g := by
        funext o; cases o; rfl
      show MergePlan.mk (WritePlan.map (MergeOutcome.map (h ∘ g)) wp) =
        MergePlan.mk (WritePlan.map (MergeOutcome.map h) (WritePlan.map (MergeOutcome.map g) wp))
      rw [hc]
      exact congrArg MergePlan.mk (comp_map (MergeOutcome.map g) (MergeOutcome.map h) wp)

/-- Metadata describing a non-key, non-write-guard, non-version column included in `MERGE` statements. -/
public structure MergeColumnSpec where
  name : String
  sqlType : SqlTypeKind
  colIndex : Nat := 0
  nullable : Bool := false
  isCreatedAt : Bool := false
  isUpdatedAt : Bool := false
  defaultSpec : Option DefaultSpec := none
  deriving Repr, BEq

namespace MergeColumnSpec

public def hasDefault (c : MergeColumnSpec) : Bool :=
  c.defaultSpec.isSome

end MergeColumnSpec

/-- Typeclass associating a `DbTable` model `M` with its generated `Merge` contract,
its `Mergeable.Key M` (`M.PK`) and `Mergeable.Result M` (`M.PKV` for versioned models,
`M.PK` for unversioned models), JSON/Schema/Validation instances, and SQL encoding/decoding. -/
public class Mergeable (M : Type) where
  entityName : String
  table : TableSchema
  defaultResolver : DefaultResolver := emptyDefaultResolver
  pkColumns : List (String × SqlTypeKind)
  separateWriteGuardColumns : List (String × SqlTypeKind)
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
  encodePk : Merge → Array SqlValue
  encodeSeparateWriteGuards : Merge → Array SqlValue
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

public instance (priority := low) {M : Type} [Mergeable M] : Coe M (Mergeable.Merge M) where
  coe := Mergeable.toMerge

/-- Validate batch preconditions (non-empty, `maxBatchSize`, and no duplicate keys in the request). -/
public def checkBatchPreconditions {M : Type} [Mergeable M]
    (merges : Array (Mergeable.Merge M)) (limits : MergeLimits := {}) :
    Except MergeError Unit := do
  if merges.isEmpty then
    throw .emptyBatch
  if merges.size > limits.maxBatchSize then
    throw (.batchTooLarge merges.size limits.maxBatchSize)
  let mut seen : Array (Mergeable.Key M) := #[]
  for item in merges do
    let k := Mergeable.extractKey (M := M) item
    if seen.contains k then
      throw (.duplicateKey (Mergeable.keyToString (M := M) k))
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
