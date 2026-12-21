module

public import Lean.Data.Json
public import AppFrame.Sql
public import AppFrame.Repository.Present
public import AppFrame.Repository.Plan
public import AppFrame.Schema.Core
public import AppFrame.Validation.Core

namespace AppFrame.Repository.Mergeable

open AppFrame.Sql (ColumnStorage DefaultResolver DefaultSpec PlanError SqlRow SqlValue TableSchema emptyDefaultResolver)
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
  storage : Except String ColumnStorage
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

end AppFrame.Repository.Mergeable
