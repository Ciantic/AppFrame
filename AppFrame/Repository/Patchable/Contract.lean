module

public import Lean.Data.Json
public import AppFrame.Sql
public import AppFrame.Repository.Present
public import AppFrame.Repository.Plan
public import AppFrame.Schema.Core
public import AppFrame.Validation.Core

namespace AppFrame.Repository.Patchable

open AppFrame.Sql (ColumnStorage DefaultResolver DefaultSpec PlanError SqlRow SqlValue TableSchema emptyDefaultResolver)
open AppFrame.Repository (Statement WritePlan)

/-- Safety bounds applied to batch patches. -/
public structure PatchLimits where
  maxBatchSize : Nat := 1000
  deriving Repr, BEq

/-- Typed errors raised by patch planning, validation, concurrency checks, default generation, or database constraints. -/
public inductive PatchError where
  | emptyBatch
  | batchTooLarge (actual : Nat) (max : Nat)
  | duplicateKey (detail : String)
  | emptyPatch (detail : String)
  | notFound (detail : String)
  | versionConflict (detail : String)
  | conflict (detail : String)
  | foreignKeyViolation (detail : String)
  | planError (err : PlanError)
  | defaultGenerationFailed (model : String) (field : String) (rowIndex : Nat) (detail : String)
  | busy (detail : String)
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
  | .planError err => err.toString
  | .defaultGenerationFailed model field rowIndex detail =>
    s!"Default generation failed for {model}.{field} at row {rowIndex}: {detail}"
  | .busy detail => s!"Database busy during patch: {detail}"
  | .sqlError message => s!"Patch SQL error: {message}"

public instance : ToString PatchError where
  toString := PatchError.toString

end PatchError

/-- A validated, target-tagged patch plan that can be inspected or printed before execution. -/
public structure PatchPlan (α : Type) where
  plan : WritePlan α

/-- All compiled statements in the patch plan. -/
public def PatchPlan.statements {α : Type} (p : PatchPlan α) : List Statement :=
  p.plan.statements

/-- The SQL of the first statement in the patch plan (empty if none). -/
public def PatchPlan.sql {α : Type} (p : PatchPlan α) : String :=
  (p.statements.head?.map (·.sql)).getD ""

/-- The constant bound parameters of the first statement in the patch plan. -/
public def PatchPlan.params {α : Type} (p : PatchPlan α) : Array SqlValue :=
  (p.statements.head?.map Statement.constParams).getD #[]

/-- Format the plan's target, slots, SQL, and bound parameters for inspection. -/
public def PatchPlan.format {α : Type} (p : PatchPlan α) : String :=
  p.plan.format

public instance {α : Type} : ToString (PatchPlan α) where
  toString := PatchPlan.format

public def PatchPlan.map {α β : Type} (f : α → β) (p : PatchPlan α) : PatchPlan β :=
  { plan := p.plan.map f }

public instance : Functor PatchPlan where
  map := PatchPlan.map

public instance : LawfulFunctor PatchPlan where
  map_const := rfl
  id_map p := by
    cases p with
    | mk wp =>
      exact congrArg PatchPlan.mk (id_map wp)
  comp_map g h p := by
    cases p with
    | mk wp =>
      exact congrArg PatchPlan.mk (comp_map g h wp)

/-- Metadata describing a patchable column included in `UPDATE` statements for a model. -/
public structure PatchColumnSpec where
  name : String
  storage : Except String ColumnStorage
  colIndex : Nat := 0
  nullable : Bool := false
  isUpdatedAt : Bool := false
  defaultSpec : Option DefaultSpec := none
  deriving Repr, BEq

end AppFrame.Repository.Patchable
