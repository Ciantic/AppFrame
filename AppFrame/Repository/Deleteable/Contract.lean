module

public import Lean.Data.Json
public import AppFrame.Sql
public import AppFrame.Repository.Plan
public import AppFrame.Schema.Core
public import AppFrame.Validation.Core

namespace AppFrame.Repository.Deleteable

open AppFrame.Sql (PlanError SqlRow SqlTypeKind SqlValue TableSchema)
open AppFrame.Repository (Statement WritePlan)

/-- Safety bounds applied to batch deletes. -/
public structure DeleteLimits where
  maxBatchSize : Nat := 1000
  deriving Repr, BEq

/-- Typed errors raised by delete planning, preconditions, concurrency checks, or database constraints. -/
public inductive DeleteError where
  | emptyBatch
  | batchTooLarge (actual : Nat) (max : Nat)
  | duplicateKey (detail : String)
  | notFound (detail : String)
  | versionConflict (detail : String)
  | foreignKeyViolation (detail : String)
  | planError (err : PlanError)
  | busy (detail : String)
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
  | .planError err => err.toString
  | .busy detail => s!"Database busy during delete: {detail}"
  | .sqlError message => s!"Delete SQL error: {message}"

public instance : ToString DeleteError where
  toString := DeleteError.toString

end DeleteError

/-- A validated, target-tagged delete plan that can be inspected or printed before execution. -/
public structure DeletePlan (α : Type) where
  plan : WritePlan α

/-- All compiled statements in the delete plan. -/
public def DeletePlan.statements {α : Type} (p : DeletePlan α) : List Statement :=
  p.plan.statements

/-- The SQL of the first statement in the delete plan (empty if none). -/
public def DeletePlan.sql {α : Type} (p : DeletePlan α) : String :=
  (p.statements.head?.map (·.sql)).getD ""

/-- The constant bound parameters of the first statement in the delete plan. -/
public def DeletePlan.params {α : Type} (p : DeletePlan α) : Array SqlValue :=
  (p.statements.head?.map Statement.constParams).getD #[]

/-- Format the plan's target, SQL, and bound parameters for inspection. -/
public def DeletePlan.format {α : Type} (p : DeletePlan α) : String :=
  p.plan.format

public instance {α : Type} : ToString (DeletePlan α) where
  toString := DeletePlan.format

public def DeletePlan.map {α β : Type} (f : α → β) (p : DeletePlan α) : DeletePlan β :=
  { plan := p.plan.map f }

public instance : Functor DeletePlan where
  map := DeletePlan.map

public instance : LawfulFunctor DeletePlan where
  map_const := rfl
  id_map p := by
    cases p with
    | mk wp =>
      exact congrArg DeletePlan.mk (id_map wp)
  comp_map g h p := by
    cases p with
    | mk wp =>
      exact congrArg DeletePlan.mk (comp_map g h wp)

end AppFrame.Repository.Deleteable
