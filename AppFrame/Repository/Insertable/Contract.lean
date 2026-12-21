module

public import Lean.Data.Json
public import AppFrame.Sql
public import AppFrame.Repository.Present
public import AppFrame.Repository.Plan
public import AppFrame.Schema.Core
public import AppFrame.Validation.Core

namespace AppFrame.Repository.Insertable

open AppFrame.Sql (ColumnStorage DefaultResolver DefaultSpec PlanError SqlRow SqlValue TableSchema emptyDefaultResolver)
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
  storage : Except String ColumnStorage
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

end AppFrame.Repository.Insertable
