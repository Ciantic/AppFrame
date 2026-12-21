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

/-- Typeclass associating a `DbTable` model `M` with its derived delete identifier
(`M.Delete`, aliasing `M.PK`/`M.PKV` when there are no separate write guards, or a dedicated
structure with optional separate write-guard fields), its `Deleteable.Key M` (`M.PK`),
JSON/Schema/Validation instances, and SQL encoding/decoding. -/
public class Deleteable (M : Type) where
  entityName : String
  table : TableSchema
  pkColumns : List (String × SqlTypeKind)
  writeGuardColumns : List (String × SqlTypeKind)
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
  extractWriteGuardJson? : Delete → String → Option Lean.Json
  encodePk : Delete → Array SqlValue
  encodeWriteGuards : Delete → Array (Option SqlValue)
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

/-- Validate batch preconditions (non-empty, `maxBatchSize`, and no duplicate keys in the request). -/
public def checkBatchPreconditions {M : Type} [Deleteable M]
    (deletes : Array (Deleteable.Delete M)) (limits : DeleteLimits := {}) :
    Except DeleteError Unit := do
  if deletes.isEmpty then
    throw .emptyBatch
  if deletes.size > limits.maxBatchSize then
    throw (.batchTooLarge deletes.size limits.maxBatchSize)
  let mut seen : Array (Deleteable.Key M) := #[]
  for item in deletes do
    let k := Deleteable.extractKey (M := M) item
    if seen.contains k then
      throw (.duplicateKey (Deleteable.keyToString (M := M) k))
    seen := seen.push k

end AppFrame.Repository.Deleteable
