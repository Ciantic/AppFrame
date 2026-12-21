module

public import AppFrame.Sql
public import AppFrame.Repository
public import AppFrame.Postgres
public import AppFrame.Sqlite

namespace AppFrame.Planning

open AppFrame.Sql
open AppFrame.Repository
open AppFrame.Repository.Queryable
open AppFrame.Repository.Insertable
open AppFrame.Repository.Patchable
open AppFrame.Repository.Deleteable
open AppFrame.Repository.Mergeable

/-- Emit DDL statements (`CREATE TABLE`, indexes, etc.) for `tables` targeting `target`. -/
public def emitSchemaStatements (target : Target) (tables : List TableSchema) :
    Except PlanError (List String) :=
  match target.backend with
  | .postgres => AppFrame.Postgres.Ddl.emitSchemaStatements tables
  | .sqlite => AppFrame.Sqlite.Ddl.emitSchemaStatements tables

/-- Emit a combined DDL script for `tables` targeting `target`. -/
public def emitSchema (target : Target) (tables : List TableSchema) :
    Except PlanError String :=
  match target.backend with
  | .postgres => AppFrame.Postgres.Ddl.emitSchema tables
  | .sqlite => AppFrame.Sqlite.Ddl.emitSchema tables

/-- Validate that a `QuerySource` and its columns/operators are supported on `target`. -/
public def validateQuerySource (target : Target) (source : QuerySource) (cols : List ColMeta) :
    Except PlanError Unit :=
  match target.backend with
  | .postgres => AppFrame.Postgres.Select.validateSource source cols
  | .sqlite => AppFrame.Sqlite.Select.validateSource source cols

/-- Validate a `TableSchema` (types, defaults, constraints, RLS, namespace) for `target`. -/
public def validateTableSchema (target : Target) (table : TableSchema) :
    Except PlanError Unit := do
  let _ ← emitSchemaStatements target [table]
  return ()

/-- Select the backend `SelectPlanner` for `target`. -/
public def selectPlannerFor (target : Target) : SelectPlanner :=
  match target.backend with
  | .postgres => AppFrame.Postgres.Select.selectPlanner target
  | .sqlite => AppFrame.Sqlite.Select.selectPlanner target

/-- Select the backend `ChildPlanner` for `target`. -/
public def childPlannerFor (target : Target) : ChildPlanner :=
  match target.backend with
  | .postgres => AppFrame.Postgres.Select.childPlanner target
  | .sqlite => AppFrame.Sqlite.Select.childPlanner target

/-- Render a single `Query M` into a target `Statement` (for inspection or tests). -/
public def renderSelect {M : Type} [Queryable M] (q : Query M) (target : Target)
    (extraSelectCols : List String := []) (limits : QueryLimits := {})
    (applyDefaultLimit : Bool := true) : Except PlanError Statement :=
  match target.backend with
  | .postgres =>
    AppFrame.Postgres.Select.renderSelect target (Queryable.source M) (Queryable.columns M)
      q.raw extraSelectCols limits applyDefaultLimit
  | .sqlite =>
    AppFrame.Sqlite.Select.renderSelect target (Queryable.source M) (Queryable.columns M)
      q.raw extraSelectCols limits applyDefaultLimit

/-- Plan a batch insert returning primary keys (`Insertable.Key M`). -/
public def planInsert {M : Type} [Insertable M] (target : Target)
    (inserts : Array (Insertable.Insert M)) (limits : InsertLimits := {}) :
    Except InsertError (InsertPlan (Insertable.Key M)) :=
  match target.backend with
  | .postgres => AppFrame.Postgres.Insert.planInsert target inserts limits
  | .sqlite => AppFrame.Sqlite.Insert.planInsert target inserts limits

/-- Plan a batch insert returning full `M` models via `RETURNING`. -/
public def planInsertReturning {M : Type} [Insertable M] (target : Target)
    (inserts : Array (Insertable.Insert M)) (limits : InsertLimits := {}) :
    Except InsertError (InsertPlan M) :=
  match target.backend with
  | .postgres => AppFrame.Postgres.Insert.planInsertReturning target inserts limits
  | .sqlite => AppFrame.Sqlite.Insert.planInsertReturning target inserts limits

/-- Plan a batch patch returning `Patchable.Result M`. -/
public def planPatch {M : Type} [Patchable M] (target : Target)
    (patches : Array (Patchable.Patch M)) (limits : PatchLimits := {}) :
    Except PatchError (PatchPlan (Patchable.Result M)) :=
  match target.backend with
  | .postgres => AppFrame.Postgres.Patch.planPatch target patches limits
  | .sqlite => AppFrame.Sqlite.Patch.planPatch target patches limits

/-- Plan a batch patch returning full `M` models via `RETURNING`. -/
public def planPatchReturning {M : Type} [Patchable M] (target : Target)
    (patches : Array (Patchable.Patch M)) (limits : PatchLimits := {}) :
    Except PatchError (PatchPlan M) :=
  match target.backend with
  | .postgres => AppFrame.Postgres.Patch.planPatchReturning target patches limits
  | .sqlite => AppFrame.Sqlite.Patch.planPatchReturning target patches limits

/-- Plan a batch hard delete returning `Deleteable.Key M`. -/
public def planDelete {M : Type} [Deleteable M] (target : Target)
    (items : Array (Deleteable.Delete M)) (limits : DeleteLimits := {}) :
    Except DeleteError (DeletePlan (Deleteable.Key M)) :=
  match target.backend with
  | .postgres => AppFrame.Postgres.Delete.planDelete target items limits
  | .sqlite => AppFrame.Sqlite.Delete.planDelete target items limits

/-- Plan a batch hard delete returning full `M` models via `RETURNING`. -/
public def planDeleteReturning {M : Type} [Deleteable M] (target : Target)
    (items : Array (Deleteable.Delete M)) (limits : DeleteLimits := {}) :
    Except DeleteError (DeletePlan M) :=
  match target.backend with
  | .postgres => AppFrame.Postgres.Delete.planDeleteReturning target items limits
  | .sqlite => AppFrame.Sqlite.Delete.planDeleteReturning target items limits

/-- Plan a batch merge returning `MergeOutcome (Mergeable.Result M)`. -/
public def planMerge {M : Type} [Mergeable M] (target : Target)
    (merges : Array (Mergeable.Merge M)) (limits : MergeLimits := {}) :
    Except MergeError (MergePlan (Mergeable.Result M)) :=
  match target.backend with
  | .postgres => AppFrame.Postgres.Merge.planMerge target merges limits
  | .sqlite => AppFrame.Sqlite.Merge.planMerge target merges limits

/-- Plan a batch merge returning `MergeOutcome M`. -/
public def planMergeReturning {M : Type} [Mergeable M] (target : Target)
    (merges : Array (Mergeable.Merge M)) (limits : MergeLimits := {}) :
    Except MergeError (MergePlan M) :=
  match target.backend with
  | .postgres => AppFrame.Postgres.Merge.planMergeReturning target merges limits
  | .sqlite => AppFrame.Sqlite.Merge.planMergeReturning target merges limits

end AppFrame.Planning

namespace AppFrame.Repository.Queryable

open AppFrame.Sql (PlanError Target)

/-- Plan a `Query M` for full `M` row decoding targeting `target`. -/
public def Query.planModels {M : Type} [Queryable M] (q : Query M)
    (target : Target) (limits : QueryLimits := {}) : Except PlanError (QueryPlan M) :=
  q.planModelsWith target (AppFrame.Planning.selectPlannerFor target) limits

/-- Plan a `Query M` for dynamic `Queryable.Projection M` decoding targeting `target`. -/
public def Query.planProjections {M : Type} [Queryable M] (q : Query M)
    (target : Target) (graph : QueryGraph := QueryGraph.empty) (limits : QueryLimits := {}) :
    Except PlanError (QueryPlan (Queryable.Projection M)) :=
  q.planProjectionsWith target (AppFrame.Planning.selectPlannerFor target)
    (AppFrame.Planning.childPlannerFor target) graph limits

/-- Plan a `Query M` for static DTO projection (`@[projection_of M]`) targeting `target`. -/
public def Query.planInto {M : Type} (Dto : Type) [Queryable M] [QueryProjection M Dto]
    (q : Query M) (target : Target) (limits : QueryLimits := {}) :
    Except PlanError (QueryPlan Dto) :=
  q.planIntoWith Dto target (AppFrame.Planning.selectPlannerFor target)
    (AppFrame.Planning.childPlannerFor target) limits

end AppFrame.Repository.Queryable
