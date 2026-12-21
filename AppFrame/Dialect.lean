module

public import AppFrame.Sql
public import AppFrame.Repository.Insertable.Contract
public import AppFrame.Repository.Patchable.Contract
public import AppFrame.Repository.Deleteable.Contract
public import AppFrame.Repository.Mergeable.Contract
public import AppFrame.Repository.Queryable.Contract

namespace AppFrame.Sql

open AppFrame.Repository
open AppFrame.Repository.Queryable
open AppFrame.Repository.Insertable
open AppFrame.Repository.Patchable
open AppFrame.Repository.Deleteable
open AppFrame.Repository.Mergeable

/-- A validated batch encoded by the repository before dialect-specific lowering. -/
public structure WriteInput (Column : Type) where
  entityName : String
  table : TableSchema
  defaultResolver : DefaultResolver := emptyDefaultResolver
  pkColumns : List (String × Except String ColumnStorage) := []
  guardColumns : List (String × Except String ColumnStorage) := []
  versionColumn : Option String := none
  columns : List Column := []
  returningCols : List String

/-- Logical/storage values in input column order. An omitted cell is distinct from an explicit
SQL null. Patch and delete guards can be absent, while merge supplies every separate guard. -/
public structure WriteRow where
  pk : Array SqlValue := #[]
  guards : Array (Option SqlValue) := #[]
  separateGuards : Array SqlValue := #[]
  version : Option SqlValue := none
  cells : Array (Option SqlValue) := #[]

/-- The dialect chooses statements and generated binds. The repository owns typed results. -/
public structure WriteProgram where
  slots : Array GenSlot := #[]
  steps : Array WriteStep
  diagnostics? : Option DiagnosticFactory := none

/-- A pure SQL compiler indexed by backend `b`. Callbacks receive the active target so they can respect
per-connection bind limits. Each write compiler sees the entire validated batch and
owns its statement strategy, including diagnostics and generated parameters. -/
public structure Dialect (b : Backend) where
  bindBudget : Nat
  emitSchemaStatements : List TableSchema → Except PlanError (List String)
  emitSchema : List TableSchema → Except PlanError String
  validateQuerySource : QuerySource → List ColMeta → Except PlanError Unit
  renderSelect : Target → QuerySource → List ColMeta → RawQuery → List String → QueryLimits → Bool → Except PlanError Statement
  childPlanner : Target → ChildPlanner
  encodeTimestamp : Std.Time.Timestamp → Except String SqlValue
  encodeUuid : String → SqlValue
  compileInsert : Target → WriteInput InsertColumnSpec → Array WriteRow → Except InsertError WriteProgram
  compilePatch : Target → WriteInput PatchColumnSpec → Array WriteRow → Except PatchError WriteProgram
  compileDelete : Target → WriteInput Unit → Array WriteRow → Except DeleteError WriteProgram
  compileMerge : Target → WriteInput MergeColumnSpec → Array WriteRow → Except MergeError WriteProgram

public def Dialect.backend {b : Backend} (_d : Dialect b) : Backend := b

public def Dialect.toTarget {b : Backend} (d : Dialect b) : Target :=
  { backend := b, bindBudget := d.bindBudget }

public def Dialect.selectPlanner {b : Backend} (d : Dialect b) : SelectPlanner :=
  fun source cols q extra limits => d.renderSelect d.toTarget source cols q extra limits true

end AppFrame.Sql

namespace AppFrame

/-- Select the planning dialect without importing concrete adapters into core. -/
public class DatabaseDialect (backend : Sql.Backend) where
  dialect : Sql.Dialect backend
  defaultSchema : Option String := none

end AppFrame
