module

public import AppFrame.Sql
public import AppFrame.Repository
public import AppFrame.Dialect

namespace AppFrame.Planning

open AppFrame.Sql
open AppFrame.Repository
open AppFrame.Repository.Queryable
open AppFrame.Repository.Insertable
open AppFrame.Repository.Patchable
open AppFrame.Repository.Deleteable
open AppFrame.Repository.Mergeable

public def emitSchemaStatements (target : Dialect) := target.emitSchemaStatements
public def emitSchema (target : Dialect) := target.emitSchema
public def validateQuerySource (target : Dialect) := target.validateQuerySource

public def validateTableSchema (target : Dialect) (table : TableSchema) : Except PlanError Unit := do
  discard <| target.emitSchemaStatements [table]

public def renderSelect {M : Type} [Queryable M] (q : Query M) (target : Dialect)
    (extraSelectCols : List String := []) (limits : QueryLimits := {})
    (applyDefaultLimit : Bool := true) : Except PlanError Statement :=
  target.renderSelect target.toTarget (Queryable.source M) (Queryable.columns M)
    q.raw extraSelectCols limits applyDefaultLimit

private def decodeAction (row : SqlRow) : Except String MergeAction := do
  MergeAction.fromSqlString (← row.get mergeActionCol)

private def buildInsertPlan {M α : Type} [Insertable M] (target : Dialect)
    (inserts : Array (Insertable.Insert M)) (returningCols : List String)
    (decodeRow : SqlRow → Except String α)
    (limits : InsertLimits) : Except InsertError (InsertPlan α) := do
  AppFrame.Repository.Insertable.checkBatchPreconditions (M := M) inserts limits
  let input : WriteInput InsertColumnSpec := {
    returningCols
    entityName := Insertable.entityName M
    table := Insertable.table M
    defaultResolver := Insertable.defaultResolver M
    columns := Insertable.insertColumns M
  }
  let rows : Array WriteRow := inserts.map fun item => {
    cells := Insertable.encodeRow (M := M) item
  }
  let program ← target.compileInsert target.toTarget input rows
  let count := rows.size
  return { plan := {
    target := target.toTarget
    steps := program.steps
    slots := program.slots
    defaultResolver := input.defaultResolver
    expectedCount := count
    diagnostics? := program.diagnostics?
    decodeResult := fun results => do
      if results.size != count then throw "incorrect number of inserted rows"
      results.mapM fun (_, r) => decodeRow r
  } }

/-- Plan a batch insert returning primary keys (`Insertable.Key M`). -/
public def planInsert {M : Type} [Insertable M]
    (target : Dialect) (inserts : Array (Insertable.Insert M)) (limits : InsertLimits := {}) :
    Except InsertError (InsertPlan (Insertable.Key M)) :=
  buildInsertPlan target inserts (Insertable.table M).primaryKey (Insertable.decodeKey (M := M)) limits

/-- Plan a batch insert returning full `M` models via `RETURNING`. -/
public def planInsertReturning {M : Type} [Insertable M]
    (target : Dialect) (inserts : Array (Insertable.Insert M)) (limits : InsertLimits := {}) :
    Except InsertError (InsertPlan M) :=
  buildInsertPlan target inserts ((Insertable.table M).columns.map (·.name)) (Insertable.decodeRow (M := M)) limits

private def reorderByKeys {α : Type} (expectedKeys : Array String)
    (rows : Array (Option Nat × SqlRow)) (decodeWithKey : SqlRow → Except String (String × α)) :
    Except String (Array α) := do
  let mut byKey : Array (String × α) := Array.mkEmpty rows.size
  for (_, row) in rows do
    let (k, v) ← decodeWithKey row
    if byKey.any (·.1 == k) then
      throw s!"duplicate returned key '{k}'"
    byKey := byKey.push (k, v)
  let mut ordered : Array α := Array.mkEmpty expectedKeys.size
  for ek in expectedKeys do
    match byKey.find? (·.1 == ek) with
    | some (_, v) => ordered := ordered.push v
    | none => throw s!"missing returned row for key '{ek}'"
  return ordered

/-- A dialect may return rows in any order for a keyed write. Decode and check
the keys inside the transaction so a missing or duplicate key aborts the write. -/
private def keyedPlan {Column α : Type} (target : Target) (input : WriteInput Column)
    (program : WriteProgram) (expectedKeys : Array String)
    (decodeWithKey : SqlRow → Except String (String × α)) : WritePlan α where
  target
  steps := program.steps
  slots := program.slots
  defaultResolver := input.defaultResolver
  expectedCount := expectedKeys.size
  diagnostics? := program.diagnostics?
  expectedKeys
  extractRowKey? := some fun row => (·.1) <$> decodeWithKey row
  hasVersionCheck := input.versionColumn.isSome
  decodeResult := fun results => reorderByKeys expectedKeys results decodeWithKey

private def buildPatchPlan {M α : Type} [Patchable M] (target : Dialect)
    (patches : Array (Patchable.Patch M)) (returningCols : List String)
    (decodeWithKey : SqlRow → Except String (String × α))
    (limits : PatchLimits) : Except PatchError (PatchPlan α) := do
  AppFrame.Repository.Patchable.checkBatchPreconditions (M := M) patches limits
  let input : WriteInput PatchColumnSpec := {
    returningCols
    entityName := Patchable.entityName M
    table := Patchable.table M
    defaultResolver := Patchable.defaultResolver M
    columns := Patchable.patchColumns M
    pkColumns := Patchable.pkColumns M
    versionColumn := Patchable.versionColumn M
    guardColumns := Patchable.writeGuardColumns M
  }
  let rows : Array WriteRow := patches.map fun item => {
    cells := Patchable.encodePatchCells (M := M) item
    pk := Patchable.encodePk (M := M) item
    version := Patchable.encodeVersion? (M := M) item
    guards := Patchable.encodeWriteGuards (M := M) item
  }
  let program ← target.compilePatch target.toTarget input rows
  let expectedKeys := patches.map fun item =>
    Patchable.keyToString (M := M) (Patchable.extractKey (M := M) item)
  return {
    plan := keyedPlan (target := target.toTarget) (input := input)
      (program := program) (expectedKeys := expectedKeys) (decodeWithKey := decodeWithKey) }

/-- Plan a batch patch returning `Patchable.Result M`. -/
public def planPatch {M : Type} [Patchable M]
    (target : Dialect) (patches : Array (Patchable.Patch M)) (limits : PatchLimits := {}) :
    Except PatchError (PatchPlan (Patchable.Result M)) :=
  let pkCols := (Patchable.pkColumns M).map (·.1)
  let retCols := match Patchable.versionColumn M with
    | some vc => pkCols ++ [vc]
    | none => pkCols
  buildPatchPlan target patches retCols (fun row => do
    let res ← Patchable.decodeResult (M := M) row
    let k := Patchable.keyToString (M := M) (Patchable.extractKeyFromResult (M := M) res)
    return (k, res)) limits

/-- Plan a batch patch returning full `M` models via `RETURNING`. -/
public def planPatchReturning {M : Type} [Patchable M]
    (target : Dialect) (patches : Array (Patchable.Patch M)) (limits : PatchLimits := {}) :
    Except PatchError (PatchPlan M) :=
  let allCols := (Patchable.table M).columns.map (·.name)
  buildPatchPlan target patches allCols (fun row => do
    let m ← Patchable.decodeRow (M := M) row
    match Patchable.extractKeyFromRow (M := M) m with
    | some k => return (Patchable.keyToString (M := M) k, m)
    | none => throw s!"Could not extract key from patched '{Patchable.entityName M}' row") limits

private def buildDeletePlan {M α : Type} [Deleteable M] (target : Dialect)
    (items : Array (Deleteable.Delete M)) (returningCols : List String)
    (decodeWithKey : SqlRow → Except String (String × α))
    (limits : DeleteLimits) : Except DeleteError (DeletePlan α) := do
  AppFrame.Repository.Deleteable.checkBatchPreconditions (M := M) items limits
  let input : WriteInput Unit := {
    returningCols
    entityName := Deleteable.entityName M
    table := Deleteable.table M
    pkColumns := Deleteable.pkColumns M
    versionColumn := Deleteable.versionColumn M
    guardColumns := Deleteable.writeGuardColumns M
  }
  let rows : Array WriteRow := items.map fun item => {
    pk := Deleteable.encodePk (M := M) item
    version := Deleteable.encodeVersion? (M := M) item
    guards := Deleteable.encodeWriteGuards (M := M) item
  }
  let program ← target.compileDelete target.toTarget input rows
  let expectedKeys := items.map fun item =>
    Deleteable.keyToString (M := M) (Deleteable.extractKey (M := M) item)
  return {
    plan := keyedPlan (target := target.toTarget) (input := input)
      (program := program) (expectedKeys := expectedKeys) (decodeWithKey := decodeWithKey) }

/-- Plan a batch hard delete returning `Deleteable.Key M`. -/
public def planDelete {M : Type} [Deleteable M]
    (target : Dialect) (items : Array (Deleteable.Delete M)) (limits : DeleteLimits := {}) :
    Except DeleteError (DeletePlan (Deleteable.Key M)) :=
  let pkCols := (Deleteable.pkColumns M).map (·.1)
  buildDeletePlan target items pkCols (fun row => do
    let k ← Deleteable.decodeKey (M := M) row
    return (Deleteable.keyToString (M := M) k, k)) limits

/-- Plan a batch hard delete returning full `M` models via `RETURNING`. -/
public def planDeleteReturning {M : Type} [Deleteable M]
    (target : Dialect) (items : Array (Deleteable.Delete M)) (limits : DeleteLimits := {}) :
    Except DeleteError (DeletePlan M) :=
  let allCols := (Deleteable.table M).columns.map (·.name)
  buildDeletePlan target items allCols (fun row => do
    let m ← Deleteable.decodeRow (M := M) row
    match Deleteable.extractKeyFromRow (M := M) m with
    | some k => return (Deleteable.keyToString (M := M) k, m)
    | none => throw s!"Could not extract key from deleted '{Deleteable.entityName M}' row") limits

private def buildMergePlan {M α : Type} [Mergeable M] (target : Dialect)
    (merges : Array (Mergeable.Merge M)) (returningCols : List String)
    (decodeWithKey : SqlRow → Except String (String × MergeOutcome α))
    (limits : MergeLimits) : Except MergeError (MergePlan α) := do
  AppFrame.Repository.Mergeable.checkBatchPreconditions (M := M) merges limits
  let input : WriteInput MergeColumnSpec := {
    returningCols
    entityName := Mergeable.entityName M
    table := Mergeable.table M
    defaultResolver := Mergeable.defaultResolver M
    columns := Mergeable.mergeColumns M
    pkColumns := Mergeable.pkColumns M
    versionColumn := Mergeable.versionColumn M
    guardColumns := Mergeable.separateWriteGuardColumns M
  }
  let rows : Array WriteRow := merges.map fun item => {
    cells := Mergeable.encodeMergeCells (M := M) item
    pk := Mergeable.encodePk (M := M) item
    version := Mergeable.encodeVersion? (M := M) item
    separateGuards := Mergeable.encodeSeparateWriteGuards (M := M) item
  }
  let program ← target.compileMerge target.toTarget input rows
  let expectedKeys := merges.map fun item =>
    Mergeable.keyToString (M := M) (Mergeable.extractKey (M := M) item)
  return {
    plan := keyedPlan (target := target.toTarget) (input := input)
      (program := program) (expectedKeys := expectedKeys) (decodeWithKey := decodeWithKey) }

/-- Plan a batch merge returning `MergeOutcome (Mergeable.Result M)`. -/
public def planMerge {M : Type} [Mergeable M]
    (target : Dialect) (merges : Array (Mergeable.Merge M)) (limits : MergeLimits := {}) :
    Except MergeError (MergePlan (Mergeable.Result M)) :=
  let pkCols := (Mergeable.pkColumns M).map (·.1)
  let retCols := match Mergeable.versionColumn M with
    | some vc => pkCols ++ [vc]
    | none => pkCols
  buildMergePlan target merges retCols (fun row => do
    let action ← decodeAction row
    let res ← Mergeable.decodeResult (M := M) row
    let k := Mergeable.keyToString (M := M) (Mergeable.extractKeyFromResult (M := M) res)
    return (k, { action, value := res })) limits

/-- Plan a batch merge returning `MergeOutcome M`. -/
public def planMergeReturning {M : Type} [Mergeable M]
    (target : Dialect) (merges : Array (Mergeable.Merge M)) (limits : MergeLimits := {}) :
    Except MergeError (MergePlan M) :=
  let allCols := (Mergeable.table M).columns.map (·.name)
  buildMergePlan target merges allCols (fun row => do
    let action ← decodeAction row
    let m ← Mergeable.decodeRow (M := M) row
    match Mergeable.extractKeyFromRow (M := M) m with
    | some k => return (Mergeable.keyToString (M := M) k, { action, value := m })
    | none => throw s!"Could not extract key from merged '{Mergeable.entityName M}' row") limits

end AppFrame.Planning
