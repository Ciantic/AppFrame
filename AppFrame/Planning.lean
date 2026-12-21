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

public def emitSchemaStatements {b : Backend} (target : Dialect b) := target.emitSchemaStatements
public def emitSchema {b : Backend} (target : Dialect b) := target.emitSchema
public def validateQuerySource {b : Backend} (target : Dialect b) := target.validateQuerySource

public def validateTableSchema {b : Backend} (target : Dialect b) (table : TableSchema) :
    Except PlanError Unit := do
  discard <| target.emitSchemaStatements [table]

public def renderSelect {b : Backend} {M : Type} [Queryable b M] (q : Query M) (target : Dialect b)
    (extraSelectCols : List String := []) (limits : QueryLimits := {})
    (applyDefaultLimit : Bool := true) : Except PlanError Statement :=
  target.renderSelect target.toTarget (Queryable.source b M) (Queryable.columns b M)
    q.raw extraSelectCols limits applyDefaultLimit

private def decodeAction (row : SqlRow) : Except String MergeAction :=
  match row.getRaw? mergeActionCol with
  | some (.text s) => MergeAction.fromSqlString s
  | some v => .error s!"column '{mergeActionCol}': expected text, got {v.kindName}"
  | none => .error s!"missing column '{mergeActionCol}'"

private def buildInsertPlan {b : Backend} {M α : Type} [Insertable b M] (target : Dialect b)
    (inserts : Array (Insertable.Insert b M)) (returningCols : List String)
    (decodeRow : SqlRow → Except String α)
    (limits : InsertLimits) : Except InsertError (InsertPlan α) := do
  AppFrame.Repository.Insertable.checkBatchPreconditions (b := b) (M := M) inserts limits
  let input : WriteInput InsertColumnSpec := {
    returningCols
    entityName := Insertable.entityName b M
    table := Insertable.table b M
    defaultResolver := Insertable.defaultResolver b M
    columns := Insertable.insertColumns b M
  }
  let rows : Array WriteRow ← inserts.mapM fun item => do
    let cells ← (Insertable.encodeRow (b := b) (M := M) item).mapError InsertError.sqlError
    return { cells }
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

/-- Plan a batch insert returning primary keys (`Insertable.Key b M`). -/
public def planInsert {b : Backend} {M : Type} [Insertable b M]
    (target : Dialect b) (inserts : Array (Insertable.Insert b M)) (limits : InsertLimits := {}) :
    Except InsertError (InsertPlan (Insertable.Key b M)) :=
  buildInsertPlan target inserts (Insertable.table b M).primaryKey (Insertable.decodeKey (b := b) (M := M)) limits

/-- Plan a batch insert returning full `M` models via `RETURNING`. -/
public def planInsertReturning {b : Backend} {M : Type} [Insertable b M]
    (target : Dialect b) (inserts : Array (Insertable.Insert b M)) (limits : InsertLimits := {}) :
    Except InsertError (InsertPlan M) :=
  buildInsertPlan target inserts ((Insertable.table b M).columns.map (·.name)) (Insertable.decodeRow (b := b) (M := M)) limits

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

private def buildPatchPlan {b : Backend} {M α : Type} [Patchable b M] (target : Dialect b)
    (patches : Array (Patchable.Patch b M)) (returningCols : List String)
    (decodeWithKey : SqlRow → Except String (String × α))
    (limits : PatchLimits) : Except PatchError (PatchPlan α) := do
  AppFrame.Repository.Patchable.checkBatchPreconditions (b := b) (M := M) patches limits
  let input : WriteInput PatchColumnSpec := {
    returningCols
    entityName := Patchable.entityName b M
    table := Patchable.table b M
    defaultResolver := Patchable.defaultResolver b M
    columns := Patchable.patchColumns b M
    pkColumns := Patchable.pkColumns b M
    versionColumn := Patchable.versionColumn b M
    guardColumns := Patchable.writeGuardColumns b M
  }
  let rows : Array WriteRow ← patches.mapM fun item => do
    let cells ← (Patchable.encodePatchCells (b := b) (M := M) item).mapError PatchError.sqlError
    let pk ← (Patchable.encodePk (b := b) (M := M) item).mapError PatchError.sqlError
    let version ← (Patchable.encodeVersion? (b := b) (M := M) item).mapError PatchError.sqlError
    let guards ← (Patchable.encodeWriteGuards (b := b) (M := M) item).mapError PatchError.sqlError
    return { cells, pk, version, guards }
  let program ← target.compilePatch target.toTarget input rows
  let expectedKeys := patches.map fun item =>
    Patchable.keyToString (b := b) (M := M) (Patchable.extractKey (b := b) (M := M) item)
  return {
    plan := keyedPlan (target := target.toTarget) (input := input)
      (program := program) (expectedKeys := expectedKeys) (decodeWithKey := decodeWithKey) }

/-- Plan a batch patch returning `Patchable.Result b M`. -/
public def planPatch {b : Backend} {M : Type} [Patchable b M]
    (target : Dialect b) (patches : Array (Patchable.Patch b M)) (limits : PatchLimits := {}) :
    Except PatchError (PatchPlan (Patchable.Result b M)) :=
  let pkCols := (Patchable.pkColumns b M).map (·.1)
  let retCols := match Patchable.versionColumn b M with
    | some vc => pkCols ++ [vc]
    | none => pkCols
  buildPatchPlan target patches retCols (fun row => do
    let res ← Patchable.decodeResult (b := b) (M := M) row
    let k := Patchable.keyToString (b := b) (M := M) (Patchable.extractKeyFromResult (b := b) (M := M) res)
    return (k, res)) limits

/-- Plan a batch patch returning full `M` models via `RETURNING`. -/
public def planPatchReturning {b : Backend} {M : Type} [Patchable b M]
    (target : Dialect b) (patches : Array (Patchable.Patch b M)) (limits : PatchLimits := {}) :
    Except PatchError (PatchPlan M) :=
  let allCols := (Patchable.table b M).columns.map (·.name)
  buildPatchPlan target patches allCols (fun row => do
    let m ← Patchable.decodeRow (b := b) (M := M) row
    match Patchable.extractKeyFromRow (b := b) (M := M) m with
    | some k => return (Patchable.keyToString (b := b) (M := M) k, m)
    | none => throw s!"Could not extract key from patched '{Patchable.entityName b M}' row") limits

private def buildDeletePlan {b : Backend} {M α : Type} [Deleteable b M] (target : Dialect b)
    (items : Array (Deleteable.Delete b M)) (returningCols : List String)
    (decodeWithKey : SqlRow → Except String (String × α))
    (limits : DeleteLimits) : Except DeleteError (DeletePlan α) := do
  AppFrame.Repository.Deleteable.checkBatchPreconditions (b := b) (M := M) items limits
  let input : WriteInput Unit := {
    returningCols
    entityName := Deleteable.entityName b M
    table := Deleteable.table b M
    pkColumns := Deleteable.pkColumns b M
    versionColumn := Deleteable.versionColumn b M
    guardColumns := Deleteable.writeGuardColumns b M
  }
  let rows : Array WriteRow ← items.mapM fun item => do
    let pk ← (Deleteable.encodePk (b := b) (M := M) item).mapError DeleteError.sqlError
    let version ← (Deleteable.encodeVersion? (b := b) (M := M) item).mapError DeleteError.sqlError
    let guards ← (Deleteable.encodeWriteGuards (b := b) (M := M) item).mapError DeleteError.sqlError
    return { pk, version, guards }
  let program ← target.compileDelete target.toTarget input rows
  let expectedKeys := items.map fun item =>
    Deleteable.keyToString (b := b) (M := M) (Deleteable.extractKey (b := b) (M := M) item)
  return {
    plan := keyedPlan (target := target.toTarget) (input := input)
      (program := program) (expectedKeys := expectedKeys) (decodeWithKey := decodeWithKey) }

/-- Plan a batch hard delete returning `Deleteable.Key b M`. -/
public def planDelete {b : Backend} {M : Type} [Deleteable b M]
    (target : Dialect b) (items : Array (Deleteable.Delete b M)) (limits : DeleteLimits := {}) :
    Except DeleteError (DeletePlan (Deleteable.Key b M)) :=
  let pkCols := (Deleteable.pkColumns b M).map (·.1)
  buildDeletePlan target items pkCols (fun row => do
    let k ← Deleteable.decodeKey (b := b) (M := M) row
    return (Deleteable.keyToString (b := b) (M := M) k, k)) limits

/-- Plan a batch hard delete returning full `M` models via `RETURNING`. -/
public def planDeleteReturning {b : Backend} {M : Type} [Deleteable b M]
    (target : Dialect b) (items : Array (Deleteable.Delete b M)) (limits : DeleteLimits := {}) :
    Except DeleteError (DeletePlan M) :=
  let allCols := (Deleteable.table b M).columns.map (·.name)
  buildDeletePlan target items allCols (fun row => do
    let m ← Deleteable.decodeRow (b := b) (M := M) row
    match Deleteable.extractKeyFromRow (b := b) (M := M) m with
    | some k => return (Deleteable.keyToString (b := b) (M := M) k, m)
    | none => throw s!"Could not extract key from deleted '{Deleteable.entityName b M}' row") limits

private def buildMergePlan {b : Backend} {M α : Type} [Mergeable b M] (target : Dialect b)
    (merges : Array (Mergeable.Merge b M)) (returningCols : List String)
    (decodeWithKey : SqlRow → Except String (String × MergeOutcome α))
    (limits : MergeLimits) : Except MergeError (MergePlan α) := do
  AppFrame.Repository.Mergeable.checkBatchPreconditions (b := b) (M := M) merges limits
  let input : WriteInput MergeColumnSpec := {
    returningCols
    entityName := Mergeable.entityName b M
    table := Mergeable.table b M
    defaultResolver := Mergeable.defaultResolver b M
    columns := Mergeable.mergeColumns b M
    pkColumns := Mergeable.pkColumns b M
    versionColumn := Mergeable.versionColumn b M
    guardColumns := Mergeable.separateWriteGuardColumns b M
  }
  let rows : Array WriteRow ← merges.mapM fun item => do
    let cells ← (Mergeable.encodeMergeCells (b := b) (M := M) item).mapError MergeError.sqlError
    let pk ← (Mergeable.encodePk (b := b) (M := M) item).mapError MergeError.sqlError
    let version ← (Mergeable.encodeVersion? (b := b) (M := M) item).mapError MergeError.sqlError
    let separateGuards ← (Mergeable.encodeSeparateWriteGuards (b := b) (M := M) item).mapError MergeError.sqlError
    return { cells, pk, version, separateGuards }
  let program ← target.compileMerge target.toTarget input rows
  let expectedKeys := merges.map fun item =>
    Mergeable.keyToString (b := b) (M := M) (Mergeable.extractKey (b := b) (M := M) item)
  return {
    plan := keyedPlan (target := target.toTarget) (input := input)
      (program := program) (expectedKeys := expectedKeys) (decodeWithKey := decodeWithKey) }

/-- Plan a batch merge returning `MergeOutcome (Mergeable.Result b M)`. -/
public def planMerge {b : Backend} {M : Type} [Mergeable b M]
    (target : Dialect b) (merges : Array (Mergeable.Merge b M)) (limits : MergeLimits := {}) :
    Except MergeError (MergePlan (Mergeable.Result b M)) :=
  let pkCols := (Mergeable.pkColumns b M).map (·.1)
  let retCols := match Mergeable.versionColumn b M with
    | some vc => pkCols ++ [vc]
    | none => pkCols
  buildMergePlan target merges retCols (fun row => do
    let action ← decodeAction row
    let res ← Mergeable.decodeResult (b := b) (M := M) row
    let k := Mergeable.keyToString (b := b) (M := M) (Mergeable.extractKeyFromResult (b := b) (M := M) res)
    return (k, { action, value := res })) limits

/-- Plan a batch merge returning `MergeOutcome M`. -/
public def planMergeReturning {b : Backend} {M : Type} [Mergeable b M]
    (target : Dialect b) (merges : Array (Mergeable.Merge b M)) (limits : MergeLimits := {}) :
    Except MergeError (MergePlan M) :=
  let allCols := (Mergeable.table b M).columns.map (·.name)
  buildMergePlan target merges allCols (fun row => do
    let action ← decodeAction row
    let m ← Mergeable.decodeRow (b := b) (M := M) row
    match Mergeable.extractKeyFromRow (b := b) (M := M) m with
    | some k => return (Mergeable.keyToString (b := b) (M := M) k, { action, value := m })
    | none => throw s!"Could not extract key from merged '{Mergeable.entityName b M}' row") limits

end AppFrame.Planning
