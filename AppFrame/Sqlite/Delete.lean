module

public import AppFrame.Sql
public import AppFrame.Repository.Plan
public import AppFrame.Repository.Deleteable.Core
public import AppFrame.Sqlite.Codec

namespace AppFrame.Sqlite.Delete

open AppFrame.Sql
open AppFrame.Repository
open AppFrame.Repository.Deleteable
open AppFrame.Sqlite (encodeStorageValue physicalType quoteIdent quoteTable)

private def buildResultCols (table : TableSchema) (returningCols : List String) :
    Except DeleteError (Array ResultColumn) := do
  let mut out : Array ResultColumn := Array.mkEmpty returningCols.length
  for name in returningCols do
    let some col := table.columns.find? (·.name == name)
      | throw (.sqlError s!"unknown RETURNING column '{name}'")
    out := out.push { alias := col.name, sqlType := col.sqlType, nullable := col.nullable }
  return out

private def buildDiagnostic {M : Type} [Deleteable M]
    (target : Target) (items : Array (Deleteable.Delete M)) (missingOrdinals : Array Nat) :
    Except PlanError (Array Statement) := do
  let table := Deleteable.table M
  let tblIdent ← quoteTable table
  let pkCols := Deleteable.pkColumns M
  let wgCols := Deleteable.writeGuardColumns M
  if pkCols.isEmpty then
    return #[]
  let selectSql := pkCols.map (fun (c, _) => quoteIdent c) |> ", ".intercalate
  let resultCols : Array ResultColumn := pkCols.toArray.map fun (c, ty) =>
    { alias := c, sqlType := ty, nullable := false }

  let mut stmts : Array Statement := #[]
  for idx in missingOrdinals do
    if let some d := items[idx]? then
      let pkVals := Deleteable.encodePk (M := M) d
      let wgVals := Deleteable.encodeWriteGuards (M := M) d
      let mut binds : Array Bind := #[]
      let mut whereClauses : Array String := #[]
      for ((col, ty), v) in pkCols.zip pkVals.toList do
        if v == .null then
          whereClauses := whereClauses.push s!"{quoteIdent col} IS NULL"
        else
          let enc ← match encodeStorageValue v (some ty) with
            | .ok sv => pure sv
            | .error err => throw (.invalidPlan err)
          binds := binds.push (.const enc)
          whereClauses := whereClauses.push s!"{quoteIdent col} = ?"
      for ((col, ty), vOpt) in wgCols.zip wgVals.toList do
        if let some v := vOpt then
          if v == .null then
            whereClauses := whereClauses.push s!"{quoteIdent col} IS NULL"
          else
            let enc ← match encodeStorageValue v (some ty) with
              | .ok sv => pure sv
              | .error err => throw (.invalidPlan err)
            binds := binds.push (.const enc)
            whereClauses := whereClauses.push s!"{quoteIdent col} = ?"
      if binds.size > target.bindBudget then
        throw (.bindBudgetExceeded .sqlite binds.size target.bindBudget)
      let whereSql := " AND ".intercalate whereClauses.toList
      stmts := stmts.push {
        sql := s!"SELECT {selectSql} FROM {tblIdent} WHERE {whereSql}"
        binds
        resultColumns := resultCols
      }
  return stmts

private def reorderByKeys {α : Type} (expectedKeys : Array String)
    (rows : Array (Option Nat × SqlRow)) (decodeWithKey : SqlRow → Except String (String × α)) :
    Except String (Array α) := do
  let mut byKey : Array (String × α) := Array.mkEmpty rows.size
  for (_, row) in rows do
    let (k, v) ← decodeWithKey row
    if byKey.any (·.1 == k) then
      throw s!"duplicate returned key '{k}' from delete"
    byKey := byKey.push (k, v)
  let mut ordered : Array α := Array.mkEmpty expectedKeys.size
  for ek in expectedKeys do
    match byKey.find? (·.1 == ek) with
    | some (_, v) => ordered := ordered.push v
    | none => throw s!"missing returned row for key '{ek}'"
  return ordered

private def buildDeletePlan {M α : Type} [Deleteable M]
    (target : Target)
    (items : Array (Deleteable.Delete M))
    (returningCols : List String)
    (decodeWithKey : SqlRow → Except String (String × α))
    (limits : DeleteLimits := {}) : Except DeleteError (DeletePlan α) := do
  checkBatchPreconditions (M := M) items limits
  let table := Deleteable.table M
  let pkCols := Deleteable.pkColumns M
  let wgCols := Deleteable.writeGuardColumns M
  let versionCol? := Deleteable.versionColumn M
  let entityName := Deleteable.entityName M
  if pkCols.isEmpty then
    throw (.sqlError s!"model '{entityName}' has no primary key columns")
  if returningCols.isEmpty then
    throw (.sqlError s!"model '{entityName}' has no RETURNING columns")

  let tblIdent ← match quoteTable table with
    | .ok t => pure t
    | .error pe => throw (.planError pe)

  for tc in table.columns do
    if let .error pe := physicalType entityName tc.name tc.sqlType then
      throw (.planError pe)

  let resultColumns ← buildResultCols table returningCols
  let retSql := returningCols.map quoteIdent |> ", ".intercalate

  let mut steps : Array WriteStep := Array.mkEmpty items.size
  for rowIdx in [:items.size] do
    let some item := items[rowIdx]?
      | throw (.sqlError "delete row index out of bounds")
    let pkVals := Deleteable.encodePk (M := M) item
    if pkVals.size != pkCols.length then
      throw (.sqlError s!"encoded PK length {pkVals.size} does not match PK column count {pkCols.length}")
    let wgVals := Deleteable.encodeWriteGuards (M := M) item
    if wgVals.size != wgCols.length then
      throw (.sqlError s!"encoded write-guard length {wgVals.size} does not match write-guard column count {wgCols.length}")

    let mut binds : Array Bind := #[]
    let mut whereClauses : Array String := #[]
    for ((col, ty), v) in pkCols.zip pkVals.toList do
      if v == .null then
        whereClauses := whereClauses.push s!"{quoteIdent col} IS NULL"
      else
        let enc ← match encodeStorageValue v (some ty) with
          | .ok sv => pure sv
          | .error err => throw (.sqlError err)
        binds := binds.push (.const enc)
        whereClauses := whereClauses.push s!"{quoteIdent col} = ?"
    for ((col, ty), vOpt) in wgCols.zip wgVals.toList do
      if let some v := vOpt then
        if v == .null then
          whereClauses := whereClauses.push s!"{quoteIdent col} IS NULL"
        else
          let enc ← match encodeStorageValue v (some ty) with
            | .ok sv => pure sv
            | .error err => throw (.sqlError err)
          binds := binds.push (.const enc)
          whereClauses := whereClauses.push s!"{quoteIdent col} = ?"
    if let some vc := versionCol? then
      let some verVal := Deleteable.encodeVersion? (M := M) item
        | throw (.sqlError s!"model '{entityName}' is versioned but encodeVersion? returned none")
      let enc ← match encodeStorageValue verVal (some .int64) with
        | .ok sv => pure sv
        | .error err => throw (.sqlError err)
      binds := binds.push (.const enc)
      whereClauses := whereClauses.push s!"{quoteIdent vc} = ?"

    if binds.size > target.bindBudget then
      throw (.planError (.bindBudgetExceeded .sqlite binds.size target.bindBudget))

    let whereSql := " AND ".intercalate whereClauses.toList
    let sql := s!"DELETE FROM {tblIdent} WHERE {whereSql} RETURNING {retSql}"
    steps := steps.push (.statement { sql, binds, resultColumns } (rowIndex? := some rowIdx))

  let expectedKeys := items.map fun d =>
    Deleteable.keyToString (M := M) (Deleteable.extractKey (M := M) d)
  let isVersioned := versionCol?.isSome

  return {
    plan := {
      target
      steps
      expectedCount := items.size
      expectedKeys
      extractRowKey? := some fun row => (·.1) <$> decodeWithKey row
      hasVersionCheck := isVersioned
      diagnostics? := if isVersioned then some (buildDiagnostic (M := M) target items) else none
      decodeResult := fun rows => reorderByKeys expectedKeys rows decodeWithKey
    }
  }

/-- Plan a SQLite batch hard delete returning `Deleteable.Key M`. -/
public def planDelete {M : Type} [Deleteable M]
    (target : Target) (items : Array (Deleteable.Delete M)) (limits : DeleteLimits := {}) :
    Except DeleteError (DeletePlan (Deleteable.Key M)) :=
  let pkCols := (Deleteable.pkColumns M).map (·.1)
  buildDeletePlan target items pkCols (fun row => do
    let k ← Deleteable.decodeKey (M := M) row
    return (Deleteable.keyToString (M := M) k, k)) limits

/-- Plan a SQLite batch hard delete returning full `M` models via `RETURNING`. -/
public def planDeleteReturning {M : Type} [Deleteable M]
    (target : Target) (items : Array (Deleteable.Delete M)) (limits : DeleteLimits := {}) :
    Except DeleteError (DeletePlan M) :=
  let allCols := (Deleteable.table M).columns.map (·.name)
  buildDeletePlan target items allCols (fun row => do
    let m ← Deleteable.decodeRow (M := M) row
    match Deleteable.extractKeyFromRow (M := M) m with
    | some k => return (Deleteable.keyToString (M := M) k, m)
    | none => throw s!"Could not extract key from deleted '{Deleteable.entityName M}' row") limits

end AppFrame.Sqlite.Delete
