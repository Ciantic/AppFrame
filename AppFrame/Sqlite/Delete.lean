module

public import AppFrame.Dialect
public import AppFrame.Sqlite.Codec

namespace AppFrame.Sqlite.Delete

open AppFrame.Sql
open AppFrame.Repository
open AppFrame.Repository.Deleteable
open AppFrame.Sqlite (quoteIdent quoteTable)

private def requireStorage (tableName colName : String) (s : Except String ColumnStorage) :
    Except DeleteError ColumnStorage :=
  s.mapError fun err => .planError (.unsupportedType .sqlite tableName colName err)

private def buildResultCols (table : TableSchema) (returningCols : List String) :
    Except DeleteError (Array ResultColumn) := do
  let mut out : Array ResultColumn := Array.mkEmpty returningCols.length
  for name in returningCols do
    let some col := table.columns.find? (·.name == name)
      | throw (.sqlError s!"unknown RETURNING column '{name}'")
    out := out.push { alias := col.name, nullable := col.nullable }
  return out

private def buildDiagnostic (input : WriteInput Unit)
    (target : Target) (items : Array WriteRow) (missingOrdinals : Array Nat) :
    Except PlanError (Array Statement) := do
  let table := input.table
  let tblIdent ← quoteTable table
  let pkCols := input.pkColumns
  let wgCols := input.guardColumns
  if pkCols.isEmpty then
    return #[]
  let selectSql := pkCols.map (fun (c, _) => quoteIdent c) |> ", ".intercalate
  let resultCols : Array ResultColumn := pkCols.toArray.map fun (c, _) =>
    { alias := c, nullable := false }

  let mut stmts : Array Statement := #[]
  for idx in missingOrdinals do
    if let some d := items[idx]? then
      let pkVals := d.pk
      let wgVals := d.guards
      let mut binds : Array Bind := #[]
      let mut whereClauses : Array String := #[]
      for ((col, _), v) in pkCols.zip pkVals.toList do
        if v == .null then
          whereClauses := whereClauses.push s!"{quoteIdent col} IS NULL"
        else
          binds := binds.push (.const v)
          whereClauses := whereClauses.push s!"{quoteIdent col} = ?"
      for ((col, _), vOpt) in wgCols.zip wgVals.toList do
        if let some v := vOpt then
          if v == .null then
            whereClauses := whereClauses.push s!"{quoteIdent col} IS NULL"
          else
            binds := binds.push (.const v)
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

public def compileDelete (target : Target) (input : WriteInput Unit)
    (items : Array WriteRow) : Except DeleteError WriteProgram := do
  let returningCols := input.returningCols
  let table := input.table
  let pkCols := input.pkColumns
  let wgCols := input.guardColumns
  let versionCol? := input.versionColumn
  let entityName := input.entityName
  if pkCols.isEmpty then
    throw (.sqlError s!"model '{entityName}' has no primary key columns")
  if returningCols.isEmpty then
    throw (.sqlError s!"model '{entityName}' has no RETURNING columns")

  let tblIdent ← match quoteTable table with
    | .ok t => pure t
    | .error pe => throw (.planError pe)

  for tc in table.columns do
    let _ ← requireStorage entityName tc.name tc.storage

  let resultColumns ← buildResultCols table returningCols
  let retSql := returningCols.map quoteIdent |> ", ".intercalate

  let mut steps : Array WriteStep := Array.mkEmpty items.size
  for rowIdx in [:items.size] do
    let some item := items[rowIdx]?
      | throw (.sqlError "delete row index out of bounds")
    let pkVals := item.pk
    if pkVals.size != pkCols.length then
      throw (.sqlError s!"encoded PK length {pkVals.size} does not match PK column count {pkCols.length}")
    let wgVals := item.guards
    if wgVals.size != wgCols.length then
      throw (.sqlError s!"encoded write-guard length {wgVals.size} does not match write-guard column count {wgCols.length}")

    let mut binds : Array Bind := #[]
    let mut whereClauses : Array String := #[]
    for ((col, _), v) in pkCols.zip pkVals.toList do
      if v == .null then
        whereClauses := whereClauses.push s!"{quoteIdent col} IS NULL"
      else
        binds := binds.push (.const v)
        whereClauses := whereClauses.push s!"{quoteIdent col} = ?"
    for ((col, _), vOpt) in wgCols.zip wgVals.toList do
      if let some v := vOpt then
        if v == .null then
          whereClauses := whereClauses.push s!"{quoteIdent col} IS NULL"
        else
          binds := binds.push (.const v)
          whereClauses := whereClauses.push s!"{quoteIdent col} = ?"
    if let some vc := versionCol? then
      let some verVal := item.version
        | throw (.sqlError s!"model '{entityName}' is versioned but encodeVersion? returned none")
      binds := binds.push (.const verVal)
      whereClauses := whereClauses.push s!"{quoteIdent vc} = ?"

    if binds.size > target.bindBudget then
      throw (.planError (.bindBudgetExceeded .sqlite binds.size target.bindBudget))

    let whereSql := " AND ".intercalate whereClauses.toList
    let sql := s!"DELETE FROM {tblIdent} WHERE {whereSql} RETURNING {retSql}"
    steps := steps.push (.statement { sql, binds, resultColumns } (rowIndex? := some rowIdx))

  return {
    steps
    diagnostics? := if versionCol?.isSome then some (buildDiagnostic input target items) else none
  }

end AppFrame.Sqlite.Delete
