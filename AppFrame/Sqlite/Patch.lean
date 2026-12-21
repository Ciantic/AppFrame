module

public import AppFrame.Dialect
public import AppFrame.Sqlite.Codec
public import AppFrame.Sqlite.Defaults

namespace AppFrame.Sqlite.Patch

open AppFrame.Sql
open AppFrame.Repository
open AppFrame.Repository.Patchable
open AppFrame.Sqlite (quoteIdent quoteTable)

private def requireStorage (tableName colName : String) (s : Except String ColumnStorage) :
    Except PatchError ColumnStorage :=
  s.mapError fun err => .planError (.unsupportedType .sqlite tableName colName err)

private def buildResultCols (table : TableSchema) (returningCols : List String) :
    Except PatchError (Array ResultColumn) := do
  let mut out : Array ResultColumn := Array.mkEmpty returningCols.length
  for name in returningCols do
    let some col := table.columns.find? (·.name == name)
      | throw (.sqlError s!"unknown RETURNING column '{name}'")
    out := out.push { alias := col.name, nullable := col.nullable }
  return out

private def buildDiagnostic (input : WriteInput PatchColumnSpec)
    (target : Target) (patches : Array WriteRow) (missingOrdinals : Array Nat) :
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
    if let some p := patches[idx]? then
      let pkVals := p.pk
      let wgVals := p.guards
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

public def compilePatch (target : Target) (input : WriteInput PatchColumnSpec)
    (patches : Array WriteRow) : Except PatchError WriteProgram := do
  let returningCols := input.returningCols
  let table := input.table
  let pkCols := input.pkColumns
  let wgCols := input.guardColumns
  let patchCols := input.columns
  let versionCol? := input.versionColumn
  let entityName := input.entityName
  let resolver := input.defaultResolver
  if pkCols.isEmpty then
    throw (.sqlError s!"model '{entityName}' has no primary key columns")
  if patchCols.isEmpty then
    throw (.sqlError s!"model '{entityName}' has no patchable columns")
  if returningCols.isEmpty then
    throw (.sqlError s!"model '{entityName}' has no RETURNING columns")

  let tblIdent ← match quoteTable table with
    | .ok t => pure t
    | .error pe => throw (.planError pe)

  for tc in table.columns do
    let _ ← requireStorage entityName tc.name tc.storage

  -- Resolve UpdatedAt defaults for SQLite upfront
  let mut resolvedDefaults : Array (Option Defaults.SqliteDefault) := Array.mkEmpty patchCols.length
  for spec in patchCols do
    if spec.isUpdatedAt then
      match spec.defaultSpec with
      | some dspec =>
        match Defaults.resolve entityName spec.name dspec with
        | .ok sqDef =>
          if let .appGen (.app _) := sqDef then
            if (resolver spec.colIndex).isNone then
              throw (.planError (.invalidPlan
                s!"missing runtime default resolver for {entityName}.{spec.name} on SQLite"))
          resolvedDefaults := resolvedDefaults.push (some sqDef)
        | .error pe => throw (.planError pe)
      | none =>
        resolvedDefaults := resolvedDefaults.push none
    else
      resolvedDefaults := resolvedDefaults.push none

  let resultColumns ← buildResultCols table returningCols
  let retSql := returningCols.map quoteIdent |> ", ".intercalate

  let mut slots : Array GenSlot := #[]
  let mut steps : Array WriteStep := Array.mkEmpty patches.size

  for rowIdx in [:patches.size] do
    let some item := patches[rowIdx]?
      | throw (.sqlError "patch row index out of bounds")
    let encoded := item.cells
    if encoded.size != patchCols.length then
      throw (.sqlError s!"encoded patch length {encoded.size} does not match patch column count {patchCols.length}")

    let mut setClauses : Array String := #[]
    let mut binds : Array Bind := #[]

    for colIdx in [:patchCols.length] do
      let some spec := patchCols[colIdx]?
        | throw (.sqlError "patch column index out of bounds")
      match encoded[colIdx]! with
      | some v =>
        binds := binds.push (.const v)
        setClauses := setClauses.push s!"{quoteIdent spec.name} = ?"
      | none =>
        if spec.isUpdatedAt then
          match resolvedDefaults[colIdx]! with
          | some (.sqlExpr expr) =>
            setClauses := setClauses.push s!"{quoteIdent spec.name} = {expr}"
          | some (.rawSqlExpr expr) =>
            setClauses := setClauses.push s!"{quoteIdent spec.name} = ({expr})"
          | some (.appGen src) =>
            let slotIdx := slots.size
            slots := slots.push {
              rowIndex := rowIdx
              colIndex := spec.colIndex
              modelName := entityName
              fieldName := spec.name
              source := src
            }
            binds := binds.push (.slot slotIdx s!"{entityName}.{spec.name}")
            setClauses := setClauses.push s!"{quoteIdent spec.name} = ?"
          | none => pure ()

    if let some vc := versionCol? then
      setClauses := setClauses.push s!"{quoteIdent vc} = {quoteIdent vc} + 1"

    let pkVals := item.pk
    if pkVals.size != pkCols.length then
      throw (.sqlError s!"encoded PK length {pkVals.size} does not match PK column count {pkCols.length}")
    let wgVals := item.guards
    if wgVals.size != wgCols.length then
      throw (.sqlError s!"encoded write-guard length {wgVals.size} does not match write-guard column count {wgCols.length}")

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

    let setSql := ", ".intercalate setClauses.toList
    let whereSql := " AND ".intercalate whereClauses.toList
    let sql := s!"UPDATE {tblIdent} SET {setSql} WHERE {whereSql} RETURNING {retSql}"
    steps := steps.push (.statement { sql, binds, resultColumns } (rowIndex? := some rowIdx))

  return {
    steps
    slots
    diagnostics? := if versionCol?.isSome then some (buildDiagnostic input target patches) else none
  }

end AppFrame.Sqlite.Patch
