module

public import AppFrame.Dialect
public import AppFrame.Postgres.Codec

namespace AppFrame.Postgres.Delete

open AppFrame.Sql
open AppFrame.Repository
open AppFrame.Repository.Deleteable
open AppFrame.Postgres (quoteDmlTable quoteIdent)

private def requireStorage (tableName colName : String) (s : Except String ColumnStorage) :
    Except DeleteError ColumnStorage :=
  s.mapError fun err => .planError (.unsupportedType .postgres tableName colName err)

private def requireStoragePlan (tableName colName : String) (s : Except String ColumnStorage) :
    Except PlanError ColumnStorage :=
  s.mapError fun err => .unsupportedType .postgres tableName colName err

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
  let missingItems := missingOrdinals.filterMap fun idx => items[idx]?
  if missingItems.isEmpty then
    return #[]
  let table := input.table
  let pkCols := input.pkColumns
  let wgCols := input.guardColumns
  if pkCols.isEmpty then
    return #[]
  let tSelectSql := pkCols.map (fun (c, _) => s!"_t.{quoteIdent c}") |> ", ".intercalate
  let resultCols : Array ResultColumn := pkCols.toArray.map fun (c, _) =>
    { alias := c, nullable := false }
  if missingItems.size == 1 then
    let some d := missingItems[0]? | return #[]
    let pkVals := d.pk
    let wgVals := d.guards
    let mut binds : Array Bind := #[]
    let mut whereClauses : Array String := #[]
    for ((col, _), v) in pkCols.zip pkVals.toList do
      if v == .null then
        whereClauses := whereClauses.push s!"_t.{quoteIdent col} IS NULL"
      else
        binds := binds.push (.const v)
        whereClauses := whereClauses.push s!"_t.{quoteIdent col} = ${binds.size}"
    for ((col, _), vOpt) in wgCols.zip wgVals.toList do
      if let some v := vOpt then
        if v == .null then
          whereClauses := whereClauses.push s!"_t.{quoteIdent col} IS NULL"
        else
          binds := binds.push (.const v)
          whereClauses := whereClauses.push s!"_t.{quoteIdent col} = ${binds.size}"
    if binds.size > target.bindBudget then
      throw (.bindBudgetExceeded .postgres binds.size target.bindBudget)
    let whereSql := " AND ".intercalate whereClauses.toList
    return #[{
      sql := s!"SELECT {tSelectSql} FROM {quoteDmlTable table} AS _t WHERE {whereSql}"
      binds
      resultColumns := resultCols
    }]
  else
    let encodedPks := missingItems.map (·.pk)
    let encodedWgs := missingItems.map (·.guards)
    let mut binds : Array Bind := #[]
    let mut unnestArgs : Array String := #[]
    let mut aliasCols : Array String := #[]
    let mut joinPreds : Array String := #[]
    let mut colIdx := 0
    for (col, sqlTy) in pkCols do
      let st ← requireStoragePlan input.entityName col sqlTy
      let pgTy := st.ddlType
      let alias := s!"k_{colIdx}"
      let colVals := encodedPks.map fun row => row[colIdx]?.getD .null
      binds := binds.push (.const (.array colVals (some pgTy)))
      unnestArgs := unnestArgs.push s!"${binds.size}::{pgTy}[]"
      aliasCols := aliasCols.push (quoteIdent alias)
      if colVals.any (· == .null) then
        joinPreds := joinPreds.push s!"_t.{quoteIdent col} IS NOT DISTINCT FROM _v.{quoteIdent alias}"
      else
        joinPreds := joinPreds.push s!"_t.{quoteIdent col} = _v.{quoteIdent alias}"
      colIdx := colIdx + 1
    let mut wgIdx := 0
    for (col, sqlTy) in wgCols do
      let st ← requireStoragePlan input.entityName col sqlTy
      let pgTy := st.ddlType
      let hasPresent := encodedWgs.any fun row => (row[wgIdx]?.join).isSome
      if hasPresent then
        let hasAbsent := encodedWgs.any fun row => (row[wgIdx]?.join).isNone
        let alias := s!"wg_{wgIdx}"
        let colVals := encodedWgs.map fun row => (row[wgIdx]?.join).getD .null
        binds := binds.push (.const (.array colVals (some pgTy)))
        unnestArgs := unnestArgs.push s!"${binds.size}::{pgTy}[]"
        aliasCols := aliasCols.push (quoteIdent alias)
        if hasAbsent then
          joinPreds := joinPreds.push s!"(_v.{quoteIdent alias} IS NULL OR _t.{quoteIdent col} = _v.{quoteIdent alias})"
        else
          joinPreds := joinPreds.push s!"_t.{quoteIdent col} = _v.{quoteIdent alias}"
      wgIdx := wgIdx + 1
    if binds.size > target.bindBudget then
      throw (.bindBudgetExceeded .postgres binds.size target.bindBudget)
    let unnestSql := ", ".intercalate unnestArgs.toList
    let aliasSql := ", ".intercalate aliasCols.toList
    let joinSql := " AND ".intercalate joinPreds.toList
    return #[{
      sql := s!"SELECT {tSelectSql} FROM {quoteDmlTable table} AS _t JOIN unnest({unnestSql}) AS _v({aliasSql}) ON {joinSql}"
      binds
      resultColumns := resultCols
    }]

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

  let resultColumns ← buildResultCols table returningCols
  let mut binds : Array Bind := #[]

  let stmt : Statement ←
    if items.size == 1 then
      let some item := items[0]?
        | throw (.sqlError "empty delete batch")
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
          whereClauses := whereClauses.push s!"{quoteIdent col} = ${binds.size}"
      for ((col, _), vOpt) in wgCols.zip wgVals.toList do
        if let some v := vOpt then
          if v == .null then
            whereClauses := whereClauses.push s!"{quoteIdent col} IS NULL"
          else
            binds := binds.push (.const v)
            whereClauses := whereClauses.push s!"{quoteIdent col} = ${binds.size}"
      if let some vc := versionCol? then
        let some verVal := item.version
          | throw (.sqlError s!"model '{entityName}' is versioned but encodeVersion? returned none")
        binds := binds.push (.const verVal)
        whereClauses := whereClauses.push s!"{quoteIdent vc} = ${binds.size}"

      if binds.size > target.bindBudget then
        throw (.planError (.bindBudgetExceeded .postgres binds.size target.bindBudget))

      let whereSql := " AND ".intercalate whereClauses.toList
      let retSql := returningCols.map quoteIdent |> ", ".intercalate
      pure {
        sql := s!"DELETE FROM {quoteDmlTable table} WHERE {whereSql} RETURNING {retSql}"
        binds
        resultColumns
      }
    else
      let mut encodedPks : Array (Array SqlValue) := Array.mkEmpty items.size
      let mut encodedWgs : Array (Array (Option SqlValue)) := Array.mkEmpty items.size
      for item in items do
        let pkVals := item.pk
        if pkVals.size != pkCols.length then
          throw (.sqlError s!"encoded PK length {pkVals.size} does not match PK column count {pkCols.length}")
        encodedPks := encodedPks.push pkVals
        let wgVals := item.guards
        if wgVals.size != wgCols.length then
          throw (.sqlError s!"encoded write-guard length {wgVals.size} does not match write-guard column count {wgCols.length}")
        encodedWgs := encodedWgs.push wgVals

      let mut unnestArgs : Array String := #[]
      let mut valuesCols : Array String := #[]
      let mut whereClauses : Array String := #[]
      let mut idx := 0
      for (col, sqlTy) in pkCols do
        let st ← requireStorage entityName col sqlTy
        let pgTy := st.ddlType
        let alias := s!"k_{idx}"
        let colVals := encodedPks.map fun row => row[idx]?.getD .null
        binds := binds.push (.const (.array colVals (some pgTy)))
        unnestArgs := unnestArgs.push s!"${binds.size}::{pgTy}[]"
        valuesCols := valuesCols.push (quoteIdent alias)
        if colVals.any (· == .null) then
          whereClauses := whereClauses.push s!"_t.{quoteIdent col} IS NOT DISTINCT FROM _v.{quoteIdent alias}"
        else
          whereClauses := whereClauses.push s!"_t.{quoteIdent col} = _v.{quoteIdent alias}"
        idx := idx + 1

      let mut wgIdx := 0
      for (col, sqlTy) in wgCols do
        let st ← requireStorage entityName col sqlTy
        let pgTy := st.ddlType
        let hasPresent := encodedWgs.any fun row => (row[wgIdx]?.join).isSome
        if hasPresent then
          let hasAbsent := encodedWgs.any fun row => (row[wgIdx]?.join).isNone
          let alias := s!"wg_{wgIdx}"
          let colVals := encodedWgs.map fun row => (row[wgIdx]?.join).getD .null
          binds := binds.push (.const (.array colVals (some pgTy)))
          unnestArgs := unnestArgs.push s!"${binds.size}::{pgTy}[]"
          valuesCols := valuesCols.push (quoteIdent alias)
          if hasAbsent then
            whereClauses := whereClauses.push s!"(_v.{quoteIdent alias} IS NULL OR _t.{quoteIdent col} = _v.{quoteIdent alias})"
          else
            whereClauses := whereClauses.push s!"_t.{quoteIdent col} = _v.{quoteIdent alias}"
        wgIdx := wgIdx + 1

      if let some vc := versionCol? then
        let mut verVals : Array SqlValue := Array.mkEmpty items.size
        for item in items do
          let some verVal := item.version
            | throw (.sqlError s!"model '{entityName}' is versioned but encodeVersion? returned none")
          verVals := verVals.push verVal
        binds := binds.push (.const (.array verVals (some "int8")))
        unnestArgs := unnestArgs.push s!"${binds.size}::int8[]"
        valuesCols := valuesCols.push (quoteIdent "ver")
        whereClauses := whereClauses.push s!"_t.{quoteIdent vc} = _v.{quoteIdent "ver"}"

      if binds.size > target.bindBudget then
        throw (.planError (.bindBudgetExceeded .postgres binds.size target.bindBudget))

      let unnestSql := ", ".intercalate unnestArgs.toList
      let valuesColSql := ", ".intercalate valuesCols.toList
      let whereSql := " AND ".intercalate whereClauses.toList
      let retSql := returningCols.map (fun c => s!"_t.{quoteIdent c}") |> ", ".intercalate
      pure {
        sql := s!"DELETE FROM {quoteDmlTable table} AS _t USING unnest({unnestSql}) AS _v({valuesColSql}) WHERE {whereSql} RETURNING {retSql}"
        binds
        resultColumns
      }

  return {
    steps := #[.statement stmt]
    diagnostics? := if versionCol?.isSome then some (buildDiagnostic input target items) else none
  }

end AppFrame.Postgres.Delete
