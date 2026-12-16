module

public import AppFrame.Postgres
public import AppFrame.Repository.Deleteable.Core

namespace AppFrame.Repository.Deleteable

open AppFrame.Postgres (PgTypeKind SqlValue TableSchema)

/-- Quote a PostgreSQL identifier with double quotes, escaping embedded quotes. -/
public def quoteIdent (ident : String) : String :=
  "\"" ++ ident.replace "\"" "\"\"" ++ "\""

private def quoteTable (table : TableSchema) : String :=
  if table.schemaName == "public" || table.schemaName.isEmpty then
    quoteIdent table.name
  else
    s!"{quoteIdent table.schemaName}.{quoteIdent table.name}"

/-- Validate batch preconditions (non-empty, `maxBatchSize`, and no duplicate primary keys). -/
public def checkBatchPreconditions {M : Type} [Deleteable M]
    (items : Array (Deleteable.Delete M)) (limits : DeleteLimits := {}) :
    Except DeleteError Unit := do
  if items.isEmpty then
    throw .emptyBatch
  if items.size > limits.maxBatchSize then
    throw (.batchTooLarge items.size limits.maxBatchSize)
  let mut seen : Array (Deleteable.Key M) := #[]
  for item in items do
    let k := Deleteable.extractKey (M := M) item
    if seen.contains k then
      throw (.duplicateKey (Deleteable.keyToString (M := M) k))
    seen := seen.push k

private def renderDiagnosticSelect {M : Type} [Deleteable M]
    (items : Array (Deleteable.Delete M)) (missingKeyStrs : Array String) :
    Option DeleteRenderedSql := do
  let missingItems := items.filter fun d =>
    let kStr := Deleteable.keyToString (M := M) (Deleteable.extractKey (M := M) d)
    missingKeyStrs.contains kStr
  if missingItems.isEmpty then
    none
  let table := Deleteable.table M
  let pkCols := Deleteable.pkColumns M
  let wgCols := Deleteable.writeGuardColumns M
  if pkCols.isEmpty then
    none
  let tSelectSql := pkCols.map (fun (c, _) => s!"_t.{quoteIdent c}") |> ", ".intercalate
  if missingItems.size == 1 then
    let d ← missingItems[0]?
    let pkVals := Deleteable.encodePk (M := M) d
    let wgVals := Deleteable.encodeWriteGuards (M := M) d
    let mut params : Array SqlValue := #[]
    let mut whereClauses : Array String := #[]
    for ((col, _), v) in pkCols.zip pkVals.toList do
      if v == .null then
        whereClauses := whereClauses.push s!"_t.{quoteIdent col} IS NULL"
      else
        params := params.push v
        whereClauses := whereClauses.push s!"_t.{quoteIdent col} = ${params.size}"
    for ((col, _), vOpt) in wgCols.zip wgVals.toList do
      if let some v := vOpt then
        if v == .null then
          whereClauses := whereClauses.push s!"_t.{quoteIdent col} IS NULL"
        else
          params := params.push v
          whereClauses := whereClauses.push s!"_t.{quoteIdent col} = ${params.size}"
    let whereSql := " AND ".intercalate whereClauses.toList
    return {
      sql := s!"SELECT {tSelectSql} FROM {quoteTable table} AS _t WHERE {whereSql}"
      params
    }
  else
    let encodedPks := missingItems.map (Deleteable.encodePk (M := M))
    let encodedWgs := missingItems.map (Deleteable.encodeWriteGuards (M := M))
    let mut params : Array SqlValue := #[]
    let mut unnestArgs : Array String := #[]
    let mut aliasCols : Array String := #[]
    let mut joinPreds : Array String := #[]
    let mut colIdx := 0
    for (col, pgTy) in pkCols do
      let alias := s!"k_{colIdx}"
      let colVals := encodedPks.map fun row => row[colIdx]?.getD .null
      params := params.push (.array colVals (some pgTy))
      unnestArgs := unnestArgs.push s!"${params.size}::{pgTy.toSql}[]"
      aliasCols := aliasCols.push (quoteIdent alias)
      if colVals.any (· == .null) then
        joinPreds := joinPreds.push s!"_t.{quoteIdent col} IS NOT DISTINCT FROM _v.{quoteIdent alias}"
      else
        joinPreds := joinPreds.push s!"_t.{quoteIdent col} = _v.{quoteIdent alias}"
      colIdx := colIdx + 1
    let mut wgIdx := 0
    for (col, pgTy) in wgCols do
      let hasPresent := encodedWgs.any fun row => (row[wgIdx]?.join).isSome
      if hasPresent then
        let hasAbsent := encodedWgs.any fun row => (row[wgIdx]?.join).isNone
        let alias := s!"wg_{wgIdx}"
        let colVals := encodedWgs.map fun row => (row[wgIdx]?.join).getD .null
        params := params.push (.array colVals (some pgTy))
        unnestArgs := unnestArgs.push s!"${params.size}::{pgTy.toSql}[]"
        aliasCols := aliasCols.push (quoteIdent alias)
        if hasAbsent then
          joinPreds := joinPreds.push s!"(_v.{quoteIdent alias} IS NULL OR _t.{quoteIdent col} = _v.{quoteIdent alias})"
        else
          joinPreds := joinPreds.push s!"_t.{quoteIdent col} = _v.{quoteIdent alias}"
      wgIdx := wgIdx + 1
    let unnestSql := ", ".intercalate unnestArgs.toList
    let aliasSql := ", ".intercalate aliasCols.toList
    let joinSql := " AND ".intercalate joinPreds.toList
    return {
      sql := s!"SELECT {tSelectSql} FROM {quoteTable table} AS _t JOIN unnest({unnestSql}) AS _v({aliasSql}) ON {joinSql}"
      params
    }

/-- Render a parameterized PostgreSQL `DELETE ... RETURNING ...` statement.
Single-row deletes emit `DELETE FROM ... WHERE ... RETURNING ...`;
multi-row deletes emit `DELETE FROM ... AS _t USING unnest(...) AS _v(...) WHERE ... RETURNING _t....`
binding one typed column array per identity/version column.
Soft-delete columns (`deletedAt`) are intentionally ignored. -/
public def renderDelete {M : Type} [Deleteable M]
    (items : Array (Deleteable.Delete M))
    (returningCols : List String)
    (limits : DeleteLimits := {}) : Except DeleteError DeleteRenderedSql := do
  checkBatchPreconditions (M := M) items limits
  let table := Deleteable.table M
  let pkCols := Deleteable.pkColumns M
  let wgCols := Deleteable.writeGuardColumns M
  let versionCol? := Deleteable.versionColumn M
  if pkCols.isEmpty then
    throw (.sqlError s!"model '{Deleteable.entityName M}' has no primary key columns")
  if returningCols.isEmpty then
    throw (.sqlError s!"model '{Deleteable.entityName M}' has no RETURNING columns")

  let mut params : Array SqlValue := #[]

  if items.size == 1 then
    let some item := items[0]?
      | throw (.sqlError "empty delete batch")
    let pkVals := Deleteable.encodePk (M := M) item
    if pkVals.size != pkCols.length then
      throw (.sqlError s!"encoded PK length {pkVals.size} does not match PK column count {pkCols.length}")
    let wgVals := Deleteable.encodeWriteGuards (M := M) item
    if wgVals.size != wgCols.length then
      throw (.sqlError s!"encoded write-guard length {wgVals.size} does not match write-guard column count {wgCols.length}")
    let mut whereClauses : Array String := #[]
    for ((col, _), v) in pkCols.zip pkVals.toList do
      if v == .null then
        whereClauses := whereClauses.push s!"{quoteIdent col} IS NULL"
      else
        params := params.push v
        if params.size > 65535 then
          throw (.sqlError "delete exceeds PostgreSQL 65535 bind-parameter limit")
        whereClauses := whereClauses.push s!"{quoteIdent col} = ${params.size}"
    for ((col, _), vOpt) in wgCols.zip wgVals.toList do
      if let some v := vOpt then
        if v == .null then
          whereClauses := whereClauses.push s!"{quoteIdent col} IS NULL"
        else
          params := params.push v
          if params.size > 65535 then
            throw (.sqlError "delete exceeds PostgreSQL 65535 bind-parameter limit")
          whereClauses := whereClauses.push s!"{quoteIdent col} = ${params.size}"
    if let some vc := versionCol? then
      let some verVal := Deleteable.encodeVersion? (M := M) item
        | throw (.sqlError s!"model '{Deleteable.entityName M}' is versioned but encodeVersion? returned none")
      params := params.push verVal
      if params.size > 65535 then
        throw (.sqlError "delete exceeds PostgreSQL 65535 bind-parameter limit")
      whereClauses := whereClauses.push s!"{quoteIdent vc} = ${params.size}"

    let whereSql := " AND ".intercalate whereClauses.toList
    let retSql := returningCols.map quoteIdent |> ", ".intercalate
    let sql := s!"DELETE FROM {quoteTable table} WHERE {whereSql} RETURNING {retSql}"
    return { sql, params }
  else
    let mut encodedPks : Array (Array SqlValue) := Array.mkEmpty items.size
    let mut encodedWgs : Array (Array (Option SqlValue)) := Array.mkEmpty items.size
    for item in items do
      let pkVals := Deleteable.encodePk (M := M) item
      if pkVals.size != pkCols.length then
        throw (.sqlError s!"encoded PK length {pkVals.size} does not match PK column count {pkCols.length}")
      encodedPks := encodedPks.push pkVals
      let wgVals := Deleteable.encodeWriteGuards (M := M) item
      if wgVals.size != wgCols.length then
        throw (.sqlError s!"encoded write-guard length {wgVals.size} does not match write-guard column count {wgCols.length}")
      encodedWgs := encodedWgs.push wgVals

    let mut unnestArgs : Array String := #[]
    let mut valuesCols : Array String := #[]
    let mut whereClauses : Array String := #[]
    let mut idx := 0
    for (col, pgTy) in pkCols do
      let alias := s!"k_{idx}"
      let colVals := encodedPks.map fun row => row[idx]?.getD .null
      params := params.push (.array colVals (some pgTy))
      unnestArgs := unnestArgs.push s!"${params.size}::{pgTy.toSql}[]"
      valuesCols := valuesCols.push (quoteIdent alias)
      if colVals.any (· == .null) then
        whereClauses := whereClauses.push s!"_t.{quoteIdent col} IS NOT DISTINCT FROM _v.{quoteIdent alias}"
      else
        whereClauses := whereClauses.push s!"_t.{quoteIdent col} = _v.{quoteIdent alias}"
      idx := idx + 1

    let mut wgIdx := 0
    for (col, pgTy) in wgCols do
      let hasPresent := encodedWgs.any fun row => (row[wgIdx]?.join).isSome
      if hasPresent then
        let hasAbsent := encodedWgs.any fun row => (row[wgIdx]?.join).isNone
        let alias := s!"wg_{wgIdx}"
        let colVals := encodedWgs.map fun row => (row[wgIdx]?.join).getD .null
        params := params.push (.array colVals (some pgTy))
        unnestArgs := unnestArgs.push s!"${params.size}::{pgTy.toSql}[]"
        valuesCols := valuesCols.push (quoteIdent alias)
        if hasAbsent then
          whereClauses := whereClauses.push s!"(_v.{quoteIdent alias} IS NULL OR _t.{quoteIdent col} = _v.{quoteIdent alias})"
        else
          whereClauses := whereClauses.push s!"_t.{quoteIdent col} = _v.{quoteIdent alias}"
      wgIdx := wgIdx + 1

    if let some vc := versionCol? then
      let mut verVals : Array SqlValue := Array.mkEmpty items.size
      for item in items do
        let some verVal := Deleteable.encodeVersion? (M := M) item
          | throw (.sqlError s!"model '{Deleteable.entityName M}' is versioned but encodeVersion? returned none")
        verVals := verVals.push verVal
      params := params.push (.array verVals (some .int8))
      unnestArgs := unnestArgs.push s!"${params.size}::int8[]"
      valuesCols := valuesCols.push (quoteIdent "ver")
      whereClauses := whereClauses.push s!"_t.{quoteIdent vc} = _v.{quoteIdent "ver"}"

    if params.size > 65535 then
      throw (.sqlError "delete exceeds PostgreSQL 65535 bind-parameter limit")

    let unnestSql := ", ".intercalate unnestArgs.toList
    let valuesColSql := ", ".intercalate valuesCols.toList
    let whereSql := " AND ".intercalate whereClauses.toList
    let retSql := returningCols.map (fun c => s!"_t.{quoteIdent c}") |> ", ".intercalate
    let sql :=
      s!"DELETE FROM {quoteTable table} AS _t USING unnest({unnestSql}) AS _v({valuesColSql}) WHERE {whereSql} RETURNING {retSql}"
    return { sql, params }

/-- Plan a batch hard delete returning `Deleteable.Key M` (`M.PK`). -/
public def planDelete {M : Type} [Deleteable M]
    (items : Array (Deleteable.Delete M)) (limits : DeleteLimits := {}) :
    Except DeleteError (DeletePlan (Deleteable.Key M)) := do
  let pkCols := (Deleteable.pkColumns M).map (·.1)
  let rendered ← renderDelete (M := M) items pkCols limits
  let expectedKeys := items.map fun d =>
    Deleteable.keyToString (M := M) (Deleteable.extractKey (M := M) d)
  let isVersioned := (Deleteable.versionColumn M).isSome
  return {
    rendered
    expectedKeys
    decodeRowWithKey := fun row => do
      let k ← Deleteable.decodeKey (M := M) row
      return (Deleteable.keyToString (M := M) k, k)
    diagnoseMissing? := fun missingKeys =>
      if isVersioned then renderDiagnosticSelect (M := M) items missingKeys else none
  }

/-- Plan a batch hard delete returning full `M` models via `RETURNING`. -/
public def planDeleteReturning {M : Type} [Deleteable M]
    (items : Array (Deleteable.Delete M)) (limits : DeleteLimits := {}) :
    Except DeleteError (DeletePlan M) := do
  let allCols := (Deleteable.table M).columns.map (·.name)
  let rendered ← renderDelete (M := M) items allCols limits
  let expectedKeys := items.map fun d =>
    Deleteable.keyToString (M := M) (Deleteable.extractKey (M := M) d)
  let isVersioned := (Deleteable.versionColumn M).isSome
  return {
    rendered
    expectedKeys
    decodeRowWithKey := fun row => do
      let m ← Deleteable.decodeRow (M := M) row
      match Deleteable.extractKeyFromRow (M := M) m with
      | some k => return (Deleteable.keyToString (M := M) k, m)
      | none => throw s!"Could not extract key from deleted '{Deleteable.entityName M}' row"
    diagnoseMissing? := fun missingKeys =>
      if isVersioned then renderDiagnosticSelect (M := M) items missingKeys else none
  }

end AppFrame.Repository.Deleteable
