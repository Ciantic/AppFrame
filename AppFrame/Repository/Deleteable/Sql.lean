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
  let idCols := Deleteable.identityColumns M
  if pkCols.isEmpty || idCols.isEmpty then
    none
  let selectSql := pkCols.map (fun (c, _) => quoteIdent c) |> ", ".intercalate
  if missingItems.size == 1 then
    let d ← missingItems[0]?
    let idVals := Deleteable.encodeIdentity (M := M) d
    let mut params : Array SqlValue := #[]
    let mut whereClauses : Array String := #[]
    for ((col, _), v) in idCols.zip idVals.toList do
      if v == .null then
        whereClauses := whereClauses.push s!"{quoteIdent col} IS NULL"
      else
        params := params.push v
        whereClauses := whereClauses.push s!"{quoteIdent col} = ${params.size}"
    let whereSql := " AND ".intercalate whereClauses.toList
    return {
      sql := s!"SELECT {selectSql} FROM {quoteTable table} WHERE {whereSql}"
      params
    }
  else
    let encodedIds := missingItems.map (Deleteable.encodeIdentity (M := M))
    let hasNull := encodedIds.any (fun row => row.any (· == .null))
    match idCols with
    | [(col, pgTy)] =>
      if !hasNull then
        let colVals := encodedIds.map fun row => row[0]?.getD .null
        return {
          sql := s!"SELECT {selectSql} FROM {quoteTable table} WHERE {quoteIdent col} = ANY($1::{pgTy.toSql}[])"
          params := #[.array colVals (some pgTy)]
        }
      else
        let colVals := encodedIds.map fun row => row[0]?.getD .null
        let tSelectSql := pkCols.map (fun (c, _) => s!"_t.{quoteIdent c}") |> ", ".intercalate
        return {
          sql := s!"SELECT {tSelectSql} FROM {quoteTable table} AS _t JOIN unnest($1::{pgTy.toSql}[]) AS _v(\"k_0\") ON _t.{quoteIdent col} IS NOT DISTINCT FROM _v.\"k_0\""
          params := #[.array colVals (some pgTy)]
        }
    | _ =>
      let mut params : Array SqlValue := #[]
      let mut unnestArgs : Array String := #[]
      if !hasNull then
        let idColList := idCols.map (fun (c, _) => quoteIdent c) |> ", ".intercalate
        let mut colIdx := 0
        for (_, pgTy) in idCols do
          let colVals := encodedIds.map fun row => row[colIdx]?.getD .null
          params := params.push (.array colVals (some pgTy))
          unnestArgs := unnestArgs.push s!"${params.size}::{pgTy.toSql}[]"
          colIdx := colIdx + 1
        let unnestSql := ", ".intercalate unnestArgs.toList
        return {
          sql := s!"SELECT {selectSql} FROM {quoteTable table} WHERE ({idColList}) IN (SELECT * FROM unnest({unnestSql}))"
          params
        }
      else
        let mut aliasCols : Array String := #[]
        let mut joinPreds : Array String := #[]
        let mut colIdx := 0
        for (col, pgTy) in idCols do
          let alias := s!"k_{colIdx}"
          let colVals := encodedIds.map fun row => row[colIdx]?.getD .null
          params := params.push (.array colVals (some pgTy))
          unnestArgs := unnestArgs.push s!"${params.size}::{pgTy.toSql}[]"
          aliasCols := aliasCols.push (quoteIdent alias)
          if colVals.any (· == .null) then
            joinPreds := joinPreds.push s!"_t.{quoteIdent col} IS NOT DISTINCT FROM _v.{quoteIdent alias}"
          else
            joinPreds := joinPreds.push s!"_t.{quoteIdent col} = _v.{quoteIdent alias}"
          colIdx := colIdx + 1
        let unnestSql := ", ".intercalate unnestArgs.toList
        let aliasSql := ", ".intercalate aliasCols.toList
        let joinSql := " AND ".intercalate joinPreds.toList
        let tSelectSql := pkCols.map (fun (c, _) => s!"_t.{quoteIdent c}") |> ", ".intercalate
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
  let idCols := Deleteable.identityColumns M
  let versionCol? := Deleteable.versionColumn M
  if idCols.isEmpty then
    throw (.sqlError s!"model '{Deleteable.entityName M}' has no identity columns")
  if returningCols.isEmpty then
    throw (.sqlError s!"model '{Deleteable.entityName M}' has no RETURNING columns")

  let mut params : Array SqlValue := #[]

  if items.size == 1 then
    let some item := items[0]?
      | throw (.sqlError "empty delete batch")
    let idVals := Deleteable.encodeIdentity (M := M) item
    if idVals.size != idCols.length then
      throw (.sqlError s!"encoded identity length {idVals.size} does not match identity column count {idCols.length}")
    let mut whereClauses : Array String := #[]
    for ((col, _), v) in idCols.zip idVals.toList do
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
    let mut encodedIds : Array (Array SqlValue) := Array.mkEmpty items.size
    for item in items do
      let idVals := Deleteable.encodeIdentity (M := M) item
      if idVals.size != idCols.length then
        throw (.sqlError s!"encoded identity length {idVals.size} does not match identity column count {idCols.length}")
      encodedIds := encodedIds.push idVals

    let mut unnestArgs : Array String := #[]
    let mut valuesCols : Array String := #[]
    let mut whereClauses : Array String := #[]
    let mut idx := 0
    for (col, pgTy) in idCols do
      let alias := s!"k_{idx}"
      let colVals := encodedIds.map fun row => row[idx]?.getD .null
      params := params.push (.array colVals (some pgTy))
      unnestArgs := unnestArgs.push s!"${params.size}::{pgTy.toSql}[]"
      valuesCols := valuesCols.push (quoteIdent alias)
      if colVals.any (· == .null) then
        whereClauses := whereClauses.push s!"_t.{quoteIdent col} IS NOT DISTINCT FROM _v.{quoteIdent alias}"
      else
        whereClauses := whereClauses.push s!"_t.{quoteIdent col} = _v.{quoteIdent alias}"
      idx := idx + 1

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
