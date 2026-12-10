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
  let mut params : Array SqlValue := #[]
  if missingItems.size == 1 then
    let d ← missingItems[0]?
    let idVals := Deleteable.encodeIdentity (M := M) d
    let mut whereClauses : Array String := #[]
    for ((col, _), v) in idCols.zip idVals.toList do
      params := params.push v
      whereClauses := whereClauses.push s!"{quoteIdent col} = ${params.size}"
    let whereSql := " AND ".intercalate whereClauses.toList
    return {
      sql := s!"SELECT {selectSql} FROM {quoteTable table} WHERE {whereSql}"
      params
    }
  else
    let idColList := idCols.map (fun (c, _) => quoteIdent c) |> ", ".intercalate
    let mut tuples : Array String := #[]
    for d in missingItems do
      let idVals := Deleteable.encodeIdentity (M := M) d
      let mut cellExprs : Array String := #[]
      for ((_, pgTy), v) in idCols.zip idVals.toList do
        params := params.push v
        cellExprs := cellExprs.push s!"${params.size}::{pgTy.toSql}"
      tuples := tuples.push ("(" ++ (", ".intercalate cellExprs.toList) ++ ")")
    let valuesSql := ", ".intercalate tuples.toList
    return {
      sql := s!"SELECT {selectSql} FROM {quoteTable table} WHERE ({idColList}) IN (VALUES {valuesSql})"
      params
    }

/-- Render a parameterized PostgreSQL `DELETE ... RETURNING ...` statement.
Single-row deletes emit `DELETE FROM ... WHERE ... RETURNING ...`;
multi-row deletes emit `DELETE FROM ... AS _t USING (VALUES ...) AS _v(...) WHERE ... RETURNING _t....`.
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
    let mut valuesCols : Array String := #[]
    let mut whereClauses : Array String := #[]
    let mut idx := 0
    for (col, _) in idCols do
      let alias := s!"k_{idx}"
      valuesCols := valuesCols.push (quoteIdent alias)
      whereClauses := whereClauses.push s!"_t.{quoteIdent col} = _v.{quoteIdent alias}"
      idx := idx + 1

    if let some vc := versionCol? then
      valuesCols := valuesCols.push (quoteIdent "ver")
      whereClauses := whereClauses.push s!"_t.{quoteIdent vc} = _v.{quoteIdent "ver"}"

    let mut rowTuples : Array String := #[]
    for item in items do
      let mut cellExprs : Array String := #[]
      let idVals := Deleteable.encodeIdentity (M := M) item
      if idVals.size != idCols.length then
        throw (.sqlError s!"encoded identity length {idVals.size} does not match identity column count {idCols.length}")
      for ((_, pgTy), v) in idCols.zip idVals.toList do
        params := params.push v
        if params.size > 65535 then
          throw (.sqlError "delete batch exceeds PostgreSQL 65535 bind-parameter limit")
        cellExprs := cellExprs.push s!"${params.size}::{pgTy.toSql}"

      if versionCol?.isSome then
        let some verVal := Deleteable.encodeVersion? (M := M) item
          | throw (.sqlError s!"model '{Deleteable.entityName M}' is versioned but encodeVersion? returned none")
        params := params.push verVal
        if params.size > 65535 then
          throw (.sqlError "delete batch exceeds PostgreSQL 65535 bind-parameter limit")
        cellExprs := cellExprs.push s!"${params.size}::int8"

      rowTuples := rowTuples.push ("(" ++ (", ".intercalate cellExprs.toList) ++ ")")

    let valuesSql := ", ".intercalate rowTuples.toList
    let valuesColSql := ", ".intercalate valuesCols.toList
    let whereSql := " AND ".intercalate whereClauses.toList
    let retSql := returningCols.map (fun c => s!"_t.{quoteIdent c}") |> ", ".intercalate
    let sql :=
      s!"DELETE FROM {quoteTable table} AS _t USING (VALUES {valuesSql}) AS _v({valuesColSql}) WHERE {whereSql} RETURNING {retSql}"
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
