module

public import AppFrame.Postgres
public import AppFrame.Repository.Insertable.Core

namespace AppFrame.Repository.Insertable

open AppFrame.Postgres (SqlValue TableSchema)

/-- Quote a PostgreSQL identifier with double quotes, escaping embedded quotes. -/
public def quoteIdent (ident : String) : String :=
  "\"" ++ ident.replace "\"" "\"\"" ++ "\""

private def quoteTable (table : TableSchema) : String :=
  if table.schemaName == "public" || table.schemaName.isEmpty then
    quoteIdent table.name
  else
    s!"{quoteIdent table.schemaName}.{quoteIdent table.name}"

/-- Validate batch preconditions (non-empty, `maxBatchSize`, and no duplicate keys in the request). -/
public def checkBatchPreconditions {M : Type} [Insertable M]
    (inserts : Array (Insertable.Insert M)) (limits : InsertLimits := {}) :
    Except InsertError Unit := do
  if inserts.isEmpty then
    throw .emptyBatch
  if inserts.size > limits.maxBatchSize then
    throw (.batchTooLarge inserts.size limits.maxBatchSize)
  let mut seen : Array (Insertable.Key M) := #[]
  for item in inserts do
    if let some k := Insertable.extractKey? (M := M) item then
      if seen.contains k then
        throw (.duplicateKey (Insertable.keyToString (M := M) k))
      seen := seen.push k

/-- Render a parameterized PostgreSQL `INSERT INTO ... VALUES ... RETURNING ...` statement.
Cells where `encodeRow` returns `none` emit `DEFAULT`; cells with `some v` bind `$1, $2, ...`. -/
public def renderInsert {M : Type} [Insertable M]
    (inserts : Array (Insertable.Insert M))
    (returningCols : List String)
    (limits : InsertLimits := {}) : Except InsertError InsertRenderedSql := do
  checkBatchPreconditions (M := M) inserts limits
  let table := Insertable.table M
  let cols := Insertable.insertColumns M
  if cols.isEmpty then
    throw (.sqlError s!"model '{Insertable.entityName M}' has no insertable columns")
  if returningCols.isEmpty then
    throw (.sqlError s!"model '{Insertable.entityName M}' has no RETURNING columns")

  let colListSql := cols.map (fun c => quoteIdent c.name) |> ", ".intercalate
  let retListSql := returningCols.map quoteIdent |> ", ".intercalate

  let mut params : Array SqlValue := #[]
  let mut rowTuples : Array String := #[]
  for item in inserts do
    let encoded := Insertable.encodeRow (M := M) item
    if encoded.size != cols.length then
      throw (.sqlError s!"encoded row length {encoded.size} does not match insert column count {cols.length}")
    let mut cellExprs : Array String := #[]
    for cellOpt in encoded do
      match cellOpt with
      | none =>
        cellExprs := cellExprs.push "DEFAULT"
      | some v =>
        params := params.push v
        if params.size > 65535 then
          throw (.sqlError s!"insert batch exceeds PostgreSQL 65535 bind-parameter limit")
        cellExprs := cellExprs.push s!"${params.size}"
    let rowSql := "(" ++ (", ".intercalate cellExprs.toList) ++ ")"
    rowTuples := rowTuples.push rowSql

  let valuesSql := ", ".intercalate rowTuples.toList
  let sql := s!"INSERT INTO {quoteTable table} ({colListSql}) VALUES {valuesSql} RETURNING {retListSql}"
  return { sql, params }

/-- Plan a batch insert returning primary keys (`Insertable.Key M`). -/
public def planInsert {M : Type} [Insertable M]
    (inserts : Array (Insertable.Insert M)) (limits : InsertLimits := {}) :
    Except InsertError (InsertPlan (Insertable.Key M)) := do
  let pkCols := (Insertable.table M).primaryKey
  let rendered ← renderInsert (M := M) inserts pkCols limits
  return {
    rendered
    decodeRows := fun rows => rows.mapM (Insertable.decodeKey (M := M))
  }

/-- Plan a batch insert returning full `M` models via `RETURNING`. -/
public def planInsertReturning {M : Type} [Insertable M]
    (inserts : Array (Insertable.Insert M)) (limits : InsertLimits := {}) :
    Except InsertError (InsertPlan M) := do
  let allCols := (Insertable.table M).columns.map (·.name)
  let rendered ← renderInsert (M := M) inserts allCols limits
  return {
    rendered
    decodeRows := fun rows => rows.mapM (Insertable.decodeRow (M := M))
  }

end AppFrame.Repository.Insertable
