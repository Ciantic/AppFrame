module

public import AppFrame.Postgres
public import AppFrame.Repository.Insertable.Core

namespace AppFrame.Repository.Insertable

open AppFrame.Postgres (PgTypeKind SqlValue TableSchema)

/-- Quote a PostgreSQL identifier with double quotes, escaping embedded quotes. -/
public def quoteIdent (ident : String) : String :=
  "\"" ++ ident.replace "\"" "\"\"" ++ "\""

private def quoteTable (table : TableSchema) : String :=
  if table.schemaName == "public" || table.schemaName.isEmpty then
    quoteIdent table.name
  else
    s!"{quoteIdent table.schemaName}.{quoteIdent table.name}"

private inductive ColPresence where
  | allAbsent
  | allPresent
  | mixed
  deriving BEq, Inhabited

private def isArrayPgType : PgTypeKind → Bool
  | .array _ => true
  | _ => false

private def encodeInsertColumnArray (spec : InsertColumnSpec)
    (encodedRows : Array (Array (Option SqlValue))) (colIdx : Nat) :
    Except InsertError (PgTypeKind × SqlValue) := do
  if isArrayPgType spec.pgType then
    let mut textVals : Array SqlValue := Array.mkEmpty encodedRows.size
    for row in encodedRows do
      match row[colIdx]! with
      | none | some .null =>
        textVals := textVals.push .null
      | some (.array elems _) =>
        textVals := textVals.push (.text (SqlValue.toPgArrayLiteral elems))
      | some other =>
        throw (.sqlError s!"expected array SqlValue for column '{spec.name}', got {other.kindName}")
    return (.text, .array textVals (some .text))
  else
    let colVals := encodedRows.map fun row =>
      match row[colIdx]! with
      | none => .null
      | some v => v
    return (spec.pgType, .array colVals (some spec.pgType))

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

/-- Render a parameterized PostgreSQL `INSERT INTO ... SELECT ... FROM unnest(...) RETURNING ...`
statement, binding one typed column array per active column.

- Columns that are `.absent` across every row in the batch are omitted from `INSERT (...)` so
  PostgreSQL applies the column `DEFAULT` natively.
- Columns that are `.present` across every row bind a single column array (`$i::type[]`).
- Columns with mixed presence bind a `boolean[]` mask (`_v."m_i"`) and value array (`_v."v_i"`),
  selecting `CASE WHEN _v."m_i" THEN _v."v_i" ELSE <defaultSql> END`.
- Array-typed columns (`PgTypeKind.array`) are bound as `text[]` PostgreSQL array literals and
  cast back per row (`_v."v_i"::type[]`). -/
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

  let mut encodedRows : Array (Array (Option SqlValue)) := Array.mkEmpty inserts.size
  for item in inserts do
    let encoded := Insertable.encodeRow (M := M) item
    if encoded.size != cols.length then
      throw (.sqlError s!"encoded row length {encoded.size} does not match insert column count {cols.length}")
    encodedRows := encodedRows.push encoded

  let mut presences : Array ColPresence := Array.mkEmpty cols.length
  for idx in [:cols.length] do
    let hasPresent := encodedRows.any (fun r => r[idx]!.isSome)
    let hasAbsent := encodedRows.any (fun r => r[idx]!.isNone)
    let p :=
      if !hasPresent then .allAbsent
      else if !hasAbsent then .allPresent
      else .mixed
    presences := presences.push p

  let retListSql := returningCols.map quoteIdent |> ", ".intercalate

  -- If every column is absent across all rows, emit `VALUES (DEFAULT), ...` with zero bind params.
  if presences.all (· == .allAbsent) then
    let some firstCol := cols.head?
      | throw (.sqlError s!"model '{Insertable.entityName M}' has no insertable columns")
    let defaultTuples := List.replicate inserts.size "(DEFAULT)" |> ", ".intercalate
    let sql := s!"INSERT INTO {quoteTable table} ({quoteIdent firstCol.name}) VALUES {defaultTuples} RETURNING {retListSql}"
    return { sql, params := #[] }

  let mut params : Array SqlValue := #[]
  let mut unnestArgs : Array String := #[]
  let mut valuesCols : Array String := #[]
  let mut insertColNames : Array String := #[]
  let mut selectExprs : Array String := #[]

  for colIdx in [:cols.length] do
    let some spec := cols[colIdx]?
      | throw (.sqlError "insert column index out of bounds")
    let some presence := presences[colIdx]?
      | throw (.sqlError "presence index out of bounds")
    match presence with
    | .allAbsent =>
      -- Omitted from INSERT so PostgreSQL applies the table DEFAULT.
      pure ()
    | .allPresent =>
      let vAlias := s!"v_{colIdx}"
      let (bindElemTy, colArray) ← encodeInsertColumnArray spec encodedRows colIdx
      params := params.push colArray
      unnestArgs := unnestArgs.push s!"${params.size}::{bindElemTy.toSql}[]"
      valuesCols := valuesCols.push (quoteIdent vAlias)
      let valExpr :=
        if isArrayPgType spec.pgType then
          s!"_v.{quoteIdent vAlias}::{spec.pgType.toSql}"
        else
          s!"_v.{quoteIdent vAlias}"
      insertColNames := insertColNames.push (quoteIdent spec.name)
      selectExprs := selectExprs.push valExpr
    | .mixed =>
      let mAlias := s!"m_{colIdx}"
      let vAlias := s!"v_{colIdx}"
      let maskVals := encodedRows.map fun r => SqlValue.bool r[colIdx]!.isSome
      params := params.push (.array maskVals (some .boolean))
      unnestArgs := unnestArgs.push s!"${params.size}::boolean[]"
      valuesCols := valuesCols.push (quoteIdent mAlias)
      let (bindElemTy, colArray) ← encodeInsertColumnArray spec encodedRows colIdx
      params := params.push colArray
      unnestArgs := unnestArgs.push s!"${params.size}::{bindElemTy.toSql}[]"
      valuesCols := valuesCols.push (quoteIdent vAlias)
      let valExpr :=
        if isArrayPgType spec.pgType then
          s!"_v.{quoteIdent vAlias}::{spec.pgType.toSql}"
        else
          s!"_v.{quoteIdent vAlias}"
      let elseExpr := spec.defaultSql.getD s!"NULL::{spec.pgType.toSql}"
      insertColNames := insertColNames.push (quoteIdent spec.name)
      selectExprs := selectExprs.push
        s!"CASE WHEN _v.{quoteIdent mAlias} THEN {valExpr} ELSE {elseExpr} END"

  if params.size > 65535 then
    throw (.sqlError "insert exceeds PostgreSQL 65535 bind-parameter limit")

  let colListSql := ", ".intercalate insertColNames.toList
  let selectSql := ", ".intercalate selectExprs.toList
  let unnestSql := ", ".intercalate unnestArgs.toList
  let valuesColSql := ", ".intercalate valuesCols.toList
  let sql :=
    s!"INSERT INTO {quoteTable table} ({colListSql}) SELECT {selectSql} FROM unnest({unnestSql}) AS _v({valuesColSql}) RETURNING {retListSql}"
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
