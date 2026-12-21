module

public import AppFrame.Sql
public import AppFrame.Repository.Plan
public import AppFrame.Repository.Insertable.Core
public import AppFrame.Sqlite.Codec
public import AppFrame.Sqlite.Defaults

namespace AppFrame.Sqlite.Insert

open AppFrame.Sql
open AppFrame.Repository
open AppFrame.Repository.Insertable
open AppFrame.Sqlite (encodeStorageValue physicalType quoteIdent quoteTable)

private def buildResultCols (table : TableSchema) (returningCols : List String) :
    Except InsertError (Array ResultColumn) := do
  let mut out : Array ResultColumn := Array.mkEmpty returningCols.length
  for name in returningCols do
    let some col := table.columns.find? (·.name == name)
      | throw (.sqlError s!"unknown RETURNING column '{name}'")
    out := out.push { alias := col.name, sqlType := col.sqlType, nullable := col.nullable }
  return out

private def makeEncodedSlotBind (slotIdx : Nat) (label : String) (sqlType : SqlTypeKind) : Bind :=
  Bind.computed s!"slot #{slotIdx} ({label})" fun slotVals => do
    let some v := slotVals[slotIdx]?
      | throw s!"missing generated slot #{slotIdx} ({label})"
    encodeStorageValue v (some sqlType)

private def buildInsertPlan {M α : Type} [Insertable M]
    (target : Target)
    (inserts : Array (Insertable.Insert M))
    (returningCols : List String)
    (decodeRow : SqlRow → Except String α)
    (limits : InsertLimits := {}) : Except InsertError (InsertPlan α) := do
  checkBatchPreconditions (M := M) inserts limits
  let table := Insertable.table M
  let cols := Insertable.insertColumns M
  let entityName := Insertable.entityName M
  let resolver := Insertable.defaultResolver M
  if cols.isEmpty then
    throw (.sqlError s!"model '{entityName}' has no insertable columns")
  if returningCols.isEmpty then
    throw (.sqlError s!"model '{entityName}' has no RETURNING columns")

  let tblIdent ← match quoteTable table with
    | .ok t => pure t
    | .error pe => throw (.planError pe)

  -- Validate all table column types and defaults for SQLite upfront.
  for tc in table.columns do
    if let .error pe := physicalType entityName tc.name tc.sqlType then
      throw (.planError pe)

  let mut resolvedDefaults : Array (Option Defaults.SqliteDefault) := Array.mkEmpty cols.length
  for spec in cols do
    match spec.defaultSpec with
    | some dspec =>
      match Defaults.resolve entityName spec.name dspec with
      | .ok sqDef =>
        if let .appGen (.app _) := sqDef then
          if (resolver .sqlite spec.colIndex).isNone then
            throw (.planError (.invalidPlan
              s!"missing runtime default resolver for {entityName}.{spec.name} on SQLite"))
        resolvedDefaults := resolvedDefaults.push (some sqDef)
      | .error pe => throw (.planError pe)
    | none =>
      resolvedDefaults := resolvedDefaults.push none

  let resultColumns ← buildResultCols table returningCols
  let retListSql := returningCols.map quoteIdent |> ", ".intercalate

  let mut slots : Array GenSlot := #[]
  let mut steps : Array WriteStep := Array.mkEmpty inserts.size

  for rowIdx in [:inserts.size] do
    let some item := inserts[rowIdx]?
      | throw (.sqlError "insert row index out of bounds")
    let encoded := Insertable.encodeRow (M := M) item
    if encoded.size != cols.length then
      throw (.sqlError s!"encoded row length {encoded.size} does not match insert column count {cols.length}")

    let mut colNames : Array String := #[]
    let mut binds : Array Bind := #[]
    for colIdx in [:cols.length] do
      let some spec := cols[colIdx]?
        | throw (.sqlError "insert column index out of bounds")
      match encoded[colIdx]! with
      | some v =>
        let enc ← match encodeStorageValue v (some spec.sqlType) with
          | .ok sv => pure sv
          | .error err => throw (.sqlError err)
        colNames := colNames.push (quoteIdent spec.name)
        binds := binds.push (.const enc)
      | none =>
        match resolvedDefaults[colIdx]! with
        | some (.appGen src) =>
          let slotIdx := slots.size
          slots := slots.push {
            rowIndex := rowIdx
            colIndex := spec.colIndex
            modelName := entityName
            fieldName := spec.name
            sqlType := spec.sqlType
            source := src
          }
          colNames := colNames.push (quoteIdent spec.name)
          binds := binds.push (makeEncodedSlotBind slotIdx s!"{entityName}.{spec.name}" spec.sqlType)
        | _ =>
          -- Omitted so SQLite applies its DDL DEFAULT (or NULL for nullable columns without default).
          pure ()

    if binds.size > target.bindBudget then
      throw (.planError (.bindBudgetExceeded .sqlite binds.size target.bindBudget))

    let sql :=
      if colNames.isEmpty then
        s!"INSERT INTO {tblIdent} DEFAULT VALUES RETURNING {retListSql}"
      else
        let colsSql := ", ".intercalate colNames.toList
        let phsSql := List.replicate colNames.size "?" |> ", ".intercalate
        s!"INSERT INTO {tblIdent} ({colsSql}) VALUES ({phsSql}) RETURNING {retListSql}"
    steps := steps.push (.statement { sql, binds, resultColumns } (rowIndex? := some rowIdx))

  return {
    plan := {
      target
      slots
      defaultResolver := resolver
      steps
      expectedCount := inserts.size
      decodeResult := fun rows => do
        if rows.size != inserts.size then
          throw s!"SQLite insert returned {rows.size} rows, expected {inserts.size}"
        rows.mapM fun (_, r) => decodeRow r
    }
  }

/-- Plan a SQLite batch insert returning primary keys (`Insertable.Key M`). -/
public def planInsert {M : Type} [Insertable M]
    (target : Target) (inserts : Array (Insertable.Insert M)) (limits : InsertLimits := {}) :
    Except InsertError (InsertPlan (Insertable.Key M)) :=
  buildInsertPlan target inserts (Insertable.table M).primaryKey (Insertable.decodeKey (M := M)) limits

/-- Plan a SQLite batch insert returning full `M` models via `RETURNING`. -/
public def planInsertReturning {M : Type} [Insertable M]
    (target : Target) (inserts : Array (Insertable.Insert M)) (limits : InsertLimits := {}) :
    Except InsertError (InsertPlan M) :=
  buildInsertPlan target inserts ((Insertable.table M).columns.map (·.name)) (Insertable.decodeRow (M := M)) limits

end AppFrame.Sqlite.Insert
