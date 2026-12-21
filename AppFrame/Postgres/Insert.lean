module

public import AppFrame.Sql
public import AppFrame.Repository.Plan
public import AppFrame.Repository.Insertable.Core
public import AppFrame.Postgres.Codec
public import AppFrame.Postgres.Defaults

namespace AppFrame.Postgres.Insert

open AppFrame.Sql
open AppFrame.Repository
open AppFrame.Repository.Insertable
open AppFrame.Postgres (PgTypeKind quoteDmlTable quoteIdent toPgArrayLiteral toPgTypeKind)

private inductive CellSource where
  | absent
  | supplied (v : SqlValue)
  | generated (slotIdx : Nat)

private def isArraySqlType : SqlTypeKind → Bool
  | .array _ => true
  | _ => false

private def buildResultCols (table : TableSchema) (returningCols : List String) :
    Except InsertError (Array ResultColumn) := do
  let mut out : Array ResultColumn := Array.mkEmpty returningCols.length
  for name in returningCols do
    let some col := table.columns.find? (·.name == name)
      | throw (.sqlError s!"unknown RETURNING column '{name}'")
    out := out.push { alias := col.name, sqlType := col.sqlType, nullable := col.nullable }
  return out

private def packColumnBind (spec : InsertColumnSpec) (cells : Array CellSource) :
    Except InsertError (PgTypeKind × Bind) := do
  let pgTy := toPgTypeKind spec.sqlType
  let hasSlots := cells.any fun c => match c with | .generated _ => true | _ => false
  if isArraySqlType spec.sqlType then
    if !hasSlots then
      let mut textVals : Array SqlValue := Array.mkEmpty cells.size
      for cell in cells do
        match cell with
        | .absent | .supplied .null => textVals := textVals.push .null
        | .supplied (.array elems _) => textVals := textVals.push (.text (toPgArrayLiteral elems))
        | .supplied other =>
          throw (.sqlError s!"expected array SqlValue for column '{spec.name}', got {other.kindName}")
        | .generated _ => unreachable!
      return (.text, .const (.array textVals (some .text)))
    else
      let resolveFn : Array SqlValue → Except String SqlValue := fun slotVals => do
        let mut textVals : Array SqlValue := Array.mkEmpty cells.size
        for cell in cells do
          let v ← match cell with
            | .absent => pure .null
            | .supplied sv => pure sv
            | .generated idx =>
              match slotVals[idx]? with
              | some sv => pure sv
              | none => throw s!"missing generated slot #{idx} for column '{spec.name}'"
          match v with
          | .null => textVals := textVals.push .null
          | .array elems _ => textVals := textVals.push (.text (toPgArrayLiteral elems))
          | other => throw s!"expected array SqlValue for column '{spec.name}', got {other.kindName}"
        return .array textVals (some .text)
      return (.text, .computed s!"array({spec.name})" resolveFn)
  else
    if !hasSlots then
      let colVals := cells.map fun c => match c with
        | .absent => .null
        | .supplied v => v
        | .generated _ => .null
      return (pgTy, .const (.array colVals (some spec.sqlType)))
    else
      let resolveFn : Array SqlValue → Except String SqlValue := fun slotVals => do
        let mut colVals : Array SqlValue := Array.mkEmpty cells.size
        for cell in cells do
          let v ← match cell with
            | .absent => pure .null
            | .supplied sv => pure sv
            | .generated idx =>
              match slotVals[idx]? with
              | some sv => pure sv
              | none => throw s!"missing generated slot #{idx} for column '{spec.name}'"
          colVals := colVals.push v
        return .array colVals (some spec.sqlType)
      return (pgTy, .computed s!"array({spec.name})" resolveFn)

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

  -- Resolve and validate all declared defaults for PostgreSQL upfront (even if supplied).
  let mut resolvedDefaults : Array (Option Defaults.PgDefault) := Array.mkEmpty cols.length
  for spec in cols do
    match spec.defaultSpec with
    | some dspec =>
      match Defaults.resolve entityName spec.name dspec with
      | .ok pgDef =>
        if let .appGen _ := pgDef then
          if (resolver .postgres spec.colIndex).isNone then
            throw (.planError (.invalidPlan
              s!"missing runtime default resolver for {entityName}.{spec.name} on PostgreSQL"))
        resolvedDefaults := resolvedDefaults.push (some pgDef)
      | .error pe => throw (.planError pe)
    | none =>
      resolvedDefaults := resolvedDefaults.push none

  let mut encodedRows : Array (Array (Option SqlValue)) := Array.mkEmpty inserts.size
  for item in inserts do
    let encoded := Insertable.encodeRow (M := M) item
    if encoded.size != cols.length then
      throw (.sqlError s!"encoded row length {encoded.size} does not match insert column count {cols.length}")
    encodedRows := encodedRows.push encoded

  -- Allocate slots in input order, then model field order.
  let mut slots : Array GenSlot := #[]
  let mut cellMatrix : Array (Array CellSource) :=
    Array.replicate cols.length (Array.mkEmpty inserts.size)
  for rowIdx in [:inserts.size] do
    let row := encodedRows[rowIdx]!
    for colIdx in [:cols.length] do
      let some spec := cols[colIdx]? | throw (.sqlError "insert column index out of bounds")
      let cell ← match row[colIdx]! with
        | some v => pure (CellSource.supplied v)
        | none =>
          match resolvedDefaults[colIdx]! with
          | some (.appGen decl) =>
            let slotIdx := slots.size
            slots := slots.push {
              rowIndex := rowIdx
              colIndex := spec.colIndex
              modelName := entityName
              fieldName := spec.name
              sqlType := spec.sqlType
              source := .app decl
            }
            pure (CellSource.generated slotIdx)
          | _ => pure CellSource.absent
      cellMatrix := cellMatrix.modify colIdx (·.push cell)

  let resultColumns ← buildResultCols table returningCols
  let retListSql := returningCols.map quoteIdent |> ", ".intercalate

  let allColsAbsent := cellMatrix.all fun colCells =>
    colCells.all fun c => match c with | .absent => true | _ => false

  let stmt : Statement ←
    if allColsAbsent then
      let some firstCol := cols.head?
        | throw (.sqlError s!"model '{entityName}' has no insertable columns")
      let defaultTuples := List.replicate inserts.size "(DEFAULT)" |> ", ".intercalate
      let sql := s!"INSERT INTO {quoteDmlTable table} ({quoteIdent firstCol.name}) VALUES {defaultTuples} RETURNING {retListSql}"
      pure { sql, binds := #[], resultColumns }
    else
      let mut binds : Array Bind := #[]
      let mut unnestArgs : Array String := #[]
      let mut valuesCols : Array String := #[]
      let mut insertColNames : Array String := #[]
      let mut selectExprs : Array String := #[]

      for colIdx in [:cols.length] do
        let some spec := cols[colIdx]? | throw (.sqlError "insert column index out of bounds")
        let cells := cellMatrix[colIdx]!
        let pgTy := toPgTypeKind spec.sqlType
        let hasPresent := cells.any fun c => match c with | .absent => false | _ => true
        let hasAbsent := cells.any fun c => match c with | .absent => true | _ => false
        if !hasPresent then
          -- Omitted from INSERT so PostgreSQL applies the table DEFAULT.
          pure ()
        else if !hasAbsent then
          let vAlias := s!"v_{colIdx}"
          let (bindElemTy, colBind) ← packColumnBind spec cells
          binds := binds.push colBind
          unnestArgs := unnestArgs.push s!"${binds.size}::{bindElemTy.toSql}[]"
          valuesCols := valuesCols.push (quoteIdent vAlias)
          let valExpr :=
            if isArraySqlType spec.sqlType then
              s!"_v.{quoteIdent vAlias}::{pgTy.toSql}"
            else
              s!"_v.{quoteIdent vAlias}"
          insertColNames := insertColNames.push (quoteIdent spec.name)
          selectExprs := selectExprs.push valExpr
        else
          let mAlias := s!"m_{colIdx}"
          let vAlias := s!"v_{colIdx}"
          let maskVals := cells.map fun c =>
            SqlValue.bool (match c with | .absent => false | _ => true)
          binds := binds.push (.const (.array maskVals (some .boolean)))
          unnestArgs := unnestArgs.push s!"${binds.size}::boolean[]"
          valuesCols := valuesCols.push (quoteIdent mAlias)
          let (bindElemTy, colBind) ← packColumnBind spec cells
          binds := binds.push colBind
          unnestArgs := unnestArgs.push s!"${binds.size}::{bindElemTy.toSql}[]"
          valuesCols := valuesCols.push (quoteIdent vAlias)
          let valExpr :=
            if isArraySqlType spec.sqlType then
              s!"_v.{quoteIdent vAlias}::{pgTy.toSql}"
            else
              s!"_v.{quoteIdent vAlias}"
          let elseExpr := match resolvedDefaults[colIdx]! with
            | some (.sqlExpr expr) => expr
            | _ => s!"NULL::{pgTy.toSql}"
          insertColNames := insertColNames.push (quoteIdent spec.name)
          selectExprs := selectExprs.push
            s!"CASE WHEN _v.{quoteIdent mAlias} THEN {valExpr} ELSE {elseExpr} END"

      if binds.size > target.bindBudget then
        throw (.planError (.bindBudgetExceeded .postgres binds.size target.bindBudget))

      let colListSql := ", ".intercalate insertColNames.toList
      let selectSql := ", ".intercalate selectExprs.toList
      let unnestSql := ", ".intercalate unnestArgs.toList
      let valuesColSql := ", ".intercalate valuesCols.toList
      let sql :=
        s!"INSERT INTO {quoteDmlTable table} ({colListSql}) SELECT {selectSql} FROM unnest({unnestSql}) AS _v({valuesColSql}) RETURNING {retListSql}"
      pure { sql, binds, resultColumns }

  return {
    plan := {
      target
      slots
      defaultResolver := resolver
      steps := #[.statement stmt]
      expectedCount := inserts.size
      decodeResult := fun rows => rows.mapM fun (_, r) => decodeRow r
    }
  }

/-- Plan a PostgreSQL batch insert returning primary keys (`Insertable.Key M`). -/
public def planInsert {M : Type} [Insertable M]
    (target : Target) (inserts : Array (Insertable.Insert M)) (limits : InsertLimits := {}) :
    Except InsertError (InsertPlan (Insertable.Key M)) :=
  buildInsertPlan target inserts (Insertable.table M).primaryKey (Insertable.decodeKey (M := M)) limits

/-- Plan a PostgreSQL batch insert returning full `M` models via `RETURNING`. -/
public def planInsertReturning {M : Type} [Insertable M]
    (target : Target) (inserts : Array (Insertable.Insert M)) (limits : InsertLimits := {}) :
    Except InsertError (InsertPlan M) :=
  buildInsertPlan target inserts ((Insertable.table M).columns.map (·.name)) (Insertable.decodeRow (M := M)) limits

end AppFrame.Postgres.Insert
