module

public import AppFrame.Dialect
public import AppFrame.Postgres.Codec
public import AppFrame.Postgres.Defaults

namespace AppFrame.Postgres.Insert

open AppFrame.Sql
open AppFrame.Repository
open AppFrame.Repository.Insertable
open AppFrame.Postgres (quoteDmlTable quoteIdent toPgArrayLiteral)

private def requireStorage (tableName colName : String) (s : Except String ColumnStorage) :
    Except InsertError ColumnStorage :=
  s.mapError fun err => .planError (.unsupportedType .postgres tableName colName err)

private inductive CellSource where
  | absent
  | supplied (v : SqlValue)
  | generated (slotIdx : Nat)

private def buildResultCols (table : TableSchema) (returningCols : List String) :
    Except InsertError (Array ResultColumn) := do
  let mut out : Array ResultColumn := Array.mkEmpty returningCols.length
  for name in returningCols do
    let some col := table.columns.find? (·.name == name)
      | throw (.sqlError s!"unknown RETURNING column '{name}'")
    out := out.push { alias := col.name, nullable := col.nullable }
  return out

private def packColumnBind (entityName : String) (spec : InsertColumnSpec) (cells : Array CellSource) :
    Except InsertError (String × Bind) := do
  let st ← requireStorage entityName spec.name spec.storage
  let pgTy := st.ddlType
  let hasSlots := cells.any fun c => match c with | .generated _ => true | _ => false
  if st.isArray then
    if !hasSlots then
      let mut textVals : Array SqlValue := Array.mkEmpty cells.size
      for cell in cells do
        match cell with
        | .absent | .supplied .null => textVals := textVals.push .null
        | .supplied (.array elems _) => textVals := textVals.push (.text (toPgArrayLiteral elems))
        | .supplied other =>
          throw (.sqlError s!"expected array SqlValue for column '{spec.name}', got {other.kindName}")
        | .generated _ => unreachable!
      return ("text", .const (.array textVals (some "text")))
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
        return .array textVals (some "text")
      return ("text", .computed s!"array({spec.name})" resolveFn)
  else
    if !hasSlots then
      let colVals := cells.map fun c => match c with
        | .absent => .null
        | .supplied v => v
        | .generated _ => .null
      return (pgTy, .const (.array colVals (some pgTy)))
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
        return .array colVals (some pgTy)
      return (pgTy, .computed s!"array({spec.name})" resolveFn)

public def compileInsert (target : Target) (input : WriteInput InsertColumnSpec)
    (inserts : Array WriteRow) : Except InsertError WriteProgram := do
  let returningCols := input.returningCols
  let table := input.table
  let cols := input.columns
  let entityName := input.entityName
  let resolver := input.defaultResolver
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
          if (resolver spec.colIndex).isNone then
            throw (.planError (.invalidPlan
              s!"missing runtime default resolver for {entityName}.{spec.name} on PostgreSQL"))
        resolvedDefaults := resolvedDefaults.push (some pgDef)
      | .error pe => throw (.planError pe)
    | none =>
      resolvedDefaults := resolvedDefaults.push none

  let mut encodedRows : Array (Array (Option SqlValue)) := Array.mkEmpty inserts.size
  for item in inserts do
    let encoded := item.cells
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
        let st ← requireStorage entityName spec.name spec.storage
        let pgTy := st.ddlType
        let hasPresent := cells.any fun c => match c with | .absent => false | _ => true
        let hasAbsent := cells.any fun c => match c with | .absent => true | _ => false
        if !hasPresent then
          -- Omitted from INSERT so PostgreSQL applies the table DEFAULT.
          pure ()
        else if !hasAbsent then
          let vAlias := s!"v_{colIdx}"
          let (bindElemTy, colBind) ← packColumnBind entityName spec cells
          binds := binds.push colBind
          unnestArgs := unnestArgs.push s!"${binds.size}::{bindElemTy}[]"
          valuesCols := valuesCols.push (quoteIdent vAlias)
          let valExpr :=
            if st.isArray then
              s!"_v.{quoteIdent vAlias}::{pgTy}"
            else
              s!"_v.{quoteIdent vAlias}"
          insertColNames := insertColNames.push (quoteIdent spec.name)
          selectExprs := selectExprs.push valExpr
        else
          let mAlias := s!"m_{colIdx}"
          let vAlias := s!"v_{colIdx}"
          let maskVals := cells.map fun c =>
            SqlValue.bool (match c with | .absent => false | _ => true)
          binds := binds.push (.const (.array maskVals (some "boolean")))
          unnestArgs := unnestArgs.push s!"${binds.size}::boolean[]"
          valuesCols := valuesCols.push (quoteIdent mAlias)
          let (bindElemTy, colBind) ← packColumnBind entityName spec cells
          binds := binds.push colBind
          unnestArgs := unnestArgs.push s!"${binds.size}::{bindElemTy}[]"
          valuesCols := valuesCols.push (quoteIdent vAlias)
          let valExpr :=
            if st.isArray then
              s!"_v.{quoteIdent vAlias}::{pgTy}"
            else
              s!"_v.{quoteIdent vAlias}"
          let elseExpr := match resolvedDefaults[colIdx]! with
            | some (.sqlExpr expr) => expr
            | _ => s!"NULL::{pgTy}"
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
    steps := #[.statement stmt]
    slots
  }

end AppFrame.Postgres.Insert
