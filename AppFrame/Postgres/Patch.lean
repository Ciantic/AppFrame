module

public import AppFrame.Dialect
public import AppFrame.Postgres.Codec
public import AppFrame.Postgres.Defaults

namespace AppFrame.Postgres.Patch

open AppFrame.Sql
open AppFrame.Repository
open AppFrame.Repository.Patchable
open AppFrame.Postgres (quoteDmlTable quoteIdent toPgArrayLiteral)

private def requireStorage (tableName colName : String) (s : Except String ColumnStorage) :
    Except PatchError ColumnStorage :=
  s.mapError fun err => .planError (.unsupportedType .postgres tableName colName err)

private def requireStoragePlan (tableName colName : String) (s : Except String ColumnStorage) :
    Except PlanError ColumnStorage :=
  s.mapError fun err => .unsupportedType .postgres tableName colName err

private inductive CellSource where
  | absent
  | supplied (v : SqlValue)
  | generated (slotIdx : Nat)
  deriving Inhabited

private def buildResultCols (table : TableSchema) (returningCols : List String) :
    Except PatchError (Array ResultColumn) := do
  let mut out : Array ResultColumn := Array.mkEmpty returningCols.length
  for name in returningCols do
    let some col := table.columns.find? (·.name == name)
      | throw (.sqlError s!"unknown RETURNING column '{name}'")
    out := out.push { alias := col.name, nullable := col.nullable }
  return out

private def packColumnBind (entityName : String) (spec : PatchColumnSpec) (cells : Array CellSource) :
    Except PatchError (String × Bind) := do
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

private def buildDiagnostic (input : WriteInput PatchColumnSpec)
    (target : Target) (patches : Array WriteRow) (missingOrdinals : Array Nat) :
    Except PlanError (Array Statement) := do
  let missingPatches := missingOrdinals.filterMap fun idx => patches[idx]?
  if missingPatches.isEmpty then
    return #[]
  let table := input.table
  let pkCols := input.pkColumns
  let wgCols := input.guardColumns
  if pkCols.isEmpty then
    return #[]
  let tSelectSql := pkCols.map (fun (c, _) => s!"_t.{quoteIdent c}") |> ", ".intercalate
  let resultCols : Array ResultColumn := pkCols.toArray.map fun (c, _) =>
    { alias := c, nullable := false }
  if missingPatches.size == 1 then
    let some p := missingPatches[0]? | return #[]
    let pkVals := p.pk
    let wgVals := p.guards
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
    let encodedPks := missingPatches.map (·.pk)
    let encodedWgs := missingPatches.map (·.guards)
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

  -- Resolve UpdatedAt defaults for PostgreSQL upfront
  let mut resolvedDefaults : Array (Option Defaults.PgDefault) := Array.mkEmpty patchCols.length
  for spec in patchCols do
    if spec.isUpdatedAt then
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
    else
      resolvedDefaults := resolvedDefaults.push none

  let mut encodedRows : Array (Array (Option SqlValue)) := Array.mkEmpty patches.size
  for item in patches do
    let encoded := item.cells
    if encoded.size != patchCols.length then
      throw (.sqlError s!"encoded patch length {encoded.size} does not match patch column count {patchCols.length}")
    encodedRows := encodedRows.push encoded

  -- Allocate slots for omitted UpdatedAt columns that use app generators
  let mut slots : Array GenSlot := #[]
  let mut cellMatrix : Array (Array CellSource) :=
    Array.replicate patchCols.length (Array.mkEmpty patches.size)
  for rowIdx in [:patches.size] do
    let row := encodedRows[rowIdx]!
    for colIdx in [:patchCols.length] do
      let some spec := patchCols[colIdx]? | throw (.sqlError "patch column index out of bounds")
      let cell ← match row[colIdx]! with
        | some v => pure (CellSource.supplied v)
        | none =>
          if spec.isUpdatedAt then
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
          else
            pure CellSource.absent
      cellMatrix := cellMatrix.modify colIdx (·.push cell)

  let resultColumns ← buildResultCols table returningCols
  let mut binds : Array Bind := #[]

  let stmt : Statement ←
    if patches.size == 1 then
      let some item := patches[0]?
        | throw (.sqlError "empty patch batch")
      let mut setClauses : Array String := #[]
      for colIdx in [:patchCols.length] do
        let some spec := patchCols[colIdx]? | throw (.sqlError "patch column index out of bounds")
        match (cellMatrix[colIdx]!)[0]! with
        | .supplied v =>
          binds := binds.push (.const v)
          setClauses := setClauses.push s!"{quoteIdent spec.name} = ${binds.size}"
        | .generated slotIdx =>
          binds := binds.push (.slot slotIdx s!"{entityName}.{spec.name}")
          setClauses := setClauses.push s!"{quoteIdent spec.name} = ${binds.size}"
        | .absent =>
          if spec.isUpdatedAt then
            if let some (.sqlExpr expr) := resolvedDefaults[colIdx]! then
              setClauses := setClauses.push s!"{quoteIdent spec.name} = {expr}"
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

      let setSql := ", ".intercalate setClauses.toList
      let whereSql := " AND ".intercalate whereClauses.toList
      let retSql := returningCols.map quoteIdent |> ", ".intercalate
      pure {
        sql := s!"UPDATE {quoteDmlTable table} SET {setSql} WHERE {whereSql} RETURNING {retSql}"
        binds
        resultColumns
      }
    else
      let mut encodedPks : Array (Array SqlValue) := Array.mkEmpty patches.size
      let mut encodedWgs : Array (Array (Option SqlValue)) := Array.mkEmpty patches.size
      for item in patches do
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
      let mut setClauses : Array String := #[]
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
        let mut verVals : Array SqlValue := Array.mkEmpty patches.size
        for item in patches do
          let some verVal := item.version
            | throw (.sqlError s!"model '{entityName}' is versioned but encodeVersion? returned none")
          verVals := verVals.push verVal
        binds := binds.push (.const (.array verVals (some "int8")))
        unnestArgs := unnestArgs.push s!"${binds.size}::int8[]"
        valuesCols := valuesCols.push (quoteIdent "ver")
        setClauses := setClauses.push s!"{quoteIdent vc} = _t.{quoteIdent vc} + 1"
        whereClauses := whereClauses.push s!"_t.{quoteIdent vc} = _v.{quoteIdent "ver"}"

      for colIdx in [:patchCols.length] do
        let some spec := patchCols[colIdx]? | throw (.sqlError "patch column index out of bounds")
        let cells := cellMatrix[colIdx]!
        let st ← requireStorage entityName spec.name spec.storage
        let pgTy := st.ddlType
        let hasPresent := cells.any fun c => match c with | .absent => false | _ => true
        let hasAbsent := cells.any fun c => match c with | .absent => true | _ => false
        if !hasPresent then
          if spec.isUpdatedAt then
            if let some (.sqlExpr expr) := resolvedDefaults[colIdx]! then
              setClauses := setClauses.push s!"{quoteIdent spec.name} = {expr}"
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
          setClauses := setClauses.push s!"{quoteIdent spec.name} = {valExpr}"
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
          let elseExpr :=
            if spec.isUpdatedAt then
              match resolvedDefaults[colIdx]! with
              | some (.sqlExpr expr) => expr
              | _ => s!"_t.{quoteIdent spec.name}"
            else
              s!"_t.{quoteIdent spec.name}"
          setClauses := setClauses.push
            s!"{quoteIdent spec.name} = CASE WHEN _v.{quoteIdent mAlias} THEN {valExpr} ELSE {elseExpr} END"

      if binds.size > target.bindBudget then
        throw (.planError (.bindBudgetExceeded .postgres binds.size target.bindBudget))

      let setSql := ", ".intercalate setClauses.toList
      let unnestSql := ", ".intercalate unnestArgs.toList
      let valuesColSql := ", ".intercalate valuesCols.toList
      let whereSql := " AND ".intercalate whereClauses.toList
      let retSql := returningCols.map (fun c => s!"_t.{quoteIdent c}") |> ", ".intercalate
      pure {
        sql := s!"UPDATE {quoteDmlTable table} AS _t SET {setSql} FROM unnest({unnestSql}) AS _v({valuesColSql}) WHERE {whereSql} RETURNING {retSql}"
        binds
        resultColumns
      }

  return {
    steps := #[.statement stmt]
    slots
    diagnostics? := if versionCol?.isSome then some (buildDiagnostic input target patches) else none
  }

end AppFrame.Postgres.Patch
