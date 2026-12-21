module

public import AppFrame.Dialect
public import AppFrame.Sqlite.Codec
public import AppFrame.Sqlite.Defaults

namespace AppFrame.Sqlite.Merge

open AppFrame.Sql
open AppFrame.Repository
open AppFrame.Repository.Mergeable
open AppFrame.Sqlite (encodeStorageValue physicalType quoteIdent quoteTable)

private def buildResultCols (table : TableSchema) (returningCols : List String) :
    Except MergeError (Array ResultColumn) := do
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

private def identityCols (input : WriteInput MergeColumnSpec) : List (String × SqlTypeKind) :=
  input.pkColumns ++ input.guardColumns

private def encodeIdentity (item : WriteRow) : Array SqlValue :=
  item.pk ++ item.separateGuards

private def buildDiagnostic (input : WriteInput MergeColumnSpec)
    (target : Target) (merges : Array WriteRow) (missingOrdinals : Array Nat) :
    Except PlanError (Array Statement) := do
  let table := input.table
  let tblIdent ← quoteTable table
  let pkCols := input.pkColumns
  let idCols := identityCols input
  if pkCols.isEmpty || idCols.isEmpty then
    return #[]
  let selectSql := pkCols.map (fun (c, _) => quoteIdent c) |> ", ".intercalate
  let resultCols : Array ResultColumn := pkCols.toArray.map fun (c, ty) =>
    { alias := c, sqlType := ty, nullable := false }

  let mut stmts : Array Statement := #[]
  for idx in missingOrdinals do
    if let some m := merges[idx]? then
      let idVals := encodeIdentity m
      let mut binds : Array Bind := #[]
      let mut whereClauses : Array String := #[]
      for ((col, ty), v) in idCols.zip idVals.toList do
        if v == .null then
          whereClauses := whereClauses.push s!"{quoteIdent col} IS NULL"
        else
          let enc ← match encodeStorageValue v (some ty) with
            | .ok sv => pure sv
            | .error err => throw (.invalidPlan err)
          binds := binds.push (.const enc)
          whereClauses := whereClauses.push s!"{quoteIdent col} = ?"
      if binds.size > target.bindBudget then
        throw (.bindBudgetExceeded .sqlite binds.size target.bindBudget)
      let whereSql := " AND ".intercalate whereClauses.toList
      stmts := stmts.push {
        sql := s!"SELECT {selectSql} FROM {tblIdent} WHERE {whereSql}"
        binds
        resultColumns := resultCols
      }
  return stmts

private def buildUpdateStmt (input : WriteInput MergeColumnSpec)
    (target : Target) (tblIdent : String) (retSql : String) (resultColumns : Array ResultColumn)
    (item : WriteRow)
    (encodedCells : Array (Option SqlValue))
    (resolvedDefaults : Array (Option Defaults.SqliteDefault))
    (rowSlots : Array (Option Nat))
    (versionVal? : Option SqlValue) : Except MergeError Statement := do
  let entityName := input.entityName
  let pkCols := input.pkColumns
  let separateWgCols := input.guardColumns
  let versionCol? := input.versionColumn
  let mergeCols := input.columns

  let mut setClauses : Array String := #[]
  let mut binds : Array Bind := #[]

  if let some vc := versionCol? then
    setClauses := setClauses.push s!"{quoteIdent vc} = {quoteIdent vc} + 1"

  for colIdx in [:mergeCols.length] do
    let some spec := mergeCols[colIdx]? | throw (.sqlError "merge column index out of bounds")
    if spec.isCreatedAt then
      -- Never overwrite CreatedAt on UPDATE
      pure ()
    else
      match encodedCells[colIdx]! with
      | some v =>
        let enc ← match encodeStorageValue v (some spec.sqlType) with
          | .ok sv => pure sv
          | .error err => throw (.sqlError err)
        binds := binds.push (.const enc)
        setClauses := setClauses.push s!"{quoteIdent spec.name} = ?"
      | none =>
        if spec.isUpdatedAt then
          match rowSlots[colIdx]!, resolvedDefaults[colIdx]! with
          | some slotIdx, _ =>
            binds := binds.push (makeEncodedSlotBind slotIdx s!"{entityName}.{spec.name}" spec.sqlType)
            setClauses := setClauses.push s!"{quoteIdent spec.name} = ?"
          | none, some (.sqlExpr expr) =>
            setClauses := setClauses.push s!"{quoteIdent spec.name} = {expr}"
          | none, some (.rawSqlExpr expr) =>
            setClauses := setClauses.push s!"{quoteIdent spec.name} = ({expr})"
          | none, _ => pure ()

  if setClauses.isEmpty then
    match pkCols.head? with
    | some (pkCol, _) =>
      setClauses := setClauses.push s!"{quoteIdent pkCol} = {quoteIdent pkCol}"
    | none =>
      throw (.sqlError s!"model '{entityName}' has no updatable columns")

  let pkVals := item.pk
  let wgVals := item.separateGuards
  let mut whereClauses : Array String := #[]
  for ((col, ty), v) in pkCols.zip pkVals.toList do
    if v == .null then
      whereClauses := whereClauses.push s!"{quoteIdent col} IS NULL"
    else
      let enc ← match encodeStorageValue v (some ty) with
        | .ok sv => pure sv
        | .error err => throw (.sqlError err)
      binds := binds.push (.const enc)
      whereClauses := whereClauses.push s!"{quoteIdent col} = ?"
  for ((col, ty), v) in separateWgCols.zip wgVals.toList do
    if v == .null then
      whereClauses := whereClauses.push s!"{quoteIdent col} IS NULL"
    else
      let enc ← match encodeStorageValue v (some ty) with
        | .ok sv => pure sv
        | .error err => throw (.sqlError err)
      binds := binds.push (.const enc)
      whereClauses := whereClauses.push s!"{quoteIdent col} = ?"
  if let (some vc, some verVal) := (versionCol?, versionVal?) then
    let enc ← match encodeStorageValue verVal (some .int64) with
      | .ok sv => pure sv
      | .error err => throw (.sqlError err)
    binds := binds.push (.const enc)
    whereClauses := whereClauses.push s!"{quoteIdent vc} = ?"

  if binds.size > target.bindBudget then
    throw (.planError (.bindBudgetExceeded .sqlite binds.size target.bindBudget))

  let setSql := ", ".intercalate setClauses.toList
  let whereSql := " AND ".intercalate whereClauses.toList
  return {
    sql := s!"UPDATE {tblIdent} SET {setSql} WHERE {whereSql} RETURNING {retSql}"
    binds
    resultColumns
  }

private def buildInsertOnConflictStmt (input : WriteInput MergeColumnSpec)
    (target : Target) (tblIdent : String) (retSql : String) (resultColumns : Array ResultColumn)
    (item : WriteRow)
    (encodedCells : Array (Option SqlValue))
    (rowSlots : Array (Option Nat)) : Except MergeError Statement := do
  let entityName := input.entityName
  let pkCols := input.pkColumns
  let separateWgCols := input.guardColumns
  let mergeCols := input.columns

  let mut colNames : Array String := #[]
  let mut binds : Array Bind := #[]

  let pkVals := item.pk
  for ((col, ty), v) in pkCols.zip pkVals.toList do
    let enc ← match encodeStorageValue v (some ty) with
      | .ok sv => pure sv
      | .error err => throw (.sqlError err)
    colNames := colNames.push (quoteIdent col)
    binds := binds.push (.const enc)

  let wgVals := item.separateGuards
  for ((col, ty), v) in separateWgCols.zip wgVals.toList do
    let enc ← match encodeStorageValue v (some ty) with
      | .ok sv => pure sv
      | .error err => throw (.sqlError err)
    colNames := colNames.push (quoteIdent col)
    binds := binds.push (.const enc)

  for colIdx in [:mergeCols.length] do
    let some spec := mergeCols[colIdx]? | throw (.sqlError "merge column index out of bounds")
    match encodedCells[colIdx]! with
    | some v =>
      let enc ← match encodeStorageValue v (some spec.sqlType) with
        | .ok sv => pure sv
        | .error err => throw (.sqlError err)
      colNames := colNames.push (quoteIdent spec.name)
      binds := binds.push (.const enc)
    | none =>
      if let some slotIdx := rowSlots[colIdx]! then
        colNames := colNames.push (quoteIdent spec.name)
        binds := binds.push (makeEncodedSlotBind slotIdx s!"{entityName}.{spec.name}" spec.sqlType)

  if binds.size > target.bindBudget then
    throw (.planError (.bindBudgetExceeded .sqlite binds.size target.bindBudget))

  let pkTargetSql := pkCols.map (fun (c, _) => quoteIdent c) |> ", ".intercalate
  let colsSql := ", ".intercalate colNames.toList
  let phsSql := List.replicate colNames.size "?" |> ", ".intercalate
  return {
    sql := s!"INSERT INTO {tblIdent} ({colsSql}) VALUES ({phsSql}) ON CONFLICT ({pkTargetSql}) DO NOTHING RETURNING {retSql}"
    binds
    resultColumns
  }

public def compileMerge (target : Target) (input : WriteInput MergeColumnSpec)
    (merges : Array WriteRow) : Except MergeError WriteProgram := do
  let returningCols := input.returningCols
  let table := input.table
  let pkCols := input.pkColumns
  let versionCol? := input.versionColumn
  let mergeCols := input.columns
  let entityName := input.entityName
  let resolver := input.defaultResolver
  if pkCols.isEmpty then
    throw (.sqlError s!"model '{entityName}' has no primary key columns")
  if returningCols.isEmpty then
    throw (.sqlError s!"model '{entityName}' has no RETURNING columns")

  let tblIdent ← match quoteTable table with
    | .ok t => pure t
    | .error pe => throw (.planError pe)

  for tc in table.columns do
    if let .error pe := physicalType entityName tc.name tc.sqlType then
      throw (.planError pe)

  let mut resolvedDefaults : Array (Option Defaults.SqliteDefault) := Array.mkEmpty mergeCols.length
  for spec in mergeCols do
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
  let retSql := returningCols.map quoteIdent |> ", ".intercalate
  let updateTag : RowTag := { column := mergeActionCol, value := .text "UPDATE" }
  let insertTag : RowTag := { column := mergeActionCol, value := .text "INSERT" }

  let mut slots : Array GenSlot := #[]
  let mut steps : Array WriteStep := Array.mkEmpty merges.size

  for rowIdx in [:merges.size] do
    let some item := merges[rowIdx]?
      | throw (.sqlError "merge row index out of bounds")
    let encodedCells := item.cells
    if encodedCells.size != mergeCols.length then
      throw (.sqlError s!"encoded merge length {encodedCells.size} does not match merge column count {mergeCols.length}")
    let verVal? := item.version
    let isVersionedUpdate := versionCol?.isSome && verVal?.isSome
    let isVersionedInsert := versionCol?.isSome && verVal?.isNone

    -- Allocate GenSlots in (rowIdx, colIdx) order
    let mut rowSlots : Array (Option Nat) := Array.mkEmpty mergeCols.length
    for colIdx in [:mergeCols.length] do
      let some spec := mergeCols[colIdx]?
        | throw (.sqlError "merge column index out of bounds")
      if encodedCells[colIdx]!.isSome then
        rowSlots := rowSlots.push none
      else
        let needGen := match resolvedDefaults[colIdx]! with
          | some (.appGen _) =>
            if isVersionedUpdate then spec.isUpdatedAt
            else true
          | _ => false
        if needGen then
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
            rowSlots := rowSlots.push (some slotIdx)
          | _ => rowSlots := rowSlots.push none
        else
          rowSlots := rowSlots.push none

    if isVersionedUpdate then
      let updStmt ← buildUpdateStmt input target tblIdent retSql resultColumns
        item encodedCells resolvedDefaults rowSlots verVal?
      steps := steps.push (.statement updStmt (rowIndex? := some rowIdx) (tag? := some updateTag))
    else if isVersionedInsert then
      let insStmt ← buildInsertOnConflictStmt input target tblIdent retSql resultColumns
        item encodedCells rowSlots
      steps := steps.push (.statement insStmt (rowIndex? := some rowIdx) (tag? := some insertTag))
    else
      -- Unversioned merge: try guarded UPDATE first; on 0 rows run INSERT ... ON CONFLICT (pk) DO NOTHING
      let updStmt ← buildUpdateStmt input target tblIdent retSql resultColumns
        item encodedCells resolvedDefaults rowSlots none
      let insStmt ← buildInsertOnConflictStmt input target tblIdent retSql resultColumns
        item encodedCells rowSlots
      steps := steps.push (.conditional
        (first := updStmt)
        (firstTag? := some updateTag)
        (fallback := insStmt)
        (fallbackTag? := some insertTag)
        (rowIndex? := some rowIdx))

  return {
    steps
    slots
    diagnostics? := if versionCol?.isSome then some (buildDiagnostic input target merges) else none
  }

end AppFrame.Sqlite.Merge
