module

public import AppFrame.Dialect
public import AppFrame.Postgres.Codec
public import AppFrame.Postgres.Defaults

namespace AppFrame.Postgres.Merge

open AppFrame.Sql
open AppFrame.Repository
open AppFrame.Repository.Mergeable
open AppFrame.Postgres (quoteDmlTable quoteIdent toPgArrayLiteral)

private def requireStorage (tableName colName : String) (s : Except String ColumnStorage) :
    Except MergeError ColumnStorage :=
  s.mapError fun err => .planError (.unsupportedType .postgres tableName colName err)

private def requireStoragePlan (tableName colName : String) (s : Except String ColumnStorage) :
    Except PlanError ColumnStorage :=
  s.mapError fun err => .unsupportedType .postgres tableName colName err

private inductive CellSource where
  | absent
  | supplied (v : SqlValue)
  | generated (slotIdx : Nat)

private def buildResultCols (table : TableSchema) (returningCols : List String) :
    Except MergeError (Array ResultColumn) := do
  let mut out : Array ResultColumn := Array.mkEmpty (returningCols.length + 1)
  out := out.push { alias := mergeActionCol, nullable := false }
  for name in returningCols do
    let some col := table.columns.find? (·.name == name)
      | throw (.sqlError s!"unknown RETURNING column '{name}'")
    out := out.push { alias := col.name, nullable := col.nullable }
  return out

private def packColumnBind (entityName : String) (spec : MergeColumnSpec) (cells : Array CellSource) :
    Except MergeError (String × Bind) := do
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

private def identityCols (input : WriteInput MergeColumnSpec) : List (String × Except String ColumnStorage) :=
  input.pkColumns ++ input.guardColumns

private def encodeIdentity (item : WriteRow) : Array SqlValue :=
  item.pk ++ item.separateGuards

private def buildDiagnostic (input : WriteInput MergeColumnSpec)
    (target : Target) (merges : Array WriteRow) (missingOrdinals : Array Nat) :
    Except PlanError (Array Statement) := do
  let missingMerges := missingOrdinals.filterMap fun idx => merges[idx]?
  if missingMerges.isEmpty then
    return #[]
  let table := input.table
  let pkCols := input.pkColumns
  let idCols := identityCols input
  if pkCols.isEmpty || idCols.isEmpty then
    return #[]
  let resultCols : Array ResultColumn := pkCols.toArray.map fun (c, _) =>
    { alias := c, nullable := false }
  let selectSql := pkCols.map (fun (c, _) => quoteIdent c) |> ", ".intercalate
  if missingMerges.size == 1 then
    let some m := missingMerges[0]? | return #[]
    let idVals := encodeIdentity m
    let mut binds : Array Bind := #[]
    let mut whereClauses : Array String := #[]
    for ((col, _), v) in idCols.zip idVals.toList do
      if v == .null then
        whereClauses := whereClauses.push s!"{quoteIdent col} IS NULL"
      else
        binds := binds.push (.const v)
        whereClauses := whereClauses.push s!"{quoteIdent col} = ${binds.size}"
    if binds.size > target.bindBudget then
      throw (.bindBudgetExceeded .postgres binds.size target.bindBudget)
    let whereSql := " AND ".intercalate whereClauses.toList
    return #[{
      sql := s!"SELECT {selectSql} FROM {quoteDmlTable table} WHERE {whereSql}"
      binds
      resultColumns := resultCols
    }]
  else
    let encodedIds := missingMerges.map (encodeIdentity)
    let hasNull := encodedIds.any (fun row => row.any (· == .null))
    match idCols with
    | [(col, sqlTy)] =>
      let st ← requireStoragePlan input.entityName col sqlTy
      let pgTy := st.ddlType
      let colVals := encodedIds.map fun row => row[0]?.getD .null
      let binds : Array Bind := #[.const (.array colVals (some pgTy))]
      if binds.size > target.bindBudget then
        throw (.bindBudgetExceeded .postgres binds.size target.bindBudget)
      if !hasNull then
        return #[{
          sql := s!"SELECT {selectSql} FROM {quoteDmlTable table} WHERE {quoteIdent col} = ANY($1::{pgTy}[])"
          binds
          resultColumns := resultCols
        }]
      else
        let tSelectSql := pkCols.map (fun (c, _) => s!"_t.{quoteIdent c}") |> ", ".intercalate
        return #[{
          sql := s!"SELECT {tSelectSql} FROM {quoteDmlTable table} AS _t JOIN unnest($1::{pgTy}[]) AS _v(\"k_0\") ON _t.{quoteIdent col} IS NOT DISTINCT FROM _v.\"k_0\""
          binds
          resultColumns := resultCols
        }]
    | many =>
      let mut binds : Array Bind := #[]
      let mut unnestArgs : Array String := #[]
      let mut aliasCols : Array String := #[]
      let mut joinPreds : Array String := #[]
      let mut colIdx := 0
      for (col, sqlTy) in many do
        let st ← requireStoragePlan input.entityName col sqlTy
        let pgTy := st.ddlType
        let alias := s!"k_{colIdx}"
        let colVals := encodedIds.map fun row => row[colIdx]?.getD .null
        binds := binds.push (.const (.array colVals (some pgTy)))
        unnestArgs := unnestArgs.push s!"${binds.size}::{pgTy}[]"
        aliasCols := aliasCols.push (quoteIdent alias)
        if colVals.any (· == .null) then
          joinPreds := joinPreds.push s!"_t.{quoteIdent col} IS NOT DISTINCT FROM _v.{quoteIdent alias}"
        else
          joinPreds := joinPreds.push s!"_t.{quoteIdent col} = _v.{quoteIdent alias}"
        colIdx := colIdx + 1
      if binds.size > target.bindBudget then
        throw (.bindBudgetExceeded .postgres binds.size target.bindBudget)
      let tSelectSql := pkCols.map (fun (c, _) => s!"_t.{quoteIdent c}") |> ", ".intercalate
      let unnestSql := ", ".intercalate unnestArgs.toList
      let aliasSql := ", ".intercalate aliasCols.toList
      let joinSql := " AND ".intercalate joinPreds.toList
      return #[{
        sql := s!"SELECT {tSelectSql} FROM {quoteDmlTable table} AS _t JOIN unnest({unnestSql}) AS _v({aliasSql}) ON {joinSql}"
        binds
        resultColumns := resultCols
      }]

public def compileMerge (target : Target) (input : WriteInput MergeColumnSpec)
    (merges : Array WriteRow) : Except MergeError WriteProgram := do
  let returningCols := input.returningCols
  let table := input.table
  let pkCols := input.pkColumns
  let separateWgCols := input.guardColumns
  let versionCol? := input.versionColumn
  let mergeCols := input.columns
  let entityName := input.entityName
  let resolver := input.defaultResolver

  if pkCols.isEmpty then
    throw (.sqlError s!"model '{entityName}' has no primary key columns")
  if returningCols.isEmpty then
    throw (.sqlError s!"model '{entityName}' has no RETURNING columns")

  -- Resolve all defaults for PostgreSQL upfront
  let mut resolvedDefaults : Array (Option Defaults.PgDefault) := Array.mkEmpty mergeCols.length
  for spec in mergeCols do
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

  let mut encodedPks : Array (Array SqlValue) := Array.mkEmpty merges.size
  let mut encodedRows : Array (Array (Option SqlValue)) := Array.mkEmpty merges.size
  for item in merges do
    let pkVals := item.pk
    if pkVals.size != pkCols.length then
      throw (.sqlError s!"encoded PK length {pkVals.size} does not match PK column count {pkCols.length}")
    encodedPks := encodedPks.push pkVals
    let encoded := item.cells
    if encoded.size != mergeCols.length then
      throw (.sqlError s!"encoded merge length {encoded.size} does not match merge column count {mergeCols.length}")
    encodedRows := encodedRows.push encoded

  -- Allocate slots in input order, then model field order.
  -- Keep original presence separate from generated candidates so omitted defaulted fields never overwrite on UPDATE!
  let mut slots : Array GenSlot := #[]
  let mut suppliedMatrix : Array (Array CellSource) :=
    Array.replicate mergeCols.length (Array.mkEmpty merges.size)
  let mut candidateMatrix : Array (Array CellSource) :=
    Array.replicate mergeCols.length (Array.mkEmpty merges.size)

  for rowIdx in [:merges.size] do
    let some item := merges[rowIdx]? | throw (.sqlError "merge row index out of bounds")
    let row := encodedRows[rowIdx]!
    let isVersionedUpdate := versionCol?.isSome && (item.version).isSome
    for colIdx in [:mergeCols.length] do
      let some spec := mergeCols[colIdx]? | throw (.sqlError "merge column index out of bounds")
      match row[colIdx]! with
      | some v =>
        suppliedMatrix := suppliedMatrix.modify colIdx (·.push (.supplied v))
        candidateMatrix := candidateMatrix.modify colIdx (·.push (.supplied v))
      | none =>
        suppliedMatrix := suppliedMatrix.modify colIdx (·.push .absent)
        let needGen := match resolvedDefaults[colIdx]! with
          | some (.appGen _) =>
            if isVersionedUpdate then spec.isUpdatedAt
            else true
          | _ => false
        if needGen then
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
            candidateMatrix := candidateMatrix.modify colIdx (·.push (.generated slotIdx))
          | _ => candidateMatrix := candidateMatrix.modify colIdx (·.push .absent)
        else
          candidateMatrix := candidateMatrix.modify colIdx (·.push .absent)

  let mut binds : Array Bind := #[]
  let mut unnestArgs : Array String := #[]
  let mut valuesCols : Array String := #[]
  let mut onClauses : Array String := #[]
  let mut matchedGuards : Array String := #[]
  let mut notMatchedGuards : Array String := #[]
  let mut setClauses : Array String := #[]
  let mut insertColNames : Array String := #[]
  let mut insertValExprs : Array String := #[]

  -- Primary keys
  let mut pkIdx := 0
  for (col, sqlTy) in pkCols do
    let st ← requireStorage entityName col sqlTy
    let pgTy := st.ddlType
    let alias := s!"k_{pkIdx}"
    let colVals := encodedPks.map (fun row => row[pkIdx]?.getD .null)
    binds := binds.push (.const (.array colVals (some pgTy)))
    unnestArgs := unnestArgs.push s!"${binds.size}::{pgTy}[]"
    valuesCols := valuesCols.push (quoteIdent alias)
    onClauses := onClauses.push s!"_t.{quoteIdent col} = _v.{quoteIdent alias}"
    insertColNames := insertColNames.push (quoteIdent col)
    insertValExprs := insertValExprs.push s!"_v.{quoteIdent alias}"
    pkIdx := pkIdx + 1

  -- Separate write-guard columns
  if !separateWgCols.isEmpty then
    let mut encodedWgs : Array (Array SqlValue) := Array.mkEmpty merges.size
    for item in merges do
      let wgVals := item.separateGuards
      if wgVals.size != separateWgCols.length then
        throw (.sqlError s!"encoded write-guard length {wgVals.size} does not match separate write-guard column count {separateWgCols.length}")
      encodedWgs := encodedWgs.push wgVals
    let mut wgIdx := 0
    for (wgCol, wgSqlTy) in separateWgCols do
      let wgSt ← requireStorage entityName wgCol wgSqlTy
      let wgPgTy := wgSt.ddlType
      let alias := s!"wg_{wgIdx}"
      let colVals := encodedWgs.map fun row => row[wgIdx]?.getD .null
      binds := binds.push (.const (.array colVals (some wgPgTy)))
      unnestArgs := unnestArgs.push s!"${binds.size}::{wgPgTy}[]"
      valuesCols := valuesCols.push (quoteIdent alias)
      if colVals.any (· == .null) then
        matchedGuards := matchedGuards.push s!"_t.{quoteIdent wgCol} IS NOT DISTINCT FROM _v.{quoteIdent alias}"
      else
        matchedGuards := matchedGuards.push s!"_t.{quoteIdent wgCol} = _v.{quoteIdent alias}"
      insertColNames := insertColNames.push (quoteIdent wgCol)
      insertValExprs := insertValExprs.push s!"_v.{quoteIdent alias}"
      wgIdx := wgIdx + 1

  -- Optimistic concurrency version column
  if let some vc := versionCol? then
    let verVals := merges.map fun item =>
      (item.version).getD .null
    binds := binds.push (.const (.array verVals (some "int8")))
    unnestArgs := unnestArgs.push s!"${binds.size}::int8[]"
    valuesCols := valuesCols.push (quoteIdent "ver")
    matchedGuards := matchedGuards.push s!"_v.{quoteIdent "ver"} IS NOT NULL"
    matchedGuards := matchedGuards.push s!"_t.{quoteIdent vc} = _v.{quoteIdent "ver"}"
    notMatchedGuards := notMatchedGuards.push s!"_v.{quoteIdent "ver"} IS NULL"
    setClauses := setClauses.push s!"{quoteIdent vc} = _t.{quoteIdent vc} + 1"

  -- Value columns
  for colIdx in [:mergeCols.length] do
    let some spec := mergeCols[colIdx]? | throw (.sqlError "merge column index out of bounds")
    let st ← requireStorage entityName spec.name spec.storage
    let pgTy := st.ddlType
    let origCells := suppliedMatrix[colIdx]!
    let candCells := candidateMatrix[colIdx]!
    let origHasPresent := origCells.any fun c => match c with | .absent => false | _ => true
    let origHasAbsent := origCells.any fun c => match c with | .absent => true | _ => false
    let hasGenerated := candCells.any fun c => match c with | .generated _ => true | _ => false

    if !hasGenerated then
      -- Standard PostgreSQL path (identical SQL snapshots to original!)
      if !origHasPresent then
        -- Omitted from INSERT so PostgreSQL applies the column DEFAULT.
        if spec.isUpdatedAt then
          if let some (.sqlExpr expr) := resolvedDefaults[colIdx]! then
            setClauses := setClauses.push s!"{quoteIdent spec.name} = {expr}"
      else if !origHasAbsent then
        let vAlias := s!"v_{colIdx}"
        let (bindElemTy, colBind) ← packColumnBind entityName spec origCells
        binds := binds.push colBind
        unnestArgs := unnestArgs.push s!"${binds.size}::{bindElemTy}[]"
        valuesCols := valuesCols.push (quoteIdent vAlias)
        let valExpr :=
          if st.isArray then
            s!"_v.{quoteIdent vAlias}::{pgTy}"
          else
            s!"_v.{quoteIdent vAlias}"
        insertColNames := insertColNames.push (quoteIdent spec.name)
        insertValExprs := insertValExprs.push valExpr
        if !spec.isCreatedAt then
          setClauses := setClauses.push s!"{quoteIdent spec.name} = {valExpr}"
      else
        let mAlias := s!"m_{colIdx}"
        let vAlias := s!"v_{colIdx}"
        let maskVals := origCells.map fun c =>
          SqlValue.bool (match c with | .absent => false | _ => true)
        binds := binds.push (.const (.array maskVals (some "boolean")))
        unnestArgs := unnestArgs.push s!"${binds.size}::boolean[]"
        valuesCols := valuesCols.push (quoteIdent mAlias)
        let (bindElemTy, colBind) ← packColumnBind entityName spec origCells
        binds := binds.push colBind
        unnestArgs := unnestArgs.push s!"${binds.size}::{bindElemTy}[]"
        valuesCols := valuesCols.push (quoteIdent vAlias)
        let valExpr :=
          if st.isArray then
            s!"_v.{quoteIdent vAlias}::{pgTy}"
          else
            s!"_v.{quoteIdent vAlias}"
        let insertElseExpr := match resolvedDefaults[colIdx]! with
          | some (.sqlExpr expr) => expr
          | _ => s!"NULL::{pgTy}"
        insertColNames := insertColNames.push (quoteIdent spec.name)
        insertValExprs := insertValExprs.push
          s!"CASE WHEN _v.{quoteIdent mAlias} THEN {valExpr} ELSE {insertElseExpr} END"
        if !spec.isCreatedAt then
          let updateElseExpr :=
            if spec.isUpdatedAt then
              match resolvedDefaults[colIdx]! with
              | some (.sqlExpr expr) => expr
              | _ => s!"_t.{quoteIdent spec.name}"
            else
              s!"_t.{quoteIdent spec.name}"
          setClauses := setClauses.push
            s!"{quoteIdent spec.name} = CASE WHEN _v.{quoteIdent mAlias} THEN {valExpr} ELSE {updateElseExpr} END"
    else
      -- Column has application-generated candidates!
      -- `candCells` has supplied values + generated slots (so INSERT always uses `v_i`).
      -- For UPDATE: if `isUpdatedAt`, use `v_i`; otherwise use original presence mask `m_i` so omitted defaulted cells never overwrite existing values!
      let vAlias := s!"v_{colIdx}"
      let (bindElemTy, colBind) ← packColumnBind entityName spec candCells
      binds := binds.push colBind
      unnestArgs := unnestArgs.push s!"${binds.size}::{bindElemTy}[]"
      valuesCols := valuesCols.push (quoteIdent vAlias)
      let valExpr :=
        if st.isArray then
          s!"_v.{quoteIdent vAlias}::{pgTy}"
        else
          s!"_v.{quoteIdent vAlias}"
      insertColNames := insertColNames.push (quoteIdent spec.name)
      insertValExprs := insertValExprs.push valExpr
      if !spec.isCreatedAt then
        if spec.isUpdatedAt then
          setClauses := setClauses.push s!"{quoteIdent spec.name} = {valExpr}"
        else if origHasPresent then
          let mAlias := s!"m_{colIdx}"
          let maskVals := origCells.map fun c =>
            SqlValue.bool (match c with | .absent => false | _ => true)
          binds := binds.push (.const (.array maskVals (some "boolean")))
          unnestArgs := unnestArgs.push s!"${binds.size}::boolean[]"
          valuesCols := valuesCols.push (quoteIdent mAlias)
          setClauses := setClauses.push
            s!"{quoteIdent spec.name} = CASE WHEN _v.{quoteIdent mAlias} THEN {valExpr} ELSE _t.{quoteIdent spec.name} END"
        else
          -- All rows omitted this non-UpdatedAt defaulted column: preserve existing column on UPDATE.
          pure ()

  if binds.size > target.bindBudget then
    throw (.planError (.bindBudgetExceeded .postgres binds.size target.bindBudget))

  if setClauses.isEmpty then
    match pkCols.head? with
    | some (pkCol, _) =>
      setClauses := setClauses.push s!"{quoteIdent pkCol} = _t.{quoteIdent pkCol}"
    | none =>
      throw (.sqlError s!"model '{entityName}' has no updatable columns")

  let resultColumns ← buildResultCols table returningCols
  let unnestSql := ", ".intercalate unnestArgs.toList
  let valuesColSql := ", ".intercalate valuesCols.toList
  let onSql := " AND ".intercalate onClauses.toList
  let matchedCondSql :=
    if matchedGuards.isEmpty then ""
    else " AND " ++ (" AND ".intercalate matchedGuards.toList)
  let notMatchedCondSql :=
    if notMatchedGuards.isEmpty then ""
    else " AND " ++ (" AND ".intercalate notMatchedGuards.toList)
  let setSql := ", ".intercalate setClauses.toList
  let insertColsSql := ", ".intercalate insertColNames.toList
  let insertValsSql := ", ".intercalate insertValExprs.toList
  let retColsSql := returningCols.map (fun c => s!"_t.{quoteIdent c}") |> ", ".intercalate
  let retSql := s!"merge_action() AS {quoteIdent mergeActionCol}, {retColsSql}"
  let sql :=
    s!"MERGE INTO {quoteDmlTable table} AS _t USING unnest({unnestSql}) AS _v({valuesColSql}) ON {onSql} WHEN MATCHED{matchedCondSql} THEN UPDATE SET {setSql} WHEN NOT MATCHED{notMatchedCondSql} THEN INSERT ({insertColsSql}) VALUES ({insertValsSql}) RETURNING {retSql}"

  let stmt : Statement := { sql, binds, resultColumns }
  return {
    steps := #[.statement stmt]
    slots
    diagnostics? := if versionCol?.isSome then some (buildDiagnostic input target merges) else none
  }

end AppFrame.Postgres.Merge
