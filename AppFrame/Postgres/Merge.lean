module

public import AppFrame.Sql
public import AppFrame.Repository.Plan
public import AppFrame.Repository.Mergeable.Core
public import AppFrame.Postgres.Codec
public import AppFrame.Postgres.Defaults

namespace AppFrame.Postgres.Merge

open AppFrame.Sql
open AppFrame.Repository
open AppFrame.Repository.Mergeable
open AppFrame.Postgres (PgTypeKind quoteDmlTable quoteIdent toPgArrayLiteral toPgTypeKind)

private inductive CellSource where
  | absent
  | supplied (v : SqlValue)
  | generated (slotIdx : Nat)

private def isArraySqlType : SqlTypeKind → Bool
  | .array _ => true
  | _ => false

private def buildResultCols (table : TableSchema) (returningCols : List String) :
    Except MergeError (Array ResultColumn) := do
  let mut out : Array ResultColumn := Array.mkEmpty (returningCols.length + 1)
  out := out.push { alias := mergeActionCol, sqlType := .text, nullable := false }
  for name in returningCols do
    let some col := table.columns.find? (·.name == name)
      | throw (.sqlError s!"unknown RETURNING column '{name}'")
    out := out.push { alias := col.name, sqlType := col.sqlType, nullable := col.nullable }
  return out

private def packColumnBind (spec : MergeColumnSpec) (cells : Array CellSource) :
    Except MergeError (PgTypeKind × Bind) := do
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

private def identityCols (M : Type) [Mergeable M] : List (String × SqlTypeKind) :=
  Mergeable.pkColumns M ++ Mergeable.separateWriteGuardColumns M

private def encodeIdentity {M : Type} [Mergeable M] (item : Mergeable.Merge M) : Array SqlValue :=
  Mergeable.encodePk (M := M) item ++ Mergeable.encodeSeparateWriteGuards (M := M) item

private def buildDiagnostic {M : Type} [Mergeable M]
    (target : Target) (merges : Array (Mergeable.Merge M)) (missingOrdinals : Array Nat) :
    Except PlanError (Array Statement) := do
  let missingMerges := missingOrdinals.filterMap fun idx => merges[idx]?
  if missingMerges.isEmpty then
    return #[]
  let table := Mergeable.table M
  let pkCols := Mergeable.pkColumns M
  let idCols := identityCols M
  if pkCols.isEmpty || idCols.isEmpty then
    return #[]
  let resultCols : Array ResultColumn := pkCols.toArray.map fun (c, ty) =>
    { alias := c, sqlType := ty, nullable := false }
  let selectSql := pkCols.map (fun (c, _) => quoteIdent c) |> ", ".intercalate
  if missingMerges.size == 1 then
    let some m := missingMerges[0]? | return #[]
    let idVals := encodeIdentity (M := M) m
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
    let encodedIds := missingMerges.map (encodeIdentity (M := M))
    let hasNull := encodedIds.any (fun row => row.any (· == .null))
    match idCols with
    | [(col, sqlTy)] =>
      let pgTy := toPgTypeKind sqlTy
      let colVals := encodedIds.map fun row => row[0]?.getD .null
      let binds : Array Bind := #[.const (.array colVals (some sqlTy))]
      if binds.size > target.bindBudget then
        throw (.bindBudgetExceeded .postgres binds.size target.bindBudget)
      if !hasNull then
        return #[{
          sql := s!"SELECT {selectSql} FROM {quoteDmlTable table} WHERE {quoteIdent col} = ANY($1::{pgTy.toSql}[])"
          binds
          resultColumns := resultCols
        }]
      else
        let tSelectSql := pkCols.map (fun (c, _) => s!"_t.{quoteIdent c}") |> ", ".intercalate
        return #[{
          sql := s!"SELECT {tSelectSql} FROM {quoteDmlTable table} AS _t JOIN unnest($1::{pgTy.toSql}[]) AS _v(\"k_0\") ON _t.{quoteIdent col} IS NOT DISTINCT FROM _v.\"k_0\""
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
        let pgTy := toPgTypeKind sqlTy
        let alias := s!"k_{colIdx}"
        let colVals := encodedIds.map fun row => row[colIdx]?.getD .null
        binds := binds.push (.const (.array colVals (some sqlTy)))
        unnestArgs := unnestArgs.push s!"${binds.size}::{pgTy.toSql}[]"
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

private def decodeAction (row : SqlRow) : Except String MergeAction := do
  let raw : String ← row.get mergeActionCol
  MergeAction.fromSqlString raw

private def reorderByKeys {α : Type} (expectedKeys : Array String)
    (rows : Array (Option Nat × SqlRow))
    (decodeWithKey : SqlRow → Except String (String × MergeOutcome α)) :
    Except String (Array (MergeOutcome α)) := do
  let mut byKey : Array (String × MergeOutcome α) := Array.mkEmpty rows.size
  for (_, row) in rows do
    let (k, v) ← decodeWithKey row
    if byKey.any (·.1 == k) then
      throw s!"duplicate returned key '{k}' from merge"
    byKey := byKey.push (k, v)
  let mut ordered : Array (MergeOutcome α) := Array.mkEmpty expectedKeys.size
  for ek in expectedKeys do
    match byKey.find? (·.1 == ek) with
    | some (_, v) => ordered := ordered.push v
    | none => throw s!"missing returned row for key '{ek}'"
  return ordered

private def buildMergePlan {M α : Type} [Mergeable M]
    (target : Target)
    (merges : Array (Mergeable.Merge M))
    (returningCols : List String)
    (decodeWithKey : SqlRow → Except String (String × MergeOutcome α))
    (limits : MergeLimits := {}) : Except MergeError (MergePlan α) := do
  checkBatchPreconditions (M := M) merges limits
  let table := Mergeable.table M
  let pkCols := Mergeable.pkColumns M
  let separateWgCols := Mergeable.separateWriteGuardColumns M
  let versionCol? := Mergeable.versionColumn M
  let mergeCols := Mergeable.mergeColumns M
  let entityName := Mergeable.entityName M
  let resolver := Mergeable.defaultResolver M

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
          if (resolver .postgres spec.colIndex).isNone then
            throw (.planError (.invalidPlan
              s!"missing runtime default resolver for {entityName}.{spec.name} on PostgreSQL"))
        resolvedDefaults := resolvedDefaults.push (some pgDef)
      | .error pe => throw (.planError pe)
    | none =>
      resolvedDefaults := resolvedDefaults.push none

  let mut encodedPks : Array (Array SqlValue) := Array.mkEmpty merges.size
  let mut encodedRows : Array (Array (Option SqlValue)) := Array.mkEmpty merges.size
  for item in merges do
    let pkVals := Mergeable.encodePk (M := M) item
    if pkVals.size != pkCols.length then
      throw (.sqlError s!"encoded PK length {pkVals.size} does not match PK column count {pkCols.length}")
    encodedPks := encodedPks.push pkVals
    let encoded := Mergeable.encodeMergeCells (M := M) item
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
    let isVersionedUpdate := versionCol?.isSome && (Mergeable.encodeVersion? (M := M) item).isSome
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
              sqlType := spec.sqlType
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
    let pgTy := toPgTypeKind sqlTy
    let alias := s!"k_{pkIdx}"
    let colVals := encodedPks.map (fun row => row[pkIdx]?.getD .null)
    binds := binds.push (.const (.array colVals (some sqlTy)))
    unnestArgs := unnestArgs.push s!"${binds.size}::{pgTy.toSql}[]"
    valuesCols := valuesCols.push (quoteIdent alias)
    onClauses := onClauses.push s!"_t.{quoteIdent col} = _v.{quoteIdent alias}"
    insertColNames := insertColNames.push (quoteIdent col)
    insertValExprs := insertValExprs.push s!"_v.{quoteIdent alias}"
    pkIdx := pkIdx + 1

  -- Separate write-guard columns
  if !separateWgCols.isEmpty then
    let mut encodedWgs : Array (Array SqlValue) := Array.mkEmpty merges.size
    for item in merges do
      let wgVals := Mergeable.encodeSeparateWriteGuards (M := M) item
      if wgVals.size != separateWgCols.length then
        throw (.sqlError s!"encoded write-guard length {wgVals.size} does not match separate write-guard column count {separateWgCols.length}")
      encodedWgs := encodedWgs.push wgVals
    let mut wgIdx := 0
    for (wgCol, wgSqlTy) in separateWgCols do
      let wgPgTy := toPgTypeKind wgSqlTy
      let alias := s!"wg_{wgIdx}"
      let colVals := encodedWgs.map fun row => row[wgIdx]?.getD .null
      binds := binds.push (.const (.array colVals (some wgSqlTy)))
      unnestArgs := unnestArgs.push s!"${binds.size}::{wgPgTy.toSql}[]"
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
      (Mergeable.encodeVersion? (M := M) item).getD .null
    binds := binds.push (.const (.array verVals (some .int64)))
    unnestArgs := unnestArgs.push s!"${binds.size}::int8[]"
    valuesCols := valuesCols.push (quoteIdent "ver")
    matchedGuards := matchedGuards.push s!"_v.{quoteIdent "ver"} IS NOT NULL"
    matchedGuards := matchedGuards.push s!"_t.{quoteIdent vc} = _v.{quoteIdent "ver"}"
    notMatchedGuards := notMatchedGuards.push s!"_v.{quoteIdent "ver"} IS NULL"
    setClauses := setClauses.push s!"{quoteIdent vc} = _t.{quoteIdent vc} + 1"

  -- Value columns
  for colIdx in [:mergeCols.length] do
    let some spec := mergeCols[colIdx]? | throw (.sqlError "merge column index out of bounds")
    let pgTy := toPgTypeKind spec.sqlType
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
        let (bindElemTy, colBind) ← packColumnBind spec origCells
        binds := binds.push colBind
        unnestArgs := unnestArgs.push s!"${binds.size}::{bindElemTy.toSql}[]"
        valuesCols := valuesCols.push (quoteIdent vAlias)
        let valExpr :=
          if isArraySqlType spec.sqlType then
            s!"_v.{quoteIdent vAlias}::{pgTy.toSql}"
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
        binds := binds.push (.const (.array maskVals (some .boolean)))
        unnestArgs := unnestArgs.push s!"${binds.size}::boolean[]"
        valuesCols := valuesCols.push (quoteIdent mAlias)
        let (bindElemTy, colBind) ← packColumnBind spec origCells
        binds := binds.push colBind
        unnestArgs := unnestArgs.push s!"${binds.size}::{bindElemTy.toSql}[]"
        valuesCols := valuesCols.push (quoteIdent vAlias)
        let valExpr :=
          if isArraySqlType spec.sqlType then
            s!"_v.{quoteIdent vAlias}::{pgTy.toSql}"
          else
            s!"_v.{quoteIdent vAlias}"
        let insertElseExpr := match resolvedDefaults[colIdx]! with
          | some (.sqlExpr expr) => expr
          | _ => s!"NULL::{pgTy.toSql}"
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
      let (bindElemTy, colBind) ← packColumnBind spec candCells
      binds := binds.push colBind
      unnestArgs := unnestArgs.push s!"${binds.size}::{bindElemTy.toSql}[]"
      valuesCols := valuesCols.push (quoteIdent vAlias)
      let valExpr :=
        if isArraySqlType spec.sqlType then
          s!"_v.{quoteIdent vAlias}::{pgTy.toSql}"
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
          binds := binds.push (.const (.array maskVals (some .boolean)))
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
  let expectedKeys := merges.map fun m =>
    Mergeable.keyToString (M := M) (Mergeable.extractKey (M := M) m)
  let isVersioned := versionCol?.isSome

  return {
    plan := {
      target
      slots
      defaultResolver := resolver
      steps := #[.statement stmt]
      expectedCount := merges.size
      expectedKeys
      extractRowKey? := some fun row => (·.1) <$> decodeWithKey row
      hasVersionCheck := isVersioned
      diagnostics? := if isVersioned then some (buildDiagnostic (M := M) target merges) else none
      decodeResult := fun rows => reorderByKeys expectedKeys rows decodeWithKey
    }
  }

/-- Plan a PostgreSQL batch merge returning `MergeOutcome (Mergeable.Result M)`. -/
public def planMerge {M : Type} [Mergeable M]
    (target : Target) (merges : Array (Mergeable.Merge M)) (limits : MergeLimits := {}) :
    Except MergeError (MergePlan (Mergeable.Result M)) :=
  let pkCols := (Mergeable.pkColumns M).map (·.1)
  let retCols := match Mergeable.versionColumn M with
    | some vc => pkCols ++ [vc]
    | none => pkCols
  buildMergePlan target merges retCols (fun row => do
    let action ← decodeAction row
    let res ← Mergeable.decodeResult (M := M) row
    let k := Mergeable.keyToString (M := M) (Mergeable.extractKeyFromResult (M := M) res)
    return (k, { action, value := res })) limits

/-- Plan a PostgreSQL batch merge returning `MergeOutcome M`. -/
public def planMergeReturning {M : Type} [Mergeable M]
    (target : Target) (merges : Array (Mergeable.Merge M)) (limits : MergeLimits := {}) :
    Except MergeError (MergePlan M) :=
  let allCols := (Mergeable.table M).columns.map (·.name)
  buildMergePlan target merges allCols (fun row => do
    let action ← decodeAction row
    let m ← Mergeable.decodeRow (M := M) row
    match Mergeable.extractKeyFromRow (M := M) m with
    | some k => return (Mergeable.keyToString (M := M) k, { action, value := m })
    | none => throw s!"Could not extract key from merged '{Mergeable.entityName M}' row") limits

end AppFrame.Postgres.Merge
