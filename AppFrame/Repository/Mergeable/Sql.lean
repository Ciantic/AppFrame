module

public import AppFrame.Postgres
public import AppFrame.Repository.Mergeable.Core

namespace AppFrame.Repository.Mergeable

open AppFrame.Postgres (PgTypeKind SqlRow SqlValue TableSchema)

/-- Synthetic column alias used for `merge_action()` in `MERGE ... RETURNING`. -/
public def mergeActionCol : String := "_mergeAction"

/-- Quote a PostgreSQL identifier with double quotes, escaping embedded quotes. -/
public def quoteIdent (ident : String) : String :=
  "\"" ++ ident.replace "\"" "\"\"" ++ "\""

private def quoteTable (table : TableSchema) : String :=
  if table.schemaName == "public" || table.schemaName.isEmpty then
    quoteIdent table.name
  else
    s!"{quoteIdent table.schemaName}.{quoteIdent table.name}"

/-- Validate batch preconditions (non-empty, `maxBatchSize`, and no duplicate keys in the request). -/
public def checkBatchPreconditions {M : Type} [Mergeable M]
    (merges : Array (Mergeable.Merge M)) (limits : MergeLimits := {}) :
    Except MergeError Unit := do
  if merges.isEmpty then
    throw .emptyBatch
  if merges.size > limits.maxBatchSize then
    throw (.batchTooLarge merges.size limits.maxBatchSize)
  let mut seen : Array (Mergeable.Key M) := #[]
  for item in merges do
    let k := Mergeable.extractKey (M := M) item
    if seen.contains k then
      throw (.duplicateKey (Mergeable.keyToString (M := M) k))
    seen := seen.push k

private inductive ColPresence where
  | allAbsent
  | allPresent
  | mixed
  deriving BEq, Inhabited

private def identityCols (M : Type) [Mergeable M] : List (String × PgTypeKind) :=
  let pkCols := Mergeable.pkColumns M
  match Mergeable.ownerTenantColumn M with
  | some tc => if Mergeable.ownerTenantInPk M then pkCols else pkCols ++ [tc]
  | none => pkCols

private def encodeIdentity {M : Type} [Mergeable M] (item : Mergeable.Merge M) : Array SqlValue :=
  let pkVals := Mergeable.encodePk (M := M) item
  if Mergeable.ownerTenantInPk M then
    pkVals
  else
    match Mergeable.encodeOwnerTenant? (M := M) item with
    | some tv => pkVals.push tv
    | none => pkVals

private def isArrayPgType : PgTypeKind → Bool
  | .array _ => true
  | _ => false

private def renderDiagnosticSelect {M : Type} [Mergeable M]
    (merges : Array (Mergeable.Merge M)) (missingKeyStrs : Array String) :
    Option MergeRenderedSql := do
  let missingMerges := merges.filter fun m =>
    let kStr := Mergeable.keyToString (M := M) (Mergeable.extractKey (M := M) m)
    missingKeyStrs.contains kStr
  if missingMerges.isEmpty then
    none
  let table := Mergeable.table M
  let pkCols := Mergeable.pkColumns M
  let idCols := identityCols M
  if pkCols.isEmpty || idCols.isEmpty then
    none
  let selectSql := pkCols.map (fun (c, _) => quoteIdent c) |> ", ".intercalate
  if missingMerges.size == 1 then
    let m ← missingMerges[0]?
    let idVals := encodeIdentity (M := M) m
    let mut params : Array SqlValue := #[]
    let mut whereClauses : Array String := #[]
    for ((col, _), v) in idCols.zip idVals.toList do
      if v == .null then
        whereClauses := whereClauses.push s!"{quoteIdent col} IS NULL"
      else
        params := params.push v
        whereClauses := whereClauses.push s!"{quoteIdent col} = ${params.size}"
    let whereSql := " AND ".intercalate whereClauses.toList
    return {
      sql := s!"SELECT {selectSql} FROM {quoteTable table} WHERE {whereSql}"
      params
    }
  else
    let encodedIds := missingMerges.map (encodeIdentity (M := M))
    let hasNull := encodedIds.any (fun row => row.any (· == .null))
    match idCols with
    | [(col, pgTy)] =>
      if !hasNull then
        let colVals := encodedIds.map fun row => row[0]?.getD .null
        return {
          sql := s!"SELECT {selectSql} FROM {quoteTable table} WHERE {quoteIdent col} = ANY($1::{pgTy.toSql}[])"
          params := #[.array colVals (some pgTy)]
        }
      else
        let colVals := encodedIds.map fun row => row[0]?.getD .null
        let tSelectSql := pkCols.map (fun (c, _) => s!"_t.{quoteIdent c}") |> ", ".intercalate
        return {
          sql := s!"SELECT {tSelectSql} FROM {quoteTable table} AS _t JOIN unnest($1::{pgTy.toSql}[]) AS _v(\"k_0\") ON _t.{quoteIdent col} IS NOT DISTINCT FROM _v.\"k_0\""
          params := #[.array colVals (some pgTy)]
        }
    | _ =>
      let mut params : Array SqlValue := #[]
      let mut unnestArgs : Array String := #[]
      if !hasNull then
        let idColList := idCols.map (fun (c, _) => quoteIdent c) |> ", ".intercalate
        let mut colIdx := 0
        for (_, pgTy) in idCols do
          let colVals := encodedIds.map fun row => row[colIdx]?.getD .null
          params := params.push (.array colVals (some pgTy))
          unnestArgs := unnestArgs.push s!"${params.size}::{pgTy.toSql}[]"
          colIdx := colIdx + 1
        let unnestSql := ", ".intercalate unnestArgs.toList
        return {
          sql := s!"SELECT {selectSql} FROM {quoteTable table} WHERE ({idColList}) IN (SELECT * FROM unnest({unnestSql}))"
          params
        }
      else
        let mut aliasCols : Array String := #[]
        let mut joinPreds : Array String := #[]
        let mut colIdx := 0
        for (col, pgTy) in idCols do
          let alias := s!"k_{colIdx}"
          let colVals := encodedIds.map fun row => row[colIdx]?.getD .null
          params := params.push (.array colVals (some pgTy))
          unnestArgs := unnestArgs.push s!"${params.size}::{pgTy.toSql}[]"
          aliasCols := aliasCols.push (quoteIdent alias)
          if colVals.any (· == .null) then
            joinPreds := joinPreds.push s!"_t.{quoteIdent col} IS NOT DISTINCT FROM _v.{quoteIdent alias}"
          else
            joinPreds := joinPreds.push s!"_t.{quoteIdent col} = _v.{quoteIdent alias}"
          colIdx := colIdx + 1
        let unnestSql := ", ".intercalate unnestArgs.toList
        let aliasSql := ", ".intercalate aliasCols.toList
        let joinSql := " AND ".intercalate joinPreds.toList
        let tSelectSql := pkCols.map (fun (c, _) => s!"_t.{quoteIdent c}") |> ", ".intercalate
        return {
          sql := s!"SELECT {tSelectSql} FROM {quoteTable table} AS _t JOIN unnest({unnestSql}) AS _v({aliasSql}) ON {joinSql}"
          params
        }

private def encodeMergeColumnArray (spec : MergeColumnSpec)
    (encodedRows : Array (Array (Option SqlValue))) (colIdx : Nat) :
    Except MergeError (PgTypeKind × SqlValue) := do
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

/-- Render a parameterized PostgreSQL `MERGE INTO ... USING unnest(...) ... RETURNING merge_action(), ...`
statement, binding one typed column array per active column.

- Joins on primary key columns (`ON _t."pk" = _v."k_i"`).
- For tenant-owned models whose tenant column is not part of the PK, guards updates with
  `WHEN MATCHED AND _t."tenantId" = _v."tenant"` so cross-tenant collisions do not fall through
  to `INSERT` and roll back as `notFound`.
- For versioned models, guards updates with `_v."ver" IS NOT NULL AND _t."version" = _v."ver"`
  (incrementing `"version" = _t."version" + 1`) and guards inserts with `_v."ver" IS NULL`.
- `CreatedAt` is never overwritten on `UPDATE`; `UpdatedAt` auto-bumps to `now()` (or its
  `@[db_default]`) when omitted.
- Array-typed columns (`PgTypeKind.array`) are bound as `text[]` PostgreSQL array literals and cast
  back to their column array type so ragged arrays and `NULL` elements work cleanly with `unnest`. -/
public def renderMerge {M : Type} [Mergeable M]
    (merges : Array (Mergeable.Merge M))
    (returningCols : List String)
    (limits : MergeLimits := {}) : Except MergeError MergeRenderedSql := do
  checkBatchPreconditions (M := M) merges limits
  let table := Mergeable.table M
  let pkCols := Mergeable.pkColumns M
  let ownerTenantCol? := Mergeable.ownerTenantColumn M
  let tenantInPk := Mergeable.ownerTenantInPk M
  let separateTenantCol? := if tenantInPk then none else ownerTenantCol?
  let versionCol? := Mergeable.versionColumn M
  let mergeCols := Mergeable.mergeColumns M

  if pkCols.isEmpty then
    throw (.sqlError s!"model '{Mergeable.entityName M}' has no primary key columns")
  if returningCols.isEmpty then
    throw (.sqlError s!"model '{Mergeable.entityName M}' has no RETURNING columns")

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

  let mut presences : Array ColPresence := Array.mkEmpty mergeCols.length
  for idx in [:mergeCols.length] do
    let hasPresent := encodedRows.any (fun r => r[idx]!.isSome)
    let hasAbsent := encodedRows.any (fun r => r[idx]!.isNone)
    let p :=
      if !hasPresent then .allAbsent
      else if !hasAbsent then .allPresent
      else .mixed
    presences := presences.push p

  let mut params : Array SqlValue := #[]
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
  for (col, pgTy) in pkCols do
    let alias := s!"k_{pkIdx}"
    let colVals := encodedPks.map (fun row => row[pkIdx]?.getD .null)
    params := params.push (.array colVals (some pgTy))
    unnestArgs := unnestArgs.push s!"${params.size}::{pgTy.toSql}[]"
    valuesCols := valuesCols.push (quoteIdent alias)
    onClauses := onClauses.push s!"_t.{quoteIdent col} = _v.{quoteIdent alias}"
    insertColNames := insertColNames.push (quoteIdent col)
    insertValExprs := insertValExprs.push s!"_v.{quoteIdent alias}"
    pkIdx := pkIdx + 1

  -- Separate owner-tenant column (guarded in WHEN MATCHED, inserted on WHEN NOT MATCHED, never updated)
  if let some (tCol, tPgTy) := separateTenantCol? then
    let mut tenantVals : Array SqlValue := Array.mkEmpty merges.size
    for item in merges do
      let some tv := Mergeable.encodeOwnerTenant? (M := M) item
        | throw (.sqlError s!"model '{Mergeable.entityName M}' is tenant-owned but encodeOwnerTenant? returned none")
      tenantVals := tenantVals.push tv
    params := params.push (.array tenantVals (some tPgTy))
    unnestArgs := unnestArgs.push s!"${params.size}::{tPgTy.toSql}[]"
    valuesCols := valuesCols.push (quoteIdent "tenant")
    if tenantVals.any (· == .null) then
      matchedGuards := matchedGuards.push s!"_t.{quoteIdent tCol} IS NOT DISTINCT FROM _v.{quoteIdent "tenant"}"
    else
      matchedGuards := matchedGuards.push s!"_t.{quoteIdent tCol} = _v.{quoteIdent "tenant"}"
    insertColNames := insertColNames.push (quoteIdent tCol)
    insertValExprs := insertValExprs.push s!"_v.{quoteIdent "tenant"}"

  -- Optimistic concurrency version column
  if let some vc := versionCol? then
    let verVals := merges.map fun item =>
      (Mergeable.encodeVersion? (M := M) item).getD .null
    params := params.push (.array verVals (some .int8))
    unnestArgs := unnestArgs.push s!"${params.size}::int8[]"
    valuesCols := valuesCols.push (quoteIdent "ver")
    matchedGuards := matchedGuards.push s!"_v.{quoteIdent "ver"} IS NOT NULL"
    matchedGuards := matchedGuards.push s!"_t.{quoteIdent vc} = _v.{quoteIdent "ver"}"
    notMatchedGuards := notMatchedGuards.push s!"_v.{quoteIdent "ver"} IS NULL"
    setClauses := setClauses.push s!"{quoteIdent vc} = _t.{quoteIdent vc} + 1"

  -- Value columns
  for colIdx in [:mergeCols.length] do
    let some spec := mergeCols[colIdx]?
      | throw (.sqlError "merge column index out of bounds")
    let some presence := presences[colIdx]?
      | throw (.sqlError "presence index out of bounds")
    match presence with
    | .allAbsent =>
      -- Omitted from INSERT so PostgreSQL applies the column DEFAULT.
      if spec.isUpdatedAt then
        let defSql := spec.defaultSql.getD "now()"
        setClauses := setClauses.push s!"{quoteIdent spec.name} = {defSql}"
    | .allPresent =>
      let vAlias := s!"v_{colIdx}"
      let (bindElemTy, colArray) ← encodeMergeColumnArray spec encodedRows colIdx
      params := params.push colArray
      unnestArgs := unnestArgs.push s!"${params.size}::{bindElemTy.toSql}[]"
      valuesCols := valuesCols.push (quoteIdent vAlias)
      let valExpr :=
        if isArrayPgType spec.pgType then
          s!"_v.{quoteIdent vAlias}::{spec.pgType.toSql}"
        else
          s!"_v.{quoteIdent vAlias}"
      insertColNames := insertColNames.push (quoteIdent spec.name)
      insertValExprs := insertValExprs.push valExpr
      if !spec.isCreatedAt then
        setClauses := setClauses.push s!"{quoteIdent spec.name} = {valExpr}"
    | .mixed =>
      let mAlias := s!"m_{colIdx}"
      let vAlias := s!"v_{colIdx}"
      let maskVals := encodedRows.map fun r => SqlValue.bool r[colIdx]!.isSome
      params := params.push (.array maskVals (some .boolean))
      unnestArgs := unnestArgs.push s!"${params.size}::boolean[]"
      valuesCols := valuesCols.push (quoteIdent mAlias)
      let (bindElemTy, colArray) ← encodeMergeColumnArray spec encodedRows colIdx
      params := params.push colArray
      unnestArgs := unnestArgs.push s!"${params.size}::{bindElemTy.toSql}[]"
      valuesCols := valuesCols.push (quoteIdent vAlias)
      let valExpr :=
        if isArrayPgType spec.pgType then
          s!"_v.{quoteIdent vAlias}::{spec.pgType.toSql}"
        else
          s!"_v.{quoteIdent vAlias}"
      let insertElseExpr := spec.defaultSql.getD s!"NULL::{spec.pgType.toSql}"
      insertColNames := insertColNames.push (quoteIdent spec.name)
      insertValExprs := insertValExprs.push
        s!"CASE WHEN _v.{quoteIdent mAlias} THEN {valExpr} ELSE {insertElseExpr} END"
      if !spec.isCreatedAt then
        let updateElseExpr :=
          if spec.isUpdatedAt then
            spec.defaultSql.getD "now()"
          else
            s!"_t.{quoteIdent spec.name}"
        setClauses := setClauses.push
          s!"{quoteIdent spec.name} = CASE WHEN _v.{quoteIdent mAlias} THEN {valExpr} ELSE {updateElseExpr} END"

  if params.size > 65535 then
    throw (.sqlError "merge exceeds PostgreSQL 65535 bind-parameter limit")

  if setClauses.isEmpty then
    match pkCols.head? with
    | some (pkCol, _) =>
      setClauses := setClauses.push s!"{quoteIdent pkCol} = _t.{quoteIdent pkCol}"
    | none =>
      throw (.sqlError s!"model '{Mergeable.entityName M}' has no updatable columns")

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
    s!"MERGE INTO {quoteTable table} AS _t USING unnest({unnestSql}) AS _v({valuesColSql}) ON {onSql} WHEN MATCHED{matchedCondSql} THEN UPDATE SET {setSql} WHEN NOT MATCHED{notMatchedCondSql} THEN INSERT ({insertColsSql}) VALUES ({insertValsSql}) RETURNING {retSql}"
  return { sql, params }

private def decodeAction (row : SqlRow) : Except String MergeAction := do
  let raw : String ← row.get mergeActionCol
  MergeAction.fromSqlString raw

/-- Plan a batch merge returning `MergeOutcome (Mergeable.Result M)`
(`M.PKV` for versioned models, `M.PK` for unversioned). -/
public def planMerge {M : Type} [Mergeable M]
    (merges : Array (Mergeable.Merge M)) (limits : MergeLimits := {}) :
    Except MergeError (MergePlan (Mergeable.Result M)) := do
  let pkCols := (Mergeable.pkColumns M).map (·.1)
  let retCols := match Mergeable.versionColumn M with
    | some vc => pkCols ++ [vc]
    | none => pkCols
  let rendered ← renderMerge (M := M) merges retCols limits
  let expectedKeys := merges.map fun m =>
    Mergeable.keyToString (M := M) (Mergeable.extractKey (M := M) m)
  let isVersioned := (Mergeable.versionColumn M).isSome
  return {
    rendered
    expectedKeys
    decodeRowWithKey := fun row => do
      let action ← decodeAction row
      let res ← Mergeable.decodeResult (M := M) row
      let k := Mergeable.keyToString (M := M) (Mergeable.extractKeyFromResult (M := M) res)
      return (k, { action, value := res })
    diagnoseMissing? := fun missingKeys =>
      if isVersioned then renderDiagnosticSelect (M := M) merges missingKeys else none
  }

/-- Plan a batch merge returning `MergeOutcome M` (full `M` models via `RETURNING`). -/
public def planMergeReturning {M : Type} [Mergeable M]
    (merges : Array (Mergeable.Merge M)) (limits : MergeLimits := {}) :
    Except MergeError (MergePlan M) := do
  let allCols := (Mergeable.table M).columns.map (·.name)
  let rendered ← renderMerge (M := M) merges allCols limits
  let expectedKeys := merges.map fun m =>
    Mergeable.keyToString (M := M) (Mergeable.extractKey (M := M) m)
  let isVersioned := (Mergeable.versionColumn M).isSome
  return {
    rendered
    expectedKeys
    decodeRowWithKey := fun row => do
      let action ← decodeAction row
      let m ← Mergeable.decodeRow (M := M) row
      match Mergeable.extractKeyFromRow (M := M) m with
      | some k => return (Mergeable.keyToString (M := M) k, { action, value := m })
      | none => throw s!"Could not extract key from merged '{Mergeable.entityName M}' row"
    diagnoseMissing? := fun missingKeys =>
      if isVersioned then renderDiagnosticSelect (M := M) merges missingKeys else none
  }

end AppFrame.Repository.Mergeable
