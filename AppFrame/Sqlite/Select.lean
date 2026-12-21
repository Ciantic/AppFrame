module

public import AppFrame.Sql
public import AppFrame.Repository.Plan
public import AppFrame.Repository.Queryable.Core
public import AppFrame.Repository.Queryable.Projection
public import AppFrame.Sqlite.Codec

namespace AppFrame.Sqlite.Select

open AppFrame.Sql
open AppFrame.Repository
open AppFrame.Repository.Queryable
open AppFrame.Sqlite (encodeStorageValue physicalType quoteIdent quoteTable)

private def orderDirToSql : OrderDir → String
  | .asc => "ASC NULLS LAST"
  | .desc => "DESC NULLS FIRST"

private partial def skipSqlTrivia : List Char → List Char
  | c :: cs =>
    if c.isWhitespace then
      skipSqlTrivia cs
    else if c == '-' && cs.head? == some '-' then
      skipLineComment cs.tail!
    else if c == '/' && cs.head? == some '*' then
      skipBlockComment cs.tail!
    else
      c :: cs
  | [] => []
where
  skipLineComment : List Char → List Char
    | '\n' :: rest => skipSqlTrivia rest
    | _ :: rest => skipLineComment rest
    | [] => []
  skipBlockComment : List Char → List Char
    | '*' :: '/' :: rest => skipSqlTrivia rest
    | _ :: rest => skipBlockComment rest
    | [] => []

private def startsWithSqlKeyword (cs : List Char) (kw : String) : Bool :=
  let rec go : List Char → List Char → Bool
    | [], [] => true
    | [], next :: _ => next.isWhitespace || next == '('
    | k :: ks, c :: cs' => c.toUpper == k.toUpper && go ks cs'
    | _ :: _, [] => false
  go kw.toList cs

/-- Normalize and validate a SQLite subquery SQL string. -/
public def normalizeSubquerySql (modelName : String) (raw : String) : Except PlanError String := do
  let mut sql := raw.trimAscii.toString
  if sql.endsWith ";" then
    sql := (sql.dropEnd 1).toString.trimAscii.toString
  if sql.isEmpty then
    throw (.invalidPlan s!"SQLite subquery SQL on '{modelName}' must not be empty")
  let headChars := skipSqlTrivia sql.toList
  let validStart :=
    headChars.head? == some '(' ||
    startsWithSqlKeyword headChars "SELECT" ||
    startsWithSqlKeyword headChars "WITH" ||
    startsWithSqlKeyword headChars "VALUES"
  if !validStart then
    throw (.invalidPlan s!"SQLite subquery SQL on '{modelName}' must start with SELECT, WITH, VALUES, or '('")
  return sql

private def quoteSource (source : QuerySource) : Except PlanError String :=
  match source with
  | .table schema _ => quoteTable schema
  | .subquery name bsql _ =>
    match bsql.sqlite with
    | some raw => do
      let sql ← normalizeSubquerySql name raw
      return s!"({sql}) AS {quoteIdent "__appframe_src"}"
    | none => .error (.missingSubqueryVariant .sqlite name)

/-- Validate that a single operator is supported on `col` in SQLite. -/
public def validateOpForColumn (modelName : String) (col : ColMeta) (op : QueryOp) :
    Except PlanError Unit := do
  if op == .like then
    throw (.unsupportedOperator .sqlite modelName col.name "like")
  match col.sqlType with
  | .json | .jsonb | .array _ =>
    if op == .isNull && col.nullable then
      pure ()
    else
      throw (.unsupportedOperator .sqlite modelName col.name op.toWireName)
  | _ =>
    match op with
    | .overlaps | .containsAll =>
      throw (.unsupportedOperator .sqlite modelName col.name op.toWireName)
    | _ => pure ()

/-- Validate that a `QuerySource` and all advertised column types, orderings, and operators
are supported on SQLite (used at route registration and planning). -/
public def validateSource (source : QuerySource) (cols : List ColMeta) : Except PlanError Unit := do
  let _ ← quoteSource source
  for col in cols do
    let _ ← physicalType source.name col.name col.sqlType
    if col.orderable && (col.sqlType.isJson || col.sqlType.isArray) then
      throw (.unsupportedFeature .sqlite "ordering on JSON/collection column"
        s!"{source.name}.{col.name} cannot be ordered on SQLite")
    for op in col.allowedOps do
      validateOpForColumn source.name col op
  return ()

private def findCol? (cols : List ColMeta) (name : String) : Option ColMeta :=
  cols.find? fun c => c.name == name

private def dedupStrings (xs : List String) : List String :=
  xs.foldl (fun acc x => if acc.contains x then acc else acc ++ [x]) []

private def extractText? : SqlValue → Option String
  | .text s => some s
  | _ => none

private def encodeBind (v : SqlValue) (kind? : Option SqlTypeKind := none) :
    Except PlanError SqlValue :=
  match encodeStorageValue v kind? with
  | .ok sv => .ok sv
  | .error err => .error (.invalidPlan err)

private def checkBudget (target : Target) (bindCount : Nat) : Except PlanError Unit :=
  if bindCount > target.bindBudget then
    .error (.bindBudgetExceeded .sqlite bindCount target.bindBudget)
  else
    .ok ()

private def buildResultCols (cols : List ColMeta) (selectCols : List String) :
    Except PlanError (Array ResultColumn) := do
  let mut out : Array ResultColumn := Array.mkEmpty selectCols.length
  for name in selectCols do
    let some col := findCol? cols name
      | throw (.invalidPlan s!"unknown column '{name}' in result projection")
    let _ ← physicalType "" col.name col.sqlType
    out := out.push { alias := col.name, sqlType := col.sqlType, nullable := col.nullable }
  return out

private partial def renderFilterNode (modelName : String) (cols : List ColMeta)
    (f : RawFilter) (params : Array SqlValue) :
    Except PlanError (String × Array SqlValue) := do
  match f with
  | .leaf field op val =>
    let some col := findCol? cols field
      | throw (.invalidPlan s!"unknown column '{field}' in filter")
    if !(col.allowedOps.contains op) then
      throw (.invalidPlan s!"operator '{op.toWireName}' is not allowed on column '{field}'")
    validateOpForColumn modelName col op
    let qCol := quoteIdent col.name
    match op, val with
    | .eq, .scalar _ sv =>
      let enc ← encodeBind sv (some col.sqlType)
      return (s!"{qCol} = ?", params.push enc)
    | .neq, .scalar _ sv =>
      let enc ← encodeBind sv (some col.sqlType)
      return (s!"{qCol} != ?", params.push enc)
    | .gt, .scalar _ sv =>
      let enc ← encodeBind sv (some col.sqlType)
      return (s!"{qCol} > ?", params.push enc)
    | .gte, .scalar _ sv =>
      let enc ← encodeBind sv (some col.sqlType)
      return (s!"{qCol} >= ?", params.push enc)
    | .lt, .scalar _ sv =>
      let enc ← encodeBind sv (some col.sqlType)
      return (s!"{qCol} < ?", params.push enc)
    | .lte, .scalar _ sv =>
      let enc ← encodeBind sv (some col.sqlType)
      return (s!"{qCol} <= ?", params.push enc)
    | .between, .range _ _ lo hi =>
      let encLo ← encodeBind lo (some col.sqlType)
      let encHi ← encodeBind hi (some col.sqlType)
      return (s!"{qCol} BETWEEN ? AND ?", params.push encLo |>.push encHi)
    | .any, .list _ svs _ =>
      if svs.isEmpty then
        throw (.invalidPlan s!"operator 'any' on column '{field}' requires a non-empty list")
      let mut p := params
      let mut phs : List String := []
      for sv in svs do
        if sv == .null then
          throw (.invalidPlan s!"operator 'any' on column '{field}' does not allow null elements")
        let enc ← encodeBind sv (some col.sqlType)
        p := p.push enc
        phs := phs ++ ["?"]
      let listSql := ", ".intercalate phs
      return (s!"{qCol} IN ({listSql})", p)
    | .notAny, .list _ svs _ =>
      if svs.isEmpty then
        throw (.invalidPlan s!"operator 'notAny' on column '{field}' requires a non-empty list")
      let mut p := params
      let mut phs : List String := []
      for sv in svs do
        if sv == .null then
          throw (.invalidPlan s!"operator 'notAny' on column '{field}' does not allow null elements")
        let enc ← encodeBind sv (some col.sqlType)
        p := p.push enc
        phs := phs ++ ["?"]
      let listSql := ", ".intercalate phs
      return (s!"{qCol} NOT IN ({listSql})", p)
    | .isNull, .isNull true =>
      return (s!"{qCol} IS NULL", params)
    | .isNull, .isNull false =>
      return (s!"{qCol} IS NOT NULL", params)
    | .iLike, .scalar _ sv =>
      let enc ← encodeBind sv (some col.sqlType)
      return (s!"{qCol} LIKE ? ESCAPE '\\'", params.push enc)
    | .startsWith, .scalar _ sv =>
      let some s := extractText? sv
        | throw (.invalidPlan s!"operator 'startsWith' on column '{field}' requires a text value")
      if s.isEmpty then
        return (s!"{qCol} IS NOT NULL", params)
      let p1 := params.push (.int64 (Int64.ofNat s.length)) |>.push (.text s)
      return (s!"substr({qCol}, 1, ?) = ?", p1)
    | .endsWith, .scalar _ sv =>
      let some s := extractText? sv
        | throw (.invalidPlan s!"operator 'endsWith' on column '{field}' requires a text value")
      if s.isEmpty then
        return (s!"{qCol} IS NOT NULL", params)
      let len := Int64.ofNat s.length
      let p1 := params.push (.int64 len) |>.push (.int64 len) |>.push (.text s)
      return (s!"(length({qCol}) >= ? AND substr({qCol}, length({qCol}) - ? + 1) = ?)", p1)
    | .contains, .scalar _ sv =>
      let some s := extractText? sv
        | throw (.invalidPlan s!"operator 'contains' on text column '{field}' requires a text value")
      if s.isEmpty then
        return (s!"{qCol} IS NOT NULL", params)
      return (s!"instr({qCol}, ?) > 0", params.push (.text s))
    | _, _ =>
      throw (.invalidPlan s!"invalid value shape for operator '{op.toWireName}' on column '{field}'")
  | .and children =>
    if children.isEmpty then
      throw (.invalidPlan "`and` filter group must not be empty")
    let mut parts : List String := []
    let mut curParams := params
    for child in children do
      let (sql, nextParams) ← renderFilterNode modelName cols child curParams
      parts := parts ++ [sql]
      curParams := nextParams
    return ("(" ++ String.intercalate " AND " parts ++ ")", curParams)
  | .or children =>
    if children.isEmpty then
      throw (.invalidPlan "`or` filter group must not be empty")
    let mut parts : List String := []
    let mut curParams := params
    for child in children do
      let (sql, nextParams) ← renderFilterNode modelName cols child curParams
      parts := parts ++ [sql]
      curParams := nextParams
    return ("(" ++ String.intercalate " OR " parts ++ ")", curParams)

private def renderTopFilters (modelName : String) (cols : List ColMeta)
    (fs : List RawFilter) (params : Array SqlValue) :
    Except PlanError (Option String × Array SqlValue) := do
  if fs.isEmpty then
    return (none, params)
  let mut parts : List String := []
  let mut curParams := params
  for f in fs do
    let (sql, nextParams) ← renderFilterNode modelName cols f curParams
    parts := parts ++ [sql]
    curParams := nextParams
  return (some (String.intercalate " AND " parts), curParams)

private def resolveSelectCols (cols : List ColMeta)
    (selectOpt : Option (List String)) (extraCols : List String) : Except PlanError (List String) := do
  let base ← match selectOpt with
    | none => pure (cols.map (·.name))
    | some sel =>
      if sel.isEmpty then
        throw (.invalidPlan "`select` cannot be an empty list")
      for name in sel do
        if (findCol? cols name).isNone then
          throw (.invalidPlan s!"unknown column '{name}' in `select`")
      pure sel
  for extra in extraCols do
    if (findCol? cols extra).isNone then
      throw (.invalidPlan s!"unknown extra select column '{extra}'")
  return dedupStrings (base ++ extraCols)

private def renderOrderByClause (source : QuerySource) (cols : List ColMeta)
    (terms : List RawOrderTerm) : Except PlanError String := do
  let mut resolved : List RawOrderTerm := []
  for t in terms do
    let some col := findCol? cols t.field
      | throw (.invalidPlan s!"unknown column '{t.field}' in `orderBy`")
    if !col.orderable then
      throw (.invalidPlan s!"column '{t.field}' is not orderable")
    if col.sqlType.isJson || col.sqlType.isArray then
      throw (.unsupportedFeature .sqlite "ordering on JSON/collection column"
        s!"{source.name}.{col.name} cannot be ordered on SQLite")
    resolved := resolved ++ [t]
  for tb in source.tiebreaker do
    if !(resolved.any fun t => t.field == tb) then
      resolved := resolved ++ [{ field := tb, dir := .asc }]
  if resolved.isEmpty then
    return ""
  let parts := resolved.map fun t => s!"{quoteIdent t.field} {orderDirToSql t.dir}"
  return " ORDER BY " ++ String.intercalate ", " parts

/-- Render a single-source `RawQuery` into a SQLite `Statement`. -/
public def renderSelect (target : Target) (source : QuerySource) (cols : List ColMeta) (q : RawQuery)
    (extraSelectCols : List String := []) (limits : QueryLimits := {})
    (applyDefaultLimit : Bool := true) : Except PlanError Statement := do
  let fromSql ← quoteSource source
  let selectCols ← resolveSelectCols cols q.select extraSelectCols
  let resultColumns ← buildResultCols cols selectCols
  let selectSql := selectCols.map quoteIdent |> String.intercalate ", "
  let (whereOpt, p1) ← renderTopFilters source.name cols q.filters #[]
  let whereSql := match whereOpt with
    | some w => s!" WHERE {w}"
    | none => ""
  let orderSql ← renderOrderByClause source cols q.orderBy
  let mut params := p1
  let effectiveLimit := if applyDefaultLimit then some (q.limit.getD limits.defaultLimit) else q.limit
  let pagingSql ← match effectiveLimit, q.offset with
    | some lim, some off =>
      if lim < 1 || lim > limits.maxLimit then
        throw (.invalidPlan s!"`limit` must be between 1 and {limits.maxLimit} (got {lim})")
      params := params.push (.int64 (Int64.ofNat lim)) |>.push (.int64 (Int64.ofNat off))
      pure " LIMIT ? OFFSET ?"
    | some lim, none =>
      if lim < 1 || lim > limits.maxLimit then
        throw (.invalidPlan s!"`limit` must be between 1 and {limits.maxLimit} (got {lim})")
      params := params.push (.int64 (Int64.ofNat lim))
      pure " LIMIT ?"
    | none, some off =>
      params := params.push (.int64 (Int64.ofNat off))
      pure " LIMIT -1 OFFSET ?"
    | none, none => pure ""
  checkBudget target params.size
  let sql := s!"SELECT {selectSql} FROM {fromSql}{whereSql}{orderSql}{pagingSql}"
  return { sql, binds := params.map Bind.const, resultColumns }

private def buildChildSqlWithParentPred (fromSql selectSql parentPred : String)
    (childWhereOpt : Option String) (isMany : Bool) (orderSql : String)
    (targetJoinCols : List String) (hasPaging : Bool) : String :=
  let whereSql := match childWhereOpt with
    | some w => s!" WHERE {parentPred} AND {w}"
    | none => s!" WHERE {parentPred}"
  if !isMany then
    s!"SELECT {selectSql} FROM {fromSql}{whereSql}"
  else if !hasPaging then
    s!"SELECT {selectSql} FROM {fromSql}{whereSql}{orderSql}"
  else
    let partitionCols := targetJoinCols.map quoteIdent |> String.intercalate ", "
    let overOrder := if orderSql.isEmpty then s!"ORDER BY {partitionCols}" else orderSql.trimAscii.toString
    let rnCol := quoteIdent "__appframe_rn"
    let subAlias := quoteIdent "__appframe_sub"
    let innerSql :=
      s!"SELECT {selectSql}, ROW_NUMBER() OVER (PARTITION BY {partitionCols} {overOrder}) AS {rnCol} FROM {fromSql}{whereSql}"
    s!"SELECT {selectSql} FROM ({innerSql}) AS {subAlias} WHERE {rnCol} > ? AND {rnCol} <= ? ORDER BY {rnCol}"

/-- Compile a SQLite child split-query `ChildTemplate` that chunks parent tuples against `target.bindBudget`. -/
public def compileChildTemplate (target : Target) (path : List String)
    (source : QuerySource) (cols : List ColMeta)
    (joinColumns : List (String × String))
    (childQuery : RawQuery) (isMany : Bool) (extraSelectCols : List String := [])
    (limits : QueryLimits := {}) : Except PlanError ChildTemplate := do
  if joinColumns.isEmpty then
    throw (.invalidPlan "include relation has no joinColumns")
  let fromSql ← quoteSource source
  let targetJoinCols := joinColumns.map (·.2)
  let mut joinColTypes : List SqlTypeKind := []
  for tc in targetJoinCols do
    let some cm := findCol? cols tc
      | throw (.invalidPlan s!"unknown target join column '{tc}'")
    let _ ← physicalType source.name tc cm.sqlType
    joinColTypes := joinColTypes ++ [cm.sqlType]
  let allExtra := dedupStrings (targetJoinCols ++ extraSelectCols)
  let selectCols ← resolveSelectCols cols childQuery.select allExtra
  let resultColumns ← buildResultCols cols selectCols
  let selectSql := selectCols.map quoteIdent |> String.intercalate ", "
  let (childWhereOpt, filterParams) ← renderTopFilters source.name cols childQuery.filters #[]
  let orderSql ← if isMany then renderOrderByClause source cols childQuery.orderBy else pure ""
  let hasPaging := isMany && (childQuery.limit.isSome || childQuery.offset.isSome)
  let mut staticParams := filterParams
  if hasPaging then
    let effLimit := childQuery.limit.getD limits.defaultLimit
    if effLimit < 1 || effLimit > limits.maxLimit then
      throw (.invalidPlan s!"nested include `limit` must be between 1 and {limits.maxLimit} (got {effLimit})")
    let effOffset := childQuery.offset.getD 0
    staticParams := staticParams.push (.int64 (Int64.ofNat effOffset))
      |>.push (.int64 (Int64.ofNat (effOffset + effLimit)))

  let keyWidth := targetJoinCols.length
  if target.bindBudget < staticParams.size + keyWidth then
    throw (.bindBudgetExceeded .sqlite (staticParams.size + keyWidth) target.bindBudget)

  let maxTuplesPerChunk := (target.bindBudget - staticParams.size) / keyWidth
  let templatePred := match targetJoinCols with
    | [tc] => s!"{quoteIdent tc} IN (?)"
    | many =>
      let lhs := "(" ++ (many.map quoteIdent |> String.intercalate ", ") ++ ")"
      let qms := "(" ++ (List.replicate many.length "?" |> String.intercalate ", ") ++ ")"
      s!"{lhs} IN (VALUES {qms})"
  let sqlTemplate := buildChildSqlWithParentPred fromSql selectSql templatePred
    childWhereOpt isMany orderSql targetJoinCols hasPaging
  let previewParams := Array.replicate keyWidth none ++ staticParams.map some

  return {
    path
    tableName := source.name
    sqlTemplate
    previewParams
    instantiate := fun keyBatches => do
      if keyBatches.isEmpty then
        return #[]
      let mut stmts : Array Statement := #[]
      let mut startIdx := 0
      while startIdx < keyBatches.size do
        let endIdx := min (startIdx + maxTuplesPerChunk) keyBatches.size
        let chunk := keyBatches.extract startIdx endIdx
        let mut chunkParams : Array SqlValue := Array.mkEmpty (chunk.size * keyWidth + staticParams.size)
        for tuple in chunk do
          for kIdx in [:keyWidth] do
            let rawVal := tuple[kIdx]?.getD .null
            let kTy := joinColTypes[kIdx]?
            let enc ← encodeBind rawVal kTy
            chunkParams := chunkParams.push enc
        for sp in staticParams do
          chunkParams := chunkParams.push sp
        let parentPred := match targetJoinCols with
          | [tc] =>
            let phs := List.replicate chunk.size "?" |> String.intercalate ", "
            s!"{quoteIdent tc} IN ({phs})"
          | many =>
            let lhs := "(" ++ (many.map quoteIdent |> String.intercalate ", ") ++ ")"
            let rowPh := "(" ++ (List.replicate many.length "?" |> String.intercalate ", ") ++ ")"
            let vals := List.replicate chunk.size rowPh |> String.intercalate ", "
            s!"{lhs} IN (VALUES {vals})"
        let sql := buildChildSqlWithParentPred fromSql selectSql parentPred
          childWhereOpt isMany orderSql targetJoinCols hasPaging
        stmts := stmts.push { sql, binds := chunkParams.map Bind.const, resultColumns }
        startIdx := endIdx
      return stmts
  }

/-- `SelectPlanner` callback for SQLite. -/
public def selectPlanner (target : Target) : SelectPlanner :=
  fun source cols q extraCols limits =>
    renderSelect target source cols q extraCols limits (applyDefaultLimit := true)

/-- `ChildPlanner` callback for SQLite. -/
public def childPlanner (target : Target) : ChildPlanner :=
  fun path source cols joinCols childQuery isMany extraCols limits =>
    compileChildTemplate target path source cols joinCols childQuery isMany extraCols limits

end AppFrame.Sqlite.Select
