module

public import AppFrame.Sql
public import AppFrame.Postgres.Target
public import AppFrame.Dialect
public import AppFrame.Postgres.Codec

namespace AppFrame.Postgres.Select

open AppFrame.Sql
open AppFrame.Repository
open AppFrame.Repository.Queryable
open AppFrame.Postgres (quoteDmlTable quoteIdent)

private def requireColStorage (col : ColMeta) : Except PlanError ColumnStorage :=
  col.storage.mapError fun err => .unsupportedType .postgres "" col.name err

private def decodeFilterJson (col : ColMeta) (j : Lean.Json) : Except PlanError SqlValue :=
  (col.decodeJson j).mapError fun err => .invalidPlan s!"column '{col.name}': {err}"

private def decodeFilterElemJson (col : ColMeta) (j : Lean.Json) : Except PlanError SqlValue := do
  let some decElem := col.decodeJsonElem
    | throw (.invalidPlan s!"operator requires an array column ('{col.name}')")
  (decElem j).mapError fun err => .invalidPlan s!"column '{col.name}': {err}"

private def orderDirToSql : OrderDir → String
  | .asc => "ASC"
  | .desc => "DESC"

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

/-- Normalize and validate a PostgreSQL subquery SQL string. -/
public def normalizeSubquerySql (modelName : String) (raw : String) : Except PlanError String := do
  let mut sql := raw.trimAscii.toString
  if sql.endsWith ";" then
    sql := (sql.dropEnd 1).toString.trimAscii.toString
  if sql.isEmpty then
    throw (.invalidPlan s!"PostgreSQL subquery SQL on '{modelName}' must not be empty")
  let headChars := skipSqlTrivia sql.toList
  let validStart :=
    headChars.head? == some '(' ||
    startsWithSqlKeyword headChars "SELECT" ||
    startsWithSqlKeyword headChars "WITH" ||
    startsWithSqlKeyword headChars "VALUES"
  if !validStart then
    throw (.invalidPlan s!"PostgreSQL subquery SQL on '{modelName}' must start with SELECT, WITH, VALUES, or '('")
  return sql

private def quoteSource (source : QuerySource) : Except PlanError String :=
  match source with
  | .table schema _ => .ok (quoteDmlTable schema)
  | .subquery name bsql _ _ =>
    match bsql.forBackend .postgres with
    | some raw => do
      let sql ← normalizeSubquerySql name raw
      return s!"({sql}) AS {quoteIdent "__appframe_src"}"
    | none => .error (.missingSubqueryVariant .postgres name)

/-- Validate that a `QuerySource` and its columns/operators are supported on PostgreSQL. -/
public def validateSource (source : QuerySource) (_cols : List ColMeta) : Except PlanError Unit := do
  let _ ← quoteSource source
  return ()

/-- Escape `\`, `%`, and `_` for use in `LIKE ... ESCAPE '\'`. -/
public def escapeLikePattern (s : String) : String := Id.run do
  let mut out := ""
  for c in s.toList do
    if c == '\\' || c == '%' || c == '_' then
      out := out.push '\\'
    out := out.push c
  return out

private def findCol? (cols : List ColMeta) (name : String) : Option ColMeta :=
  cols.find? fun c => c.name == name

private def dedupStrings (xs : List String) : List String :=
  xs.foldl (fun acc x => if acc.contains x then acc else acc ++ [x]) []

private def pushParam (params : Array SqlValue) (v : SqlValue) : String × Array SqlValue :=
  let next := params.push v
  (s!"${next.size}", next)

private def extractText? : SqlValue → Option String
  | .text s => some s
  | _ => none

private def checkBudget (target : Target) (bindCount : Nat) : Except PlanError Unit :=
  if bindCount > target.bindBudget then
    .error (.bindBudgetExceeded .postgres bindCount target.bindBudget)
  else
    .ok ()

private def buildResultCols (cols : List ColMeta) (selectCols : List String) :
    Except PlanError (Array ResultColumn) := do
  let mut out : Array ResultColumn := Array.mkEmpty selectCols.length
  for name in selectCols do
    let some col := findCol? cols name
      | throw (.invalidPlan s!"unknown column '{name}' in result projection")
    out := out.push { alias := col.name, nullable := col.nullable }
  return out

private partial def renderFilterNode (cols : List ColMeta) (f : RawFilter) (params : Array SqlValue) :
    Except PlanError (String × Array SqlValue) := do
  match f with
  | .leaf field op val =>
    let some col := findCol? cols field
      | throw (.invalidPlan s!"unknown column '{field}' in filter")
    if !(col.allowedOps.contains op) then
      throw (.invalidPlan s!"operator '{op.toWireName}' is not allowed on column '{field}'")
    let st ← requireColStorage col
    let qCol := quoteIdent col.name
    match op, val with
    | .eq, .scalar j =>
      let sv ← decodeFilterJson col j
      let (ph, p1) := pushParam params sv
      return (s!"{qCol} = {ph}", p1)
    | .neq, .scalar j =>
      let sv ← decodeFilterJson col j
      let (ph, p1) := pushParam params sv
      return (s!"{qCol} != {ph}", p1)
    | .gt, .scalar j =>
      let sv ← decodeFilterJson col j
      let (ph, p1) := pushParam params sv
      return (s!"{qCol} > {ph}", p1)
    | .gte, .scalar j =>
      let sv ← decodeFilterJson col j
      let (ph, p1) := pushParam params sv
      return (s!"{qCol} >= {ph}", p1)
    | .lt, .scalar j =>
      let sv ← decodeFilterJson col j
      let (ph, p1) := pushParam params sv
      return (s!"{qCol} < {ph}", p1)
    | .lte, .scalar j =>
      let sv ← decodeFilterJson col j
      let (ph, p1) := pushParam params sv
      return (s!"{qCol} <= {ph}", p1)
    | .between, .range loJson hiJson =>
      let lo ← decodeFilterJson col loJson
      let hi ← decodeFilterJson col hiJson
      let (ph1, p1) := pushParam params lo
      let (ph2, p2) := pushParam p1 hi
      return (s!"{qCol} BETWEEN {ph1} AND {ph2}", p2)
    | .any, .list js =>
      if js.isEmpty then
        throw (.invalidPlan s!"operator 'any' on column '{field}' requires a non-empty list")
      let svs ← js.mapM (decodeFilterJson col)
      let (ph, p1) := pushParam params (.array svs (some st.ddlType))
      return (s!"{qCol} = ANY({ph})", p1)
    | .notAny, .list js =>
      if js.isEmpty then
        throw (.invalidPlan s!"operator 'notAny' on column '{field}' requires a non-empty list")
      let svs ← js.mapM (decodeFilterJson col)
      let (ph, p1) := pushParam params (.array svs (some st.ddlType))
      return (s!"NOT ({qCol} = ANY({ph}))", p1)
    | .isNull, .isNull true =>
      return (s!"{qCol} IS NULL", params)
    | .isNull, .isNull false =>
      return (s!"{qCol} IS NOT NULL", params)
    | .like, .scalar j =>
      let sv ← decodeFilterJson col j
      let (ph, p1) := pushParam params sv
      return (s!"{qCol} LIKE {ph}", p1)
    | .iLike, .scalar j =>
      let sv ← decodeFilterJson col j
      let (ph, p1) := pushParam params sv
      return (s!"{qCol} ILIKE {ph}", p1)
    | .startsWith, .scalar j =>
      let sv ← decodeFilterJson col j
      let some s := extractText? sv
        | throw (.invalidPlan s!"operator 'startsWith' on column '{field}' requires a text value")
      let (ph, p1) := pushParam params (.text (escapeLikePattern s ++ "%"))
      return (s!"{qCol} LIKE {ph} ESCAPE '\\'", p1)
    | .endsWith, .scalar j =>
      let sv ← decodeFilterJson col j
      let some s := extractText? sv
        | throw (.invalidPlan s!"operator 'endsWith' on column '{field}' requires a text value")
      let (ph, p1) := pushParam params (.text ("%" ++ escapeLikePattern s))
      return (s!"{qCol} LIKE {ph} ESCAPE '\\'", p1)
    | .contains, .scalar j =>
      if st.isArray then
        let sv ← decodeFilterElemJson col j
        let (ph, p1) := pushParam params sv
        return (s!"{ph} = ANY({qCol})", p1)
      else
        let sv ← decodeFilterJson col j
        let some s := extractText? sv
          | throw (.invalidPlan s!"operator 'contains' on text column '{field}' requires a text value")
        let (ph, p1) := pushParam params (.text ("%" ++ escapeLikePattern s ++ "%"))
        return (s!"{qCol} LIKE {ph} ESCAPE '\\'", p1)
    | .overlaps, .list js =>
      if js.isEmpty then
        throw (.invalidPlan s!"operator 'overlaps' on column '{field}' requires a non-empty list")
      let svs ← js.mapM (decodeFilterElemJson col)
      let (ph, p1) := pushParam params (.array svs st.arrayElemDdlType?)
      return (s!"{qCol} && {ph}", p1)
    | .containsAll, .list js =>
      if js.isEmpty then
        throw (.invalidPlan s!"operator 'containsAll' on column '{field}' requires a non-empty list")
      let svs ← js.mapM (decodeFilterElemJson col)
      let (ph, p1) := pushParam params (.array svs st.arrayElemDdlType?)
      return (s!"{qCol} @> {ph}", p1)
    | _, _ =>
      throw (.invalidPlan s!"invalid value shape for operator '{op.toWireName}' on column '{field}'")
  | .and children =>
    if children.isEmpty then
      throw (.invalidPlan "`and` filter group must not be empty")
    let mut parts : List String := []
    let mut curParams := params
    for child in children do
      let (sql, nextParams) ← renderFilterNode cols child curParams
      parts := parts ++ [sql]
      curParams := nextParams
    return ("(" ++ String.intercalate " AND " parts ++ ")", curParams)
  | .or children =>
    if children.isEmpty then
      throw (.invalidPlan "`or` filter group must not be empty")
    let mut parts : List String := []
    let mut curParams := params
    for child in children do
      let (sql, nextParams) ← renderFilterNode cols child curParams
      parts := parts ++ [sql]
      curParams := nextParams
    return ("(" ++ String.intercalate " OR " parts ++ ")", curParams)

private def renderTopFilters (cols : List ColMeta) (fs : List RawFilter) (params : Array SqlValue) :
    Except PlanError (Option String × Array SqlValue) := do
  if fs.isEmpty then
    return (none, params)
  let mut parts : List String := []
  let mut curParams := params
  for f in fs do
    let (sql, nextParams) ← renderFilterNode cols f curParams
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
    resolved := resolved ++ [t]
  for tb in source.tiebreaker do
    if !(resolved.any fun t => t.field == tb) then
      resolved := resolved ++ [{ field := tb, dir := .asc }]
  if resolved.isEmpty then
    return ""
  let parts := resolved.map fun t => s!"{quoteIdent t.field} {orderDirToSql t.dir}"
  return " ORDER BY " ++ String.intercalate ", " parts

/-- Render a single-source `RawQuery` into a PostgreSQL `Statement`. -/
public def renderSelect (target : Target) (source : QuerySource) (cols : List ColMeta) (q : RawQuery)
    (extraSelectCols : List String := []) (limits : QueryLimits := {})
    (applyDefaultLimit : Bool := true) : Except PlanError Statement := do
  let fromSql ← quoteSource source
  let selectCols ← resolveSelectCols cols q.select extraSelectCols
  let resultColumns ← buildResultCols cols selectCols
  let selectSql := selectCols.map quoteIdent |> String.intercalate ", "
  let (whereOpt, p1) ← renderTopFilters cols q.filters #[]
  let whereSql := match whereOpt with
    | some w => s!" WHERE {w}"
    | none => ""
  let orderSql ← renderOrderByClause source cols q.orderBy
  let mut params := p1
  let mut limitSql := ""
  let effectiveLimit := if applyDefaultLimit then some (q.limit.getD limits.defaultLimit) else q.limit
  if let some lim := effectiveLimit then
    if lim < 1 || lim > limits.maxLimit then
      throw (.invalidPlan s!"`limit` must be between 1 and {limits.maxLimit} (got {lim})")
    let (ph, pNext) := pushParam params (.int64 (Int64.ofNat lim))
    params := pNext
    limitSql := s!" LIMIT {ph}"
  let mut offsetSql := ""
  if let some off := q.offset then
    let (ph, pNext) := pushParam params (.int64 (Int64.ofNat off))
    params := pNext
    offsetSql := s!" OFFSET {ph}"
  checkBudget target params.size
  let sql := s!"SELECT {selectSql} FROM {fromSql}{whereSql}{orderSql}{limitSql}{offsetSql}"
  return { sql, binds := params.map Bind.const, resultColumns }

private def renderParentKeyPredicateTemplate (cols : List ColMeta) (joinColumns : List (String × String)) :
    Except PlanError (String × List String) := do
  if joinColumns.isEmpty then
    throw (.invalidPlan "include relation has no joinColumns")
  match joinColumns with
  | [(_, targetCol)] =>
    let some colMeta := findCol? cols targetCol
      | throw (.invalidPlan s!"unknown target join column '{targetCol}'")
    let st ← requireColStorage colMeta
    return (s!"{quoteIdent targetCol} = ANY($1)", [st.ddlType])
  | manyCols =>
    let mut targetIdents : List String := []
    let mut unnestExprs : List String := []
    let mut colTypes : List String := []
    for idx in [:manyCols.length] do
      let (_, targetCol) := manyCols[idx]!
      let some colMeta := findCol? cols targetCol
        | throw (.invalidPlan s!"unknown target join column '{targetCol}'")
      let st ← requireColStorage colMeta
      let pgTy := st.ddlType
      let ph := s!"${idx + 1}"
      targetIdents := targetIdents ++ [quoteIdent targetCol]
      unnestExprs := unnestExprs ++ [s!"{ph}::{pgTy}[]"]
      colTypes := colTypes ++ [pgTy]
    let lhs := "(" ++ String.intercalate ", " targetIdents ++ ")"
    let rhs := "SELECT * FROM unnest(" ++ String.intercalate ", " unnestExprs ++ ")"
    return (s!"{lhs} IN ({rhs})", colTypes)

/-- Compile a PostgreSQL child split-query `ChildTemplate`. -/
public def compileChildTemplate (target : Target) (path : List String)
    (source : QuerySource) (cols : List ColMeta)
    (joinColumns : List (String × String))
    (childQuery : RawQuery) (isMany : Bool) (extraSelectCols : List String := [])
    (limits : QueryLimits := {}) : Except PlanError ChildTemplate := do
  let fromSql ← quoteSource source
  let targetJoinCols := joinColumns.map (·.2)
  let allExtra := dedupStrings (targetJoinCols ++ extraSelectCols)
  let selectCols ← resolveSelectCols cols childQuery.select allExtra
  let resultColumns ← buildResultCols cols selectCols
  let selectSql := selectCols.map quoteIdent |> String.intercalate ", "
  let (parentPred, joinColTypes) ← renderParentKeyPredicateTemplate cols joinColumns
  let keyCount := joinColTypes.length
  let keyPlaceholders : Array SqlValue := Array.replicate keyCount .null
  let (childWhereOpt, p2) ← renderTopFilters cols childQuery.filters keyPlaceholders
  let whereSql := match childWhereOpt with
    | some w => s!" WHERE {parentPred} AND {w}"
    | none => s!" WHERE {parentPred}"
  let (sql, allParams) ←
    if !isMany then
      pure (s!"SELECT {selectSql} FROM {fromSql}{whereSql}", p2)
    else
      let orderSql ← renderOrderByClause source cols childQuery.orderBy
      let hasPaging := childQuery.limit.isSome || childQuery.offset.isSome
      if !hasPaging then
        pure (s!"SELECT {selectSql} FROM {fromSql}{whereSql}{orderSql}", p2)
      else
        let effLimit := childQuery.limit.getD limits.defaultLimit
        if effLimit < 1 || effLimit > limits.maxLimit then
          throw (.invalidPlan s!"nested include `limit` must be between 1 and {limits.maxLimit} (got {effLimit})")
        let effOffset := childQuery.offset.getD 0
        let partitionCols := targetJoinCols.map quoteIdent |> String.intercalate ", "
        let overOrder := if orderSql.isEmpty then s!"ORDER BY {partitionCols}" else orderSql.trimAscii.toString
        let (phOff, p3) := pushParam p2 (.int64 (Int64.ofNat effOffset))
        let (phEnd, p4) := pushParam p3 (.int64 (Int64.ofNat (effOffset + effLimit)))
        let rnCol := quoteIdent "__appframe_rn"
        let subAlias := quoteIdent "__appframe_sub"
        let innerSql :=
          s!"SELECT {selectSql}, ROW_NUMBER() OVER (PARTITION BY {partitionCols} {overOrder}) AS {rnCol} FROM {fromSql}{whereSql}"
        let outerSql :=
          s!"SELECT {selectSql} FROM ({innerSql}) AS {subAlias} WHERE {rnCol} > {phOff} AND {rnCol} <= {phEnd} ORDER BY {rnCol}"
        pure (outerSql, p4)
  checkBudget target allParams.size
  let staticParams := allParams.extract keyCount allParams.size
  let previewParams := Array.replicate keyCount none ++ staticParams.map some
  return {
    path
    tableName := source.name
    sqlTemplate := sql
    previewParams
    instantiate := fun keyBatches => do
      if keyBatches.isEmpty then
        return #[]
      let mut outParams : Array SqlValue := Array.mkEmpty allParams.size
      let mut idx := 0
      for sqlTy in joinColTypes do
        let keyVals := keyBatches.filterMap (·[idx]?)
        outParams := outParams.push (.array keyVals (some sqlTy))
        idx := idx + 1
      for p in staticParams do
        outParams := outParams.push p
      return #[{ sql, binds := outParams.map Bind.const, resultColumns }]
  }

/-- `ChildPlanner` callback for PostgreSQL. -/
public def childPlanner (target : Target) : ChildPlanner :=
  fun path source cols joinCols childQuery isMany extraCols limits =>
    compileChildTemplate target path source cols joinCols childQuery isMany extraCols limits

end AppFrame.Postgres.Select
