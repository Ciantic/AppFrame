module

public import AppFrame.Postgres
public import AppFrame.Repository.Patchable.Core

namespace AppFrame.Repository.Patchable

open AppFrame.Postgres (PgTypeKind SqlValue TableSchema)

/-- Quote a PostgreSQL identifier with double quotes, escaping embedded quotes. -/
public def quoteIdent (ident : String) : String :=
  "\"" ++ ident.replace "\"" "\"\"" ++ "\""

private def quoteTable (table : TableSchema) : String :=
  if table.schemaName == "public" || table.schemaName.isEmpty then
    quoteIdent table.name
  else
    s!"{quoteIdent table.schemaName}.{quoteIdent table.name}"

/-- Validate batch preconditions (non-empty, `maxBatchSize`, no duplicate keys, and at least one
`.present` patchable column per record). -/
public def checkBatchPreconditions {M : Type} [Patchable M]
    (patches : Array (Patchable.Patch M)) (limits : PatchLimits := {}) :
    Except PatchError Unit := do
  if patches.isEmpty then
    throw .emptyBatch
  if patches.size > limits.maxBatchSize then
    throw (.batchTooLarge patches.size limits.maxBatchSize)
  let mut seen : Array (Patchable.Key M) := #[]
  for item in patches do
    let k := Patchable.extractKey (M := M) item
    if seen.contains k then
      throw (.duplicateKey (Patchable.keyToString (M := M) k))
    seen := seen.push k
    let cells := Patchable.encodePatchCells (M := M) item
    if !cells.any (·.isSome) then
      throw (.emptyPatch (Patchable.keyToString (M := M) k))

private inductive ColPresence where
  | allAbsent
  | allPresent
  | mixed
  deriving BEq, Inhabited

private def isArrayPgType : PgTypeKind → Bool
  | .array _ => true
  | _ => false

private def encodePatchColumnArray (spec : PatchColumnSpec)
    (encodedRows : Array (Array (Option SqlValue))) (colIdx : Nat) :
    Except PatchError (PgTypeKind × SqlValue) := do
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

private def renderDiagnosticSelect {M : Type} [Patchable M]
    (patches : Array (Patchable.Patch M)) (missingKeyStrs : Array String) :
    Option PatchRenderedSql := do
  let missingPatches := patches.filter fun p =>
    let kStr := Patchable.keyToString (M := M) (Patchable.extractKey (M := M) p)
    missingKeyStrs.contains kStr
  if missingPatches.isEmpty then
    none
  let table := Patchable.table M
  let pkCols := Patchable.pkColumns M
  let idCols := Patchable.identityColumns M
  if pkCols.isEmpty || idCols.isEmpty then
    none
  let selectSql := pkCols.map (fun (c, _) => quoteIdent c) |> ", ".intercalate
  if missingPatches.size == 1 then
    let p ← missingPatches[0]?
    let idVals := Patchable.encodeIdentity (M := M) p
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
    let encodedIds := missingPatches.map (Patchable.encodeIdentity (M := M))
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

/-- Render a parameterized PostgreSQL `UPDATE ... RETURNING ...` statement.
Single-row patches emit a direct `UPDATE ... SET ... WHERE ... RETURNING ...`;
multi-row patches emit a single set-based `UPDATE ... AS _t SET ... FROM unnest(...) AS _v(...)`
binding one typed column array per active column. -/
public def renderPatch {M : Type} [Patchable M]
    (patches : Array (Patchable.Patch M))
    (returningCols : List String)
    (limits : PatchLimits := {}) : Except PatchError PatchRenderedSql := do
  checkBatchPreconditions (M := M) patches limits
  let table := Patchable.table M
  let idCols := Patchable.identityColumns M
  let patchCols := Patchable.patchColumns M
  let versionCol? := Patchable.versionColumn M
  if idCols.isEmpty then
    throw (.sqlError s!"model '{Patchable.entityName M}' has no identity columns")
  if patchCols.isEmpty then
    throw (.sqlError s!"model '{Patchable.entityName M}' has no patchable columns")
  if returningCols.isEmpty then
    throw (.sqlError s!"model '{Patchable.entityName M}' has no RETURNING columns")

  let mut params : Array SqlValue := #[]

  if patches.size == 1 then
    let some item := patches[0]?
      | throw (.sqlError "empty patch batch")
    let encoded := Patchable.encodePatchCells (M := M) item
    if encoded.size != patchCols.length then
      throw (.sqlError s!"encoded patch length {encoded.size} does not match patch column count {patchCols.length}")
    let mut setClauses : Array String := #[]
    for (spec, cellOpt) in patchCols.zip encoded.toList do
      match cellOpt with
      | some v =>
        params := params.push v
        if params.size > 65535 then
          throw (.sqlError "patch exceeds PostgreSQL 65535 bind-parameter limit")
        setClauses := setClauses.push s!"{quoteIdent spec.name} = ${params.size}"
      | none =>
        if spec.isUpdatedAt then
          let defSql := spec.updatedAtDefaultSql.getD "now()"
          setClauses := setClauses.push s!"{quoteIdent spec.name} = {defSql}"
    if let some vc := versionCol? then
      setClauses := setClauses.push s!"{quoteIdent vc} = {quoteIdent vc} + 1"

    let idVals := Patchable.encodeIdentity (M := M) item
    if idVals.size != idCols.length then
      throw (.sqlError s!"encoded identity length {idVals.size} does not match identity column count {idCols.length}")
    let mut whereClauses : Array String := #[]
    for ((col, _), v) in idCols.zip idVals.toList do
      if v == .null then
        whereClauses := whereClauses.push s!"{quoteIdent col} IS NULL"
      else
        params := params.push v
        if params.size > 65535 then
          throw (.sqlError "patch exceeds PostgreSQL 65535 bind-parameter limit")
        whereClauses := whereClauses.push s!"{quoteIdent col} = ${params.size}"
    if let some vc := versionCol? then
      let some verVal := Patchable.encodeVersion? (M := M) item
        | throw (.sqlError s!"model '{Patchable.entityName M}' is versioned but encodeVersion? returned none")
      params := params.push verVal
      if params.size > 65535 then
        throw (.sqlError "patch exceeds PostgreSQL 65535 bind-parameter limit")
      whereClauses := whereClauses.push s!"{quoteIdent vc} = ${params.size}"

    let setSql := ", ".intercalate setClauses.toList
    let whereSql := " AND ".intercalate whereClauses.toList
    let retSql := returningCols.map quoteIdent |> ", ".intercalate
    let sql := s!"UPDATE {quoteTable table} SET {setSql} WHERE {whereSql} RETURNING {retSql}"
    return { sql, params }
  else
    let mut encodedIds : Array (Array SqlValue) := Array.mkEmpty patches.size
    let mut encodedRows : Array (Array (Option SqlValue)) := Array.mkEmpty patches.size
    for item in patches do
      let idVals := Patchable.encodeIdentity (M := M) item
      if idVals.size != idCols.length then
        throw (.sqlError s!"encoded identity length {idVals.size} does not match identity column count {idCols.length}")
      encodedIds := encodedIds.push idVals
      let encoded := Patchable.encodePatchCells (M := M) item
      if encoded.size != patchCols.length then
        throw (.sqlError s!"encoded patch length {encoded.size} does not match patch column count {patchCols.length}")
      encodedRows := encodedRows.push encoded

    let mut presences : Array ColPresence := Array.mkEmpty patchCols.length
    for idx in [:patchCols.length] do
      let hasPresent := encodedRows.any (fun r => r[idx]!.isSome)
      let hasAbsent := encodedRows.any (fun r => r[idx]!.isNone)
      let p :=
        if !hasPresent then .allAbsent
        else if !hasAbsent then .allPresent
        else .mixed
      presences := presences.push p

    let mut unnestArgs : Array String := #[]
    let mut valuesCols : Array String := #[]
    let mut setClauses : Array String := #[]
    let mut whereClauses : Array String := #[]

    let mut idx := 0
    for (col, pgTy) in idCols do
      let alias := s!"k_{idx}"
      let colVals := encodedIds.map fun row => row[idx]?.getD .null
      params := params.push (.array colVals (some pgTy))
      unnestArgs := unnestArgs.push s!"${params.size}::{pgTy.toSql}[]"
      valuesCols := valuesCols.push (quoteIdent alias)
      if colVals.any (· == .null) then
        whereClauses := whereClauses.push s!"_t.{quoteIdent col} IS NOT DISTINCT FROM _v.{quoteIdent alias}"
      else
        whereClauses := whereClauses.push s!"_t.{quoteIdent col} = _v.{quoteIdent alias}"
      idx := idx + 1

    if let some vc := versionCol? then
      let mut verVals : Array SqlValue := Array.mkEmpty patches.size
      for item in patches do
        let some verVal := Patchable.encodeVersion? (M := M) item
          | throw (.sqlError s!"model '{Patchable.entityName M}' is versioned but encodeVersion? returned none")
        verVals := verVals.push verVal
      params := params.push (.array verVals (some .int8))
      unnestArgs := unnestArgs.push s!"${params.size}::int8[]"
      valuesCols := valuesCols.push (quoteIdent "ver")
      setClauses := setClauses.push s!"{quoteIdent vc} = _t.{quoteIdent vc} + 1"
      whereClauses := whereClauses.push s!"_t.{quoteIdent vc} = _v.{quoteIdent "ver"}"

    for colIdx in [:patchCols.length] do
      let some spec := patchCols[colIdx]?
        | throw (.sqlError "patch column index out of bounds")
      let some presence := presences[colIdx]?
        | throw (.sqlError "presence index out of bounds")
      match presence with
      | .allAbsent =>
        if spec.isUpdatedAt then
          let defSql := spec.updatedAtDefaultSql.getD "now()"
          setClauses := setClauses.push s!"{quoteIdent spec.name} = {defSql}"
      | .allPresent =>
        let vAlias := s!"v_{colIdx}"
        let (bindElemTy, colArray) ← encodePatchColumnArray spec encodedRows colIdx
        params := params.push colArray
        unnestArgs := unnestArgs.push s!"${params.size}::{bindElemTy.toSql}[]"
        valuesCols := valuesCols.push (quoteIdent vAlias)
        let valExpr :=
          if isArrayPgType spec.pgType then
            s!"_v.{quoteIdent vAlias}::{spec.pgType.toSql}"
          else
            s!"_v.{quoteIdent vAlias}"
        setClauses := setClauses.push s!"{quoteIdent spec.name} = {valExpr}"
      | .mixed =>
        let mAlias := s!"m_{colIdx}"
        let vAlias := s!"v_{colIdx}"
        let maskVals := encodedRows.map fun r => SqlValue.bool r[colIdx]!.isSome
        params := params.push (.array maskVals (some .boolean))
        unnestArgs := unnestArgs.push s!"${params.size}::boolean[]"
        valuesCols := valuesCols.push (quoteIdent mAlias)
        let (bindElemTy, colArray) ← encodePatchColumnArray spec encodedRows colIdx
        params := params.push colArray
        unnestArgs := unnestArgs.push s!"${params.size}::{bindElemTy.toSql}[]"
        valuesCols := valuesCols.push (quoteIdent vAlias)
        let valExpr :=
          if isArrayPgType spec.pgType then
            s!"_v.{quoteIdent vAlias}::{spec.pgType.toSql}"
          else
            s!"_v.{quoteIdent vAlias}"
        let elseExpr :=
          if spec.isUpdatedAt then
            spec.updatedAtDefaultSql.getD "now()"
          else
            s!"_t.{quoteIdent spec.name}"
        setClauses := setClauses.push
          s!"{quoteIdent spec.name} = CASE WHEN _v.{quoteIdent mAlias} THEN {valExpr} ELSE {elseExpr} END"

    if params.size > 65535 then
      throw (.sqlError "patch exceeds PostgreSQL 65535 bind-parameter limit")

    let setSql := ", ".intercalate setClauses.toList
    let unnestSql := ", ".intercalate unnestArgs.toList
    let valuesColSql := ", ".intercalate valuesCols.toList
    let whereSql := " AND ".intercalate whereClauses.toList
    let retSql := returningCols.map (fun c => s!"_t.{quoteIdent c}") |> ", ".intercalate
    let sql :=
      s!"UPDATE {quoteTable table} AS _t SET {setSql} FROM unnest({unnestSql}) AS _v({valuesColSql}) WHERE {whereSql} RETURNING {retSql}"
    return { sql, params }

/-- Plan a batch patch returning `Patchable.Result M` (`M.PKV` for versioned models, `M.PK` for unversioned). -/
public def planPatch {M : Type} [Patchable M]
    (patches : Array (Patchable.Patch M)) (limits : PatchLimits := {}) :
    Except PatchError (PatchPlan (Patchable.Result M)) := do
  let pkCols := (Patchable.pkColumns M).map (·.1)
  let retCols := match Patchable.versionColumn M with
    | some vc => pkCols ++ [vc]
    | none => pkCols
  let rendered ← renderPatch (M := M) patches retCols limits
  let expectedKeys := patches.map fun p =>
    Patchable.keyToString (M := M) (Patchable.extractKey (M := M) p)
  let isVersioned := (Patchable.versionColumn M).isSome
  return {
    rendered
    expectedKeys
    decodeRowWithKey := fun row => do
      let res ← Patchable.decodeResult (M := M) row
      let k := Patchable.keyToString (M := M) (Patchable.extractKeyFromResult (M := M) res)
      return (k, res)
    diagnoseMissing? := fun missingKeys =>
      if isVersioned then renderDiagnosticSelect (M := M) patches missingKeys else none
  }

/-- Plan a batch patch returning full `M` models via `RETURNING`. -/
public def planPatchReturning {M : Type} [Patchable M]
    (patches : Array (Patchable.Patch M)) (limits : PatchLimits := {}) :
    Except PatchError (PatchPlan M) := do
  let allCols := (Patchable.table M).columns.map (·.name)
  let rendered ← renderPatch (M := M) patches allCols limits
  let expectedKeys := patches.map fun p =>
    Patchable.keyToString (M := M) (Patchable.extractKey (M := M) p)
  let isVersioned := (Patchable.versionColumn M).isSome
  return {
    rendered
    expectedKeys
    decodeRowWithKey := fun row => do
      let m ← Patchable.decodeRow (M := M) row
      match Patchable.extractKeyFromRow (M := M) m with
      | some k => return (Patchable.keyToString (M := M) k, m)
      | none => throw s!"Could not extract key from patched '{Patchable.entityName M}' row"
    diagnoseMissing? := fun missingKeys =>
      if isVersioned then renderDiagnosticSelect (M := M) patches missingKeys else none
  }

end AppFrame.Repository.Patchable
