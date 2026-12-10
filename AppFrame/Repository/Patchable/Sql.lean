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
  let mut params : Array SqlValue := #[]
  if missingPatches.size == 1 then
    let p ← missingPatches[0]?
    let idVals := Patchable.encodeIdentity (M := M) p
    let mut whereClauses : Array String := #[]
    for ((col, _), v) in idCols.zip idVals.toList do
      params := params.push v
      whereClauses := whereClauses.push s!"{quoteIdent col} = ${params.size}"
    let whereSql := " AND ".intercalate whereClauses.toList
    return {
      sql := s!"SELECT {selectSql} FROM {quoteTable table} WHERE {whereSql}"
      params
    }
  else
    let idColList := idCols.map (fun (c, _) => quoteIdent c) |> ", ".intercalate
    let mut tuples : Array String := #[]
    for p in missingPatches do
      let idVals := Patchable.encodeIdentity (M := M) p
      let mut cellExprs : Array String := #[]
      for ((_, pgTy), v) in idCols.zip idVals.toList do
        params := params.push v
        cellExprs := cellExprs.push s!"${params.size}::{pgTy.toSql}"
      tuples := tuples.push ("(" ++ (", ".intercalate cellExprs.toList) ++ ")")
    let valuesSql := ", ".intercalate tuples.toList
    return {
      sql := s!"SELECT {selectSql} FROM {quoteTable table} WHERE ({idColList}) IN (VALUES {valuesSql})"
      params
    }

/-- Render a parameterized PostgreSQL `UPDATE ... RETURNING ...` statement.
Single-row patches emit a direct `UPDATE ... SET ... WHERE ... RETURNING ...`;
multi-row patches emit a single set-based `UPDATE ... AS _t SET ... FROM (VALUES ...) AS _v(...)`. -/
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
    let mut encodedRows : Array (Array (Option SqlValue)) := #[]
    for item in patches do
      let encoded := Patchable.encodePatchCells (M := M) item
      if encoded.size != patchCols.length then
        throw (.sqlError s!"encoded patch length {encoded.size} does not match patch column count {patchCols.length}")
      encodedRows := encodedRows.push encoded

    let mut presences : Array ColPresence := #[]
    for idx in [:patchCols.length] do
      let hasPresent := encodedRows.any (fun r => r[idx]!.isSome)
      let hasAbsent := encodedRows.any (fun r => r[idx]!.isNone)
      let p :=
        if !hasPresent then .allAbsent
        else if !hasAbsent then .allPresent
        else .mixed
      presences := presences.push p

    let mut valuesCols : Array String := #[]
    let mut setClauses : Array String := #[]
    let mut whereClauses : Array String := #[]

    let mut idx := 0
    for (col, _) in idCols do
      let alias := s!"k_{idx}"
      valuesCols := valuesCols.push (quoteIdent alias)
      whereClauses := whereClauses.push s!"_t.{quoteIdent col} = _v.{quoteIdent alias}"
      idx := idx + 1

    if let some vc := versionCol? then
      valuesCols := valuesCols.push (quoteIdent "ver")
      setClauses := setClauses.push s!"{quoteIdent vc} = _t.{quoteIdent vc} + 1"
      whereClauses := whereClauses.push s!"_t.{quoteIdent vc} = _v.{quoteIdent "ver"}"

    let mut activeCols : Array (Nat × PatchColumnSpec × Bool) := #[]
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
        valuesCols := valuesCols.push (quoteIdent vAlias)
        setClauses := setClauses.push s!"{quoteIdent spec.name} = _v.{quoteIdent vAlias}"
        activeCols := activeCols.push (colIdx, spec, false)
      | .mixed =>
        let mAlias := s!"m_{colIdx}"
        let vAlias := s!"v_{colIdx}"
        valuesCols := valuesCols.push (quoteIdent mAlias)
        valuesCols := valuesCols.push (quoteIdent vAlias)
        let elseExpr :=
          if spec.isUpdatedAt then
            spec.updatedAtDefaultSql.getD "now()"
          else
            s!"_t.{quoteIdent spec.name}"
        setClauses := setClauses.push
          s!"{quoteIdent spec.name} = CASE WHEN _v.{quoteIdent mAlias} THEN _v.{quoteIdent vAlias} ELSE {elseExpr} END"
        activeCols := activeCols.push (colIdx, spec, true)

    let mut rowTuples : Array String := #[]
    for (item, encoded) in patches.zip encodedRows do
      let mut cellExprs : Array String := #[]

      let idVals := Patchable.encodeIdentity (M := M) item
      if idVals.size != idCols.length then
        throw (.sqlError s!"encoded identity length {idVals.size} does not match identity column count {idCols.length}")
      for ((_, pgTy), v) in idCols.zip idVals.toList do
        params := params.push v
        if params.size > 65535 then
          throw (.sqlError "patch batch exceeds PostgreSQL 65535 bind-parameter limit")
        cellExprs := cellExprs.push s!"${params.size}::{pgTy.toSql}"

      if versionCol?.isSome then
        let some verVal := Patchable.encodeVersion? (M := M) item
          | throw (.sqlError s!"model '{Patchable.entityName M}' is versioned but encodeVersion? returned none")
        params := params.push verVal
        if params.size > 65535 then
          throw (.sqlError "patch batch exceeds PostgreSQL 65535 bind-parameter limit")
        cellExprs := cellExprs.push s!"${params.size}::int8"

      for (colIdx, spec, isMixed) in activeCols do
        let cellOpt := encoded[colIdx]!
        if isMixed then
          cellExprs := cellExprs.push (if cellOpt.isSome then "true" else "false")
        match cellOpt with
        | none =>
          cellExprs := cellExprs.push s!"NULL::{spec.pgType.toSql}"
        | some .null =>
          cellExprs := cellExprs.push s!"NULL::{spec.pgType.toSql}"
        | some v =>
          params := params.push v
          if params.size > 65535 then
            throw (.sqlError "patch batch exceeds PostgreSQL 65535 bind-parameter limit")
          cellExprs := cellExprs.push s!"${params.size}::{spec.pgType.toSql}"

      rowTuples := rowTuples.push ("(" ++ (", ".intercalate cellExprs.toList) ++ ")")

    let setSql := ", ".intercalate setClauses.toList
    let valuesSql := ", ".intercalate rowTuples.toList
    let valuesColSql := ", ".intercalate valuesCols.toList
    let whereSql := " AND ".intercalate whereClauses.toList
    let retSql := returningCols.map (fun c => s!"_t.{quoteIdent c}") |> ", ".intercalate
    let sql :=
      s!"UPDATE {quoteTable table} AS _t SET {setSql} FROM (VALUES {valuesSql}) AS _v({valuesColSql}) WHERE {whereSql} RETURNING {retSql}"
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
