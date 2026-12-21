module

public import AppFrame.Sql
public import AppFrame.Repository.Plan
public import AppFrame.Repository.Deleteable.Core
public import AppFrame.Postgres.Codec

namespace AppFrame.Postgres.Delete

open AppFrame.Sql
open AppFrame.Repository
open AppFrame.Repository.Deleteable
open AppFrame.Postgres (quoteDmlTable quoteIdent toPgTypeKind)

private def buildResultCols (table : TableSchema) (returningCols : List String) :
    Except DeleteError (Array ResultColumn) := do
  let mut out : Array ResultColumn := Array.mkEmpty returningCols.length
  for name in returningCols do
    let some col := table.columns.find? (·.name == name)
      | throw (.sqlError s!"unknown RETURNING column '{name}'")
    out := out.push { alias := col.name, sqlType := col.sqlType, nullable := col.nullable }
  return out

private def buildDiagnostic {M : Type} [Deleteable M]
    (target : Target) (items : Array (Deleteable.Delete M)) (missingOrdinals : Array Nat) :
    Except PlanError (Array Statement) := do
  let missingItems := missingOrdinals.filterMap fun idx => items[idx]?
  if missingItems.isEmpty then
    return #[]
  let table := Deleteable.table M
  let pkCols := Deleteable.pkColumns M
  let wgCols := Deleteable.writeGuardColumns M
  if pkCols.isEmpty then
    return #[]
  let tSelectSql := pkCols.map (fun (c, _) => s!"_t.{quoteIdent c}") |> ", ".intercalate
  let resultCols : Array ResultColumn := pkCols.toArray.map fun (c, ty) =>
    { alias := c, sqlType := ty, nullable := false }
  if missingItems.size == 1 then
    let some d := missingItems[0]? | return #[]
    let pkVals := Deleteable.encodePk (M := M) d
    let wgVals := Deleteable.encodeWriteGuards (M := M) d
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
    let encodedPks := missingItems.map (Deleteable.encodePk (M := M))
    let encodedWgs := missingItems.map (Deleteable.encodeWriteGuards (M := M))
    let mut binds : Array Bind := #[]
    let mut unnestArgs : Array String := #[]
    let mut aliasCols : Array String := #[]
    let mut joinPreds : Array String := #[]
    let mut colIdx := 0
    for (col, sqlTy) in pkCols do
      let pgTy := toPgTypeKind sqlTy
      let alias := s!"k_{colIdx}"
      let colVals := encodedPks.map fun row => row[colIdx]?.getD .null
      binds := binds.push (.const (.array colVals (some sqlTy)))
      unnestArgs := unnestArgs.push s!"${binds.size}::{pgTy.toSql}[]"
      aliasCols := aliasCols.push (quoteIdent alias)
      if colVals.any (· == .null) then
        joinPreds := joinPreds.push s!"_t.{quoteIdent col} IS NOT DISTINCT FROM _v.{quoteIdent alias}"
      else
        joinPreds := joinPreds.push s!"_t.{quoteIdent col} = _v.{quoteIdent alias}"
      colIdx := colIdx + 1
    let mut wgIdx := 0
    for (col, sqlTy) in wgCols do
      let pgTy := toPgTypeKind sqlTy
      let hasPresent := encodedWgs.any fun row => (row[wgIdx]?.join).isSome
      if hasPresent then
        let hasAbsent := encodedWgs.any fun row => (row[wgIdx]?.join).isNone
        let alias := s!"wg_{wgIdx}"
        let colVals := encodedWgs.map fun row => (row[wgIdx]?.join).getD .null
        binds := binds.push (.const (.array colVals (some sqlTy)))
        unnestArgs := unnestArgs.push s!"${binds.size}::{pgTy.toSql}[]"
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

private def reorderByKeys {α : Type} (expectedKeys : Array String)
    (rows : Array (Option Nat × SqlRow)) (decodeWithKey : SqlRow → Except String (String × α)) :
    Except String (Array α) := do
  let mut byKey : Array (String × α) := Array.mkEmpty rows.size
  for (_, row) in rows do
    let (k, v) ← decodeWithKey row
    if byKey.any (·.1 == k) then
      throw s!"duplicate returned key '{k}' from delete"
    byKey := byKey.push (k, v)
  let mut ordered : Array α := Array.mkEmpty expectedKeys.size
  for ek in expectedKeys do
    match byKey.find? (·.1 == ek) with
    | some (_, v) => ordered := ordered.push v
    | none => throw s!"missing returned row for key '{ek}'"
  return ordered

private def buildDeletePlan {M α : Type} [Deleteable M]
    (target : Target)
    (items : Array (Deleteable.Delete M))
    (returningCols : List String)
    (decodeWithKey : SqlRow → Except String (String × α))
    (limits : DeleteLimits := {}) : Except DeleteError (DeletePlan α) := do
  checkBatchPreconditions (M := M) items limits
  let table := Deleteable.table M
  let pkCols := Deleteable.pkColumns M
  let wgCols := Deleteable.writeGuardColumns M
  let versionCol? := Deleteable.versionColumn M
  let entityName := Deleteable.entityName M
  if pkCols.isEmpty then
    throw (.sqlError s!"model '{entityName}' has no primary key columns")
  if returningCols.isEmpty then
    throw (.sqlError s!"model '{entityName}' has no RETURNING columns")

  let resultColumns ← buildResultCols table returningCols
  let mut binds : Array Bind := #[]

  let stmt : Statement ←
    if items.size == 1 then
      let some item := items[0]?
        | throw (.sqlError "empty delete batch")
      let pkVals := Deleteable.encodePk (M := M) item
      if pkVals.size != pkCols.length then
        throw (.sqlError s!"encoded PK length {pkVals.size} does not match PK column count {pkCols.length}")
      let wgVals := Deleteable.encodeWriteGuards (M := M) item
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
        let some verVal := Deleteable.encodeVersion? (M := M) item
          | throw (.sqlError s!"model '{entityName}' is versioned but encodeVersion? returned none")
        binds := binds.push (.const verVal)
        whereClauses := whereClauses.push s!"{quoteIdent vc} = ${binds.size}"

      if binds.size > target.bindBudget then
        throw (.planError (.bindBudgetExceeded .postgres binds.size target.bindBudget))

      let whereSql := " AND ".intercalate whereClauses.toList
      let retSql := returningCols.map quoteIdent |> ", ".intercalate
      pure {
        sql := s!"DELETE FROM {quoteDmlTable table} WHERE {whereSql} RETURNING {retSql}"
        binds
        resultColumns
      }
    else
      let mut encodedPks : Array (Array SqlValue) := Array.mkEmpty items.size
      let mut encodedWgs : Array (Array (Option SqlValue)) := Array.mkEmpty items.size
      for item in items do
        let pkVals := Deleteable.encodePk (M := M) item
        if pkVals.size != pkCols.length then
          throw (.sqlError s!"encoded PK length {pkVals.size} does not match PK column count {pkCols.length}")
        encodedPks := encodedPks.push pkVals
        let wgVals := Deleteable.encodeWriteGuards (M := M) item
        if wgVals.size != wgCols.length then
          throw (.sqlError s!"encoded write-guard length {wgVals.size} does not match write-guard column count {wgCols.length}")
        encodedWgs := encodedWgs.push wgVals

      let mut unnestArgs : Array String := #[]
      let mut valuesCols : Array String := #[]
      let mut whereClauses : Array String := #[]
      let mut idx := 0
      for (col, sqlTy) in pkCols do
        let pgTy := toPgTypeKind sqlTy
        let alias := s!"k_{idx}"
        let colVals := encodedPks.map fun row => row[idx]?.getD .null
        binds := binds.push (.const (.array colVals (some sqlTy)))
        unnestArgs := unnestArgs.push s!"${binds.size}::{pgTy.toSql}[]"
        valuesCols := valuesCols.push (quoteIdent alias)
        if colVals.any (· == .null) then
          whereClauses := whereClauses.push s!"_t.{quoteIdent col} IS NOT DISTINCT FROM _v.{quoteIdent alias}"
        else
          whereClauses := whereClauses.push s!"_t.{quoteIdent col} = _v.{quoteIdent alias}"
        idx := idx + 1

      let mut wgIdx := 0
      for (col, sqlTy) in wgCols do
        let pgTy := toPgTypeKind sqlTy
        let hasPresent := encodedWgs.any fun row => (row[wgIdx]?.join).isSome
        if hasPresent then
          let hasAbsent := encodedWgs.any fun row => (row[wgIdx]?.join).isNone
          let alias := s!"wg_{wgIdx}"
          let colVals := encodedWgs.map fun row => (row[wgIdx]?.join).getD .null
          binds := binds.push (.const (.array colVals (some sqlTy)))
          unnestArgs := unnestArgs.push s!"${binds.size}::{pgTy.toSql}[]"
          valuesCols := valuesCols.push (quoteIdent alias)
          if hasAbsent then
            whereClauses := whereClauses.push s!"(_v.{quoteIdent alias} IS NULL OR _t.{quoteIdent col} = _v.{quoteIdent alias})"
          else
            whereClauses := whereClauses.push s!"_t.{quoteIdent col} = _v.{quoteIdent alias}"
        wgIdx := wgIdx + 1

      if let some vc := versionCol? then
        let mut verVals : Array SqlValue := Array.mkEmpty items.size
        for item in items do
          let some verVal := Deleteable.encodeVersion? (M := M) item
            | throw (.sqlError s!"model '{entityName}' is versioned but encodeVersion? returned none")
          verVals := verVals.push verVal
        binds := binds.push (.const (.array verVals (some .int64)))
        unnestArgs := unnestArgs.push s!"${binds.size}::int8[]"
        valuesCols := valuesCols.push (quoteIdent "ver")
        whereClauses := whereClauses.push s!"_t.{quoteIdent vc} = _v.{quoteIdent "ver"}"

      if binds.size > target.bindBudget then
        throw (.planError (.bindBudgetExceeded .postgres binds.size target.bindBudget))

      let unnestSql := ", ".intercalate unnestArgs.toList
      let valuesColSql := ", ".intercalate valuesCols.toList
      let whereSql := " AND ".intercalate whereClauses.toList
      let retSql := returningCols.map (fun c => s!"_t.{quoteIdent c}") |> ", ".intercalate
      pure {
        sql := s!"DELETE FROM {quoteDmlTable table} AS _t USING unnest({unnestSql}) AS _v({valuesColSql}) WHERE {whereSql} RETURNING {retSql}"
        binds
        resultColumns
      }

  let expectedKeys := items.map fun d =>
    Deleteable.keyToString (M := M) (Deleteable.extractKey (M := M) d)
  let isVersioned := versionCol?.isSome

  return {
    plan := {
      target
      steps := #[.statement stmt]
      expectedCount := items.size
      expectedKeys
      extractRowKey? := some fun row => (·.1) <$> decodeWithKey row
      hasVersionCheck := isVersioned
      diagnostics? := if isVersioned then some (buildDiagnostic (M := M) target items) else none
      decodeResult := fun rows => reorderByKeys expectedKeys rows decodeWithKey
    }
  }

/-- Plan a PostgreSQL batch hard delete returning `Deleteable.Key M`. -/
public def planDelete {M : Type} [Deleteable M]
    (target : Target) (items : Array (Deleteable.Delete M)) (limits : DeleteLimits := {}) :
    Except DeleteError (DeletePlan (Deleteable.Key M)) :=
  let pkCols := (Deleteable.pkColumns M).map (·.1)
  buildDeletePlan target items pkCols (fun row => do
    let k ← Deleteable.decodeKey (M := M) row
    return (Deleteable.keyToString (M := M) k, k)) limits

/-- Plan a PostgreSQL batch hard delete returning full `M` models via `RETURNING`. -/
public def planDeleteReturning {M : Type} [Deleteable M]
    (target : Target) (items : Array (Deleteable.Delete M)) (limits : DeleteLimits := {}) :
    Except DeleteError (DeletePlan M) :=
  let allCols := (Deleteable.table M).columns.map (·.name)
  buildDeletePlan target items allCols (fun row => do
    let m ← Deleteable.decodeRow (M := M) row
    match Deleteable.extractKeyFromRow (M := M) m with
    | some k => return (Deleteable.keyToString (M := M) k, m)
    | none => throw s!"Could not extract key from deleted '{Deleteable.entityName M}' row") limits

end AppFrame.Postgres.Delete
